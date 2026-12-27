(in-package #:canvas-backend-impeller)

;;; The renderer. Every entry goes the same way: PREPARE answers the list to draw, with every
;;; refusal signalled; COMPILE-DISPLAY-LIST makes one Impeller display list of it; the target
;;; gets that display list. So a target gets the whole picture or nothing, whatever fails.

(defgeneric impeller-renderer-context (renderer)
  (:documentation "The Impeller context RENDERER was made with, the caller's; also after
RENDERER's release."))

(defclass impeller-renderer (owned canvas:draw-renderer)
  ((context :initarg :context :reader impeller-renderer-context)
   (graphics :initarg :graphics :reader renderer-graphics
             :documentation "The GL resolver, or :METAL.")
   (measurer :initform (make-impeller-measurer) :reader canvas:renderer-measurer)
   (framebuffer :initform nil :accessor renderer-framebuffer)
   (framebuffers-made :initform 0 :accessor renderer-framebuffers-made)
   (textures :initform (make-hash-table :test #'eq) :reader renderer-textures
             :documentation "The textures alive, as keys.")
   (images :initform (make-hash-table :test #'eq) :reader renderer-images
           :documentation "Image -> its texture.")
   (paragraphs :initform (make-hash-table :test #'equal) :reader renderer-paragraphs
               :documentation "(string family width style) -> (paragraph . when last used).")
   (paragraph-cache-size :initarg :paragraph-cache-size :reader renderer-paragraph-cache-size)
   (clock :initform 0 :accessor renderer-clock
          :documentation "Counts the uses of the cached paragraphs and cut out textures."))
  (:documentation "A canvas-protocol draw renderer on an Impeller context. See
MAKE-IMPELLER-RENDERER."))

(defun make-impeller-renderer (context graphics &key (paragraph-cache-size 256))
  "A renderer on CONTEXT, an Impeller context that stays the caller's; a NULL one is refused when
it is first needed. GRAPHICS is what CONTEXT was made for, as
CL-STACK-IMPELLER:MAKE-IMPELLER-CONTEXT takes it: a resolver, a function of a GL function's name
that answers its address, or :METAL. At most PARAGRAPH-CACHE-SIZE laid out texts are kept
between draw lists. The calling thread owns the renderer. Release it, before CONTEXT, with
RELEASE-IMPELLER-RENDERER."
  (check-type context cffi:foreign-pointer)
  (check-type graphics (or function symbol))
  (check-type paragraph-cache-size (integer 0))
  (impeller:with-impeller-float-traps
      (make-instance 'impeller-renderer :context context :graphics graphics
                                        :paragraph-cache-size paragraph-cache-size)))

(defun drawing-context (renderer)
  "RENDERER's Impeller context, where Impeller is going to use it. A renderer on a NULL context
can measure and compile text; what needs the context is a TYPE-ERROR."
  (let ((context (impeller-renderer-context renderer)))
    (check-type context native-handle)
    context))

(defun drop-framebuffer (renderer)
  (free-handle (renderer-framebuffer renderer) #'impeller:destroy-framebuffer))

(defun release-impeller-renderer (renderer)
  "Release RENDERER: its textures, cached paragraphs, measurer (with the layouts still alive)
and framebuffer, not its Impeller context, which must be released after it. -> true the first
time, then NIL."
  (check-type renderer impeller-renderer)
  (release-entry renderer))

(defmethod free-parts ((renderer impeller-renderer))
  (loop for texture being the hash-keys of (renderer-textures renderer)
        do (release-owned texture))
  (loop with paragraphs = (renderer-paragraphs renderer)
        for key being the hash-keys of paragraphs using (hash-value entry)
        do (remhash key paragraphs)
           (ffi:impeller-paragraph-release (car entry)))
  (release-owned (canvas:renderer-measurer renderer))
  (drop-framebuffer renderer))

(defmacro with-impeller-renderer ((variable context graphics &rest options) &body body)
  "Run BODY with VARIABLE bound to a renderer made with MAKE-IMPELLER-RENDERER from CONTEXT,
GRAPHICS and OPTIONS, released on every way out."
  (let ((renderer (gensym "RENDERER")))
    `(let ((,renderer (make-impeller-renderer ,context ,graphics ,@options)))
       (unwind-protect (let ((,variable ,renderer)) ,@body)
         (release-impeller-renderer ,renderer)))))

(defun impeller-renderer-resources (renderer)
  "What RENDERER holds, a property list: :FRAMEBUFFERS alive (0 or 1), :FRAMEBUFFERS-MADE so
far, :TEXTURES alive (those cut out for a source rectangle included), :PARAGRAPHS in its cache
and :LAYOUTS alive of its measurer."
  (check-type renderer impeller-renderer)
  (list :framebuffers (if (renderer-framebuffer renderer) 1 0)
        :framebuffers-made (renderer-framebuffers-made renderer)
        :textures (loop for texture being the hash-keys of (renderer-textures renderer)
                        sum (1+ (hash-table-count (texture-parts texture))))
        :paragraphs (hash-table-count (renderer-paragraphs renderer))
        :layouts (impeller-measurer-layout-count (canvas:renderer-measurer renderer))))

(defmethod canvas:renderer-unsupported-features ((renderer impeller-renderer))
  ;; Impeller's C interface has no path effect; a dashed :LINE is drawn piece by piece
  (list (list :dashes :rect :rounded-rect :oval :path)))

;;; --- the paragraph cache ---

(defun call-with-text-paragraph (renderer string style wrap-width function)
  "Call FUNCTION with the paragraph RENDERER's measurer lays out for these, from the cache when
it is there. FUNCTION does not keep it."
  (let* ((measurer (canvas:renderer-measurer renderer))
         ;; the family found, not only those asked for: *GENERIC-FONT-FAMILIES* can be rebound
         (family (style-family measurer style))
         (cache (renderer-paragraphs renderer))
         (entry (gethash (list string family wrap-width style) cache))
         (size (renderer-paragraph-cache-size renderer)))
    (flet ((new-paragraph ()
             (make-paragraph (measurer-typography measurer) string style family wrap-width)))
      (cond (entry
             (setf (cdr entry) (incf (renderer-clock renderer)))
             (funcall function (car entry)))
            ((zerop size)
             (impeller:with-impeller-handles ((paragraph :paragraph (new-paragraph)))
               (funcall function paragraph)))
            (t
             (loop while (>= (hash-table-count cache) size)
                   do (drop-oldest-entry cache #'ffi:impeller-paragraph-release))
             (let ((paragraph (new-paragraph)))
               (setf (gethash (list (copy-seq string) family wrap-width (copy-tree style)) cache)
                     (cons paragraph (incf (renderer-clock renderer))))
               (funcall function paragraph)))))))

;;; --- from a draw list to a display list ---

(defun prepare (renderer draw-list)
  "DRAW-LIST as it will be drawn, valid and with every refusal answered. canvas-protocol
resolves what RENDERER declares; what is no image and no texture is refused here, and so is a
line of too many dashes. RENDERER's measurer, which a caller can release, must be alive: texts
are laid out with it."
  (check-live (canvas:renderer-measurer renderer))
  (loop for operation in (canvas:resolve-draw-list renderer draw-list)
        for index from 0
        for source = (and (eq :image (first operation)) (second operation))
        when (typep source 'impeller-texture)
          do (check-live source)
        when (eq :line (first operation))
          do (apply #'check-dash-count (rest operation))
        if (and (eq :image (first operation))
                (not (typep source '(or impeller-texture image:image))))
          append (canvas:render-unsupported renderer operation index :feature :image-source)
        else
          collect operation))

(defun compile-display-list (renderer prepared scale)
  "PREPARED at SCALE pixels a unit as an Impeller display list, the caller's to release."
  (impeller:with-impeller-handles
      ((builder :display-list-builder
                (ffi:impeller-display-list-builder-new (cffi:null-pointer))))
    (ffi:impeller-display-list-builder-scale builder (single scale) (single scale))
    (dolist (operation prepared)
      (emit-operation renderer builder operation))
    (checked-handle (ffi:impeller-display-list-builder-create-display-list-new builder)
                    "ImpellerDisplayListBuilderCreateDisplayListNew")))

(defun draw-prepared (renderer context prepared scale target width height)
  "Draw PREPARED on TARGET as CL-STACK-IMPELLER:DRAW-DISPLAY-LIST takes and answers it. CONTEXT
is RENDERER's DRAWING-CONTEXT."
  (impeller:with-impeller-handles
      ((display-list :display-list (compile-display-list renderer prepared scale)))
    (impeller:draw-display-list context target display-list :width width :height height)))

;;; --- the entries ---

(defstruct (metal-layer (:constructor %make-metal-layer (pointer)) (:copier nil) (:predicate nil))
  "A target of RENDER-DRAW-LIST: see the function METAL-LAYER."
  (pointer nil :read-only t))

(defun metal-layer (pointer)
  "The CAMetalLayer at POINTER, such as a window library gives for its window, as a target of
RENDER-DRAW-LIST. A plain pointer is a display-list builder there. The layer stays the
caller's and must live as long as it is drawn to."
  (check-type pointer native-handle)
  (%make-metal-layer pointer))

(defmethod canvas:render-draw-list ((renderer impeller-renderer) draw-list target
                                    &key (scale 1) width height &allow-other-keys)
  "TARGET is one of
- an Impeller display-list builder (a foreign pointer), which gets the picture between a save
  and a restore;
- the name of a GL framebuffer (0: the window's), which is cleared and drawn. WIDTH and HEIGHT
  are its true size in pixels: neither they nor that the name exists is checked. It stays
  bound;
- a METAL-LAYER, for a renderer made with :METAL. Its next drawable gets the size WIDTH by
  HEIGHT pixels, is drawn and presented.
SCALE is pixels a unit. -> the list as drawn, and whether it was: NIL when the layer had no
drawable, so that the caller still owes this frame, else T."
  (with-entry (renderer)
    (check-type scale (real (0)))
    (if (eq :metal (renderer-graphics renderer))
        (check-type target (or native-handle metal-layer))
        (check-type target (or native-handle (integer 0))))
    (let ((builder-p (cffi:pointerp target)))
      (unless builder-p
        (check-type width (integer 1))
        (check-type height (integer 1)))
      (let ((prepared (prepare renderer draw-list)))
        (values prepared
                (if builder-p
                    (impeller:with-impeller-handles
                        ((display-list :display-list
                                       (compile-display-list renderer prepared scale)))
                      (ffi:impeller-display-list-builder-save target)
                      (ffi:impeller-display-list-builder-draw-display-list
                       target display-list 1f0)
                      (ffi:impeller-display-list-builder-restore target)
                      t)
                    (draw-prepared renderer (drawing-context renderer) prepared scale
                                   (if (typep target 'metal-layer)
                                       (metal-layer-pointer target)
                                       target)
                                   width height)))))))

(defun draw-list-display-list (renderer draw-list &key (scale 1))
  "DRAW-LIST at SCALE pixels a unit as an Impeller display list: immutable, to draw as often as
wanted. The caller releases it (CL-STACK-IMPELLER.FFI:IMPELLER-DISPLAY-LIST-RELEASE) before the
Impeller context."
  (check-type renderer impeller-renderer)
  (with-entry (renderer)
    (check-type scale (real (0)))
    (compile-display-list renderer (prepare renderer draw-list) scale)))

(defun ensure-framebuffer (renderer width height)
  "RENDERER's own framebuffer, WIDTH by HEIGHT pixels: the one it has when the size is equal."
  (let ((framebuffer (renderer-framebuffer renderer)))
    (if (and framebuffer
             (= width (impeller:framebuffer-width framebuffer))
             (= height (impeller:framebuffer-height framebuffer)))
        framebuffer
        (progn
          (drop-framebuffer renderer)
          (setf framebuffer (impeller:make-framebuffer (renderer-graphics renderer) width height)
                (renderer-framebuffer renderer) framebuffer)
          (incf (renderer-framebuffers-made renderer))
          framebuffer))))

(defun render-draw-list-pixels (renderer draw-list width height &key (scale 1))
  "DRAW-LIST drawn on WIDTH by HEIGHT units at SCALE pixels a unit -> an array (rows columns 4)
of (unsigned-byte 8): row 0 the top; red, green, blue and alpha, premultiplied; 0 0 0 0 where
nothing is drawn. Framebuffer 0 is bound afterwards."
  (check-type renderer impeller-renderer)
  (with-entry (renderer)
    (check-type width (real (0)))
    (check-type height (real (0)))
    (check-type scale (real (0)))
    (let* ((prepared (prepare renderer draw-list))
           (context (drawing-context renderer))
           (columns (ceiling (* width scale)))
           (rows (ceiling (* height scale)))
           (framebuffer (ensure-framebuffer renderer columns rows)))
      (unwind-protect
           (progn
             (draw-prepared renderer context prepared scale framebuffer nil nil)
             (impeller:read-framebuffer framebuffer))
        (impeller:unbind-framebuffer framebuffer)))))

(defun render-draw-list-image (renderer draw-list width height &key (scale 1))
  "The picture of RENDER-DRAW-LIST-PIXELS as an image-protocol image, :RGBA with straight
alpha."
  (let* ((pixels (render-draw-list-pixels renderer draw-list width height :scale scale))
         (size (array-total-size pixels))
         (octets (make-array size :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 8) (* * 4)) pixels))
    (loop for pixel of-type fixnum from 0 below size by 4
          for alpha = (row-major-aref pixels (+ pixel 3))
          do (setf (aref octets (+ pixel 3)) alpha)
             (unless (zerop alpha)
               (dotimes (channel 3)
                 (setf (aref octets (+ pixel channel))
                       (min 255 (round (* 255 (row-major-aref pixels (+ pixel channel)))
                                       alpha))))))
    (image:make-image :width (array-dimension pixels 1) :height (array-dimension pixels 0)
                      :format :rgba :pixels octets)))
