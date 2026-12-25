(in-package #:canvas-backend-impeller)

;;; Images as Impeller textures. The renderer holds them (renderer.lisp): RENDERER-TEXTURES has
;;; every texture alive, RENDERER-IMAGES the texture of each image.

(defgeneric impeller-texture-width (texture)
  (:documentation "TEXTURE's width in texels, also after its release."))

(defgeneric impeller-texture-height (texture)
  (:documentation "TEXTURE's height in texels, also after its release."))

(defclass impeller-texture (owned)
  ((renderer :initarg :renderer :reader texture-renderer)
   (handle :initarg :handle :accessor texture-handle)
   (width :initarg :width :reader impeller-texture-width)
   (height :initarg :height :reader impeller-texture-height)
   (image :initarg :image :initform nil :reader texture-image
          :documentation "The image it was made from; NIL for an adopted one.")
   (parts :initform (make-hash-table :test #'equal) :reader texture-parts
          :documentation "(left top width height) of the image -> (native texture of those texels .
when last used), +PARTS-KEPT+ at most."))
  (:documentation "An Impeller texture held by a renderer: an image's (IMAGE-TEXTURE) or the
caller's own (ADOPT-TEXTURE). It can be the source of a CANVAS-PROTOCOL:DRAW-IMAGE."))

(defun image-rgba-octets (image)
  "The samples of IMAGE as red, green, blue and alpha, straight."
  (unless (eql 8 (image:image-depth image))
    (error 'image:image-unsupported-feature
           :format (image:image-format image)
           :feature (format nil "a texture of a depth-~A image" (image:image-depth image))))
  (image:image-pixels (image:convert-image image :rgba)))

(defun upload-image (context image)
  "IMAGE as a new Impeller texture, premultiplied; the caller's to release."
  (let* ((width (image:image-width image))
         (height (image:image-height image))
         (octets (image-rgba-octets image))
         (size (* 4 width height)))
    (declare (type (simple-array (unsigned-byte 8) (*)) octets))
    (cffi:with-foreign-object (texels :uint8 size)
      (loop for pixel of-type fixnum from 0 below size by 4
            for alpha = (aref octets (+ pixel 3))
            do (dotimes (channel 3)
                 (setf (cffi:mem-aref texels :uint8 (+ pixel channel))
                       (round (* alpha (aref octets (+ pixel channel))) 255)))
               (setf (cffi:mem-aref texels :uint8 (+ pixel 3)) alpha))
      (with-foreign-structs ((descriptor ffi:impeller-texture-descriptor
                                         :pixel-format ffi:+impeller-pixel-format-rgba8888+
                                         :mip-count 1)
                             ;; Impeller copies the texels before the call returns
                             (mapping ffi:impeller-mapping
                                      :data texels :length size :on-release (cffi:null-pointer)))
        (let ((extent (cffi:foreign-slot-pointer
                       descriptor '(:struct ffi:impeller-texture-descriptor) :size)))
          (setf (cffi:foreign-slot-value extent '(:struct ffi:impeller-i-size) :width) width
                (cffi:foreign-slot-value extent '(:struct ffi:impeller-i-size) :height) height))
        (checked-handle (ffi:impeller-texture-create-with-contents-new
                         context descriptor mapping (cffi:null-pointer))
                        "ImpellerTextureCreateWithContentsNew")))))

(defun add-texture (renderer handle width height &optional image)
  "A new texture of RENDERER, which owns HANDLE from now on."
  (let ((texture (make-instance 'impeller-texture
                                :thread (owner-thread renderer) :renderer renderer
                                :handle handle :width width :height height :image image)))
    (setf (gethash texture (renderer-textures renderer)) t)
    texture))

(defun texture-of-image (renderer image)
  (or (gethash image (renderer-images renderer))
      (setf (gethash image (renderer-images renderer))
            (add-texture renderer (upload-image (drawing-context renderer) image)
                         (image:image-width image) (image:image-height image) image))))

(defun image-texture (renderer image)
  "The texture of the image-protocol image IMAGE: uploaded the first time, the same object for
the same (EQ) image afterwards. IMAGE must not be changed after that. RENDERER holds on to both
until the texture (RELEASE-IMPELLER-TEXTURE) or RENDERER is released."
  (check-type renderer impeller-renderer)
  (with-entry (renderer)
    (check-type image image:image)
    (texture-of-image renderer image)))

(defun adopt-texture (renderer handle width height)
  "A texture around HANDLE, an Impeller texture of WIDTH by HEIGHT that the caller made.
RENDERER takes over the caller's reference."
  (check-type renderer impeller-renderer)
  (with-entry (renderer)
    (check-type handle native-handle)
    (check-type width (integer 1))
    (check-type height (integer 1))
    (add-texture renderer handle width height)))

(defun release-impeller-texture (texture)
  "Release TEXTURE and what was cut from it. -> true the first time, then NIL. An image drawn
or asked for again gets a new one."
  (check-type texture impeller-texture)
  (release-entry texture))

(defmethod free-parts ((texture impeller-texture))
  (let* ((renderer (texture-renderer texture))
         (image (texture-image texture))
         (images (renderer-images renderer))
         (parts (texture-parts texture)))
    ;; first, so that the image never answers a texture released in part; and only its own
    ;; entry, as the image can have a new texture by the time an interrupted release goes on
    (when (eq texture (gethash image images))
      (remhash image images))
    (loop for key being the hash-keys of parts using (hash-value part)
          do (remhash key parts)
             (ffi:impeller-texture-release (car part)))
    (free-handle (texture-handle texture) #'ffi:impeller-texture-release)
    (remhash texture (renderer-textures renderer))))

(defun impeller-texture-handle (texture)
  "TEXTURE's Impeller handle, which stays TEXTURE's. IMPELLER-OBJECT-RELEASED after its
release."
  (check-type texture impeller-texture)
  (check-live texture)
  (texture-handle texture))

(defconstant +parts-kept+ 32
  "How many cut out textures an image keeps, those used last. A source rectangle that moves makes
a new one at every step; one that is drawn again among the last so many is not uploaded again.")

(defun image-part (renderer texture rectangle)
  "The native texture of the texels RECTANGLE, (left top width height), of TEXTURE's image."
  (let* ((parts (texture-parts texture))
         (entry (gethash rectangle parts)))
    (unless entry
      ;; a display list that draws the part dropped here holds on to it
      (when (>= (hash-table-count parts) +parts-kept+)
        (drop-oldest-entry parts #'ffi:impeller-texture-release))
      (setf entry (cons (upload-image (drawing-context renderer)
                                      (apply #'image:crop-image (texture-image texture)
                                             rectangle))
                        0)
            (gethash rectangle parts) entry))
    (setf (cdr entry) (incf (renderer-clock renderer)))
    (car entry)))

(defun sampled-texture (renderer texture source-rect)
  "What to sample for SOURCE-RECT (NIL: all) of TEXTURE -> a native handle and the rectangle
in it, a list; NIL when SOURCE-RECT touches no texel. Impeller has no strict source rectangle,
so the texels an image's rectangle touches become a texture of their own (IMAGE-PART): with
linear sampling no colour from outside comes in. An adopted texture has no texels to cut."
  (let ((handle (texture-handle texture))
        (all-width (impeller-texture-width texture))
        (all-height (impeller-texture-height texture)))
    (cond ((null source-rect) (values handle (list 0 0 all-width all-height)))
          ((null (texture-image texture)) (values handle source-rect))
          (t
           (destructuring-bind (x y width height) source-rect
             (let* ((left (max 0 (floor x)))
                    (top (max 0 (floor y)))
                    (part-width (- (min all-width (ceiling (+ x width))) left))
                    (part-height (- (min all-height (ceiling (+ y height))) top)))
               (when (and (plusp part-width) (plusp part-height))
                 (values (image-part renderer texture (list left top part-width part-height))
                         (list (- x left) (- y top) width height)))))))))
