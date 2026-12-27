(in-package #:canvas-backend-impeller/tests)

;;; The renderer (brief: "UI2 contract (canvas-backend-impeller 0.1.0)", The renderer).
;;; Each case makes its own hidden window, GL context, Impeller context and renderer, and
;;; takes them down again, on the thread that runs the case.

(defun rust-square (&optional (x 4) (y 4) (size 4))
  (canvas:draw-rect x y size size *rust*))

(defparameter *rust-pixel* '(200 40 20 255))
(defparameter *azure-pixel* '(20 120 200 255))
(defparameter *white-pixel* '(255 255 255 255))

;;; --- what it is ---

(deftest renderer-kind
  (call-with-impeller-context
   (lambda (context)
     (backend:with-impeller-renderer (renderer context (graphics))
       (ok (typep renderer 'backend:impeller-renderer))
       (ok (typep renderer 'canvas:draw-renderer))
       (ok (eq context (backend:impeller-renderer-context renderer)))
       (let ((measurer (canvas:renderer-measurer renderer)))
         (ok (typep measurer 'backend:impeller-measurer))
         (ok (eq measurer (canvas:renderer-measurer renderer)) "one measurer, every time")
         (backend:with-impeller-measurer (other)
           (ok (= (width-of measurer "Hello, world" (style :size 16))
                  (width-of other "Hello, world" (style :size 16)))
               "it measures as a measurer made alone does")
           (ok (plusp (width-of measurer "Hello, world" (style :size 16))))))))))

(deftest unsupported-features-are-data
  (with-renderer (renderer)
    (ok (equal '((:dashes :rect :rounded-rect :oval :path))
               (canvas:renderer-unsupported-features renderer))
        "dashes, on the four kinds Impeller cannot dash")
    (let ((list (on-white 16 16 (rust-square))))
      (ok (equal list (canvas:resolve-draw-list renderer list))
          "canvas-protocol takes the declaration: it resolves a list with it"))))

;;; --- pixels ---

(deftest pixels-are-an-array-of-rows
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer (canvas:make-draw-list (rust-square 4 4 4)) 30 20)))
      (ok (equal '(20 30 4) (array-dimensions pixels)) "rows, columns, four channels")
      (ok (equal '(unsigned-byte 8) (array-element-type pixels)))
      (ok (equal *rust-pixel* (pixel pixels 4 4)))
      (ok (equal *rust-pixel* (pixel pixels 7 7)))
      (ok (equal '(0 0 0 0) (pixel pixels 8 8)) "nothing drawn: transparent")
      (ok (equal '(0 0 0 0) (pixel pixels 29 19)))
      (ok (= 16 (count-pixels pixels *rust*))))))

(deftest pixels-are-cleared-between-calls
  (with-renderer (renderer)
    (setf *sink* (pixels-of renderer (canvas:make-draw-list (rust-square 0 0 16)) 16 16))
    (let ((pixels (pixels-of renderer (canvas:make-draw-list (rust-square 8 8 4)) 16 16)))
      (ok (equal '(0 0 0 0) (pixel pixels 2 2)) "the picture before is gone")
      (ok (equal *rust-pixel* (pixel pixels 9 9))))))

(deftest pixels-are-premultiplied-and-images-are-not
  (with-renderer (renderer)
    (let* ((list (canvas:make-draw-list (canvas:draw-rect 0 0 8 8 (rgb 255 0 0 1/5))))
           (pixels (pixels-of renderer list 16 16))
           (image (backend:render-draw-list-image renderer list 16 16)))
      (ok (equal '(51 0 0 51) (pixel pixels 2 2)) "red at a fifth, as the framebuffer holds it")
      (ok (typep image 'image:image))
      (when (typep image 'image:image)
        (ok (equal '(16 16) (list (image:image-width image) (image:image-height image))))
        (ok (eq :rgba (image:image-format image)))
        (ok (= (* 16 16 4) (length (image:image-pixels image))))
        (ok (equalp #(255 0 0 51) (subseq (image:image-pixels image) (* 4 (+ 2 (* 2 16)))
                                           (+ 4 (* 4 (+ 2 (* 2 16))))))
            "the image has straight alpha")
        (ok (= 0 (aref (image:image-pixels image) (+ 3 (* 4 (+ 12 (* 12 16))))))
            "transparent where nothing is drawn")))))

(deftest an-image-of-an-opaque-picture
  (with-renderer (renderer)
    (let ((image (backend:render-draw-list-image
                  renderer (on-white 8 4 (rust-square 0 0 2)) 8 4 :scale 2)))
      (ok (typep image 'image:image))
      (when (typep image 'image:image)
        (ok (equal '(16 8) (list (image:image-width image) (image:image-height image)))
            "the image has the size in pixels")
        (ok (equalp #(200 40 20 255) (subseq (image:image-pixels image) 0 4))
            "the first pixel of the image is the top left of the picture")
        (ok (equalp #(200 40 20 255) (subseq (image:image-pixels image)
                                              (* 4 (+ 3 (* 3 16))) (+ 4 (* 4 (+ 3 (* 3 16)))))))
        (ok (equalp #(255 255 255 255) (subseq (image:image-pixels image)
                                                (* 4 (+ 4 (* 3 16)))
                                                (+ 4 (* 4 (+ 4 (* 3 16)))))))
        (ok (equalp #(255 255 255 255) (subseq (image:image-pixels image)
                                                (* 4 (* 7 16)) (+ 4 (* 4 (* 7 16)))))
            "the last row is the bottom: white")))))

(deftest the-first-row-is-the-top
  ;; glReadPixels answers the bottom row first; a picture that is not symmetric shows it.
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer
                             (on-white 16 32
                                       (canvas:draw-rect 0 0 8 4 *rust*)
                                       (canvas:draw-rect 0 28 8 4 *azure*))
                             16 32)))
      (ok (equal *rust-pixel* (pixel pixels 2 1)) "the rectangle at y 0 is in row 1")
      (ok (equal *azure-pixel* (pixel pixels 2 30)) "the rectangle at y 28 is in row 30")
      (ok (equal *white-pixel* (pixel pixels 12 1)))
      (ok (equal *white-pixel* (pixel pixels 2 16))))))

;;; --- the scale factor ---

(deftest scale-is-pixels-a-unit
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer (on-white 16 16 (rust-square 4 4 4)) 16 16 :scale 2)))
      (ok (equal '(32 32 4) (array-dimensions pixels)))
      (ok (equal *white-pixel* (pixel pixels 7 7)))
      (ok (equal *rust-pixel* (pixel pixels 8 8)))
      (ok (equal *rust-pixel* (pixel pixels 15 15)))
      (ok (equal *white-pixel* (pixel pixels 16 16)))
      (ok (equal *white-pixel* (pixel pixels 31 31)) "the white unit square fills the picture")
      (ok (= 64 (count-pixels pixels *rust*))))
    (ok (equal '(13 13 4)
               (array-dimensions (pixels-of renderer (on-white 10 10) 10 10 :scale 1.25)))
        "a size in pixels is rounded up")
    (ok (equal '(8 12 4)
               (array-dimensions (pixels-of renderer (on-white 8 5) 8 5 :scale 3/2))))))

(deftest scale-comes-before-the-lists-own-transforms
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer
                             (on-white 16 16
                                       (canvas:draw-save)
                                       (canvas:draw-translate 4 4)
                                       (rust-square 0 0 4)
                                       (canvas:draw-restore)
                                       (canvas:draw-rect 12 12 2 2 *azure*))
                             16 16 :scale 2)))
      (ok (equal *rust-pixel* (pixel pixels 8 8)) "a translation of 4 units is 8 pixels")
      (ok (equal *rust-pixel* (pixel pixels 15 15)))
      (ok (equal *white-pixel* (pixel pixels 5 5)))
      (ok (equal *white-pixel* (pixel pixels 16 16)))
      (ok (equal *azure-pixel* (pixel pixels 24 24)) "after the restore the scale holds")
      (ok (equal *azure-pixel* (pixel pixels 27 27)))
      (ok (equal *white-pixel* (pixel pixels 28 28))))))

;;; --- targets ---

(deftest a-display-list-builder-as-target
  (with-renderer (renderer)
    (let ((list (on-white 16 16 (rust-square 4 4 4)))
          (context (backend:impeller-renderer-context renderer)))
      (call-with-builder
       32 32
       (lambda (builder)
         (let ((answer (canvas:render-draw-list renderer list builder :scale 2)))
           (ok (equal list answer) "the answer is the list as it was drawn")
           (impeller:with-impeller-handles
               ((display-list :display-list
                              (ffi:impeller-display-list-builder-create-display-list-new
                               builder)))
             (let ((pixels (draw-display-list context display-list 32 32)))
               (ok (equal *white-pixel* (pixel pixels 7 7)))
               (ok (equal *rust-pixel* (pixel pixels 8 8)))
               (ok (equal *rust-pixel* (pixel pixels 15 15)))
               (ok (equal *white-pixel* (pixel pixels 16 16)))))))))))

(deftest a-builder-keeps-what-it-had-and-its-own-transform
  (with-renderer (renderer)
    (let ((context (backend:impeller-renderer-context renderer)))
      (call-with-builder
       32 16
       (lambda (builder)
         (setf *sink* (canvas:render-draw-list renderer (canvas:make-draw-list (rust-square 4 4 4))
                                               builder :scale 2))
         ;; the scale of the first list must not leak into the second
         (setf *sink* (canvas:render-draw-list
                       renderer
                       (canvas:make-draw-list (canvas:draw-rect 20 4 4 4 *azure*))
                       builder))
         (impeller:with-impeller-handles
             ((display-list :display-list
                            (ffi:impeller-display-list-builder-create-display-list-new builder)))
           (let ((pixels (draw-display-list context display-list 32 16)))
             (ok (equal *rust-pixel* (pixel pixels 9 9)) "the first list is still there")
             (ok (equal *azure-pixel* (pixel pixels 20 4))
                 "the second list is drawn at its own scale")
             (ok (equal *azure-pixel* (pixel pixels 23 7)))
             (ok (equal '(0 0 0 0) (pixel pixels 24 8))))))))))

(deftest-gl a-framebuffer-as-target
  (with-renderer (renderer)
    (let ((framebuffer (impeller:make-framebuffer #'resolve 32 32)))
      (unwind-protect
           (let ((name (impeller:framebuffer-name framebuffer)))
             (let ((answer (canvas:render-draw-list renderer (on-white 16 16 (rust-square 4 4 4))
                                                    name :width 32 :height 32 :scale 2)))
               (ok (equal (on-white 16 16 (rust-square 4 4 4)) answer)))
             (let ((pixels (impeller:read-framebuffer framebuffer)))
               (ok (equal *rust-pixel* (pixel pixels 8 8)))
               (ok (equal *rust-pixel* (pixel pixels 15 15)))
               (ok (equal *white-pixel* (pixel pixels 16 16))))
             (setf *sink* (canvas:render-draw-list
                           renderer (canvas:make-draw-list (canvas:draw-rect 20 20 4 4 *azure*))
                           name :width 32 :height 32))
             (let ((pixels (impeller:read-framebuffer framebuffer)))
               (ok (equal *azure-pixel* (pixel pixels 21 21)))
               (ok (equal '(0 0 0 0) (pixel pixels 9 9))
                   "Impeller clears a framebuffer before it draws")))
        (impeller:destroy-framebuffer framebuffer)))
    (ok (typep (condition-of (lambda ()
                               (canvas:render-draw-list renderer (on-white 16 16) 0)))
               'type-error)
        "a framebuffer needs its :width and :height")))

(deftest a-display-list-to-keep
  (with-renderer (renderer)
    (let ((display-list (backend:draw-list-display-list
                         renderer (on-white 16 16 (rust-square 4 4 4)) :scale 2)))
      (ok (and (cffi:pointerp display-list) (not (cffi:null-pointer-p display-list))))
      (when (and (cffi:pointerp display-list) (not (cffi:null-pointer-p display-list)))
        (unwind-protect
             (dotimes (time 2)
               (let ((pixels (draw-display-list (backend:impeller-renderer-context renderer)
                                                display-list 32 32)))
                 (ok (equal *rust-pixel* (pixel pixels 8 8)))
                 (ok (equal *rust-pixel* (pixel pixels 15 15)))
                 (ok (equal *white-pixel* (pixel pixels 16 16)))))
          (ffi:impeller-display-list-release display-list))))
    (let ((plain (backend:draw-list-display-list renderer (on-white 16 16 (rust-square 4 4 4)))))
      (when (and (cffi:pointerp plain) (not (cffi:null-pointer-p plain)))
        (unwind-protect
             (ok (equal *white-pixel*
                        (pixel (draw-display-list (backend:impeller-renderer-context renderer)
                                                  plain 16 16)
                               8 8))
                 "without a scale a unit is a pixel")
          (ffi:impeller-display-list-release plain))))))

(deftest an-invalid-draw-list-is-refused-before-drawing
  (with-renderer (renderer)
    (ok (typep (condition-of (lambda () (pixels-of renderer '((:rect 0 0 4)) 16 16)))
               'canvas:invalid-draw-list))
    (ok (typep (condition-of
                (lambda ()
                  (call-with-builder
                   16 16
                   (lambda (builder)
                     (canvas:render-draw-list renderer '((:no-such-operation)) builder)))))
               'canvas:invalid-draw-list))
    (ok (equal *rust-pixel* (pixel (pixels-of renderer (on-white 16 16 (rust-square)) 16 16) 5 5))
        "the renderer still draws")))

;;; --- what it holds ---

(deftest one-framebuffer-used-again
  (with-renderer (renderer)
    (flet ((made () (getf (backend:impeller-renderer-resources renderer) :framebuffers-made))
           (alive () (getf (backend:impeller-renderer-resources renderer) :framebuffers)))
      (ok (equal '(0 0) (list (alive) (made))) "none before the first picture")
      (let ((names (gl-live-names "glIsFramebuffer")))
        (dotimes (time 3)
          (setf *sink* (pixels-of renderer (on-white 16 16 (rust-square)) 16 16)))
        (ok (equal '(1 1) (list (alive) (made))) "three pictures of one size: one framebuffer")
        (unless (metal-p) (ok (= (1+ names) (gl-live-names "glIsFramebuffer")) "and the GL context says so"))
        (setf *sink* (pixels-of renderer (on-white 24 16 (rust-square)) 24 16))
        (ok (equal '(1 2) (list (alive) (made))) "another size replaces it")
        (setf *sink* (pixels-of renderer (on-white 24 16 (rust-square)) 24 16 :scale 2))
        (ok (equal '(1 3) (list (alive) (made))) "the size in pixels counts")
        (setf *sink* (pixels-of renderer (on-white 24 16 (rust-square)) 48 32))
        (ok (equal '(1 3) (list (alive) (made))) "48 by 32 pixels again: the same framebuffer")
        (unless (metal-p) (ok (= (1+ names) (gl-live-names "glIsFramebuffer"))))
        (ok (eq t (backend:release-impeller-renderer renderer)))
        (ok (eql names (gl-live-names "glIsFramebuffer"))
            "the release takes the framebuffer out of the GL context")))))

(deftest drawing-again-holds-nothing-more
  ;; Counted two ways: by the renderer, and by asking the GL context which names are alive.
  (with-renderer (renderer)
    (let* ((image (make-rgba-image 2 2 '((255 0 0 255) (0 255 0 255)
                                          (0 0 255 255) (255 255 0 255))))
           (list (on-white 96 64
                           (rust-square 4 4 16)
                           (canvas:draw-oval 30 4 20 12 (canvas:make-stroke-paint *azure* :width 2))
                           (canvas:draw-text "Hello" 4 28 (style :size 16))
                           (canvas:draw-image image 60 4 16 16)
                           (canvas:draw-image image 60 24 16 16 :source-rect '(1 0 1 2))
                           (canvas:draw-shadow (rust-square 30 30 12) *black* :blur 3 :dy 2))))
      (dotimes (time 5)
        (setf *sink* (pixels-of renderer list 96 64)))
      (let ((resources (backend:impeller-renderer-resources renderer))
            (framebuffers (gl-live-names "glIsFramebuffer"))
            (textures (gl-live-names "glIsTexture")))
        (dotimes (time 60)
          (setf *sink* (pixels-of renderer list 96 64)))
        (ok (equal resources (backend:impeller-renderer-resources renderer))
            (format nil "the renderer holds what it held: ~S" resources))
        (ok (eql framebuffers (gl-live-names "glIsFramebuffer")))
        (ok (eql textures (gl-live-names "glIsTexture")))
        (ok (equal '(1 1 2 1 0)
                   (list (getf resources :framebuffers) (getf resources :framebuffers-made)
                         (getf resources :textures) (getf resources :paragraphs)
                         (getf resources :layouts)))
            "one framebuffer; two textures (the image and the part cut out for its source
rectangle); one paragraph; no layout")))))

(deftest the-paragraph-cache-is-bounded
  (flet ((draw-texts (renderer count)
           (dotimes (number count)
             (setf *sink* (pixels-of renderer
                                     (on-white 64 24
                                               (canvas:draw-text (format nil "text ~D" number)
                                                                 2 2 (style :size 14)))
                                     64 24))))
         (paragraphs (renderer)
           (getf (backend:impeller-renderer-resources renderer) :paragraphs)))
    (with-renderer (renderer :paragraph-cache-size 4)
      (draw-texts renderer 1)
      (ok (eql 1 (paragraphs renderer)))
      (draw-texts renderer 1)
      (ok (eql 1 (paragraphs renderer)) "the same text again is the same paragraph")
      (draw-texts renderer 10)
      (ok (eql 4 (paragraphs renderer)) "never more than the size given")
      (ok (eql 0 (getf (backend:impeller-renderer-resources renderer) :layouts))
          "drawing leaves no layout alive in the measurer"))
    (with-renderer (renderer :paragraph-cache-size 0)
      (draw-texts renderer 3)
      (ok (eql 0 (paragraphs renderer)) "size 0: no cache")
      (ok (ink-p (pixels-of renderer
                            (on-white 64 24 (canvas:draw-text "text" 2 2 (style :size 14)))
                            64 24)
                 :some 0 0 64 24)
          "and text is still drawn"))
    (with-renderer (renderer)
      (draw-texts renderer 300)
      (ok (eql 256 (paragraphs renderer)) "256 unless told otherwise"))))

;;; --- lifetime and threads ---

(deftest releasing-a-renderer
  (call-with-impeller-context
   (lambda (context)
     (let* ((renderer (backend:make-impeller-renderer context (graphics)))
            (measurer (canvas:renderer-measurer renderer))
            (layout (canvas:layout-text measurer "ab" (style) nil))
            (texture (backend:image-texture renderer (make-rgba-image 1 1 '((1 2 3 255))))))
       (setf *sink* (pixels-of renderer (on-white 16 16) 16 16))
       (ok (eq t (backend:release-impeller-renderer renderer)) "true the first time")
       (ok (null (backend:release-impeller-renderer renderer)) "NIL afterwards")
       (let ((condition (condition-of (lambda () (pixels-of renderer (on-white 16 16) 16 16)))))
         (ok (typep condition 'backend:impeller-object-released))
         (ok (and (typep condition 'backend:impeller-object-released)
                  (eq renderer (backend:impeller-object-released-object condition)))))
       (ok (typep (condition-of
                   (lambda ()
                     (backend:render-draw-list-image renderer (on-white 16 16) 16 16)))
                  'backend:impeller-object-released))
       (ok (typep (condition-of
                   (lambda () (backend:draw-list-display-list renderer (on-white 16 16))))
                  'backend:impeller-object-released))
       (ok (typep (condition-of (lambda () (canvas:layout-text measurer "ab" (style) nil)))
                  'backend:impeller-object-released)
           "its measurer went with it")
       (ok (typep (condition-of (lambda () (canvas:text-layout-width layout)))
                  'backend:impeller-object-released)
           "and the measurer's layouts")
       (ok (typep (condition-of (lambda () (backend:impeller-texture-handle texture)))
                  'backend:impeller-object-released)
           "and its textures")
       (ok (eq context (backend:impeller-renderer-context renderer))
           "the context is the caller's and is still named")))))

(deftest with-impeller-renderer-releases
  (call-with-impeller-context
   (lambda (context)
     (let ((kept nil))
       (backend:with-impeller-renderer (renderer context (graphics) :paragraph-cache-size 0)
         (setf kept renderer)
         (setf *sink* (pixels-of renderer
                                 (on-white 32 16 (canvas:draw-text "a" 2 2 (style))) 32 16))
         (ok (eql 0 (getf (backend:impeller-renderer-resources renderer) :paragraphs))
             "the options reach the renderer"))
       (ok (typep (condition-of (lambda () (pixels-of kept (on-white 16 16) 16 16)))
                  'backend:impeller-object-released))
       (ok (null (backend:release-impeller-renderer kept)))
       (ok (typep (condition-of
                   (lambda ()
                     (backend:with-impeller-renderer (renderer context (graphics))
                       (setf kept renderer)
                       (error "out"))))
                  'simple-error))
       (ok (null (backend:release-impeller-renderer kept)) "released on an error too")))))

(deftest a-renderer-belongs-to-its-thread
  (with-renderer (renderer)
    (let* ((here (bt:current-thread))
           (condition (in-other-thread
                       (lambda () (pixels-of renderer (on-white 16 16) 16 16)))))
      (ok (typep condition 'backend:impeller-wrong-thread))
      (when (typep condition 'backend:impeller-wrong-thread)
        (ok (eq renderer (backend:impeller-wrong-thread-object condition)))
        (ok (eq here (backend:impeller-wrong-thread-owner condition)))
        (ok (not (eq here (backend:impeller-wrong-thread-thread condition))))
        (ok (eq t (in-other-thread
                   (lambda ()
                     (block probe
                       (handler-bind ((backend:impeller-wrong-thread
                                        (lambda (condition)
                                          (return-from probe
                                            (and (find-restart 'continue condition) t)))))
                         (setf *sink* (pixels-of renderer (on-white 16 16) 16 16))
                         nil)))))
            "the restart CONTINUE is offered, and declining it draws nothing")))
    (ok (typep (in-other-thread
                (lambda () (backend:draw-list-display-list renderer (on-white 16 16))))
               'backend:impeller-wrong-thread))
    (ok (typep (in-other-thread (lambda () (backend:release-impeller-renderer renderer)))
               'backend:impeller-wrong-thread))
    (ok (typep (in-other-thread
                (lambda ()
                  (backend:image-texture renderer (make-rgba-image 1 1 '((1 2 3 255))))))
               'backend:impeller-wrong-thread))
    (ok (equal *rust-pixel* (pixel (pixels-of renderer (on-white 16 16 (rust-square)) 16 16) 5 5))
        "refused calls changed nothing: it still draws on its own thread")))
