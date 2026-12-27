(in-package #:canvas-backend-impeller/tests)

;;; A CAMetalLayer as the target, and what RENDER-DRAW-LIST answers for each target. That
;;; Metal draws what OpenGL ES draws is the rest of the suite, which runs on (GRAPHICS).
;;; The layers here belong to no window.

(defun native (name)
  (or (cffi:foreign-symbol-pointer name) (error "no ~A in this process" name)))

(defun objc-class (name)
  (cffi:foreign-funcall-pointer (native "objc_getClass") () :string name :pointer))

(defun selector (name)
  (cffi:foreign-funcall-pointer (native "sel_registerName") () :string name :pointer))

(defmacro msg (receiver selector &rest types-and-values)
  "Send SELECTOR to RECEIVER; the arguments and the return type as in CFFI:FOREIGN-FUNCALL."
  `(cffi:foreign-funcall-pointer (native "objc_msgSend") () :pointer ,receiver
                                 :pointer (selector ,selector) ,@types-and-values))

(cffi:defcallback no-drawable :pointer ((layer :pointer) (selector :pointer))
  (declare (ignore layer selector))
  (cffi:null-pointer))

(defun drained-class ()
  "A subclass of CAMetalLayer whose nextDrawable gives nil, as a covered window's may."
  (let ((class (cffi:foreign-funcall-pointer (native "objc_allocateClassPair") ()
                                             :pointer (objc-class "CAMetalLayer")
                                             :string (format nil "CanvasDrained~D" (random 1000000000))
                                             :uint64 0 :pointer)))
    (cffi:foreign-funcall-pointer (native "class_addMethod") ()
                                  :pointer class :pointer (selector "nextDrawable")
                                  :pointer (cffi:callback no-drawable) :string "@@:" :uint8)
    (cffi:foreign-funcall-pointer (native "objc_registerClassPair") () :pointer class :void)
    class))

(defun call-with-layer (class function)
  "Call FUNCTION with a renderer and the target for a new layer of CLASS, a thunk's value."
  (with-renderer (renderer)
    (let ((layer (msg (msg (funcall class) "alloc" :pointer) "init" :pointer)))
      (unwind-protect (funcall function renderer (backend:metal-layer layer))
        (msg layer "release" :void)))))

(defmacro deftest-metal (name &body body)
  `(deftest ,name
     (if (metal-p)
         (progn ,@body)
         (skip "Metal: macOS only"))))

;;; --- on every platform ---

(deftest a-metal-layer-names-a-pointer
  (let ((pointer (cffi:make-pointer 4096)))
    (ok (typep (backend:metal-layer pointer) 'backend:metal-layer))
    (ok (cffi:pointer-eq pointer (backend:metal-layer-pointer (backend:metal-layer pointer)))))
  (ok (signals (backend:metal-layer (cffi:null-pointer)) 'type-error) "never NULL")
  (ok (signals (backend:metal-layer 1) 'type-error)))

(deftest the-second-value-tells-that-it-was-drawn
  (with-renderer (renderer)
    (let ((list (on-white 16 16 (rust-square))))
      (call-with-builder
       16 16
       (lambda (builder)
         (ok (equal (list list t)
                    (multiple-value-list (canvas:render-draw-list renderer list builder)))
             "a display-list builder")))
      (unless (metal-p)
        (ok (equal (list list t)
                   (multiple-value-list
                    (canvas:render-draw-list renderer list 0 :width 64 :height 64)))
            "the window's framebuffer")))))

(deftest a-target-of-the-other-graphics-interface-is-a-type-error
  (with-renderer (renderer)
    (ok (signals (canvas:render-draw-list
                  renderer (on-white 16 16)
                  (if (metal-p) 0 (backend:metal-layer (cffi:make-pointer 4096)))
                  :width 16 :height 16)
            'type-error))))

;;; --- on macOS ---

(defun deviations (renderer case-name color left top)
  "How far the red of 8 rows of 8 pixels from (LEFT, TOP) is from COLOR, (red green blue), in
the picture of a conformance case. A list where the channels differ in it."
  (let* ((case (find case-name
                     (canvas:draw-conformance-cases :measurer (canvas:renderer-measurer renderer)
                                                    :image #'description-image)
                     :key (lambda (case) (getf case :name))))
         (pixels (pixels-of renderer (getf case :draw-list) (getf case :width) (getf case :height))))
    (loop for row from top below (+ top 8)
          collect (loop for column from left below (+ left 8)
                        collect (let ((away (mapcar #'- (butlast (pixel pixels column row)) color)))
                                  (if (apply #'= away) (first away) away))))))

(deftest-metal a-gradient-is-dithered
  ;; Where a gradient has one colour, Impeller's Metal shaders still move each pixel a little,
  ;; by its place in an 8 by 8 cell; with OpenGL ES the colour is exact.
  (with-renderer (renderer)
    (loop for (name color left top) in '((:linear-gradient-ends (200 40 20) 8 24)
                                         (:linear-gradient-ends (200 40 20) 8 32)
                                         (:linear-gradient-ends (20 40 200) 48 32))
          for cell = (deviations renderer name color left top)
          for all = (reduce #'append cell)
          do (ok (and (every #'integerp all) (every (lambda (away) (<= (abs away) 2)) all))
                 (format nil "~(~A~) from ~D ~D: at most 2 away, all channels alike:~{~%  ~{~3D~}~}"
                         name left top cell))
             (ok (<= (abs (/ (reduce #'+ all) 64)) 1/2)
                 (format nil "on average ~F" (/ (reduce #'+ all) 64.0))))))

(deftest-metal a-layer-as-target
  (call-with-layer
   (lambda () (objc-class "CAMetalLayer"))
   (lambda (renderer target)
     (let* ((image (make-rgba-image 2 2 '((255 0 0 255) (0 255 0 255)
                                          (0 0 255 255) (255 255 0 255))))
            (list (on-white 96 64 (rust-square 4 4 16) (canvas:draw-text "Hello" 4 28 (style :size 16))
                            (canvas:draw-image image 60 4 16 16))))
       (flet ((frame (&rest size)
                (multiple-value-list
                 (apply #'canvas:render-draw-list renderer list target :scale 2 size))))
         (ok (equal (list list t) (frame :width 192 :height 128)) "drawn and presented")
         (let ((resources (backend:impeller-renderer-resources renderer)))
           (ok (loop repeat 100 always (second (frame :width 192 :height 128))) "100 frames more")
           (ok (second (frame :width 100 :height 80)) "another size")
           (ok (equal resources (backend:impeller-renderer-resources renderer))
               (format nil "it holds what it held: ~S" resources))
           (ok (eql 0 (getf resources :framebuffers)) "and no framebuffer"))
         (ok (signals (frame) 'type-error) "a layer needs its :width and :height"))))))

(deftest-metal a-layer-without-a-drawable-is-told
  (call-with-layer
   #'drained-class
   (lambda (renderer target)
     (let ((list (on-white 16 16 (rust-square))))
       (ok (equal (list list nil)
                  (multiple-value-list
                   (canvas:render-draw-list renderer list target :width 16 :height 16)))
           "nothing was drawn: the frame is still owed")
       (ok (equal *rust-pixel* (pixel (pixels-of renderer list 16 16) 5 5))
           "and the renderer goes on")))))
