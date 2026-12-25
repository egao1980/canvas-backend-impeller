(in-package #:canvas-backend-impeller/tests)

;;; Cases for the findings of the independent review, by its numbers. Where the code before the
;;; repair would hand a NULL pointer to Impeller, an image it cannot upload stops it first, so
;;; that a failing run leaves the process whole.

;;; --- 1: far outside ---

(defun hit (layout x y)
  "The two values of TEXT-INDEX-AT as a list, the second as T or NIL."
  (multiple-value-bind (index far-half-p) (canvas:text-index-at layout x y)
    (list index (and far-half-p t))))

(defparameter *far*
  (list* 1000 1f9 1d9 1d300 most-positive-fixnum
         #+sbcl (list sb-ext:single-float-positive-infinity sb-ext:double-float-positive-infinity)
         #-sbcl '())
  "Distances at which a small difference between two floats is lost, and a nearer one.")

(deftest a-point-far-outside-hits-the-nearest-cluster
  (impeller:with-impeller-float-traps
    (backend:with-impeller-measurer (measurer)
      (canvas:with-text-layout (layout measurer (text "hello world" 10 "abc") (style :size 16))
        (dolist (far *far*)
          (ok (equal '(10 t) (hit layout far 0)) (format nil "right, ~S" far))
          (ok (equal '(0 nil) (hit layout (- far) 0)) (format nil "left, ~S" far))
          (ok (equal '(10 t) (hit layout far (- far))) (format nil "above to the right, ~S" far))
          (ok (equal '(14 t) (hit layout far far)) (format nil "below to the right, ~S" far))
          (ok (equal '(12 nil) (hit layout (- far) far)) (format nil "below to the left, ~S" far))))
      (testing "right to left, the first character is the rightmost"
        (canvas:with-text-layout (layout measurer *arabic* (style :size 16 :direction :rtl))
          (dolist (far *far*)
            (ok (equal '(0 nil) (hit layout far 0)) (format nil "right, ~S" far))
            (ok (equal '(4 t) (hit layout (- far) 0)) (format nil "left, ~S" far))))))))

;;; --- 2: unwrapped text that does not start at the left ---

(deftest-parametrize unwrapped-text-is-inside-its-layout
    ((align direction) :ids ("end" "center" "right" "rtl" "rtl-end" "rtl-center")
     (:end :ltr)
     (:center :ltr)
     (:right :ltr)
     (:start :rtl)
     (:end :rtl)
     (:center :rtl))
  (let ((style (style :size 16 :align align :direction direction)))
    (with-renderer (renderer)
      (let ((measurer (canvas:renderer-measurer renderer)))
        (ok (null (canvas:run-measurer-conformance measurer :style style)))
        (dolist (string (list "Hello" (text "Hello world" 10 "abc") *arabic*))
          (canvas:with-text-layout (layout measurer string style)
            (let ((width (canvas:text-layout-width layout)))
              (ok (loop for index from 0 to (length string)
                        always (destructuring-bind (x y box-width height) (box-of layout index)
                                 (declare (ignore y height))
                                 (and (<= 0 x) (<= (+ x box-width) width))))
                  "the boxes")
              (ok (no-ink-outside-p
                   (pixels-of renderer
                              (on-white 140 60 (canvas:draw-text string 10 10 style))
                              140 60)
                   (layout-pixel-box layout 10 10))
                  "the ink"))))))))

;;; --- 4: an ellipsis and no limit of lines ---

(deftest an-ellipsis-without-a-limit-cuts-nothing
  (backend:with-impeller-measurer (measurer)
    (let ((string "one two three four five six seven eight nine ten"))
      (flet ((lines (&rest keys)
               (canvas:with-text-layout (layout measurer string (apply #'style :size 16 keys) 100)
                 (canvas:text-layout-lines layout))))
        (ok (< 1 (length (lines))))
        (ok (equal (lines) (lines :ellipsis "...")))
        (ok (= 2 (length (lines :ellipsis "..." :max-lines 2))) "with a limit it still cuts")))
    (ok (null (canvas:run-measurer-conformance measurer :style (style :ellipsis "..."))))))

;;; --- 5: NULL where a handle is needed ---

(defun null-refused-p (thunk)
  "Whether THUNK is refused by this system itself."
  (typep (condition-of thunk) '(or type-error backend:impeller-canvas-error)))

(deftest a-null-builder-is-refused
  (with-renderer (renderer)
    (flet ((refused-p (operation)
             (null-refused-p (lambda ()
                               (canvas:render-draw-list renderer (on-white 10 10 operation)
                                                        (cffi:null-pointer))))))
      (when (ok (refused-p (canvas:draw-image (make-deep-image) 0 0 1 1))
                "before the list is compiled")
        (ok (refused-p (canvas:draw-rect 1 1 2 2 *rust*)))))))

(deftest a-null-texture-is-not-adopted
  (with-renderer (renderer)
    (ok (null-refused-p (lambda ()
                          (backend:adopt-texture renderer (cffi:null-pointer) 2 2))))
    (ok (zerop (getf (backend:impeller-renderer-resources renderer) :textures)))))

(deftest a-null-context-is-refused-when-it-is-needed
  (call-with-gl-window
   (lambda ()
     (let ((renderer (make-renderer-without-context))
           (deep (make-deep-image)))
       (unwind-protect
            (flet ((refused-p (thunk what) (ok (null-refused-p thunk) what)))
              ;; not AND: every one of them is to be tried
              (when (every #'identity
                           (list
                            (refused-p (lambda () (backend:image-texture renderer deep))
                                       "an upload")
                            (refused-p (lambda ()
                                         (backend:render-draw-list-pixels
                                          renderer (on-white 9 9 (canvas:draw-image deep 0 0 1 1))
                                          9 9))
                                       "pixels")
                            (refused-p (lambda ()
                                         (canvas:render-draw-list
                                          renderer (on-white 9 9 (canvas:draw-image deep 0 0 1 1))
                                          0 :width 9 :height 9))
                                       "a framebuffer")))
                (refused-p (lambda () (backend:render-draw-list-pixels renderer (on-white 9 9) 9 9))
                           "pixels without an image")
                (refused-p (lambda ()
                             (canvas:render-draw-list renderer (on-white 9 9)
                                                      0 :width 9 :height 9))
                           "a framebuffer without an image")
                (ok (zerop (getf (backend:impeller-renderer-resources renderer)
                                 :framebuffers-made))
                    "and nothing was made for it")))
         (backend:release-impeller-renderer renderer))))))

;;; --- 6: an object of another kind ---

(deftest a-release-takes-its-own-kind-only
  (with-renderer (renderer)
    (let* ((measurer (canvas:renderer-measurer renderer))
           (texture (backend:image-texture renderer (make-rgba-image 1 1 '((0 255 0 255)))))
           (layout (canvas:layout-text measurer "x" (style) nil)))
      (flet ((refuses (release &rest objects)
               (dolist (object (list* nil "a string" layout objects))
                 (ok (typep (condition-of (lambda () (funcall release object))) 'type-error)
                     (format nil "~S of ~S" release (type-of object))))))
        (refuses 'backend:release-impeller-texture renderer measurer)
        (refuses 'backend:release-impeller-measurer renderer texture)
        (refuses 'backend:release-impeller-renderer measurer texture))
      (ok (equal '(1 1) (let ((resources (backend:impeller-renderer-resources renderer)))
                          (list (getf resources :textures) (getf resources :layouts))))
          "nothing was released")
      (ok (null (condition-of (lambda () (pixels-of renderer (on-white 4 4) 4 4))))
          "the renderer still draws"))))

(deftest another-kind-of-object-is-a-type-error
  (with-renderer (renderer)
    (dolist (call (list (lambda () (backend:render-draw-list-pixels nil (on-white 4 4) 4 4))
                        (lambda () (backend:render-draw-list-image nil (on-white 4 4) 4 4))
                        (lambda () (backend:draw-list-display-list nil (on-white 4 4)))
                        (lambda () (backend:image-texture nil (make-deep-image)))
                        (lambda () (backend:adopt-texture nil (cffi:null-pointer) 1 1))
                        (lambda () (backend:impeller-renderer-resources nil))
                        (lambda () (backend:impeller-measurer-layout-count renderer))
                        (lambda () (backend:impeller-texture-handle renderer))))
      (ok (typep (condition-of call) 'type-error)))))

;;; --- 7: source rectangles that move ---

(defun column-image (width)
  "An image of WIDTH by 1 whose red is the column."
  (make-rgba-image width 1 (loop for column below width collect (list column 0 0 255))))

(deftest cut-out-textures-are-bounded
  (with-renderer (renderer)
    (let ((image (column-image 201)))
      (flet ((textures ()
               (getf (backend:impeller-renderer-resources renderer) :textures))
             (texel (column x)
               (canvas:draw-image image x 0 1 1 :source-rect (list column 0 1 1))))
        (let ((most 0)
              (moving-right-p t)
              (kept-right-p t))
          (dotimes (column 200)
            (let ((pixels (pixels-of renderer (on-white 2 1 (texel 200 0) (texel column 1)) 2 1)))
              ;; the image changes after its first upload, as no caller may do: a second upload
              ;; of the rectangle used in every picture would show it
              (when (zerop column)
                (setf (aref (image:image-pixels image) (* 4 200)) 77))
              (setf most (max most (textures))
                    kept-right-p (and kept-right-p (equal '(200 0 0 255) (pixel pixels 0 0)))
                    moving-right-p (and moving-right-p
                                        (equal (list column 0 0 255) (pixel pixels 1 0))))))
          (ok (< most 100) (format nil "at most ~D textures" most))
          (ok moving-right-p "every moving rectangle shows its texel")
          (ok kept-right-p "the rectangle of every picture was uploaded once"))))))

(deftest more-rectangles-in-one-picture-than-are-kept
  (with-renderer (renderer)
    (let* ((image (column-image 200))
           (list (apply #'canvas:make-draw-list
                        (loop for column below 200
                              collect (canvas:draw-image image column 0 1 1
                                                         :source-rect (list column 0 1 1)))))
           (display-list (backend:draw-list-display-list renderer list)))
      (unwind-protect
           (flet ((right-p (pixels)
                    (loop for column below 200
                          always (equal (list column 0 0 255) (pixel pixels column 0)))))
             (ok (< (getf (backend:impeller-renderer-resources renderer) :textures) 100))
             (ok (right-p (pixels-of renderer list 200 1)) "the picture")
             (ok (right-p (draw-display-list (backend:impeller-renderer-context renderer)
                                             display-list 200 1))
                 "a display list kept while its textures were dropped"))
        (ffi:impeller-display-list-release display-list)))))

;;; --- 8: dashes without end ---

(defun dashed-line (length dash)
  (canvas:draw-line 0 2 length 2 (stroke 4 :dashes (list dash dash))))

(deftest a-line-of-too-many-dashes-is-refused
  (with-renderer (renderer)
    (let ((image (make-rgba-image 1 1 '((0 255 0 255)))))
      (flet ((refused-p (line)
               (typep (condition-of
                       (lambda ()
                         (pixels-of renderer
                                    (on-white 20 4 (canvas:draw-image image 0 0 1 1) line)
                                    20 4)))
                      'backend:impeller-canvas-error)))
        ;; 200,000 dashes; the longer lines would take the unrepaired code minutes and more
        (when (ok (refused-p (dashed-line 2000 1/200)))
          (ok (refused-p (dashed-line 1f9 1)))
          (ok (refused-p (dashed-line 1f12 1)) "the longest canvas-protocol takes"))
        (let ((resources (backend:impeller-renderer-resources renderer)))
          (ok (zerop (getf resources :textures)) "nothing was uploaded")
          (ok (zerop (getf resources :framebuffers-made)) "nothing was made to draw on"))))
    (testing "many dashes far smaller than a pixel are drawn"
      (ok (null (condition-of (lambda ()
                                (pixels-of renderer (on-white 20 4 (dashed-line 2000 1/40))
                                           20 4))))))))
