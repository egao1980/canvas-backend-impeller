(in-package #:canvas-backend-impeller/tests)

;;; Cases for the findings of the review: F1 to F5 of the ledger's review.md.

(defun make-renderer-without-context ()
  "A renderer that can measure and compile text, and needs no window: its Impeller context is
NULL, so it has no textures and draws on no framebuffer."
  (backend:make-impeller-renderer (cffi:null-pointer) (graphics)))

(defun make-deep-image ()
  "An image of 16 bits a sample, which the renderer refuses when it comes to it."
  (image:make-image :width 1 :height 1 :format :rgba :depth 16
                    :pixels (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))

(defun call-continuing (thunk &optional times)
  "Call THUNK and answer IMPELLER-WRONG-THREAD with CONTINUE: always, or TIMES times, and leave
THUNK at the next one. -> a list: THUNK's value or :GIVEN-UP, and how many were signalled."
  (let ((signals 0))
    (list (block given-up
            (handler-bind ((backend:impeller-wrong-thread
                             (lambda (condition)
                               (incf signals)
                               (if (and times (> signals times))
                                   (return-from given-up :given-up)
                                   (continue condition)))))
              (funcall thunk)))
          signals)))

(defun bound-framebuffer ()
  "The name bound to GL_FRAMEBUFFER in the current GL context."
  (cffi:with-foreign-object (name :int)
    (cffi:foreign-funcall-pointer (resolve "glGetIntegerv") () :uint #x8CA6 :pointer name :void)
    (cffi:mem-ref name :int)))

;;; --- F1 ---

(deftest text-after-the-measurer-was-released
  (let* ((renderer (make-renderer-without-context))
         (measurer (canvas:renderer-measurer renderer))
         (text (canvas:draw-text "abc" 0 0 (style :size 12))))
    (unwind-protect
         (flet ((refused-p (&rest operations)
                  (let ((condition (condition-of
                                    (lambda ()
                                      (backend:draw-list-display-list
                                       renderer (apply #'canvas:make-draw-list operations))))))
                    (and (typep condition 'backend:impeller-object-released)
                         (eq measurer (backend:impeller-object-released-object condition))))))
           (backend:release-impeller-measurer measurer)
           ;; A renderer without the check would lay the text out on freed memory. The image
           ;; stops it before the text, so that this case can fail and leave the process whole.
           (when (ok (refused-p (canvas:draw-image (make-deep-image) 0 0 1 1) text)
                     "refused before anything is compiled")
             (ok (refused-p text) "the text alone")))
      (backend:release-impeller-renderer renderer))))

;;; --- F2 ---

(deftest a-release-on-another-thread-signals-once
  (let* ((renderer (make-renderer-without-context))
         (layout (canvas:layout-text (canvas:renderer-measurer renderer) "ab" (style) nil)))
    (ok (equal '(t 1) (in-other-thread
                       (lambda ()
                         (call-continuing
                          (lambda () (backend:release-impeller-renderer renderer)))))))
    (ok (typep (condition-of (lambda () (canvas:text-layout-width layout)))
               'backend:impeller-object-released))))

(deftest a-release-with-textures-signals-once
  ;; GL stays on this thread: it is the renderer that was made on another one.
  (call-with-impeller-context
   (lambda (context)
     (let ((renderer (in-other-thread
                      (lambda () (backend:make-impeller-renderer context (graphics))))))
       (destructuring-bind (textures signals)
           (call-continuing
            (lambda ()
              (loop repeat 2
                    collect (backend:image-texture renderer
                                                   (make-rgba-image 1 1 '((1 2 3 255)))))))
         (ok (= 2 signals) "one for each texture asked for")
         (ok (equal '(t 1) (call-continuing
                            (lambda () (backend:release-impeller-renderer renderer)))))
         (ok (loop for texture in textures
                   always (typep (condition-of
                                  (lambda () (backend:impeller-texture-handle texture)))
                                 'backend:impeller-object-released))))))))

;;; --- F5 ---

(deftest a-release-given-up-is-finished-by-the-next
  (loop for times from 0 to 2
        do (let* ((renderer (make-renderer-without-context))
                  (measurer (canvas:renderer-measurer renderer))
                  (layout (canvas:layout-text measurer "ab" (style) nil)))
             (in-other-thread
              (lambda ()
                (call-continuing (lambda () (backend:release-impeller-renderer renderer)) times)))
             (backend:release-impeller-renderer renderer)
             (ok (typep (condition-of (lambda () (canvas:text-layout-width layout)))
                        'backend:impeller-object-released)
                 (format nil "given up after ~D: the layout is released" times))
             (ok (= 0 (backend:impeller-measurer-layout-count measurer)))
             (ok (null (backend:release-impeller-measurer measurer))
                 "and nothing is left of the measurer"))))

(deftest-gl a-picture-that-fails-leaves-no-framebuffer-bound
  (with-renderer (renderer)
    (ok (signals (pixels-of renderer
                            (on-white 8 8 (canvas:draw-image (make-deep-image) 0 0 1 1)) 8 8)
            'image:image-unsupported-feature))
    (ok (= 0 (bound-framebuffer)))))

;;; --- F3 ---

(deftest a-dashed-line-of-no-length-is-a-dot
  (with-renderer (renderer)
    (flet ((dot (&rest keys)
             (pixels-of renderer
                        (on-white 16 16 (canvas:draw-line 8 8 8 8
                                                          (apply #'stroke 6 :cap :round keys)))
                        16 16)))
      (let ((undashed (dot)))
        (ok (solid-p undashed 8 8 *rust*) "the cap of the undashed line")
        (ok (equalp undashed (dot :dashes '(8 4))) "the same dashed")
        (ok (equalp undashed (dot :dashes '(8 4) :dash-offset 6)) "and inside a dash")))))

;;; --- F4 ---

(deftest a-generic-family-with-nothing-installed-is-passed-over
  (backend:with-impeller-measurer (measurer)
    (flet ((width (&rest families)
             (width-of measurer "iiiiWWWW mmmm" (style :size 16 :families families))))
      (let* ((family (monospace-family measurer))
             (monospace (width family))
             (default (width "No Such Family 3f8e"))
             (backend:*generic-font-families* '(("monospace" "No Such Family 3f8e")
                                                ("sans-serif"))))
        (ok (/= monospace default))
        (ok (= monospace (width "monospace" family)) "the walk goes on")
        (ok (= default (width "monospace")) "to the default font when nothing follows")
        (ok (= default (width "sans-serif" family))
            "a generic name without families is the default font, which is always there")))))
