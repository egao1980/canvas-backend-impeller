(in-package #:canvas-backend-impeller/tests)

;;; What Impeller's C interface cannot draw is refused through canvas-protocol's
;;; RENDER-UNSUPPORTED, before anything is drawn (brief: The renderer, the two refusals).

(defun dashed (&rest dashes)
  (canvas:make-stroke-paint *rust* :width 4 :dashes dashes))

(defun dashed-operations ()
  "A dashed stroke on each kind that Impeller cannot dash."
  (list (canvas:draw-rect 8.5 8.5 40 32 (dashed 4 4))
        (canvas:draw-rounded-rect 8.5 8.5 40 32 6 (dashed 4 4))
        (canvas:draw-oval 8.5 8.5 40 32 (dashed 4 4))
        (canvas:draw-path (list (canvas:path-move 8.5 8.5) (canvas:path-line 48.5 8.5)
                                (canvas:path-line 48.5 40.5) (canvas:path-close))
                          (dashed 4 4))))

(defun refusals (thunk restart)
  "Call THUNK, answering every UNSUPPORTED-DRAW-OPERATION with RESTART. -> THUNK's value and
the refusals, each (feature index operation skip-there-p placeholder-there-p)."
  (let ((seen '()))
    (values
     (handler-bind ((canvas:unsupported-draw-operation
                      (lambda (condition)
                        (push (list (canvas:unsupported-draw-operation-feature condition)
                                    (canvas:unsupported-draw-operation-index condition)
                                    (canvas:unsupported-draw-operation-operation condition)
                                    (and (find-restart 'canvas:skip-operation) t)
                                    (and (find-restart 'canvas:use-placeholder) t))
                              seen)
                        (invoke-restart restart))))
       (funcall thunk))
     (reverse seen))))

(defun nothing-reached-the-builder-p (renderer list)
  "Whether drawing LIST into a builder, with no handler, is refused and leaves the builder
empty: a picture of that builder is transparent where LIST begins with white."
  (let ((refused nil) (empty nil))
    (call-with-builder
     64 64
     (lambda (builder)
       (setf refused (typep (condition-of
                             (lambda () (canvas:render-draw-list renderer list builder)))
                            'canvas:unsupported-draw-operation))
       (impeller:with-impeller-handles
           ((display-list :display-list
                          (ffi:impeller-display-list-builder-create-display-list-new builder)))
         (setf empty (equal '(0 0 0 0)
                            (pixel (draw-display-list
                                    (backend:impeller-renderer-context renderer)
                                    display-list 64 64)
                                   2 2))))))
    (and refused empty)))

(deftest a-dashed-shape-is-refused
  (with-renderer (renderer)
    (dolist (operation (dashed-operations))
      (multiple-value-bind (pixels seen)
          (refusals (lambda () (pixels-of renderer (on-white 64 64 operation) 64 64))
                    'canvas:skip-operation)
        (ok (equal (list (list :dashes 1 operation t t)) seen)
            (format nil "a dashed ~(~A~): the feature, the index, the operation, both restarts"
                    (first operation)))
        (ok (= (* 64 64) (count-pixels pixels *white*))
            (format nil "a skipped ~(~A~) leaves the picture as it was" (first operation)))))))

(deftest an-unanswered-refusal-is-an-error-and-draws-nothing
  (with-renderer (renderer)
    (let ((list (on-white 64 64 (first (dashed-operations)))))
      (let ((condition (condition-of (lambda () (pixels-of renderer list 64 64)))))
        (ok (typep condition 'canvas:unsupported-draw-operation))
        (ok (typep condition 'canvas:canvas-error))
        (ok (and (typep condition 'canvas:unsupported-draw-operation)
                 (eq renderer (canvas:unsupported-draw-operation-renderer condition)))))
      (ok (nothing-reached-the-builder-p renderer list)
          "the white rectangle before the refused operation was not drawn either")
      (ok (typep (condition-of (lambda () (backend:draw-list-display-list renderer list)))
                 'canvas:unsupported-draw-operation))
      (ok (typep (condition-of
                  (lambda () (backend:render-draw-list-image renderer list 64 64)))
                 'canvas:unsupported-draw-operation))
      (ok (equal '(200 40 20 255)
                 (pixel (pixels-of renderer (on-white 16 16 (canvas:draw-rect 4 4 4 4 *rust*))
                                   16 16)
                        5 5))
          "the renderer still draws"))))

(deftest skip-operation-answers-the-list-without-it
  (with-renderer (renderer)
    (let* ((operation (first (dashed-operations)))
           (square (canvas:draw-rect 50 50 8 8 *azure*))
           (list (on-white 64 64 operation square)))
      (call-with-builder
       64 64
       (lambda (builder)
         (multiple-value-bind (answer seen)
             (refusals (lambda () (canvas:render-draw-list renderer list builder))
                       'canvas:skip-operation)
           (ok (= 1 (length seen)))
           (ok (equal (on-white 64 64 square) answer)
               "the answer is what was drawn: the list without the operation")))))))

(deftest use-placeholder-draws-the-placeholder
  (with-renderer (renderer)
    (dolist (operation (dashed-operations))
      (let ((placeholder (canvas:draw-operation-placeholder operation))
            (list (on-white 64 64 operation)))
        (multiple-value-bind (pixels seen)
            (refusals (lambda () (pixels-of renderer list 64 64)) 'canvas:use-placeholder)
          (ok (= 1 (length seen)))
          (ok (plusp (count-pixels pixels *rust*))
              (format nil "the placeholder of a dashed ~(~A~) is drawn" (first operation)))
          (ok (equalp pixels
                      (pixels-of renderer (apply #'on-white 64 64 placeholder) 64 64))
              "the picture is the picture of the placeholder"))
        (call-with-builder
         64 64
         (lambda (builder)
           (ok (equal (apply #'on-white 64 64 placeholder)
                      (refusals (lambda () (canvas:render-draw-list renderer list builder))
                                'canvas:use-placeholder))
               "the answer has the placeholder in the operation's place")))))))

(deftest a-dashed-line-is-drawn
  (with-renderer (renderer)
    (flet ((row (&rest keys)
             (multiple-value-bind (pixels seen)
                 (refusals
                  (lambda ()
                    (pixels-of renderer
                               (on-white 64 32
                                         (canvas:draw-line
                                          4 16 60 16
                                          (apply #'canvas:make-stroke-paint *rust* :width 8 keys)))
                               64 32))
                  'canvas:skip-operation)
               (ok (null seen) "a dashed line is not refused")
               (lambda (x) (pixel pixels x 16)))))
      ;; on 8, off 4, on 2, off 4, from x 4: on 4-12, 16-18, 22-30, 34-36, 40-48
      (let ((at (row :dashes '(8 4 2 4))))
        (ok (equal (list *rust-pixel* *rust-pixel* *white-pixel* *white-pixel* *rust-pixel*
                         *rust-pixel* *white-pixel* *white-pixel* *rust-pixel* *rust-pixel*
                         *white-pixel* *rust-pixel* *white-pixel* *rust-pixel*)
                   (mapcar at '(4 11 12 15 16 17 18 21 22 29 31 34 37 41)))
            "on 8, off 4, on 2, off 4")
        (ok (equal *white-pixel* (funcall at 2)) "nothing before the line begins"))
      ;; the same pattern begun 6 along: on 4-6, 10-12, 16-24, 28-30
      (let ((at (row :dashes '(8 4 2 4) :dash-offset 6)))
        (ok (equal (list *rust-pixel* *rust-pixel* *white-pixel* *white-pixel* *rust-pixel*
                         *rust-pixel* *white-pixel* *rust-pixel* *rust-pixel* *white-pixel*
                         *white-pixel* *rust-pixel*)
                   (mapcar at '(4 5 6 9 10 11 13 16 23 24 27 28)))
            "the dash offset moves the pattern"))
      ;; on 6, off 6: on 4-10, 16-22
      (let ((at (row :dashes '(6 6))))
        (ok (equal (list *rust-pixel* *rust-pixel* *white-pixel* *white-pixel* *rust-pixel*)
                   (mapcar at '(4 9 10 15 16)))
            "on 6, off 6")))))

(deftest an-image-source-that-is-not-an-image-is-refused
  ;; Not a declared feature (canvas-protocol has no such name): the renderer refuses it
  ;; itself, through RENDER-UNSUPPORTED with the feature :IMAGE-SOURCE.
  (with-renderer (renderer)
    (let* ((operation (canvas:draw-image "https://example.invalid/picture.png" 8 8 16 16))
           (list (on-white 32 32 operation)))
      (multiple-value-bind (pixels seen)
          (refusals (lambda () (pixels-of renderer list 32 32)) 'canvas:skip-operation)
        (ok (equal (list (list :image-source 1 operation t t)) seen))
        (ok (= (* 32 32) (count-pixels pixels *white*))))
      (multiple-value-bind (pixels seen)
          (refusals (lambda () (pixels-of renderer list 32 32)) 'canvas:use-placeholder)
        (ok (= 1 (length seen)))
        (ok (equalp pixels
                    (pixels-of renderer
                               (apply #'on-white 32 32
                                      (canvas:draw-operation-placeholder operation))
                               32 32)))
        (ok (< (count-pixels pixels *white*) (* 32 32)) "the placeholder shows"))
      (ok (typep (condition-of (lambda () (pixels-of renderer list 32 32)))
                 'canvas:unsupported-draw-operation)
          "unanswered, it is an error")
      (ok (nothing-reached-the-builder-p renderer list)
          "and it is refused before anything is drawn"))))

(deftest every-refusal-of-a-list-is-signalled
  ;; The image stands before the dashed shapes, so its index is 1 whether a renderer
  ;; refuses everything in one pass or resolves the dashes first (brief: The renderer).
  (with-renderer (renderer)
    (let ((list (apply #'on-white 64 64
                       (canvas:draw-image "name" 0 0 4 4)
                       (append (dashed-operations)
                               (list (canvas:draw-rect 50 50 8 8 *azure*))))))
      (multiple-value-bind (pixels seen)
          (refusals (lambda () (pixels-of renderer list 64 64)) 'canvas:skip-operation)
        (let ((found (mapcar (lambda (refusal) (subseq refusal 0 2)) seen)))
          (ok (equal '((:dashes 2) (:dashes 3) (:dashes 4) (:dashes 5))
                     (remove :image-source found :key #'first))
              "the dashed shapes in the order of the list, each with its index")
          (ok (equal '((:image-source 1)) (remove :dashes found :key #'first))
              "and the image, once"))
        (ok (= 64 (count-pixels pixels *azure*)) "what can be drawn is drawn")
        (ok (= (- (* 64 64) 64) (count-pixels pixels *white*)))))))
