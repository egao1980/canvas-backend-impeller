(in-package #:canvas-backend-impeller/tests)

;;; canvas-protocol's 41 conformance cases on a real GPU. The verdict on a pixel is
;;; canvas-protocol's judge alone. Its two text cases ask only where ink is and pass a
;;; renderer that draws no glyphs (canvas-protocol#55): what text looks like is pinned in
;;; text-test.lisp.

(deftest draw-conformance
  (with-renderer (renderer)
    (let ((measurer (canvas:renderer-measurer renderer))
          (cases '()))
      (ok (= 41 (length (setf cases (canvas:draw-conformance-cases
                                     :measurer measurer :image #'description-image))))
          "the 41 cases, laid out with this measurer")
      (dolist (case cases)
        (let ((failures (canvas:run-draw-conformance (render-for-judge renderer)
                                                     :measurer measurer
                                                     :image #'description-image
                                                     :cases (list case))))
          (ok (null failures)
              (format nil "~(~A~)~@[: ~S~]" (getf case :name) failures)))))))

(deftest draw-conformance-in-one-run
  ;; All cases through one renderer and one framebuffer, as RUN-DRAW-CONFORMANCE runs them.
  (with-renderer (renderer)
    (ok (null (canvas:run-draw-conformance (render-for-judge renderer)
                                           :measurer (canvas:renderer-measurer renderer)
                                           :image #'description-image))
        "the renderer conforms")
    (ok (eql 0 (getf (backend:impeller-renderer-resources renderer) :layouts)))))

(deftest measurer-conformance-of-the-renderers-measurer
  (with-renderer (renderer)
    (let ((measurer (canvas:renderer-measurer renderer)))
      (ok (subsetp '(:cluster-boxes :hit-testing :word-ranges :bidi)
                   (canvas:measurer-capabilities measurer)))
      (let ((failures (canvas:run-measurer-conformance measurer)))
        (ok (null failures)
            (format nil "canvas-protocol's measurer conformance, no failure~@[: ~S~]"
                    failures))))))
