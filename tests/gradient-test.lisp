(in-package #:canvas-backend-impeller/tests)

;;; What the mean of 4 rows, which the judge gets for *DITHERED-PICTURES* on Metal, still
;;; catches. These cases use the mean on every platform. The expected values and the limit of 1
;;; are canvas-protocol's.

(defun failures-with-the-mean (case pixels)
  "What the judge has against PIXELS as the picture of CASE, seen through MEAN-OF-ROWS."
  (canvas:run-draw-conformance (lambda (draw-list width height)
                                 (declare (ignore draw-list width height))
                                 (mean-of-rows pixels))
                               :cases (list case)))

(defun picture-of-case (renderer case &optional (draw-list (getf case :draw-list)))
  (pixels-of renderer draw-list (getf case :width) (getf case :height)))

(defun shifted (pixels by)
  "A copy of PIXELS whose gradient is BY more in red, green and blue, within 0 to 255. The white
around it stays, so that only a probe in the gradient can refuse the copy."
  (let ((copy (make-array (array-dimensions pixels) :element-type '(unsigned-byte 8))))
    (destructuring-bind (height width channels) (array-dimensions pixels)
      (dotimes (y height copy)
        (dotimes (x width)
          (let ((white (loop for channel below 3 always (= 255 (aref pixels y x channel)))))
            (dotimes (channel channels)
              (let ((value (aref pixels y x channel)))
                (setf (aref copy y x channel)
                      (if (or white (= channel 3)) value (max 0 (min 255 (+ value by)))))))))))))

(defun probe-distances (case pixels)
  "For each probe of CASE at one place: where, and how far red, green and blue are from the
colour it wants, or from the range between its two colours: of the pixel, and of the mean."
  (loop for probe in (getf case :probes)
        when (member (getf probe :rule) '(:solid :between))
          collect (destructuring-bind (&key at color (from color) (to color) &allow-other-keys) probe
                    (flet ((away (function)
                             (loop for value in (butlast (multiple-value-list
                                                          (funcall function (first at) (second at))))
                                   for a in from
                                   for b in to
                                   collect (- value (max (min a b) (min value (max a b)))))))
                      (list :at at :pixel (away (pixel-function pixels))
                            :mean (away (mean-of-rows pixels)))))))

(defun refused-by (failures)
  "The rule and place of each probe in FAILURES."
  (loop for failure in failures
        for probe = (getf failure :probe)
        collect (list (getf probe :rule) (getf probe :at))))

(deftest gradients-conform-through-the-mean
  (with-renderer (renderer)
    (dolist (name *dithered-pictures*)
      (let* ((case (conformance-case renderer name))
             (pixels (picture-of-case renderer case)))
        (ok (null (failures-with-the-mean case pixels))
            (format nil "~(~A~), away from its colours:~{~%  ~S~}" name
                    (probe-distances case pixels)))))))

(deftest a-gradient-off-by-two-fails-through-the-mean
  (with-renderer (renderer)
    (dolist (name *dithered-pictures*)
      (let* ((case (conformance-case renderer name))
             (pixels (picture-of-case renderer case)))
        (dolist (by '(2 -2))
          (let ((failures (failures-with-the-mean case (shifted pixels by))))
            (ok failures
                (format nil "~(~A~), ~@D: refused by ~S" name by (refused-by failures)))))))))

(deftest a-gradient-with-its-stops-swapped-fails-through-the-mean
  (with-renderer (renderer)
    (let ((from (canvas:make-draw-color 200 40 20))
          (to (canvas:make-draw-color 20 40 200)))
      (dolist (name *dithered-pictures*)
        (let* ((case (conformance-case renderer name))
               (list (getf case :draw-list))
               (swapped (sublis (list (cons from to) (cons to from)) list :test #'equal))
               (failures (failures-with-the-mean case (picture-of-case renderer case swapped))))
          (ok (not (equal list swapped)) (format nil "~(~A~) has the two colours" name))
          (ok failures
              (format nil "~(~A~), its stops swapped: refused by ~S" name
                      (refused-by failures))))))))

(deftest the-judge-gets-the-mean-on-metal-only
  (with-renderer (renderer)
    (dolist (name (cons :gradient-stops *dithered-pictures*))
      (let* ((case (conformance-case renderer name))
             (pixels (picture-of-case renderer case))
             (judged (funcall (render-for-judge renderer) (getf case :draw-list)
                              (getf case :width) (getf case :height)))
             (expected (if (and (metal-p) (member name *dithered-pictures*))
                           (mean-of-rows pixels)
                           (pixel-function pixels))))
        (ok (loop for x from 8 below 56
                  always (equal (multiple-value-list (funcall expected x 32))
                                (multiple-value-list (funcall judged x 32))))
            (format nil "~(~A~)" name))))))
