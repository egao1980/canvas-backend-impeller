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
  "A copy of PIXELS whose red, green and blue are BY more, within 0 to 255."
  (let ((copy (make-array (array-dimensions pixels) :element-type '(unsigned-byte 8))))
    (dotimes (index (array-total-size pixels) copy)
      (let ((value (row-major-aref pixels index)))
        (setf (row-major-aref copy index)
              (if (= 3 (mod index 4)) value (max 0 (min 255 (+ value by)))))))))

(defun solid-probes (case pixels)
  "For each probe of CASE for one colour: where, how far the pixel is from it, how far the mean."
  (loop for probe in (getf case :probes)
        when (eq :solid (getf probe :rule))
          collect (destructuring-bind (x y) (getf probe :at)
                    (flet ((away (function)
                             (mapcar #'- (butlast (multiple-value-list (funcall function x y)))
                                     (getf probe :color))))
                      (list :at (list x y) :pixel (away (pixel-function pixels))
                            :mean (away (mean-of-rows pixels)))))))

(deftest gradients-conform-through-the-mean
  (with-renderer (renderer)
    (dolist (name *dithered-pictures*)
      (let* ((case (conformance-case renderer name))
             (pixels (picture-of-case renderer case)))
        (ok (null (failures-with-the-mean case pixels))
            (format nil "~(~A~), away from its colours:~{~%  ~S~}" name (solid-probes case pixels)))))))

(deftest a-gradient-off-by-two-fails-through-the-mean
  (with-renderer (renderer)
    (dolist (name *dithered-pictures*)
      (let* ((case (conformance-case renderer name))
             (pixels (picture-of-case renderer case)))
        (dolist (by '(2 -2))
          (ok (failures-with-the-mean case (shifted pixels by))
              (format nil "~(~A~), ~@D everywhere" name by)))))))

(deftest a-gradient-with-its-stops-swapped-fails-through-the-mean
  (with-renderer (renderer)
    (let ((from (canvas:make-draw-color 200 40 20))
          (to (canvas:make-draw-color 20 40 200)))
      (dolist (name *dithered-pictures*)
        (let* ((case (conformance-case renderer name))
               (list (getf case :draw-list))
               (swapped (sublis (list (cons from to) (cons to from)) list :test #'equal)))
          (ok (not (equal list swapped)) (format nil "~(~A~) has the two colours" name))
          (ok (failures-with-the-mean case (picture-of-case renderer case swapped))
              (format nil "~(~A~), its stops swapped" name)))))))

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
