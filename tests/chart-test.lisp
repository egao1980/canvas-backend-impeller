(in-package #:canvas-backend-impeller/tests)

;;; canvas-protocol's charts as draw lists, laid out with this measurer and drawn here.

(defun sample-chart (kind)
  (flet ((points (&rest values)
           (ecase kind
             (:histogram values)
             (:bar (mapcar #'cons '("x" "y" "z" "w") values))
             ((:line :scatter) (loop for value in values
                                     for x from 1
                                     collect (cons x value))))))
    (canvas:make-chart kind
                       :title "Sales" :width 320 :height 200
                       :series (list (canvas:make-series "first" (points 2 5 3 8))
                                     (canvas:make-series "second" (points 4 1 6 2))))))

(defun palette-color (index)
  "The INDEXth colour of canvas-protocol's chart palette as a draw colour."
  (let ((text (nth index canvas:*chart-palette*)))
    (rgb (parse-integer text :start 1 :end 3 :radix 16)
         (parse-integer text :start 3 :end 5 :radix 16)
         (parse-integer text :start 5 :end 7 :radix 16))))

(deftest charts-are-drawn
  (with-renderer (renderer)
    (let ((measurer (canvas:renderer-measurer renderer)))
      (dolist (kind '(:line :bar :scatter :histogram))
        (let* ((chart (sample-chart kind))
               (parts (canvas:chart-draw-parts chart :measurer measurer))
               (list (canvas:chart-draw-list chart :measurer measurer)))
          (destructuring-bind (width height) (getf parts :size)
            (destructuring-bind (x y w h) (mapcar #'floor (getf parts :plot))
              (multiple-value-bind (pixels seen)
                  (refusals (lambda ()
                              (pixels-of renderer (apply #'on-white width height list)
                                         width height))
                            'canvas:skip-operation)
                (ok (null seen) (format nil "a ~(~A~) chart needs nothing unsupported" kind))
                (ok (equal (list height width 4) (array-dimensions pixels)))
                (ok (plusp (count-pixels pixels (palette-color 0) x y (1+ w) (1+ h)))
                    (format nil "~(~A~): the first series is in the plot, in its colour" kind))
                (ok (plusp (count-pixels pixels (palette-color 1) x y (1+ w) (1+ h)))
                    (format nil "~(~A~): the second series too" kind))
                (ok (ink-p pixels :some 0 0 width y)
                    (format nil "~(~A~): the title is drawn above the plot" kind))
                (ok (ink-p pixels :some 0 y x h)
                    (format nil "~(~A~): the tick labels are drawn left of the plot"
                            kind)))))))
      (ok (eql 0 (getf (backend:impeller-renderer-resources renderer) :layouts))
          "laying charts out leaves no layout alive"))))
