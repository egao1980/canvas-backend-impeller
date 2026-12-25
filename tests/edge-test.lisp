(in-package #:canvas-backend-impeller/tests)

;;; The solver's own cases: what the sealed tests leave open. Pixels are judged as there, by
;;; exact equality on whole pixels or by canvas-protocol's judge.

(defun stroke (width &rest keys)
  (apply #'canvas:make-stroke-paint *rust* :width width keys))

(deftest a-fill-closes-open-parts
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer
                             (on-white 64 32
                                       (canvas:draw-path
                                        (list (canvas:path-move 4 4) (canvas:path-line 28 4)
                                              (canvas:path-line 28 28) (canvas:path-line 4 28)
                                              (canvas:path-move 36 4) (canvas:path-line 60 4)
                                              (canvas:path-line 60 28) (canvas:path-line 36 28))
                                        *rust*))
                             64 32)))
      (ok (solid-p pixels 8 16 *rust*) "the left edge of the first part")
      (ok (solid-p pixels 32 16 *white*) "between the parts")
      (ok (solid-p pixels 40 16 *rust*) "the left edge of the second part"))))

(deftest arcs-of-any-sweep
  (with-renderer (renderer)
    (flet ((pie (start sweep)
             (pixels-of renderer
                        (on-white 64 64
                                  (canvas:draw-path
                                   (list (canvas:path-move 32 32)
                                         (canvas:path-arc 8 8 48 48 start sweep)
                                         (canvas:path-close))
                                   *rust*))
                        64 64))
           (quarters (pixels)
             (loop for (x y) in '((42 42) (22 42) (22 22) (42 22))
                   collect (solid-p pixels x y *rust*))))
      (ok (equal '(t t t nil) (quarters (pie 0 270))) "clockwise from +x")
      (ok (equal '(nil nil nil t) (quarters (pie 0 -90))) "a negative sweep goes the other way")
      (ok (equal '(t t t t) (quarters (pie 30 360))) "a whole turn")
      (ok (equal '(nil nil nil nil) (quarters (pie 30 0))) "no sweep, no area"))))

(deftest radii-are-clockwise-from-the-top-left
  (with-renderer (renderer)
    (loop for corner from 0
          for (x y) in '((10 10) (53 10) (53 53) (10 53))
          for radii = (loop for i below 4 collect (if (= i corner) 20 0))
          for pixels = (pixels-of renderer
                                  (on-white 64 64 (canvas:draw-rounded-rect 8 8 48 48 radii *rust*))
                                  64 64)
          do (ok (solid-p pixels x y *white*) (format nil "corner ~D is round" corner))
             (ok (= 1 (loop for (u v) in '((10 10) (53 10) (53 53) (10 53))
                            count (solid-p pixels u v *white*)))
                 "and no other"))))

(deftest line-height-is-a-multiple-of-the-size
  ;; canvas-protocol 0.12.0, MAKE-TEXT-STYLE: "a multiple of the size and not a length: 2 at the
  ;; size 10 is 20". Its fixed measurer is asked the same.
  (backend:with-impeller-measurer (measurer)
    (loop with string = (format nil "ab~%cd")
          for (size line-height) in '((10 2) (16 5/2) (16 1))
          for style = (style :size size :line-height line-height)
          do (canvas:with-text-layout (layout measurer string style)
               (canvas:with-text-layout (fixed (canvas:make-fixed-measurer) string style)
                 (ok (every #'near-p (line-values fixed :height) (line-values layout :height))
                     (format nil "~A at the size ~A" line-height size)))))))

(deftest dashes-on-a-slanted-line
  ;; 48 along x and 36 along y is 60 long: on 0-15, off 15-30, on 30-45, off 45-60.
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer
                             (on-white 64 64 (canvas:draw-line 8 8 56 44 (stroke 8 :dashes '(15 15))))
                             64 64)))
      (flet ((along (distance) (list (floor (+ 8 (* distance 4/5))) (floor (+ 8 (* distance 3/5))))))
        (loop for (distance color) in (list (list 15/2 *rust*) (list 45/2 *white*)
                                            (list 75/2 *rust*) (list 105/2 *white*))
              for (x y) = (along distance)
              do (ok (solid-p pixels x y color) (format nil "~A along" distance)))))))

(deftest a-layer-holds-what-is-far-from-the-origin
  ;; The layer must not cut at the picture's own size: here its coordinates are negative and
  ;; small. The frames after it matter to the teardown: Impeller keeps the layer's framebuffer
  ;; for some frames, and a GL context destroyed with it alive kills the process. They go when
  ;; https://github.com/egao1980/cl-stack-impeller/issues/4 is fixed.
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer
                             (on-white 64 64
                                       (canvas:draw-translate 64 64) (canvas:draw-scale 1/100)
                                       (canvas:draw-layer 1/2)
                                       (canvas:draw-rect -5600 -5600 3200 3200 *rust*)
                                       (canvas:draw-rect -4000 -4000 3200 3200 *azure*)
                                       (canvas:draw-restore))
                             64 64)))
      (ok (mix-p pixels 16 16 *white* *rust* 1/2))
      (ok (mix-p pixels 32 32 *white* *azure* 1/2) "the layer is one picture")
      (ok (mix-p pixels 48 48 *white* *azure* 1/2)))
    (dotimes (frame 8)
      (setf *sink* (pixels-of renderer (on-white 64 64) 64 64)))))

(deftest images-of-every-pixel-format
  (with-renderer (renderer)
    (loop for (format octets expected) in '((:gray (100) (100 100 100 255))
                                            (:gray-alpha (100 255) (100 100 100 255))
                                            (:rgb (10 20 30) (10 20 30 255)))
          for image = (image:make-image :width 1 :height 1 :format format
                                        :pixels (make-array (length octets)
                                                            :element-type '(unsigned-byte 8)
                                                            :initial-contents octets))
          do (ok (equal expected
                        (pixel (pixels-of renderer (on-white 8 8 (canvas:draw-image image 2 2 1 1)) 8 8)
                               2 2))
                 (format nil "~S" format)))
    (ok (signals (backend:image-texture
                  renderer
                  (image:make-image :width 1 :height 1 :format :rgba :depth 16
                                    :pixels (make-array 8 :element-type '(unsigned-byte 8)
                                                          :initial-element 0)))
            'image:image-unsupported-feature)
        "sixteen bits a sample")))

(deftest a-source-rectangle-outside-the-image-draws-nothing
  (with-renderer (renderer)
    (ok (ink-p (pixels-of renderer
                          (on-white 16 16 (canvas:draw-image (make-rgba-image 1 1 '((1 2 3 255)))
                                                             4 4 8 8 :source-rect '(3 3 1 1)))
                          16 16)
               :none 0 0 16 16))))

(deftest cached-text-follows-the-generic-families
  (with-renderer (renderer)
    (let ((list (on-white 64 32 (canvas:draw-text "iiii" 4 4 (style :size 16 :families "monospace")))))
      (let ((before (pixels-of renderer list 64 32)))
        (let ((backend:*generic-font-families* '(("monospace"))))
          (ng (equalp before (pixels-of renderer list 64 32)) "the table is read again"))
        (ok (equalp before (pixels-of renderer list 64 32)))))))

(deftest text-left-out-by-max-lines-still-answers
  (backend:with-impeller-measurer (measurer)
    (let ((string (format nil "one~%two three~%four")))
      (canvas:with-text-layout (layout measurer string (style :size 16 :max-lines 1))
        (ok (= 1 (length (canvas:text-layout-lines layout))))
        (loop for index from 0 to (length string)
              for (x y width height) = (box-of layout index)
              do (ok (and (<= 0 x) (<= 0 y) (<= 0 width) (plusp height)) (format nil "box ~D" index)))
        (ok (equal '(8 13) (multiple-value-list (canvas:text-word-range layout 9)))
            "the words are those of the whole string")
        (ok (= 2 (canvas:text-index-at layout 5000 5000)))))))

(deftest a-hit-on-an-empty-line
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer (format nil "a~%~%b~%") (style :size 16))
      (loop for y in (line-values layout :y)
            for expected in '(0 2 3 5)
            do (ok (eql expected (canvas:text-index-at layout 0 (+ y 5))))))))

(deftest bad-arguments-are-type-errors
  (with-renderer (renderer)
    (let ((list (on-white 8 8)))
      (ok (signals (canvas:render-draw-list renderer list "a file") 'type-error))
      (ok (signals (backend:render-draw-list-pixels renderer list 0 8) 'type-error))
      (ok (signals (backend:render-draw-list-pixels renderer list 8 8 :scale 0) 'type-error)))))
