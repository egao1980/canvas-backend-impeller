(in-package #:canvas-backend-impeller/tests)

;;; Drawn text is where the measurer says it is, and it is glyphs (brief: The measurer, one
;;; paragraph code for measuring and drawing; Drawn text). canvas-protocol's two text cases
;;; ask only where ink is and pass a renderer that draws no glyphs (canvas-protocol#55), so
;;; this file pins the ink itself. Ink is judged by canvas-protocol's :INK rule; the boxes
;;; are the measurer's, as whole pixels (support-more.lisp, the ink rule).

(deftest ink-is-where-the-layout-is
  (with-renderer (renderer)
    (let* ((style (style :size 64 :color *rust*))
           (measurer (canvas:renderer-measurer renderer))
           (pixels (pixels-of renderer (on-white 128 128 (canvas:draw-text "H" 16 8 style))
                              128 128)))
      (canvas:with-text-layout (layout measurer "H" style)
        (let* ((width (ceiling (canvas:text-layout-width layout)))
               (height (ceiling (canvas:text-layout-height layout)))
               (baseline (+ 8 (canvas:text-layout-baseline layout))))
          (ok (< 0 width 100))
          (ok (ink-p pixels :some 16 8 width height) "ink inside the layout's box")
          (ok (ink-p pixels :none 0 0 16 128) "none left of it")
          (ok (ink-p pixels :none (+ 16 width 1) 0 (- 128 16 width 1) 128) "none right of it")
          (ok (ink-p pixels :none 0 0 128 8) "none above it")
          (ok (ink-p pixels :none 0 (+ 8 height) 128 (- 128 8 height)) "none below it")
          (ok (ink-p pixels :some 16 (- (floor baseline) 4) width 4)
              "an H stands on the baseline")
          (ok (ink-p pixels :none 0 (+ (ceiling baseline) 1) 128 (- 128 (ceiling baseline) 1))
              "and has nothing below it")
          (ok (plusp (count-pixels pixels *rust*)) "the text has the style's colour"))))))

;;; --- glyphs, not something in their place ---

(deftest text-is-glyphs-not-a-box
  ;; Upright capitals in the default font, large. Three facts a filled box, a frame around
  ;; the text and a bar along the line each break: a letter has ink in the middle third of
  ;; its line (its stems) between its own edges; it has none in the rows under the top of
  ;; the line (capitals do not reach it); a space has none at all.
  (with-renderer (renderer)
    (let* ((style (style :size 64 :color *black*))
           (string "HE  EH")
           (measurer (canvas:renderer-measurer renderer))
           (pixels (pixels-of renderer (on-white 320 112 (canvas:draw-text string 16 8 style))
                              320 112)))
      (canvas:with-text-layout (layout measurer string style)
        (ok (< 0 (canvas:text-layout-width layout) 288) "the text fits the picture")
        (ok (no-ink-outside-p pixels (layout-pixel-box layout 16 8))
            "no ink outside the layout's box")
        (loop for index below (length string)
              for character = (char string index)
              for (left top width height) = (cluster-pixel-box layout index 16 8)
              for third = (floor height 3)
              do (cond ((char= character #\Space)
                        (ok (ink-p pixels :none (+ left 2) top (- width 4) height)
                            (format nil "index ~D, a space: no ink" index)))
                       (t
                        (ok (ink-p pixels :some (+ left 2) (+ top third) (- width 4) third)
                            (format nil "index ~D, ~A: ink in the middle third of the line"
                                    index character))
                        (ok (ink-p pixels :none left (+ top 2) width 2)
                            (format nil "index ~D, ~A: none under the top of the line"
                                    index character)))))))))

(deftest different-letters-give-different-ink
  ;; In a monospaced font HHHH and LLLL have the same boxes; anything drawn from the boxes
  ;; alone gives one picture for both. An L has a stem on the left and nothing on the right
  ;; above its foot; an H has a stem on both sides.
  (with-renderer (renderer)
    (let* ((mono (style :size 48 :color *black* :families '("monospace")))
           (measurer (canvas:renderer-measurer renderer)))
      (flet ((picture (string)
               (pixels-of renderer (on-white 192 80 (canvas:draw-text string 8 8 mono)) 192 80))
             (boxes (string)
               (canvas:with-text-layout (layout measurer string mono)
                 (loop for index to (length string) collect (box-of layout index)))))
        (let ((h (picture "HHHH")) (l (picture "LLLL")))
          (ok (equal (boxes "HHHH") (boxes "LLLL"))
              "monospace: the two strings have the same boxes")
          (ok (< 0 (first (fifth (boxes "HHHH"))) 176) "and fit the picture")
          (ok (not (equalp h l)) "and still they are not the same picture")
          (ok (equalp h (picture "HHHH")) "the same string again is the same picture")
          (canvas:with-text-layout (layout measurer "HHHH" mono)
            (dotimes (index 4)
              (destructuring-bind (left top width height) (cluster-pixel-box layout index 8 8)
                (let ((across (floor width 3)) (down (floor height 3)))
                  (ok (ink-p h :some (+ left (* 2 across)) (+ top down) across down)
                      (format nil "H ~D: a stem in the right third" index))
                  (ok (ink-p l :none (+ left (* 2 across)) (+ top down) across down)
                      (format nil "L ~D: nothing in the right third above the foot" index))
                  (ok (ink-p l :some left (+ top down) across down)
                      (format nil "L ~D: a stem in the left third" index)))))))))))

(deftest text-has-the-styles-colour
  (with-renderer (renderer)
    (let ((pixels (pixels-of renderer
                             (on-white 160 112
                                       (canvas:draw-text "H" 8 8 (style :size 64 :color *rust*))
                                       (canvas:draw-text "H" 88 8 (style :size 64 :color *azure*)))
                             160 112)))
      (ok (plusp (count-pixels pixels *rust* 0 0 80 112)) "the first H has pixels of its colour")
      (ok (zerop (count-pixels pixels *azure* 0 0 80 112)) "and none of the other's")
      (ok (plusp (count-pixels pixels *azure* 80 0 80 112)) "the second H likewise")
      (ok (zerop (count-pixels pixels *rust* 80 0 80 112)))
      (ok (zerop (count-pixels pixels *black*)) "nothing is drawn in a colour of its own"))))

(deftest-parametrize a-script-is-drawn-in-its-clusters
    ((name)
     (:latin) (:cyrillic) (:cjk) (:arabic) (:emoji-family) (:emoji-flag) (:emoji-skin-tone)
     (:astral) (:multiline))
  ;; canvas-protocol's measurer samples, drawn: every index that is not white space has ink
  ;; in the box the measurer answers for it (a string index), and nothing lies outside the
  ;; layout.
  (with-renderer (renderer)
    (let ((string (cdr (assoc name (canvas:measurer-conformance-samples))))
          (style (style :size 32 :color *black*))
          (measurer (canvas:renderer-measurer renderer)))
      (ok (plusp (length string)) (format nil "canvas-protocol has the sample ~S" name))
      (canvas:with-text-layout (layout measurer string style)
        (let* ((width (+ 16 (ceiling (canvas:text-layout-width layout))))
               (height (+ 16 (ceiling (canvas:text-layout-height layout))))
               (pixels (pixels-of renderer
                                  (on-white width height (canvas:draw-text string 8 8 style))
                                  width height))
               (empty (loop for index below (length string)
                            unless (or (white-space-p (char string index))
                                       (apply #'ink-p pixels :some
                                              (cluster-pixel-box layout index 8 8)))
                              collect index)))
          (ok (null empty)
              (format nil "~S: ink in the box of every index~@[, but not of ~S~]" name empty))
          (ok (no-ink-outside-p pixels (layout-pixel-box layout 8 8))
              (format nil "~S: no ink outside the layout's box" name)))))))

;;; --- scale, lines, alignment, families ---

(deftest text-is-scaled-with-the-picture
  (with-renderer (renderer)
    (let* ((style (style :size 24 :color *black*))
           (measurer (canvas:renderer-measurer renderer))
           (pixels (pixels-of renderer (on-white 64 48 (canvas:draw-text "H" 8 4 style)) 64 48
                              :scale 2)))
      (canvas:with-text-layout (layout measurer "H" style)
        (let ((width (ceiling (canvas:text-layout-width layout)))
              (height (ceiling (canvas:text-layout-height layout))))
          (ok (ink-p pixels :some 16 8 (* 2 width) (* 2 height)))
          (ok (ink-p pixels :some (+ 16 width) 8 width (* 2 height))
              "ink in the right half of the doubled box: the glyph is twice as wide")
          (ok (ink-p pixels :none (+ 16 (* 2 width) 2) 0 (- 128 16 (* 2 width) 2) 96))
          (ok (ink-p pixels :none 0 0 16 96)))))))

(deftest wrapped-text-is-drawn-on-its-lines
  ;; Wrapped at the width of one "hello" and two units, as the measurer test wraps it.
  (with-renderer (renderer)
    (let* ((style (style :size 16 :color *black*))
           (measurer (canvas:renderer-measurer renderer))
           (wrap (+ 2 (ceiling (width-of measurer "hello" style)))))
      (ok (< wrap 60) "a hello at size 16 is narrower than 58")
      (canvas:with-text-layout (layout measurer "hello hello" style wrap)
        (ok (= 2 (length (canvas:text-layout-lines layout))))
        (let* ((second (or (second (canvas:text-layout-lines layout))
                           '(:y 0 :height 0)))
               (y (+ 4 (floor (getf second :y))))
               (height (floor (getf second :height)))
               (right (+ 4 wrap 1))
               (wrapped (pixels-of renderer
                                   (on-white 128 64
                                             (canvas:draw-text "hello hello" 4 4 style
                                                               :width wrap))
                                   128 64))
               (unwrapped (pixels-of renderer
                                     (on-white 128 64 (canvas:draw-text "hello hello" 4 4 style))
                                     128 64)))
          (ok (ink-p wrapped :some 4 y wrap height) "the second line is drawn one line down")
          (ok (ink-p wrapped :none right 0 (- 128 right) 64) "nothing right of the wrap width")
          (ok (ink-p unwrapped :none 0 y 128 (- 64 y)) "unwrapped: one line")
          (ok (ink-p unwrapped :some right 4 (- 128 right) height)
              "that goes on to the right"))))))

(deftest alignment-is-drawn
  ;; The line is drawn where the measurer puts it in the wrap width.
  (with-renderer (renderer)
    (let ((measurer (canvas:renderer-measurer renderer))
          (lefts '()))
      (dolist (align '(:start :center :end))
        (let* ((style (style :size 16 :color *black* :align align))
               (pixels (pixels-of renderer
                                  (on-white 128 40 (canvas:draw-text "ab" 10 4 style :width 100))
                                  128 40)))
          (canvas:with-text-layout (layout measurer "ab" style 100)
            (let ((box (layout-pixel-box layout 10 4)))
              (push (first box) lefts)
              (ok (apply #'ink-p pixels :some box)
                  (format nil "~(~A~): ink where the measurer puts the line" align))
              (ok (no-ink-outside-p pixels box)
                  (format nil "~(~A~): and nowhere else" align))))))
      (ok (apply #'> lefts) "start, centre and end are three places, left to right"))))

(deftest a-family-is-drawn-as-it-is-measured
  (with-renderer (renderer)
    (let* ((mono (style :size 20 :color *black* :families '("monospace")))
           (measurer (canvas:renderer-measurer renderer))
           (width (ceiling (width-of measurer "iiii" mono)))
           (pixels (pixels-of renderer (on-white 128 40 (canvas:draw-text "WWWW" 4 4 mono))
                              128 40)))
      (ok (< 0 width 120))
      (ok (ink-p pixels :some 4 4 width 30))
      (ok (ink-p pixels :none (+ 4 width 2) 0 (- 128 4 width 2) 40)
          "four W in monospace end where four i end"))))
