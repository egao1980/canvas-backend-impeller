(in-package #:canvas-backend-impeller/tests)

;;; The measurer (brief: "UI2 contract (canvas-backend-impeller 0.1.0)", The measurer).
;;; No window, no GL context and no float-trap masking anywhere in this file: the measurer
;;; needs none of them.

;;; --- what it is ---

(deftest measurer-kind
  (backend:with-impeller-measurer (measurer)
    (ok (typep measurer 'backend:impeller-measurer))
    (ok (typep measurer 'canvas:text-measurer))
    (ok (null (set-exclusive-or (canvas:measurer-capabilities measurer)
                                '(:cluster-boxes :hit-testing :word-ranges :bidi)))
        "Impeller gives cluster boxes, hit testing, word ranges and bidi")
    (canvas:with-text-layout (layout measurer "ab" (style))
      (ok (typep layout 'backend:impeller-layout))
      (ok (typep layout 'canvas:text-layout)))))

(deftest condition-kinds
  (ok (subtypep 'backend:impeller-canvas-error 'canvas:canvas-error))
  (ok (subtypep 'backend:impeller-object-released 'backend:impeller-canvas-error))
  (ok (subtypep 'backend:impeller-wrong-thread 'backend:impeller-canvas-error))
  (backend:with-impeller-measurer (measurer)
    (let ((layout (canvas:layout-text measurer "ab" (style) nil)))
      (canvas:release-text-layout layout)
      (let ((condition (condition-of (lambda () (canvas:text-layout-width layout)))))
        (ok (typep condition 'backend:impeller-object-released))
        (ok (and (typep condition 'backend:impeller-object-released)
                 (eq layout (backend:impeller-object-released-object condition))))
        (ok (and condition (plusp (length (princ-to-string condition))))
            "the condition reports itself")))))

;;; --- canvas-protocol's measurer conformance ---

(deftest measurer-conformance
  (backend:with-impeller-measurer (measurer)
    (ok (subsetp '(:cluster-boxes :hit-testing :word-ranges :bidi)
                 (canvas:measurer-capabilities measurer))
        "everything is declared, so everything is asked")
    (let ((failures (canvas:run-measurer-conformance measurer)))
      (ok (null failures)
          (format nil "canvas-protocol's measurer conformance, no failure~@[: ~S~]" failures)))
    (ok (zerop (backend:impeller-measurer-layout-count measurer))
        "the conformance run leaves no layout alive")))

(deftest emoji-samples-at-widths-that-hold-the-cluster
  ;; Wrapping at widths that hold the widest cluster: a cluster is never split, a narrower
  ;; width never gives fewer lines, and at the widest cluster's width a line holds a cluster.
  (backend:with-impeller-measurer (measurer)
    (dolist (name '(:emoji-family :emoji-flag))
      (let ((string (cdr (assoc name (canvas:measurer-conformance-samples))))
            (style (style)))
        (canvas:with-text-layout (whole measurer string style)
          (let* ((widest (loop for index below (length string)
                               maximize (third (box-of whole index))))
                 (fit (ceiling widest))
                 (counts '()))
            (ok (plusp widest) (format nil "~S has a cluster with a width" name))
            (when (plusp widest)
              (dolist (width (list (ceiling (canvas:text-layout-width whole)) (* 2 fit) fit))
                (canvas:with-text-layout (layout measurer string style width)
                  (push (length (canvas:text-layout-lines layout)) counts)
                  (ok (loop for index to (length string)
                            for (x nil w nil) = (box-of layout index)
                            always (and (>= x -1/100) (<= (+ x w) (+ width 1/100))))
                      (format nil "~S at ~D: every box inside the width" name width))
                  (ok (equal (box-of layout 1) (box-of layout 2))
                      (format nil "~S at ~D: the cluster is not split" name width))))
              (ok (apply #'>= counts)
                  (format nil "~S: narrower never gives fewer lines: ~S" name
                          (reverse counts)))
              (ok (= 3 (first counts))
                  (format nil "~S at the widest cluster's width: a line a cluster"
                          name)))))))))

;;; --- widths ---

(deftest widths-follow-the-text
  (backend:with-impeller-measurer (measurer)
    (let ((narrow (width-of measurer "iiii" (style :size 16)))
          (wide (width-of measurer "WWWW" (style :size 16))))
      (ok (< 0 narrow wide) "four i are narrower than four W in the default font")
      (ok (< (width-of measurer "ii" (style :size 16)) narrow)))
    (let ((small (width-of measurer "mmmm" (style :size 16)))
          (large (width-of measurer "mmmm" (style :size 32))))
      (ok (< (* 19/10 small) large (* 21/10 small)) "twice the size, twice the width"))
    (ok (< (width-of measurer "mmmm" (style :size 16))
           (width-of measurer "mmmm" (style :size 16 :weight 700)))
        "bold is wider")
    (ok (= (width-of measurer "mmmm" (style :size 16 :weight 690))
           (width-of measurer "mmmm" (style :size 16 :weight 700)))
        "a weight goes to the nearest hundred")
    (ok (= (width-of measurer "mmmm" (style :size 16))
           (width-of measurer "mmmm" (style :size 16 :decoration :underline)))
        "a decoration changes no width")))

(deftest generic-monospace
  (backend:with-impeller-measurer (measurer)
    (let ((mono (style :size 16 :families '("monospace"))))
      (ok (= (width-of measurer "iiii" mono) (width-of measurer "WWWW" mono))
          "monospace is a monospaced font")
      (ok (plusp (width-of measurer "iiii" mono))))
    (ok (/= (width-of measurer "iiii" (style :size 16 :families '("sans-serif")))
            (width-of measurer "WWWW" (style :size 16 :families '("sans-serif")))))))

(deftest families-are-walked
  (backend:with-impeller-measurer (measurer)
    (let ((sample "iiiiWWWW mmmm"))
      (let ((consolas (width-of measurer sample (style :size 16 :families '("Consolas"))))
            (default (width-of measurer sample (style :size 16 :families '("sans-serif")))))
        (ok (/= consolas default) "Consolas is installed and is not the default font")
        (ok (= consolas
               (width-of measurer sample
                         (style :size 16 :families '("No Such Family 3f8e" "Consolas"))))
            "a family that is not installed is passed over")
        (ok (= default
               (width-of measurer sample (style :size 16 :families '("No Such Family 3f8e"))))
            "nothing installed: the default font")
        (ok (= consolas
               (width-of measurer sample
                         (style :size 16 :families '("No Such Family 3f8e" "monospace"
                                                     "Times New Roman"))))
            "a generic name ends the walk")))))

(deftest generic-families-are-data
  (backend:with-impeller-measurer (measurer)
    (let ((mono (style :size 16 :families '("monospace")))
          (fancy (style :size 16 :families '("fancy-3f8e"))))
      (ok (assoc "monospace" backend:*generic-font-families* :test #'string=))
      (ok (assoc "sans-serif" backend:*generic-font-families* :test #'string=))
      (ok (assoc "serif" backend:*generic-font-families* :test #'string=))
      (let ((before (width-of measurer "iiii" mono)))
        (let ((backend:*generic-font-families* '(("monospace") ("fancy-3f8e" "Consolas"))))
          (ok (/= (width-of measurer "iiii" mono) (width-of measurer "WWWW" mono))
              "monospace with no families is the default font")
          (ok (= (width-of measurer "iiii" fancy) (width-of measurer "WWWW" fancy))
              "a new generic name is resolved"))
        (ok (= before (width-of measurer "iiii" mono))
            "the table as it was answers as it did")))))

;;; --- lines ---

(deftest empty-string
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer "" (style :size 16))
      (ok (= 0 (canvas:text-layout-width layout)))
      (ok (plusp (canvas:text-layout-height layout)) "an empty text has the font's line height")
      (ok (< 0 (canvas:text-layout-baseline layout) (canvas:text-layout-height layout)))
      (let ((lines (canvas:text-layout-lines layout)))
        (ok (= 1 (length lines)))
        (ok (equal '(0 0) (list (getf (first lines) :start) (getf (first lines) :end))))
        (ok (= (getf (first lines) :height) (canvas:text-layout-height layout))))
      (destructuring-bind (x y width height) (box-of layout 0)
        (ok (and (= 0 x) (= 0 y) (= 0 width)))
        (ok (= height (canvas:text-layout-height layout))))
      (ok (equal '(0 nil) (multiple-value-list (canvas:text-index-at layout 5 5))))
      (ok (equal '(0 0) (multiple-value-list (canvas:text-word-range layout 0)))))))

(deftest lines-cover-the-string
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer (format nil "ab c~%d~%") (style :size 16))
      (ok (equal '(0 5 7) (line-values layout :start)))
      (ok (equal '(5 7 7) (line-values layout :end)) "a line's end includes its line break")
      (let ((heights (line-values layout :height)))
        (ok (every #'plusp heights))
        (ok (equal (line-values layout :y)
                   (list 0 (first heights) (+ (first heights) (second heights))))
            "each line begins where the one before ends")
        (ok (near-p (canvas:text-layout-height layout) (reduce #'+ heights))))
      (ok (loop for line in (canvas:text-layout-lines layout)
                always (< (getf line :y) (getf line :baseline)
                          (+ (getf line :y) (getf line :height))))
          "each baseline is inside its line")
      (ok (near-p (canvas:text-layout-baseline layout)
                  (first (line-values layout :baseline))))
      (ok (= 0 (third (line-values layout :width))) "the line after the last break is empty")
      (ok (near-p (canvas:text-layout-width layout)
                  (reduce #'max (line-values layout :width)))))))

(deftest wrapping
  ;; The wrap width is the width of one "hello" and two units: whatever the font, one word
  ;; fits on a line and two do not.
  (backend:with-impeller-measurer (measurer)
    (let* ((style (style :size 16))
           (wrap (+ 2 (ceiling (width-of measurer "hello" style)))))
      (canvas:with-text-layout (layout measurer "hello hello" style)
        (ok (= 1 (length (canvas:text-layout-lines layout))))
        (ok (< wrap (canvas:text-layout-width layout))))
      (canvas:with-text-layout (layout measurer "hello hello" style wrap)
        (ok (equal '(0 6) (line-values layout :start)))
        (ok (equal '(6 11) (line-values layout :end)))
        (ok (every (lambda (width) (<= 0 width wrap)) (line-values layout :width)))
        (ok (<= (canvas:text-layout-width layout) wrap))
        (ok (near-p (first (line-values layout :width)) (second (line-values layout :width)))
            "the space the line was broken at has no width")))))

(deftest line-height-of-the-style
  ;; canvas-protocol 0.12.0: :line-height is a multiple of the size, so 5/2
  ;; at size 16 is the 40 expected below (the contract first gave 40, a
  ;; length: an input against the protocol; the expectations are unchanged).
  ;; Wrapped at the width of one "ab" and two units: a word a line.
  (backend:with-impeller-measurer (measurer)
    (let* ((style (style :size 16 :line-height 5/2))
           (wrap (+ 2 (ceiling (width-of measurer "ab" style)))))
      (canvas:with-text-layout (layout measurer "ab cd ef gh" style wrap)
        (ok (= 4 (length (canvas:text-layout-lines layout))))
        (ok (every (lambda (height) (near-p 40 height)) (line-values layout :height)))
        (ok (near-p 160 (canvas:text-layout-height layout)))))))

(deftest max-lines-and-ellipsis
  (backend:with-impeller-measurer (measurer)
    (let ((string "one two three four five"))
      (canvas:with-text-layout
          (layout measurer string (style :size 16 :max-lines 1 :ellipsis (text #x2026)) 60)
        (ok (= 1 (length (canvas:text-layout-lines layout))))
        (ok (equal (list 0 (length string))
                   (list (first (line-values layout :start)) (first (line-values layout :end))))
            "the one line still covers the string")
        (ok (< 0 (canvas:text-layout-width layout) 60.01))))))

(deftest alignment-in-the-wrap-width
  (backend:with-impeller-measurer (measurer)
    (flet ((line (&rest keys)
             (canvas:with-text-layout (layout measurer "ab" (apply #'style :size 16 keys) 100)
               (first (canvas:text-layout-lines layout)))))
      (let ((width (getf (line) :width)))
        (ok (< 0 width 100))
        (ok (near-p 0 (getf (line) :x)))
        (ok (near-p (/ (- 100 width) 2) (getf (line :align :center) :x)))
        (ok (near-p (- 100 width) (getf (line :align :end) :x)))
        (ok (near-p (- 100 width) (getf (line :direction :rtl) :x))
            "the start of a right-to-left paragraph is the right")
        (ok (near-p 0 (getf (line :align :justify) :x)) "justify is laid out as start")))
    (canvas:with-text-layout
        (layout measurer (format nil "aaaaaa~%b") (style :size 16 :align :end))
      (let ((lines (canvas:text-layout-lines layout)))
        (ok (= 2 (length lines)))
        (when (= 2 (length lines))
          (destructuring-bind (first second) lines
            (ok (< (getf first :x) 1) "unwrapped, the widest line starts within a unit of 0")
            (ok (< 1 (getf second :x)))
            (ok (near-p (+ (getf first :x) (getf first :width))
                        (+ (getf second :x) (getf second :width)))
                "both lines end at the same place")))))))

;;; --- boxes, hit testing, words: string indices ---

(deftest boxes-run-along-the-line
  ;; Impeller answers the bounds of a cluster with x and y exchanged; here they are right.
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer (format nil "abc~%de") (style :size 16))
      (let ((height (first (line-values layout :height))))
        (destructuring-bind (a b c) (loop for index below 3 collect (box-of layout index))
          (ok (= 0 (first a)))
          (ok (< 0 (third a)))
          (ok (near-p (first b) (+ (first a) (third a))) "b begins where a ends")
          (ok (near-p (first c) (+ (first b) (third b))))
          (ok (every (lambda (box) (and (= 0 (second box)) (near-p height (fourth box))))
                     (list a b c))
              "a box of the first line begins at 0 and has the line's height"))
        (destructuring-bind (x y w h) (box-of layout 4)
          (declare (ignore w))
          (ok (near-p 0 x) "the second line begins at the left")
          (ok (near-p height y) "and one line down")
          (ok (near-p height h)))
        (ok (eq :ltr (nth-value 1 (canvas:text-index-box layout 0))))))))

(deftest caret-box-after-the-last-character
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer "abc" (style :size 16))
      (destructuring-bind (x y width height) (box-of layout 3)
        (ok (near-p x (canvas:text-layout-width layout)))
        (ok (= 0 y))
        (ok (= 0 width))
        (ok (near-p height (canvas:text-layout-height layout)))))
    (canvas:with-text-layout (layout measurer (format nil "abc~%") (style :size 16))
      (destructuring-bind (x y width height) (box-of layout 4)
        (declare (ignore height))
        (ok (and (near-p 0 x) (= 0 width)))
        (ok (near-p y (second (line-values layout :y))) "after a last break: on the empty line")))))

(deftest a-cluster-has-one-box
  (backend:with-impeller-measurer (measurer)
    (let ((string (text "a" *family-emoji* "b")))
      (ok (= 7 (length string)))
      (canvas:with-text-layout (layout measurer string (style :size 16))
        (let ((cluster (box-of layout 1)))
          (ok (plusp (third cluster)))
          (ok (loop for index from 2 to 5 always (equal cluster (box-of layout index)))
              "every index inside the cluster answers the cluster's box")
          (ok (near-p (first (box-of layout 6)) (+ (first cluster) (third cluster)))
              "b begins where the cluster ends")
          (ok (equal '(1 6) (multiple-value-list (canvas:text-word-range layout 3))))
          (ok (= 1 (canvas:text-index-at layout (+ (first cluster) 1) 5))
              "a point in the cluster answers its first index")
          (ok (equal '(0 7) (list (first (line-values layout :start))
                                  (first (line-values layout :end))))))))))

(deftest indices-are-string-indices
  ;; U+1F600 is one character and two UTF-16 units: an answer in UTF-16 units is off by
  ;; one after it.
  (backend:with-impeller-measurer (measurer)
    (let ((string (text "a" #x1F600 "b c")))
      (ok (= 5 (length string)))
      (canvas:with-text-layout (layout measurer string (style :size 16))
        (let ((emoji (box-of layout 1)) (b (box-of layout 2)))
          (ok (plusp (third b)))
          (ok (near-p (first b) (+ (first emoji) (third emoji))) "index 2 is b, after the emoji")
          (ok (near-p (third b) (width-of measurer "b" (style :size 16)))
              "the box of index 2 is as wide as a b")
          (ok (equal '(2 3) (multiple-value-list (canvas:text-word-range layout 2))))
          (ok (equal '(4 5) (multiple-value-list (canvas:text-word-range layout 4))))
          (ok (equal '(2 nil)
                     (multiple-value-list (canvas:text-index-at layout (+ (first b) 1) 5))))
          (ok (equal '(1 t)
                     (multiple-value-list
                      (canvas:text-index-at layout (+ (first emoji) (third emoji) -1) 5))))
          (ok (equal '(5) (line-values layout :end)))
          (ok (near-p (first (box-of layout 5)) (canvas:text-layout-width layout))))))))

(deftest hit-testing
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer "hello world" (style :size 16))
      (let* ((h (box-of layout 0))
             (w (box-of layout 6))
             (end (canvas:text-layout-width layout)))
        (flet ((at (x y) (multiple-value-list (canvas:text-index-at layout x y))))
          (ok (equal '(0 nil) (at (* 1/4 (third h)) 5)))
          (ok (equal '(0 t) (at (* 3/4 (third h)) 5)))
          (ok (equal '(6 nil) (at (+ (first w) (* 1/4 (third w))) 5)))
          (ok (equal '(6 t) (at (+ (first w) (* 3/4 (third w))) 5)))
          (ok (equal '(0 nil) (at -50 5)) "left of the line: its first cluster")
          (ok (equal '(10 t) (at (+ end 50) 5)) "right of the line: after its last cluster")
          (ok (equal '(6 nil) (at (+ (first w) (* 1/4 (third w))) 5000))
              "below the text: the last line")
          (ok (equal '(6 nil) (at (+ (first w) (* 1/4 (third w))) -5000))
              "above the text: the first line"))))
    (canvas:with-text-layout (layout measurer (format nil "ab~%cd") (style :size 16))
      (let ((second-line (second (line-values layout :y))))
        (ok (= 3 (canvas:text-index-at layout 1 (+ second-line 5)))
            "a point in the second line answers an index of the second line")))))

(deftest word-ranges
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer "hello world" (style :size 16))
      (flet ((word (index) (multiple-value-list (canvas:text-word-range layout index))))
        (ok (equal '(0 5) (word 0)))
        (ok (equal '(0 5) (word 4)))
        (ok (equal '(5 6) (word 5)) "a space is a word of its own")
        (ok (equal '(6 11) (word 7)))
        (ok (equal '(11 11) (word 11)))))
    (canvas:with-text-layout
        (layout measurer (text #x65E5 #x672C #x8A9E) (style :size 16))
      (ok (equal '(1 2) (multiple-value-list (canvas:text-word-range layout 1)))
          "an ideograph is a word")
      (ok (near-p (first (box-of layout 2))
                  (* 2 (third (box-of layout 0))))
          "ideographs have one width"))))

(deftest right-to-left
  (backend:with-impeller-measurer (measurer)
    (canvas:with-text-layout (layout measurer (text "ab " *arabic*) (style :size 16))
      (flet ((direction (index) (nth-value 1 (canvas:text-index-box layout index))))
        (ok (eq :ltr (direction 0)))
        (ok (eq :rtl (direction 3)))
        (ok (eq :rtl (direction 7)))
        (ok (> (first (box-of layout 3)) (first (box-of layout 7)))
            "the first Arabic letter is the rightmost")
        (ok (< (first (box-of layout 1)) (first (box-of layout 7)))
            "the Latin letters stay on the left")
        (ok (near-p (+ (first (box-of layout 3)) (third (box-of layout 3)))
                    (canvas:text-layout-width layout))
            "the first Arabic letter ends the line on the right")))))

;;; --- lifetime ---

(deftest layouts-are-counted
  (backend:with-impeller-measurer (measurer)
    (ok (= 0 (backend:impeller-measurer-layout-count measurer)))
    (let ((first (canvas:layout-text measurer "one" (style) nil))
          (second (canvas:layout-text measurer "two" (style) 40)))
      (ok (= 2 (backend:impeller-measurer-layout-count measurer)))
      (canvas:release-text-layout first)
      (ok (= 1 (backend:impeller-measurer-layout-count measurer)))
      (ok (null (condition-of (lambda () (canvas:release-text-layout first))))
          "releasing twice is not an error")
      (ok (= 1 (backend:impeller-measurer-layout-count measurer)))
      (ok (plusp (canvas:text-layout-width second)) "the other layout still answers")
      (canvas:release-text-layout second)
      (ok (= 0 (backend:impeller-measurer-layout-count measurer))))
    (canvas:with-text-layout (layout measurer "three" (style))
      (ok (= 1 (backend:impeller-measurer-layout-count measurer)))
      (setf *sink* layout))
    (ok (= 0 (backend:impeller-measurer-layout-count measurer)))))

(deftest a-released-layout-refuses-every-query
  (backend:with-impeller-measurer (measurer)
    (let ((layout (canvas:layout-text measurer "hello world" (style) nil)))
      (canvas:release-text-layout layout)
      (loop for (name query)
              in (list (list "width" (lambda () (canvas:text-layout-width layout)))
                       (list "height" (lambda () (canvas:text-layout-height layout)))
                       (list "baseline" (lambda () (canvas:text-layout-baseline layout)))
                       (list "lines" (lambda () (canvas:text-layout-lines layout)))
                       (list "box" (lambda () (canvas:text-index-box layout 0)))
                       (list "index at" (lambda () (canvas:text-index-at layout 1 1)))
                       (list "word" (lambda () (canvas:text-word-range layout 0))))
            do (ok (typep (condition-of query) 'backend:impeller-object-released) name)))))

(deftest releasing-a-measurer
  (let* ((measurer (backend:make-impeller-measurer))
         (layout (canvas:layout-text measurer "ab" (style) nil)))
    (ok (eq t (backend:release-impeller-measurer measurer)) "true the first time")
    (ok (null (backend:release-impeller-measurer measurer)) "NIL afterwards")
    (ok (typep (condition-of (lambda () (canvas:text-layout-width layout)))
               'backend:impeller-object-released)
        "its layouts went with it")
    (let ((condition (condition-of (lambda () (canvas:layout-text measurer "ab" (style) nil)))))
      (ok (typep condition 'backend:impeller-object-released))
      (ok (and (typep condition 'backend:impeller-object-released)
               (eq measurer (backend:impeller-object-released-object condition)))))
    (ok (null (condition-of (lambda () (canvas:release-text-layout layout))))
        "releasing a layout of a released measurer is not an error")))

;;; --- threads ---

(deftest another-thread-is-refused
  (backend:with-impeller-measurer (measurer)
    (let* ((here (bt:current-thread))
           (there nil)
           (condition (in-other-thread
                       (lambda ()
                         (setf there (bt:current-thread))
                         (canvas:layout-text measurer "ab" (style) nil)))))
      (ok (typep condition 'backend:impeller-wrong-thread))
      (when (typep condition 'backend:impeller-wrong-thread)
        (ok (eq measurer (backend:impeller-wrong-thread-object condition)))
        (ok (eq here (backend:impeller-wrong-thread-owner condition)))
        (ok (eq there (backend:impeller-wrong-thread-thread condition)))))
    (canvas:with-text-layout (layout measurer "ab" (style))
      (ok (typep (in-other-thread (lambda () (canvas:text-layout-width layout)))
                 'backend:impeller-wrong-thread)
          "a query of a layout")
      (ok (typep (in-other-thread (lambda () (canvas:release-text-layout layout)))
                 'backend:impeller-wrong-thread)
          "the release of a layout")
      (ok (plusp (canvas:text-layout-width layout)) "the refused release released nothing"))
    (ok (typep (in-other-thread (lambda () (backend:release-impeller-measurer measurer)))
               'backend:impeller-wrong-thread)
        "the release of the measurer")
    (ok (plusp (width-of measurer "ab" (style))) "the measurer still works on its own thread")))

(deftest continue-makes-the-call-on-the-other-thread
  (backend:with-impeller-measurer (measurer)
    (let* ((restart-seen nil)
           (answer (in-other-thread
                    (lambda ()
                      (handler-bind ((backend:impeller-wrong-thread
                                       (lambda (condition)
                                         (let ((restart (find-restart 'continue condition)))
                                           (when restart
                                             (setf restart-seen t)
                                             (invoke-restart restart))))))
                        (canvas:with-text-layout (layout measurer "ab" (style :size 16))
                          (canvas:text-layout-width layout)))))))
      (ok restart-seen "the restart CONTINUE is there")
      (ok (and (realp answer) (= answer (width-of measurer "ab" (style :size 16))))
          "the other thread measured what this one measures")
      (ok (= 0 (backend:impeller-measurer-layout-count measurer))))))
