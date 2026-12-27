(in-package #:canvas-backend-impeller)

;;; A string in a text style as a native paragraph. The measurer and the renderer's :TEXT both
;;; make theirs here, so glyphs are where the measurer's boxes are.

(defvar *generic-font-families*
  ;; Windows, then macOS, then Linux: a name that is not installed is passed over.
  (let ((serif '("Times New Roman" "Georgia" "DejaVu Serif" "Liberation Serif" "Noto Serif"))
        (monospace '("Consolas" "Cascadia Mono" "Menlo" "Courier New"
                     "DejaVu Sans Mono" "Liberation Mono" "Noto Sans Mono")))
    `(("sans-serif") ("system-ui") ("ui-sans-serif")
      ("serif" ,@serif)
      ("ui-serif" ,@serif)
      ("monospace" ,@monospace)
      ("ui-monospace" ,@monospace)))
  "Generic family name -> the families tried for it, in order; none: Impeller's default font.")

(defconstant +unwrapped-width+ 1f9
  "The width a text without a wrap width is laid out in to find its own.")

(defun impeller-weight (weight)
  "The Impeller weight nearest to WEIGHT, 1 to 1000: they are 0 to 8 for 100 to 900."
  (max 0 (min 8 (1- (floor (+ weight 50) 100)))))

(defun impeller-alignment (align)
  (ecase align
    ;; canvas-protocol's fixed measurer lays :JUSTIFY out as :START, and so does this one
    ((:start :justify) ffi:+impeller-text-alignment-start+)
    (:center ffi:+impeller-text-alignment-center+)
    (:end ffi:+impeller-text-alignment-end+)
    (:left ffi:+impeller-text-alignment-left+)
    (:right ffi:+impeller-text-alignment-right+)))

(defun set-text-decoration (paragraph-style kinds color)
  "Lines of the kinds KINDS (:underline, :overline, :line-through) in COLOR."
  (with-foreign-structs ((decoration ffi:impeller-text-decoration
                                     :types (loop for kind in kinds
                                                  sum (ecase kind
                                                        (:underline ffi:+impeller-text-decoration-type-underline+)
                                                        (:overline ffi:+impeller-text-decoration-type-overline+)
                                                        (:line-through ffi:+impeller-text-decoration-type-line-through+)))
                                     :style ffi:+impeller-text-decoration-style-solid+
                                     :thickness-multiplier 1f0))
    (fill-color (cffi:foreign-slot-pointer decoration '(:struct ffi:impeller-text-decoration)
                                           :color)
                color)
    (ffi:impeller-paragraph-style-set-text-decoration paragraph-style decoration)))

(defun apply-text-style (paragraph-style style family)
  "Set the canvas-protocol text style STYLE on PARAGRAPH-STYLE, with FAMILY (NIL: the default
font) in place of its families."
  (destructuring-bind (&key size weight slant color decoration align direction max-lines
                         ellipsis locale line-height &allow-other-keys)
      style
    (impeller:with-impeller-handles ((paint :paint (ffi:impeller-paint-new)))
      (with-foreign-structs ((foreground ffi:impeller-color))
        (fill-color foreground color)
        (ffi:impeller-paint-set-color paint foreground))
      (ffi:impeller-paragraph-style-set-foreground paragraph-style paint))
    (when family
      (ffi:impeller-paragraph-style-set-font-family paragraph-style family))
    (ffi:impeller-paragraph-style-set-font-size paragraph-style (single size))
    (ffi:impeller-paragraph-style-set-font-weight paragraph-style (impeller-weight weight))
    (ffi:impeller-paragraph-style-set-font-style
     paragraph-style
     (ecase slant
       (:normal ffi:+impeller-font-style-normal+)
       (:italic ffi:+impeller-font-style-italic+)))
    (ffi:impeller-paragraph-style-set-text-alignment paragraph-style (impeller-alignment align))
    (ffi:impeller-paragraph-style-set-text-direction
     paragraph-style
     (ecase direction
       (:ltr ffi:+impeller-text-direction-ltr+)
       (:rtl ffi:+impeller-text-direction-rtl+)))
    (when decoration
      (set-text-decoration paragraph-style decoration color))
    (when max-lines
      (ffi:impeller-paragraph-style-set-max-lines paragraph-style max-lines))
    ;; without a limit Impeller would keep one line and cut the text there
    (when (and ellipsis max-lines)
      (ffi:impeller-paragraph-style-set-ellipsis paragraph-style ellipsis))
    (when locale
      (ffi:impeller-paragraph-style-set-locale paragraph-style locale))
    (when line-height
      (ffi:impeller-paragraph-style-set-height paragraph-style (single line-height)))))

(defun starts-at-the-left-p (style)
  "Whether every line of STYLE starts at x 0, whatever the width it is laid out in."
  (or (eq :left (getf style :align))
      (and (eq :ltr (getf style :direction))
           (member (getf style :align) '(:start :justify)))))

(defun aligned-in-its-own-width-p (string style wrap-width)
  "Whether the lines of STRING are aligned inside the widest one, its width rounded up to a
whole unit: there is no width to align them in, and they do not just start at the left."
  (not (or wrap-width
           (starts-at-the-left-p style)
           ;; an empty text has no line, and then the longest line is no number to use
           (string= "" string))))

(defun make-paragraph (typography string style family wrap-width)
  "STRING as a native paragraph, the caller's to release. FAMILY is the font family found for
STYLE, or NIL for the default font. Without WRAP-WIDTH the lines are aligned inside the widest
one, its width rounded up to a whole unit."
  (impeller:with-impeller-handles
      ((paragraph-style :paragraph-style (ffi:impeller-paragraph-style-new))
       (builder :paragraph-builder (ffi:impeller-paragraph-builder-new typography)))
    (apply-text-style paragraph-style style family)
    (ffi:impeller-paragraph-builder-push-style builder paragraph-style)
    (cffi:with-foreign-string ((text size) string :encoding :utf-8 :null-terminated-p nil)
      (ffi:impeller-paragraph-builder-add-text builder text size))
    (flet ((build (width)
             (checked-handle (ffi:impeller-paragraph-builder-build-paragraph-new
                              builder (single width))
                             "ImpellerParagraphBuilderBuildParagraphNew")))
      (if (aligned-in-its-own-width-p string style wrap-width)
          (let ((width (impeller:with-impeller-handles
                           ((paragraph :paragraph (build +unwrapped-width+)))
                         (ffi:impeller-paragraph-get-longest-line-width paragraph))))
            (build (max 1 (ceiling width))))
          (build (or wrap-width +unwrapped-width+))))))

;;; --- which family ---

(defun probe-width (typography family)
  "How wide a fixed text is in FAMILY. Impeller has no font query and draws a family it does
not have in its default font, so a family that measures as the default does counts as absent:
that is the same picture."
  (impeller:with-impeller-handles
      ((paragraph :paragraph (make-paragraph typography "iiiiWWWW mmmm"
                                             (canvas:make-text-style :size 16) family nil)))
    (ffi:impeller-paragraph-get-longest-line-width paragraph)))

(defun find-family (families installed-p)
  "The first of FAMILIES for which INSTALLED-P is true, or NIL: the default font. A generic
name stands for the families of its entry in *GENERIC-FONT-FAMILIES*: with none of them
installed the walk goes on, and an entry without families is the default font, which ends it."
  (dolist (family families nil)
    (let* ((generic (assoc family *generic-font-families* :test #'string-equal))
           (found (find-if installed-p (if generic (rest generic) (list family)))))
      (when (or found (and generic (null (rest generic))))
        (return found)))))

;;; --- reading a paragraph: UTF-16 offsets become string indices here and in measurer.lisp ---

(defun empty-line (paragraph)
  (list :start 0 :end 0 :x 0 :y 0 :width 0
        :height (ffi:impeller-paragraph-get-height paragraph)
        :baseline (ffi:impeller-paragraph-get-alphabetic-baseline paragraph)))

(defun paragraph-lines (paragraph string style)
  "The lines of PARAGRAPH as canvas-protocol's property lists. They cover STRING: each starts
where the one before ended (Impeller's own start of an empty last line is one too far), and the
last ends at the length, also when :MAX-LINES left text out."
  (let ((count (ffi:impeller-paragraph-get-line-count paragraph)))
    (if (zerop count)
        (list (empty-line paragraph))
        ;; the metrics are the paragraph's own: there is nothing to release
        (let ((metrics (checked-handle (ffi:impeller-paragraph-get-line-metrics paragraph)
                                       "ImpellerParagraphGetLineMetrics"))
              (start 0)
              (y 0)
              (lines '()))
          (dotimes (line count)
            (let ((end (if (= line (1- count))
                           (length string)
                           (canvas:utf-16-offset-string-index
                            string
                            (ffi:impeller-line-metrics-get-code-unit-end-index-including-newline
                             metrics line))))
                  (height (ffi:impeller-line-metrics-get-height metrics line)))
              (push (list :start start :end end
                          :x (ffi:impeller-line-metrics-get-left metrics line) :y y
                          :width (ffi:impeller-line-metrics-get-width metrics line)
                          :height height
                          :baseline (ffi:impeller-line-metrics-get-baseline metrics line))
                    lines)
              (setf start end)
              (incf y height)))
          (when (and (getf style :ellipsis) (getf style :max-lines))
            ;; a line's width leaves its ellipsis out, the longest line's does not
            (let ((longest (ffi:impeller-paragraph-get-longest-line-width paragraph))
                  (last-line (first lines)))
              (when (> longest (reduce #'max lines :key (lambda (line) (getf line :width))))
                (setf (getf last-line :width) longest))))
          (nreverse lines)))))

(defun paragraph-cluster (paragraph unit)
  "The grapheme cluster that holds the UTF-16 code unit UNIT -> its first unit, the unit after
it, its x, its width and :LTR or :RTL; NIL where PARAGRAPH laid nothing out."
  (let ((glyph (ffi:impeller-paragraph-create-glyph-info-at-code-unit-index-new paragraph unit)))
    (unless (cffi:null-pointer-p glyph)
      (impeller:with-impeller-handles ((glyph :glyph-info glyph))
        (with-foreign-structs ((bounds ffi:impeller-rect))
          (ffi:impeller-glyph-info-get-grapheme-cluster-bounds glyph bounds)
          (values (ffi:impeller-glyph-info-get-grapheme-cluster-code-unit-range-begin glyph)
                  (ffi:impeller-glyph-info-get-grapheme-cluster-code-unit-range-end glyph)
                  ;; Impeller 1.4.0 answers this rectangle with x and y exchanged
                  (cffi:foreign-slot-value bounds '(:struct ffi:impeller-rect) :y)
                  (cffi:foreign-slot-value bounds '(:struct ffi:impeller-rect) :width)
                  (if (= ffi:+impeller-text-direction-rtl+
                         (ffi:impeller-glyph-info-get-text-direction glyph))
                      :rtl
                      :ltr)))))))

(defun paragraph-word (paragraph unit)
  "The word that holds the UTF-16 code unit UNIT -> its first unit and the unit after it."
  (with-foreign-structs ((range ffi:impeller-range))
    (ffi:impeller-paragraph-get-word-boundary paragraph unit range)
    (values (cffi:foreign-slot-value range '(:struct ffi:impeller-range) :start)
            (cffi:foreign-slot-value range '(:struct ffi:impeller-range) :end))))
