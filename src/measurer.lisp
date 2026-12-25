(in-package #:canvas-backend-impeller)

;;; canvas-protocol's text measurement on Impeller's paragraphs.

(defclass impeller-measurer (owned canvas:text-measurer)
  ((typography :initform (checked-handle (ffi:impeller-typography-context-new)
                                         "ImpellerTypographyContextNew")
               :accessor measurer-typography)
   (layouts :initform (make-hash-table :test #'eq) :reader measurer-layouts
            :documentation "The layouts alive, as keys.")
   (default-width :initform nil :accessor measurer-default-width
     :documentation "PROBE-WIDTH of the default font, once asked for.")
   (installed :initform (make-hash-table :test #'equal) :reader measurer-installed
              :documentation "Family name -> whether it is installed, once asked for."))
  (:documentation "A canvas-protocol text measurer on Impeller's paragraphs, with a typography
context of its own. It needs no window and no GL context. See MAKE-IMPELLER-MEASURER."))

(defclass impeller-layout (owned canvas:text-layout)
  ((paragraph :initarg :paragraph :accessor layout-paragraph)
   (lines :initarg :lines :reader layout-lines))
  (:documentation "A canvas-protocol text layout that owns an Impeller paragraph until
CANVAS-PROTOCOL:RELEASE-TEXT-LAYOUT, or until its measurer is released."))

(defun make-impeller-measurer ()
  "A text measurer on a typography context of its own. The calling thread owns it. Release it
with RELEASE-IMPELLER-MEASURER, or use WITH-IMPELLER-MEASURER."
  (impeller:with-impeller-float-traps
    (make-instance 'impeller-measurer)))

(defun release-impeller-measurer (measurer)
  "Release MEASURER and every layout of it still alive. -> true the first time, then NIL."
  (check-type measurer impeller-measurer)
  (release-entry measurer))

(defmethod free-parts ((measurer impeller-measurer))
  (loop for layout being the hash-keys of (measurer-layouts measurer)
        do (release-owned layout))
  (free-handle (measurer-typography measurer) #'ffi:impeller-typography-context-release))

(defmacro with-impeller-measurer ((variable) &body body)
  "Run BODY with VARIABLE bound to a new measurer, released on every way out."
  (let ((measurer (gensym "MEASURER")))
    `(let ((,measurer (make-impeller-measurer)))
       (unwind-protect (let ((,variable ,measurer)) ,@body)
         (release-impeller-measurer ,measurer)))))

(defun impeller-measurer-layout-count (measurer)
  "How many layouts of MEASURER are alive."
  (check-type measurer impeller-measurer)
  (hash-table-count (measurer-layouts measurer)))

(defmethod canvas:measurer-capabilities ((measurer impeller-measurer))
  (list :cluster-boxes :hit-testing :word-ranges :bidi))

(defun family-installed-p (measurer family)
  (let ((installed (measurer-installed measurer))
        (typography (measurer-typography measurer)))
    (multiple-value-bind (answer known) (gethash family installed)
      (if known
          answer
          (let ((default (or (measurer-default-width measurer)
                             (setf (measurer-default-width measurer)
                                   (probe-width typography nil)))))
            (setf (gethash (copy-seq family) installed)
                  (/= default (probe-width typography family))))))))

(defun style-family (measurer style)
  "The font family STYLE gets on this machine, or NIL for the default font."
  (find-family (getf style :families)
               (lambda (family) (family-installed-p measurer family))))

(defmethod canvas:layout-text ((measurer impeller-measurer) string style width)
  (with-entry (measurer)
    (let ((paragraph (make-paragraph (measurer-typography measurer) string style
                                     (style-family measurer style) width))
          (layout nil))
      (unwind-protect
           (progn
             (setf layout (make-instance 'impeller-layout
                                         :thread (owner-thread measurer)
                                         :measurer measurer :string string :style style
                                         :wrap-width width :paragraph paragraph
                                         :lines (paragraph-lines paragraph string style)))
             (setf (gethash layout (measurer-layouts measurer)) t))
        (unless layout
          (ffi:impeller-paragraph-release paragraph)))
      layout)))

(defmethod canvas:release-text-layout ((layout impeller-layout))
  (release-entry layout))

(defmethod free-parts ((layout impeller-layout))
  (free-handle (layout-paragraph layout) #'ffi:impeller-paragraph-release)
  (remhash layout (measurer-layouts (canvas:text-layout-measurer layout))))

;;; --- lines ---

(defmethod canvas:text-layout-width ((layout impeller-layout))
  (with-entry (layout)
    (if (aligned-in-its-own-width-p (canvas:text-layout-string layout)
                                    (canvas:text-layout-style layout)
                                    (canvas:text-layout-wrap-width layout))
        ;; the lines are moved inside this width, which is a little more than the widest line
        (ffi:impeller-paragraph-get-max-width (layout-paragraph layout))
        (reduce #'max (layout-lines layout) :key (lambda (line) (getf line :width))))))

(defmethod canvas:text-layout-height ((layout impeller-layout))
  (with-entry (layout)
    (reduce #'+ (layout-lines layout) :key (lambda (line) (getf line :height)))))

(defmethod canvas:text-layout-baseline ((layout impeller-layout))
  (with-entry (layout)
    (getf (first (layout-lines layout)) :baseline)))

(defmethod canvas:text-layout-lines ((layout impeller-layout))
  (with-entry (layout)
    (mapcar #'copy-list (layout-lines layout))))

;;; --- boxes, hits, words ---

(defun line-of-index (layout index)
  "The line that holds the character at INDEX; the last one for the string's length."
  (or (find-if (lambda (line) (< index (getf line :end))) (layout-lines layout))
      (first (last (layout-lines layout)))))

(defun line-of-y (layout y)
  "The line at Y, or the nearest one."
  (or (find-if (lambda (line) (< y (+ (getf line :y) (getf line :height))))
               (layout-lines layout))
      (first (last (layout-lines layout)))))

(defun cluster-of-index (layout index)
  "PARAGRAPH-CLUSTER of the character at INDEX."
  (paragraph-cluster (layout-paragraph layout)
                     (canvas:string-index-utf-16-offset (canvas:text-layout-string layout)
                                                        index)))

(defun caret-after (layout line)
  "The x and the direction of a caret after the last character of LINE."
  (destructuring-bind (&key start end x &allow-other-keys) line
    (multiple-value-bind (begin after left width direction)
        (if (= start end) nil (cluster-of-index layout (1- end)))
      (declare (ignore after))
      (cond ((null begin) (values (if (= start end) x (+ x (getf line :width))) :ltr))
            ((eq direction :rtl) (values left :rtl))
            (t (values (+ left width) :ltr))))))

(defmethod canvas:text-index-box ((layout impeller-layout) index)
  (with-entry (layout)
    (let ((length (length (canvas:text-layout-string layout))))
      (unless (typep index `(integer 0 ,length))
        (error 'type-error :datum index :expected-type `(integer 0 ,length)))
      (let ((line (line-of-index layout index)))
        (flet ((box (x width direction)
                 (values (list x (getf line :y) width (getf line :height)) direction)))
          (multiple-value-bind (begin after x width direction)
              (if (= index length) nil (cluster-of-index layout index))
            (declare (ignore after))
            (if begin
                (box x width direction)
                ;; the end of the text, or a character :MAX-LINES left out
                (multiple-value-bind (x direction) (caret-after layout line)
                  (box x 0 direction)))))))))

(defun nearest-cluster (layout line x)
  "The cluster of LINE at X, or the nearest one -> its first UTF-16 code unit and whether X is
in its far half; NIL for a line with no cluster but its line break."
  (let* ((string (canvas:text-layout-string layout))
         (start (getf line :start))
         (end (getf line :end))
         (unit (canvas:string-index-utf-16-offset string start))
         (last-unit (canvas:string-index-utf-16-offset
                     string
                     (if (and (< start end) (char= #\Newline (char string (1- end))))
                         (1- end)
                         end)))
         (clusters '()))
    (loop while (< unit last-unit)
          do (multiple-value-bind (begin after left width direction)
                 (paragraph-cluster (layout-paragraph layout) unit)
               (unless begin (return))
               (push (list begin left (+ left width) direction) clusters)
               (setf unit (max after (1+ unit)))))
    (setf clusters (nreverse clusters))
    (when clusters
      ;; far outside, the distances to all clusters are the same float: measure from the edge
      (let ((x (max (reduce #'min clusters :key #'second)
                    (min (reduce #'max clusters :key #'third) x)))
            (nearest nil)
            (nearest-distance nil))
        (dolist (cluster clusters)
          (destructuring-bind (left right) (subseq cluster 1 3)
            (let ((distance (cond ((< x left) (- left x))
                                  ((< x right) -1)
                                  (t (- x right)))))
              (when (or (null nearest) (< distance nearest-distance))
                (setf nearest cluster
                      nearest-distance distance)))))
        (destructuring-bind (begin left right direction) nearest
          (let ((middle (/ (+ left right) 2)))
            (values begin (if (eq direction :rtl) (< x middle) (>= x middle)))))))))

(defmethod canvas:text-index-at ((layout impeller-layout) x y)
  (with-entry (layout)
    (let ((line (line-of-y layout y)))
      (multiple-value-bind (unit far-half-p) (nearest-cluster layout line x)
        (if unit
            (values (canvas:utf-16-offset-string-index (canvas:text-layout-string layout) unit)
                    far-half-p)
            (values (getf line :start) nil))))))

(defmethod canvas:text-word-range ((layout impeller-layout) index)
  (with-entry (layout)
    (let* ((string (canvas:text-layout-string layout))
           (length (length string)))
      (unless (typep index `(integer 0 ,length))
        (error 'type-error :datum index :expected-type `(integer 0 ,length)))
      (if (= index length)
          (values length length)
          (multiple-value-bind (start end)
              (paragraph-word (layout-paragraph layout)
                              (canvas:string-index-utf-16-offset string index))
            (values (canvas:utf-16-offset-string-index string start)
                    (canvas:utf-16-offset-string-index string end)))))))
