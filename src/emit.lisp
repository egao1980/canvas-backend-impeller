(in-package #:canvas-backend-impeller)

;;; A draw list as calls on an Impeller display-list builder.

;;; --- paints ---

(defun set-gradient (paint source)
  "Give PAINT the colours of the gradient SOURCE. Outside its stops a gradient has the colour
of the nearest."
  (let* ((stops (first (last source)))
         (count (length stops))
         (color-size (cffi:foreign-type-size '(:struct ffi:impeller-color))))
    (cffi:with-foreign-objects ((colors '(:struct ffi:impeller-color) count)
                                (offsets :float count))
      (loop for (offset color) in stops
            for i from 0
            do (fill-color (cffi:inc-pointer colors (* i color-size)) color)
               (setf (cffi:mem-aref offsets :float i) (single offset)))
      (impeller:with-impeller-handles
          ((color-source
            :color-source
            (ecase (first source)
              (:linear-gradient
               (destructuring-bind (x0 y0 x1 y1 stops) (rest source)
                 (declare (ignore stops))
                 (with-points ((from x0 y0) (to x1 y1))
                   (ffi:impeller-color-source-create-linear-gradient-new
                    from to count colors offsets ffi:+impeller-tile-mode-clamp+
                    (cffi:null-pointer)))))
              (:radial-gradient
               (destructuring-bind (x y radius stops) (rest source)
                 (declare (ignore stops))
                 (with-points ((center x y))
                   (ffi:impeller-color-source-create-radial-gradient-new
                    center (single radius) count colors offsets ffi:+impeller-tile-mode-clamp+
                    (cffi:null-pointer))))))))
        (ffi:impeller-paint-set-color-source paint color-source)))))

(defun set-stroke (paint width cap join miter-limit)
  (ffi:impeller-paint-set-draw-style paint ffi:+impeller-draw-style-stroke+)
  (ffi:impeller-paint-set-stroke-width paint (single width))
  (ffi:impeller-paint-set-stroke-cap paint (ecase cap
                                             (:butt ffi:+impeller-stroke-cap-butt+)
                                             (:round ffi:+impeller-stroke-cap-round+)
                                             (:square ffi:+impeller-stroke-cap-square+)))
  (ffi:impeller-paint-set-stroke-join paint (ecase join
                                              (:miter ffi:+impeller-stroke-join-miter+)
                                              (:round ffi:+impeller-stroke-join-round+)
                                              (:bevel ffi:+impeller-stroke-join-bevel+)))
  (ffi:impeller-paint-set-stroke-miter paint (single miter-limit)))

(defun call-with-paint (paint function)
  "Call FUNCTION with an Impeller paint for the canvas-protocol paint PAINT."
  (destructuring-bind (kind source &key (blur 0) width cap join miter-limit &allow-other-keys)
      paint
    (impeller:with-impeller-handles ((native :paint (ffi:impeller-paint-new)))
      (if (eq :rgba (first source))
          (with-foreign-structs ((color ffi:impeller-color))
            (fill-color color source)
            (ffi:impeller-paint-set-color native color))
          (set-gradient native source))
      (when (eq kind :stroke)
        (set-stroke native width cap join miter-limit))
      (when (plusp blur)
        (impeller:with-impeller-handles
            ((filter :mask-filter (ffi:impeller-mask-filter-create-blur-new
                                   ffi:+impeller-blur-style-normal+ (single blur))))
          (ffi:impeller-paint-set-mask-filter native filter)))
      (funcall function native))))

(defmacro with-paint ((variable paint) &body body)
  `(call-with-paint ,paint (lambda (,variable) ,@body)))

;;; --- paths ---

(defun add-arc (builder x y width height start sweep)
  "Add a line to the start of the arc and the arc, as cubic curves of at most a quarter turn.
Angles are degrees, clockwise on screen."
  (let* ((rx (/ width 2)) (ry (/ height 2))
         (cx (+ x rx)) (cy (+ y ry))
         (count (ceiling (abs sweep) 90))
         (radian (/ pi 180))
         (angle (* radian start))
         (step (if (zerop count) 0 (/ (* radian sweep) count)))
         ;; how far along the tangent the control points of one piece are
         (reach (* 4/3 (tan (/ step 4)))))
    (flet ((x-at (angle along) (+ cx (* rx (- (cos angle) (* along (sin angle))))))
           (y-at (angle along) (+ cy (* ry (+ (sin angle) (* along (cos angle)))))))
      (with-points ((from (x-at angle 0) (y-at angle 0)))
        (ffi:impeller-path-builder-line-to builder from))
      (loop repeat count
            for next = (+ angle step)
            do (with-points ((control-1 (x-at angle reach) (y-at angle reach))
                             (control-2 (x-at next (- reach)) (y-at next (- reach)))
                             (to (x-at next 0) (y-at next 0)))
                 (ffi:impeller-path-builder-cubic-curve-to builder control-1 control-2 to))
               (setf angle next)))))

(defun add-segment (builder segment)
  (destructuring-bind (kind &rest numbers) segment
    (ecase kind
      (:move (destructuring-bind (x y) numbers
               (with-points ((to x y)) (ffi:impeller-path-builder-move-to builder to))))
      (:line (destructuring-bind (x y) numbers
               (with-points ((to x y)) (ffi:impeller-path-builder-line-to builder to))))
      (:quad (destructuring-bind (cx cy x y) numbers
               (with-points ((control cx cy) (to x y))
                 (ffi:impeller-path-builder-quadratic-curve-to builder control to))))
      (:cubic (destructuring-bind (c1x c1y c2x c2y x y) numbers
                (with-points ((control-1 c1x c1y) (control-2 c2x c2y) (to x y))
                  (ffi:impeller-path-builder-cubic-curve-to builder control-1 control-2 to))))
      (:arc (destructuring-bind (x y width height start sweep) numbers
              (add-arc builder x y width height start sweep)))
      (:close (ffi:impeller-path-builder-close builder)))))

(defun make-native-path (segments fill-rule)
  "SEGMENTS as an Impeller path, the caller's to release."
  (impeller:with-impeller-handles ((builder :path-builder (ffi:impeller-path-builder-new)))
    (dolist (segment segments)
      (add-segment builder segment))
    (checked-handle (ffi:impeller-path-builder-take-path-new
                     builder
                     (ecase fill-rule
                       (:nonzero ffi:+impeller-fill-type-non-zero+)
                       (:evenodd ffi:+impeller-fill-type-odd+)))
                    "ImpellerPathBuilderTakePathNew")))

(defun call-with-radii (radii function)
  "Call FUNCTION with Impeller's structure for RADII, which are clockwise from the top left."
  (with-foreign-structs ((native ffi:impeller-rounding-radii))
    (loop for radius in radii
          for corner in '(:top-left :top-right :bottom-right :bottom-left)
          for point = (cffi:foreign-slot-pointer
                       native '(:struct ffi:impeller-rounding-radii) corner)
          do (setf (cffi:foreign-slot-value point '(:struct ffi:impeller-point) :x) (single radius)
                   (cffi:foreign-slot-value point '(:struct ffi:impeller-point) :y) (single radius)))
    (funcall function native)))

;;; --- dashes ---

(defconstant +most-dashes+ 100000
  "The most dashes a line may have. Each is a line of its own to Impeller, which keeps the memory
they take; so many take about a third of a second.")

(defun line-length (dx dy)
  (sqrt (+ (* dx dx) (* dy dy))))

(defun check-dash-count (x0 y0 x1 y1 paint)
  "Signal IMPELLER-CANVAS-ERROR for a line that would be cut into more than +MOST-DASHES+."
  (let ((dashes (getf (cddr paint) :dashes)))
    (when dashes
      (let ((length (line-length (- x1 x0) (- y1 y0))))
        (when (> (* (/ length (reduce #'+ dashes)) (/ (length dashes) 2)) +most-dashes+)
          (error 'impeller-canvas-error
                 :message (format nil "A line of length ~A with the dashes ~S has more than ~D dashes."
                                  length dashes +most-dashes+)))))))

(defun dash-pieces (length dashes offset)
  "The drawn pieces ((from to) ...) of a line of LENGTH, for DASHES (on off ...) started OFFSET
into their pattern."
  (let ((position (- (mod offset (reduce #'+ dashes))))
        (pieces '()))
    (loop
      (loop for (on off) on dashes by #'cddr
            do (when (>= position length)
                 (return-from dash-pieces (nreverse pieces)))
               (let ((end (+ position on)))
                 (when (plusp end)
                   (push (list (max 0 position) (min length end)) pieces))
                 (setf position (+ end off)))))))

(defun emit-line (builder x0 y0 x1 y1 paint)
  (with-paint (native paint)
    (flet ((piece (x0 y0 x1 y1)
             (with-points ((from x0 y0) (to x1 y1))
               (ffi:impeller-display-list-builder-draw-line builder from to native))))
      (destructuring-bind (&key dashes (dash-offset 0) &allow-other-keys) (cddr paint)
        (let* ((dx (- x1 x0))
               (dy (- y1 y0))
               (length (line-length dx dy)))
          ;; a line of no length has only its caps, and nothing to dash
          (if (or (null dashes) (zerop length))
              (piece x0 y0 x1 y1)
              ;; Impeller's own dashed line has one dash, one gap and no offset
              (loop for (from to) in (dash-pieces length dashes dash-offset)
                    do (piece (+ x0 (* dx (/ from length))) (+ y0 (* dy (/ from length)))
                              (+ x0 (* dx (/ to length))) (+ y0 (* dy (/ to length)))))))))))

;;; --- operations ---

(defun emit-shape (builder shape paint)
  "Draw SHAPE, a rect, rounded-rect, oval or path operation (its own paint is not looked at),
with PAINT."
  (with-paint (native paint)
    (ecase (first shape)
      (:rect
       (destructuring-bind (x y width height &rest rest) (rest shape)
         (declare (ignore rest))
         (with-rect (rect x y width height)
           (ffi:impeller-display-list-builder-draw-rect builder rect native))))
      (:rounded-rect
       (destructuring-bind (x y width height radii &rest rest) (rest shape)
         (declare (ignore rest))
         (with-rect (rect x y width height)
           (call-with-radii radii
                            (lambda (radii)
                              (ffi:impeller-display-list-builder-draw-rounded-rect
                               builder rect radii native))))))
      (:oval
       (destructuring-bind (x y width height &rest rest) (rest shape)
         (declare (ignore rest))
         (with-rect (rect x y width height)
           (ffi:impeller-display-list-builder-draw-oval builder rect native))))
      (:path
       (destructuring-bind (segments fill-rule &rest rest) (rest shape)
         (declare (ignore rest))
         (impeller:with-impeller-handles ((path :path (make-native-path segments fill-rule)))
           (ffi:impeller-display-list-builder-draw-path builder path native)))))))

(defun emit-shadow (builder shape color blur dx dy)
  (ffi:impeller-display-list-builder-save builder)
  (ffi:impeller-display-list-builder-translate builder (single dx) (single dy))
  (emit-shape builder shape (canvas:make-fill-paint color :blur blur))
  (ffi:impeller-display-list-builder-restore builder))

(defun emit-image (renderer builder source x y width height source-rect)
  (let ((texture (if (typep source 'impeller-texture)
                     source
                     (texture-of-image renderer source))))
    (multiple-value-bind (handle rectangle) (sampled-texture renderer texture source-rect)
      (when handle
        (destructuring-bind (from-x from-y from-width from-height) rectangle
          (with-rect (from from-x from-y from-width from-height)
            (with-rect (to x y width height)
              (impeller:with-impeller-handles ((paint :paint (ffi:impeller-paint-new)))
                (ffi:impeller-display-list-builder-draw-texture-rect
                 builder handle from to ffi:+impeller-texture-sampling-linear+ paint)))))))))

(defun emit-text (renderer builder string x y style wrap-width)
  (unless (string= "" string)
    (call-with-text-paragraph
     renderer string style wrap-width
     (lambda (paragraph)
       (with-points ((point x y))
         (ffi:impeller-display-list-builder-draw-paragraph builder paragraph point))))))

(defun emit-transform (builder a b c d e f)
  ;; a 4 by 4 matrix, column by column
  (cffi:with-foreign-object (matrix '(:struct ffi:impeller-matrix))
    (loop for value in (list a b 0 0  c d 0 0  0 0 1 0  e f 0 1)
          for i from 0
          do (setf (cffi:mem-aref matrix :float i) (single value)))
    (ffi:impeller-display-list-builder-transform builder matrix)))

(defun emit-layer (builder opacity)
  (impeller:with-impeller-handles ((paint :paint (ffi:impeller-paint-new)))
    (with-foreign-structs ((color ffi:impeller-color))
      (fill-color color (list :rgba 255 255 255 opacity))
      (ffi:impeller-paint-set-color paint color))
    ;; Impeller wants bounds (NULL is a memory fault) and cuts the layer at them: everything
    (with-rect (everything -1e9 -1e9 2e9 2e9)
      (ffi:impeller-display-list-builder-save-layer builder everything paint
                                                    (cffi:null-pointer)))))

(defun emit-operation (renderer builder operation)
  "Append OPERATION, which RENDERER can draw, to BUILDER."
  (destructuring-bind (kind &rest parts) operation
    (ecase kind
      ((:rect :rounded-rect :oval :path)
       (emit-shape builder operation (first (last operation))))
      (:line (apply #'emit-line builder parts))
      (:text (apply #'emit-text renderer builder parts))
      (:image (apply #'emit-image renderer builder parts))
      (:shadow (apply #'emit-shadow builder parts))
      (:save (ffi:impeller-display-list-builder-save builder))
      (:restore (ffi:impeller-display-list-builder-restore builder))
      (:translate (destructuring-bind (dx dy) parts
                    (ffi:impeller-display-list-builder-translate builder (single dx) (single dy))))
      (:scale (destructuring-bind (sx sy) parts
                (ffi:impeller-display-list-builder-scale builder (single sx) (single sy))))
      (:rotate (ffi:impeller-display-list-builder-rotate builder (single (first parts))))
      (:transform (apply #'emit-transform builder parts))
      (:clip-rect (destructuring-bind (x y width height) parts
                    (with-rect (rect x y width height)
                      (ffi:impeller-display-list-builder-clip-rect
                       builder rect ffi:+impeller-clip-operation-intersect+))))
      (:clip-rounded-rect
       (destructuring-bind (x y width height radii) parts
         (with-rect (rect x y width height)
           (call-with-radii radii
                            (lambda (radii)
                              (ffi:impeller-display-list-builder-clip-rounded-rect
                               builder rect radii ffi:+impeller-clip-operation-intersect+))))))
      (:clip-path
       (destructuring-bind (segments fill-rule) parts
         (impeller:with-impeller-handles ((path :path (make-native-path segments fill-rule)))
           (ffi:impeller-display-list-builder-clip-path
            builder path ffi:+impeller-clip-operation-intersect+))))
      (:layer (emit-layer builder (first parts))))))
