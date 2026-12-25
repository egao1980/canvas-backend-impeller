(in-package #:canvas-backend-impeller)

;;; STUBS of the contract (slice UI2): every export exists, so the test system loads and
;;; each symbol resolves; every function and method signals "not implemented", so each
;;; case fails on that error and on nothing else. Nothing here calls Impeller. The
;;; implementation replaces this file; the contract is the section
;;; "UI2 contract (canvas-backend-impeller 0.1.0)" of cl-stack's docs/capabilities/ui.md
;;; and tests/.

(defun not-implemented (name)
  "What every stub does."
  (error "canvas-backend-impeller: ~S is not implemented (the contract's stub)." name))

(defvar *generic-font-families*
  '(("sans-serif") ("system-ui") ("ui-sans-serif")
    ("serif" "Times New Roman" "Georgia")
    ("ui-serif" "Times New Roman" "Georgia")
    ("monospace" "Consolas" "Cascadia Mono" "Courier New")
    ("ui-monospace" "Consolas" "Cascadia Mono" "Courier New"))
  "Generic family name -> the families tried for it, in order; none: Impeller's default font.")

;;; the measurer

(defclass impeller-measurer (canvas:text-measurer) ())

(defclass impeller-layout (canvas:text-layout) ())

(defun make-impeller-measurer ()
  (not-implemented 'make-impeller-measurer))

(defun release-impeller-measurer (measurer)
  (declare (ignore measurer))
  (not-implemented 'release-impeller-measurer))

(defmacro with-impeller-measurer ((variable) &body body)
  `(let ((,variable (make-impeller-measurer)))
     (unwind-protect (progn ,@body)
       (release-impeller-measurer ,variable))))

(defun impeller-measurer-layout-count (measurer)
  (declare (ignore measurer))
  (not-implemented 'impeller-measurer-layout-count))

(defmethod canvas:layout-text ((measurer impeller-measurer) string style width)
  (declare (ignore string style width))
  (not-implemented 'canvas:layout-text))

(defmethod canvas:text-layout-width ((layout impeller-layout))
  (not-implemented 'canvas:text-layout-width))

(defmethod canvas:text-layout-height ((layout impeller-layout))
  (not-implemented 'canvas:text-layout-height))

(defmethod canvas:text-layout-baseline ((layout impeller-layout))
  (not-implemented 'canvas:text-layout-baseline))

(defmethod canvas:text-layout-lines ((layout impeller-layout))
  (not-implemented 'canvas:text-layout-lines))

(defmethod canvas:text-index-box ((layout impeller-layout) index)
  (declare (ignore index))
  (not-implemented 'canvas:text-index-box))

(defmethod canvas:text-index-at ((layout impeller-layout) x y)
  (declare (ignore x y))
  (not-implemented 'canvas:text-index-at))

(defmethod canvas:text-word-range ((layout impeller-layout) index)
  (declare (ignore index))
  (not-implemented 'canvas:text-word-range))

;;; the renderer

(defclass impeller-renderer (canvas:draw-renderer)
  ())

(defclass impeller-texture () ())

(defun make-impeller-renderer (context resolver &key (paragraph-cache-size 256))
  (declare (ignore context resolver paragraph-cache-size))
  (not-implemented 'make-impeller-renderer))

(defun release-impeller-renderer (renderer)
  (declare (ignore renderer))
  (not-implemented 'release-impeller-renderer))

(defmacro with-impeller-renderer ((variable context resolver &rest options) &body body)
  `(let ((,variable (make-impeller-renderer ,context ,resolver ,@options)))
     (unwind-protect (progn ,@body)
       (release-impeller-renderer ,variable))))

(defun impeller-renderer-context (renderer)
  (declare (ignore renderer))
  (not-implemented 'impeller-renderer-context))

(defun impeller-renderer-resources (renderer)
  (declare (ignore renderer))
  (not-implemented 'impeller-renderer-resources))

(defmethod canvas:renderer-measurer ((renderer impeller-renderer))
  (not-implemented 'canvas:renderer-measurer))

(defmethod canvas:render-draw-list ((renderer impeller-renderer) draw-list target
                                    &key (scale 1) width height &allow-other-keys)
  (declare (ignore draw-list target scale width height))
  (not-implemented 'canvas:render-draw-list))

(defun draw-list-display-list (renderer draw-list &key (scale 1))
  (declare (ignore renderer draw-list scale))
  (not-implemented 'draw-list-display-list))

(defun render-draw-list-pixels (renderer draw-list width height &key (scale 1))
  (declare (ignore renderer draw-list width height scale))
  (not-implemented 'render-draw-list-pixels))

(defun render-draw-list-image (renderer draw-list width height &key (scale 1))
  (declare (ignore renderer draw-list width height scale))
  (not-implemented 'render-draw-list-image))

(defun image-texture (renderer image)
  (declare (ignore renderer image))
  (not-implemented 'image-texture))

(defun adopt-texture (renderer handle width height)
  (declare (ignore renderer handle width height))
  (not-implemented 'adopt-texture))

(defun release-impeller-texture (texture)
  (declare (ignore texture))
  (not-implemented 'release-impeller-texture))

(defun impeller-texture-width (texture)
  (declare (ignore texture))
  (not-implemented 'impeller-texture-width))

(defun impeller-texture-height (texture)
  (declare (ignore texture))
  (not-implemented 'impeller-texture-height))

(defun impeller-texture-handle (texture)
  (declare (ignore texture))
  (not-implemented 'impeller-texture-handle))
