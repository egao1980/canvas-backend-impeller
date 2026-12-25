(in-package #:canvas-backend-impeller/tests)

;;; --- text ---

(defun text (&rest parts)
  "One string from PARTS: strings, characters and code points."
  (with-output-to-string (out)
    (dolist (part parts)
      (etypecase part
        (string (write-string part out))
        (character (write-char part out))
        (integer (write-char (code-char part) out))))))

(defun style (&rest keys)
  (apply #'canvas:make-text-style keys))

(defun width-of (measurer string style &optional wrap-width)
  (canvas:with-text-layout (layout measurer string style wrap-width)
    (canvas:text-layout-width layout)))

(defun box-of (layout index)
  "The box of INDEX as a list (x y width height)."
  (values (canvas:text-index-box layout index)))

(defun near-p (a b)
  "Whether two lengths of a layout are the same length: within a hundredth of a unit.
For lengths only; a pixel is judged by canvas-protocol's judge or by equality."
  (< (abs (- a b)) 1/100))

(defun line-values (layout key)
  (mapcar (lambda (line) (getf line key)) (canvas:text-layout-lines layout)))

(defparameter *family-emoji* (text #x1F468 #x200D #x1F469 #x200D #x1F467)
  "Man, ZWJ, woman, ZWJ, girl: five characters, eight UTF-16 units, one cluster.")

(defparameter *arabic* (text #x645 #x631 #x62D #x628 #x627)
  "Five Arabic letters, one word, right to left.")

(defun white-space-p (character)
  (and (member character '(#\Space #\Newline #\Tab #\Return)) t))

;;; --- where drawn text is: the measurer's boxes as whole pixels ---
;;;
;;; The ink rule of the brief: text drawn at a whole point, at scale 1, puts its ink
;;; inside its layout's box rounded outward to whole pixels and grown by one pixel (the
;;; antialiasing of an edge). No other margin is used anywhere.

(defun pixel-box (x y box)
  "BOX (x y width height) of a layout drawn at the whole point (X, Y), as whole pixels
rounded outward: (left top width height)."
  (destructuring-bind (bx by bw bh) box
    (let ((left (floor (+ x bx))) (top (floor (+ y by))))
      (list left top (- (ceiling (+ x bx bw)) left) (- (ceiling (+ y by bh)) top)))))

(defun cluster-pixel-box (layout index x y)
  "The pixels of the cluster of INDEX when LAYOUT is drawn at (X, Y)."
  (pixel-box x y (box-of layout index)))

(defun layout-pixel-box (layout x y)
  "The pixels of the whole LAYOUT drawn at (X, Y), grown by the one pixel of the ink rule."
  (destructuring-bind (left top width height)
      (pixel-box x y (list (reduce #'min (line-values layout :x))
                           0
                           (- (reduce #'max (mapcar #'+ (line-values layout :x)
                                                    (line-values layout :width)))
                              (reduce #'min (line-values layout :x)))
                           (canvas:text-layout-height layout)))
    (list (- left 1) (- top 1) (+ width 2) (+ height 2))))

(defun no-ink-outside-p (pixels box)
  "Whether the picture PIXELS (on white) has no ink outside BOX (left top width height)."
  (destructuring-bind (rows columns channels) (array-dimensions pixels)
    (declare (ignore channels))
    (destructuring-bind (left top width height) box
      (let ((left (max 0 left)) (top (max 0 top))
            (right (min columns (+ left width))) (bottom (min rows (+ top height))))
        (flet ((clean-p (x y w h)
                 (or (<= w 0) (<= h 0) (ink-p pixels :none x y w h))))
          (and (clean-p 0 0 columns top)
               (clean-p 0 bottom columns (- rows bottom))
               (clean-p 0 top left (- bottom top))
               (clean-p right top (- columns right) (- bottom top))))))))

;;; --- Impeller objects of the tests' own, through cl-stack-impeller's public interface ---

(defun make-raw-texture (context width height pixels)
  "An Impeller texture made here from PIXELS, a list of (r g b a) as Impeller takes them
(premultiplied), rows from the top. The caller owns the handle."
  (let ((count (* width height 4)))
    (cffi:with-foreign-objects ((descriptor '(:struct ffi:impeller-texture-descriptor))
                                (mapping '(:struct ffi:impeller-mapping))
                                (octets :uint8 count))
      (loop for texel in pixels
            for i from 0 by 4
            do (loop for value in texel
                     for channel from 0
                     do (setf (cffi:mem-aref octets :uint8 (+ i channel)) value)))
      (let ((size (cffi:foreign-slot-pointer
                   descriptor '(:struct ffi:impeller-texture-descriptor) :size)))
        (setf (cffi:foreign-slot-value descriptor '(:struct ffi:impeller-texture-descriptor)
                                       :pixel-format)
              ffi:+impeller-pixel-format-rgba8888+
              (cffi:foreign-slot-value size '(:struct ffi:impeller-i-size) :width) width
              (cffi:foreign-slot-value size '(:struct ffi:impeller-i-size) :height) height
              (cffi:foreign-slot-value descriptor '(:struct ffi:impeller-texture-descriptor)
                                       :mip-count)
              1
              (cffi:foreign-slot-value mapping '(:struct ffi:impeller-mapping) :data) octets
              (cffi:foreign-slot-value mapping '(:struct ffi:impeller-mapping) :length) count
              (cffi:foreign-slot-value mapping '(:struct ffi:impeller-mapping) :on-release)
              (cffi:null-pointer)))
      (let ((texture (ffi:impeller-texture-create-with-contents-new
                      context descriptor mapping (cffi:null-pointer))))
        (when (cffi:null-pointer-p texture)
          (error "ImpellerTextureCreateWithContentsNew answered NULL"))
        texture))))

(defun draw-display-list (context display-list width height)
  "Draw DISPLAY-LIST into a framebuffer of the test's own -> its pixels, row 0 the top."
  (let ((framebuffer (impeller:make-framebuffer #'resolve width height)))
    (unwind-protect
         (cffi:with-foreign-object (size '(:struct ffi:impeller-i-size))
           (setf (cffi:foreign-slot-value size '(:struct ffi:impeller-i-size) :width) width
                 (cffi:foreign-slot-value size '(:struct ffi:impeller-i-size) :height) height)
           (impeller:bind-framebuffer framebuffer)
           (impeller:with-impeller-handles
               ((surface :surface (ffi:impeller-surface-create-wrapped-fbo-new
                                   context (impeller:framebuffer-name framebuffer)
                                   ffi:+impeller-pixel-format-rgba8888+ size)))
             (unless (ffi:impeller-surface-draw-display-list surface display-list)
               (error "ImpellerSurfaceDrawDisplayList answered false")))
           (impeller:read-framebuffer framebuffer))
      (impeller:destroy-framebuffer framebuffer))))

(defun call-with-builder (width height function)
  "Call FUNCTION with a display-list builder of WIDTH by HEIGHT, released afterwards."
  (cffi:with-foreign-object (cull '(:struct ffi:impeller-rect))
    (setf (cffi:foreign-slot-value cull '(:struct ffi:impeller-rect) :x) 0f0
          (cffi:foreign-slot-value cull '(:struct ffi:impeller-rect) :y) 0f0
          (cffi:foreign-slot-value cull '(:struct ffi:impeller-rect) :width)
          (coerce width 'single-float)
          (cffi:foreign-slot-value cull '(:struct ffi:impeller-rect) :height)
          (coerce height 'single-float))
    (impeller:with-impeller-handles
        ((builder :display-list-builder (ffi:impeller-display-list-builder-new cull)))
      (funcall function builder))))

(defun count-pixels (pixels color &optional (x 0) (y 0) width height)
  "How many pixels of the box are exactly COLOR, opaque. The box defaults to the picture."
  (destructuring-bind (rows columns channels) (array-dimensions pixels)
    (declare (ignore channels))
    (let ((want (append (color-triple color) '(255))))
      (loop for row from (max 0 y) below (min rows (+ y (or height rows)))
            sum (loop for column from (max 0 x) below (min columns (+ x (or width columns)))
                      count (equal (pixel pixels column row) want))))))
