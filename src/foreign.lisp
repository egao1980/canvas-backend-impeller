(in-package #:canvas-backend-impeller)

;;; Impeller's structures from Lisp numbers.

(declaim (inline single))
(defun single (number)
  (coerce number 'single-float))

(defmacro with-foreign-structs ((&rest bindings) &body body)
  "Run BODY with each variable bound to a foreign structure. A binding is
(VARIABLE STRUCTURE &rest slots and values)."
  `(cffi:with-foreign-objects ,(loop for (variable structure) in bindings
                                     collect `(,variable '(:struct ,structure)))
     ,@(loop for (variable structure . slots) in bindings
             append (loop for (slot value) on slots by #'cddr
                          collect `(setf (cffi:foreign-slot-value ,variable '(:struct ,structure)
                                                                  ,slot)
                                         ,value)))
     ,@body))

(defmacro with-rect ((variable x y width height) &body body)
  `(with-foreign-structs ((,variable ffi:impeller-rect
                                     :x (single ,x) :y (single ,y)
                                     :width (single ,width) :height (single ,height)))
     ,@body))

(defmacro with-points ((&rest bindings) &body body)
  "A binding is (VARIABLE x y)."
  `(with-foreign-structs ,(loop for (variable x y) in bindings
                                collect `(,variable ffi:impeller-point
                                                    :x (single ,x) :y (single ,y)))
     ,@body))

(defun fill-color (pointer color)
  "Write the draw colour COLOR, (:rgba r g b a), to the Impeller colour at POINTER."
  (destructuring-bind (red green blue alpha) (rest color)
    (loop for (slot value) in `((:red ,(/ red 255)) (:green ,(/ green 255))
                                (:blue ,(/ blue 255)) (:alpha ,alpha))
          do (setf (cffi:foreign-slot-value pointer '(:struct ffi:impeller-color) slot)
                   (single value))))
  (setf (cffi:foreign-slot-value pointer '(:struct ffi:impeller-color) :color-space)
        ffi:+impeller-color-space-srgb+))

(deftype native-handle ()
  "A foreign pointer that is not NULL: Impeller takes a NULL handle and faults on it."
  '(and cffi:foreign-pointer (not (satisfies cffi:null-pointer-p))))

(defun checked-handle (handle function)
  "HANDLE, for the caller to release; IMPELLER-CALL-ERROR naming FUNCTION when it is NULL."
  (if (cffi:null-pointer-p handle)
      (error 'impeller:impeller-call-error :function function)
      handle))
