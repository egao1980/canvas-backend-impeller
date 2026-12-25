(in-package #:canvas-backend-impeller)

;;; Whose an object is and whether it still lives. Renderers, measurers, layouts and textures
;;; are OWNED; each function a caller can reach begins with WITH-ENTRY or WITH-RELEASE.

(defclass owned ()
  ((thread :initarg :thread :initform (bt:current-thread) :reader owner-thread)
   (released-p :initform nil :accessor released-p))
  (:documentation "Something with native parts: it belongs to one thread and is released once."))

(defun check-thread (object)
  "Signal IMPELLER-WRONG-THREAD on another thread than OBJECT's, with the restart CONTINUE."
  (let ((thread (bt:current-thread)))
    (unless (eq thread (owner-thread object))
      (cerror "Make the call on this thread anyway." 'impeller-wrong-thread
              :object object :owner (owner-thread object) :thread thread))))

(defun check-live (object)
  "Signal IMPELLER-OBJECT-RELEASED when OBJECT is released."
  (when (released-p object)
    (error 'impeller-object-released :object object)))

(defmacro with-entry ((object) &body body)
  "Run BODY as an entry that uses OBJECT: float traps masked, the thread checked, then that
OBJECT is not released."
  (let ((object-variable (gensym "OBJECT")))
    `(let ((,object-variable ,object))
       (impeller:with-impeller-float-traps
         (check-thread ,object-variable)
         (check-live ,object-variable)
         ,@body))))

(defmacro with-release ((object) &body body)
  "Run BODY, which frees what OBJECT holds, the first time only. -> true, then NIL. OBJECT
counts as released before BODY runs."
  (let ((object-variable (gensym "OBJECT")))
    `(let ((,object-variable ,object))
       (impeller:with-impeller-float-traps
         (check-thread ,object-variable)
         (unless (released-p ,object-variable)
           (setf (released-p ,object-variable) t)
           ,@body
           t)))))
