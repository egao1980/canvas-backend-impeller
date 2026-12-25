(in-package #:canvas-backend-impeller)

;;; The conditions of this system. They are canvas-protocol's errors, so a program that
;;; knows canvas-protocol alone handles them; a failed native call stays what the binding
;;; signals (IMPELLER:IMPELLER-CALL-ERROR). An operation that cannot be drawn is
;;; canvas-protocol's UNSUPPORTED-DRAW-OPERATION, through CANVAS:RENDER-UNSUPPORTED.

(define-condition impeller-canvas-error (canvas:canvas-error)
  ()
  (:documentation "Base of the errors canvas-backend-impeller signals itself. Signalled as it is
for a line that its dashes would cut into too many pieces."))

(define-condition impeller-object-released (impeller-canvas-error)
  ((object :initarg :object :reader impeller-object-released-object))
  (:report (lambda (condition stream)
             (format stream "~S is released and cannot be used."
                     (impeller-object-released-object condition))))
  (:documentation "A renderer, measurer, layout or texture was used after its release."))

(define-condition impeller-wrong-thread (impeller-canvas-error)
  ((object :initarg :object :reader impeller-wrong-thread-object)
   (owner :initarg :owner :reader impeller-wrong-thread-owner)
   (thread :initarg :thread :reader impeller-wrong-thread-thread))
  (:report (lambda (condition stream)
             (format stream "~S belongs to the thread ~S and was called on ~S."
                     (impeller-wrong-thread-object condition)
                     (impeller-wrong-thread-owner condition)
                     (impeller-wrong-thread-thread condition))))
  (:documentation "An entry of this system was called on another thread than the one that
made the object. Restart CONTINUE: make the call on this thread anyway."))

;;; A condition's :READER takes no documentation of its own.
(setf (documentation 'impeller-object-released-object 'function)
      "The renderer, measurer, layout or texture that was used after its release."
      (documentation 'impeller-wrong-thread-object 'function)
      "The object the entry was called with."
      (documentation 'impeller-wrong-thread-owner 'function)
      "The thread that made the object."
      (documentation 'impeller-wrong-thread-thread 'function)
      "The thread the call was made on.")
