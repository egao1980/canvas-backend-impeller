(in-package #:canvas-backend-impeller)

;;; Whose an object is and whether it still lives. Renderers, measurers, layouts and textures
;;; are OWNED; each function a caller can reach goes through WITH-ENTRY or RELEASE-ENTRY.

(defclass owned ()
  ((thread :initarg :thread :initform (bt:current-thread) :reader owner-thread)
   (released-p :initform nil :accessor released-p
               :documentation "NIL, :PARTLY from the start of a release to its end, then T."))
  (:documentation "Something with native parts: it belongs to one thread and is released once."))

(defun check-thread (object)
  "Signal IMPELLER-WRONG-THREAD on another thread than OBJECT's, with the restart CONTINUE."
  (let ((thread (bt:current-thread)))
    (unless (eq thread (owner-thread object))
      (cerror "Make the call on this thread anyway." 'impeller-wrong-thread
              :object object :owner (owner-thread object) :thread thread))))

(defun check-live (object)
  "Signal IMPELLER-OBJECT-RELEASED when OBJECT is released, or partly so."
  (when (released-p object)
    (error 'impeller-object-released :object object)))

(defmacro with-entry ((object) &body body)
  "Run BODY as an entry that uses OBJECT: float traps masked, in an autorelease pool on macOS,
the thread checked, then that OBJECT is not released."
  (let ((object-variable (gensym "OBJECT")))
    `(let ((,object-variable ,object))
       (impeller:with-impeller-float-traps
           (impeller:with-metal-autorelease-pool
               (check-thread ,object-variable)
             (check-live ,object-variable)
             ,@body)))))

(defgeneric free-parts (object)
  (:documentation "Free what OBJECT holds. A second call after an interrupted one frees the
rest: each native handle is taken out of OBJECT before it is freed, and an owned part leaves
OBJECT's tables only once it is released."))

(defmacro free-handle (place release)
  "Give the native handle in PLACE to the function RELEASE, the first time: PLACE is NIL then."
  (let ((handle (gensym "HANDLE")))
    `(let ((,handle ,place))
       (when ,handle
         (setf ,place nil)
         (funcall ,release ,handle)))))

(defun drop-oldest-entry (cache release)
  "Take the entry used the longest ago out of CACHE, a hash table of key -> (native handle . when
last used), and give its handle to the function RELEASE."
  (let ((oldest-key nil)
        (oldest nil))
    (loop for key being the hash-keys of cache using (hash-value entry)
          do (when (or (null oldest) (< (cdr entry) (cdr oldest)))
               (setf oldest-key key
                     oldest entry)))
    (remhash oldest-key cache)
    (funcall release (car oldest))))

(defun release-owned (object)
  "Free OBJECT's parts unless that is done. -> true, then NIL. The thread is not checked: this
is also how an owner releases its parts, after the one check of its own entry."
  (unless (eq t (released-p object))
    (setf (released-p object) :partly)
    (free-parts object)
    (setf (released-p object) t)))

(defun release-entry (object)
  "The release of OBJECT a caller can reach: float traps masked, the thread checked once."
  (impeller:with-impeller-float-traps
      (impeller:with-metal-autorelease-pool
          (check-thread object)
        (release-owned object))))
