(in-package #:canvas-backend-impeller/tests)

;;; Helpers of the contract tests (slice UI2). Public API only: of this system, of
;;; canvas-protocol, cl-stack-impeller (its generated .ffi package is public), cl-stack-sdl3
;;; and image-protocol.
;;;
;;; One thread: a window, its GL context, the Impeller context, the renderer, every drawing
;;; and every read-back happen inside one call of CALL-WITH-RENDERER, on the thread that runs
;;; the test. Everything of Impeller is released before the GL context goes
;;; (cl-stack-impeller#2).

(defvar *sink* nil
  "Where a test stores a value it does not use, so that the call cannot be dropped.")

;;; --- a hidden window with an OpenGL ES 3.0 context ---

(defun resolve (name)
  "The resolver given to the renderer: the GL function NAME of the current context."
  (sdl:sdl-gl-get-proc-address name))

(defun metal-p ()
  "Whether the tests draw with Metal: on macOS, which has no OpenGL ES."
  (uiop:os-macosx-p))

(defun graphics ()
  "What the renderer is given: the resolver, or :METAL."
  (if (metal-p) :metal #'resolve))

(defmacro deftest-gl (name &body body)
  "DEFTEST of a case about OpenGL ES itself."
  `(deftest ,name
     (if (metal-p)
         (skip "macOS has no OpenGL ES")
         (progn ,@body))))

(defun call-with-gl-window (function)
  "Call FUNCTION with a hidden SDL window whose OpenGL ES 3.0 context is current on this
thread, float traps masked. The context, the window and SDL go on every way out, in that
order. A window or a context that cannot be made is an error: never a skip."
  (impeller:call-with-impeller-float-traps
   (lambda ()
     (sdl3:call-with-sdl3-float-traps
      (lambda ()
        (sdl3:open-sdl3 :subsystems '(:video :events))
        (unwind-protect
             (progn
               ;; As a host on Linux does it: EGL under X11 too, where SDL would take GLX.
               (when (uiop:os-unix-p) (sdl:sdl-set-hint "SDL_VIDEO_FORCE_EGL" "1"))
               (sdl:sdl-gl-reset-attributes)
               (unless (and (sdl:sdl-gl-set-attribute sdl:+sdl-gl-context-profile-mask+
                                                      sdl:+sdl-gl-context-profile-es+)
                            (sdl:sdl-gl-set-attribute sdl:+sdl-gl-context-major-version+ 3)
                            (sdl:sdl-gl-set-attribute sdl:+sdl-gl-context-minor-version+ 0)
                            (sdl:sdl-gl-set-attribute sdl:+sdl-gl-stencil-size+ 8))
                 (error "SDL_GL_SetAttribute: ~A" (sdl:sdl-get-error)))
               (let ((window (sdl:sdl-create-window
                              "canvas-backend-impeller test" 64 64
                              (logior sdl:+sdl-window-hidden+ sdl:+sdl-window-opengl+))))
                 (when (cffi:null-pointer-p window)
                   (error "SDL_CreateWindow: ~A" (sdl:sdl-get-error)))
                 (unwind-protect
                      (let ((context (sdl:sdl-gl-create-context window)))
                        (when (cffi:null-pointer-p context)
                          (error "SDL_GL_CreateContext (OpenGL ES 3.0): ~A" (sdl:sdl-get-error)))
                        (unwind-protect
                             (progn
                               (unless (sdl:sdl-gl-make-current window context)
                                 (error "SDL_GL_MakeCurrent: ~A" (sdl:sdl-get-error)))
                               (funcall function))
                          (sdl:sdl-gl-destroy-context context)))
                   (sdl:sdl-destroy-window window))))
          (sdl3:close-sdl3)))))))

(defun call-with-graphics (function)
  "Call FUNCTION where (GRAPHICS) can draw: Metal needs no window."
  (if (metal-p)
      (impeller:call-with-impeller-float-traps function)
      (call-with-gl-window function)))

(defun call-with-impeller-context (function)
  "Call FUNCTION with an Impeller context: Metal's, or one on a hidden window's GL context.
The Impeller context is released, and the framebuffers it leaves deleted, before the GL
context goes."
  (call-with-graphics
   (lambda ()
     (impeller:with-impeller-context (context (graphics))
       (funcall function context)))))

(defun call-with-renderer (function &rest options)
  "Call FUNCTION with a renderer made with OPTIONS, released on every way out, before its
Impeller context."
  (call-with-impeller-context
   (lambda (context)
     (let ((renderer (apply #'backend:make-impeller-renderer context (graphics) options)))
       (unwind-protect (funcall function renderer)
         (backend:release-impeller-renderer renderer))))))

(defmacro with-renderer ((renderer &rest options) &body body)
  `(call-with-renderer (lambda (,renderer) ,@body) ,@options))

;;; --- GL of the tests' own: counting live objects without asking the system ---

(defun gl-live-names (predicate &optional (limit 4096))
  "How many of the names 1 to LIMIT the GL predicate (\"glIsFramebuffer\", \"glIsTexture\")
calls alive in the current context. NIL with Metal, which has no names to ask for."
  (unless (metal-p)
    (let ((address (resolve predicate)))
      (when (cffi:null-pointer-p address)
        (error "the GL context has no ~A" predicate))
      (loop for name from 1 to limit
            count (plusp (cffi:foreign-funcall-pointer address () :uint name :uint8))))))

;;; --- colours and draw lists ---

(defun rgb (red green blue &optional (alpha 1))
  (canvas:make-draw-color red green blue alpha))

(defparameter *white* (rgb 255 255 255))
(defparameter *black* (rgb 0 0 0))
(defparameter *rust* (rgb 200 40 20))
(defparameter *azure* (rgb 20 120 200))

(defun on-white (width height &rest operations)
  "A draw list: an opaque white picture of WIDTH by HEIGHT, then OPERATIONS."
  (canvas:make-draw-list (canvas:draw-rect 0 0 width height *white*) operations))

;;; --- pixels: (aref pixels row column channel), row 0 the top ---

(defun pixel (pixels x y)
  "The red, green, blue and alpha of the pixel in column X of row Y, as a list."
  (loop for channel below 4 collect (aref pixels y x channel)))

(defun pixel-function (pixels)
  "PIXELS as canvas-protocol's judge takes them: a function of x and y -> four values."
  (lambda (x y)
    (values (aref pixels y x 0) (aref pixels y x 1) (aref pixels y x 2) (aref pixels y x 3))))

(defun accepted-p (pixels probe)
  "Whether canvas-protocol's judge accepts PROBE on PIXELS. The judge and exact equality
are the only two ways a test of this system decides a pixel."
  (values (canvas:judge-draw-probe probe (pixel-function pixels))))

(defun color-triple (color)
  (destructuring-bind (red green blue alpha) (rest color)
    (declare (ignore alpha))
    (list red green blue)))

(defun solid-p (pixels x y color)
  (accepted-p pixels (list :rule :solid :at (list x y) :color (color-triple color))))

(defun mix-p (pixels x y from to amount)
  (accepted-p pixels (list :rule :mix :at (list x y) :from (color-triple from)
                           :to (color-triple to) :amount amount)))

(defun ink-p (pixels expect x y width height &optional (background *white*))
  "EXPECT is :SOME or :NONE: ink that differs from BACKGROUND in the box."
  (accepted-p pixels (list :rule :ink :rect (list x y width height)
                           :background (color-triple background) :expect expect)))

(defun pixels-of (renderer draw-list width height &rest keys)
  (apply #'backend:render-draw-list-pixels renderer draw-list width height keys))

(defparameter *dithered-pictures* '(:linear-gradient :linear-gradient-ends :radial-gradient)
  "The conformance cases the judge sees through MEAN-OF-ROWS when Metal draws them.")

(defun conformance-case (renderer name)
  "canvas-protocol's draw case NAME, laid out with RENDERER's measurer."
  (find name (canvas:draw-conformance-cases :measurer (canvas:renderer-measurer renderer)
                                            :image #'description-image)
        :key (lambda (case) (getf case :name))))

(defun mean-of-rows (pixels)
  "As PIXEL-FUNCTION, but each value is the mean of 4 rows, from y down, in the column x, to the
nearest integer. Impeller's Metal shaders dither a gradient by up to 2 of 255 in a pattern that
repeats every 4 rows; its mean in a column is within 1/2 of 0."
  (lambda (x y)
    (flet ((mean (channel)
             (round (loop for row from y below (+ y 4) sum (aref pixels row x channel)) 4)))
      (values (mean 0) (mean 1) (mean 2) (mean 3)))))

(defun render-for-judge (renderer)
  "What RUN-DRAW-CONFORMANCE is given: draw list, width, height -> a pixel function. The pixels
as they are, but for *DITHERED-PICTURES* on Metal: those through MEAN-OF-ROWS."
  (let ((dithered (when (metal-p)
                    (loop for name in *dithered-pictures*
                          collect (getf (conformance-case renderer name) :draw-list)))))
    (lambda (draw-list width height)
      (funcall (if (member draw-list dithered :test #'equal) #'mean-of-rows #'pixel-function)
               (pixels-of renderer draw-list width height)))))

;;; --- images ---

(defun make-rgba-image (width height pixels)
  "An image-protocol image of WIDTH by HEIGHT from PIXELS, a list of (r g b a), rows from
the top, straight alpha."
  (let ((octets (make-array (* width height 4) :element-type '(unsigned-byte 8))))
    (loop for (red green blue alpha) in pixels
          for i from 0 by 4
          do (setf (aref octets i) red (aref octets (+ i 1)) green
                   (aref octets (+ i 2)) blue (aref octets (+ i 3)) alpha))
    (image:make-image :width width :height height :format :rgba :pixels octets)))

(defun description-image (description)
  "The :IMAGE function of the conformance cases: (:width w :height h :pixels (...)) -> an image."
  (make-rgba-image (getf description :width) (getf description :height) (getf description :pixels)))

;;; --- conditions ---

(defun condition-of (thunk)
  "The error THUNK signals, or NIL when it returns."
  (handler-case (progn (setf *sink* (funcall thunk)) nil)
    (error (condition) condition)))

(defun in-other-thread (thunk)
  "Call THUNK on a new thread and wait for it. -> its value, or the error it signalled."
  (bt:join-thread
   (bt:make-thread (lambda ()
                     (handler-case (funcall thunk)
                       (error (condition) condition)))
                   :name "canvas-backend-impeller test, second thread")))
