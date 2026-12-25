(defpackage #:canvas-backend-impeller/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:backend #:canvas-backend-impeller)
                    (#:canvas #:canvas-protocol)
                    (#:impeller #:cl-stack-impeller)
                    (#:ffi #:cl-stack-impeller.ffi)
                    (#:sdl3 #:cl-stack-sdl3)
                    (#:sdl #:cl-stack-sdl3.ffi)
                    (#:image #:image-protocol)
                    (#:bt #:bordeaux-threads)))

(in-package #:canvas-backend-impeller/tests)
