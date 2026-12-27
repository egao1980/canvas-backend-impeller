(defpackage #:canvas-backend-impeller
  (:use #:cl)
  (:local-nicknames (#:canvas #:canvas-protocol)
                    (#:impeller #:cl-stack-impeller)
                    (#:ffi #:cl-stack-impeller.ffi)
                    (#:image #:image-protocol)
                    (#:bt #:bordeaux-threads))
  (:documentation "canvas-protocol draw lists drawn with Impeller: a renderer (display lists, pixels read back), a text measurer on Impeller paragraphs, images as textures. No window: the caller makes an OpenGL ES context current and gives a resolver, or draws with Metal. Contract: cl-stack docs/capabilities/ui.md, 'UI2 contract'.")
  (:export
   ;; conditions
   #:impeller-canvas-error
   #:impeller-object-released
   #:impeller-object-released-object
   #:impeller-wrong-thread
   #:impeller-wrong-thread-object
   #:impeller-wrong-thread-owner
   #:impeller-wrong-thread-thread
   ;; the renderer
   #:impeller-renderer
   #:make-impeller-renderer
   #:release-impeller-renderer
   #:with-impeller-renderer
   #:impeller-renderer-context
   #:impeller-renderer-resources
   #:draw-list-display-list
   #:render-draw-list-pixels
   #:render-draw-list-image
   #:metal-layer
   #:metal-layer-pointer
   ;; images as textures
   #:impeller-texture
   #:impeller-texture-width
   #:impeller-texture-height
   #:impeller-texture-handle
   #:image-texture
   #:adopt-texture
   #:release-impeller-texture
   ;; the measurer
   #:impeller-measurer
   #:make-impeller-measurer
   #:release-impeller-measurer
   #:with-impeller-measurer
   #:impeller-measurer-layout-count
   #:impeller-layout
   #:*generic-font-families*))

(in-package #:canvas-backend-impeller)
