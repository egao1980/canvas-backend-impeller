(in-package #:canvas-backend-impeller/tests)

;;; Images and textures (brief: Images).

(defparameter *six-texels*
  '((255 0 0 255) (0 255 0 255) (0 0 255 255)
    (10 20 30 255) (200 100 50 255) (1 2 3 255))
  "A 3 by 2 image, every texel different.")

(defun texture-count (renderer)
  (getf (backend:impeller-renderer-resources renderer) :textures))

(deftest an-image-texel-for-pixel
  (with-renderer (renderer)
    (let* ((image (make-rgba-image 3 2 *six-texels*))
           (pixels (pixels-of renderer (on-white 16 16 (canvas:draw-image image 4 5 3 2)) 16 16)))
      (ok (equal (list (list *white-pixel* '(255 0 0 255) '(0 255 0 255) '(0 0 255 255)
                             *white-pixel*)
                       (list *white-pixel* '(10 20 30 255) '(200 100 50 255) '(1 2 3 255)
                             *white-pixel*))
                 (loop for y from 5 to 6
                       collect (loop for x from 3 to 7 collect (pixel pixels x y))))
          "each texel is its pixel, rows from the top, nothing beside them")
      (ok (equal *white-pixel* (pixel pixels 5 4)))
      (ok (equal *white-pixel* (pixel pixels 5 7))))))

(deftest an-image-through-the-picture-and-back
  (with-renderer (renderer)
    (let* ((image (make-rgba-image 3 2 *six-texels*))
           (back (backend:render-draw-list-image
                  renderer (canvas:make-draw-list (canvas:draw-image image 0 0 3 2)) 3 2)))
      (ok (typep back 'image:image))
      (ok (and (typep back 'image:image)
               (equalp (image:image-pixels image) (image:image-pixels back)))
          "drawn at its own size and read back, an opaque image is itself"))))

(deftest image-pixels-are-straight-alpha
  ;; Impeller takes premultiplied texels; an image-protocol image has straight alpha.
  ;; Green 128 at alpha 51 over white is a fifth of the way from white to (0 128 0); sent
  ;; as it is, it would add the whole 128 and more.
  (with-renderer (renderer)
    (let* ((texel '(0 128 0 51))
           (image (make-rgba-image 2 2 (list texel texel texel texel)))
           (pixels (pixels-of renderer (on-white 16 16 (canvas:draw-image image 4 4 8 8)) 16 16)))
      (ok (mix-p pixels 8 8 *white* (rgb 0 128 0) 1/5))
      (ok (mix-p pixels 5 10 *white* (rgb 0 128 0) 1/5))
      (ok (solid-p pixels 2 2 *white*)))
    (let* ((texel '(255 0 0 51))
           (image (make-rgba-image 1 1 (list texel)))
           (pixels (pixels-of renderer (canvas:make-draw-list (canvas:draw-image image 0 0 4 4))
                              4 4)))
      (ok (equal '(51 0 0 51) (pixel pixels 2 2))
          "on nothing, the framebuffer holds the premultiplied texel"))))

(deftest an-image-has-one-texture
  (with-renderer (renderer)
    (let ((image (make-rgba-image 3 2 *six-texels*))
          (other (make-rgba-image 3 2 *six-texels*)))
      (ok (eql 0 (texture-count renderer)))
      (let ((texture (backend:image-texture renderer image)))
        (ok (typep texture 'backend:impeller-texture))
        (ok (eq texture (backend:image-texture renderer image)) "the same image, the same texture")
        (ok (eql 1 (texture-count renderer)))
        (when (typep texture 'backend:impeller-texture)
          (ok (equal '(3 2) (list (backend:impeller-texture-width texture)
                                  (backend:impeller-texture-height texture))))
          (ok (let ((handle (backend:impeller-texture-handle texture)))
                (and (cffi:pointerp handle) (not (cffi:null-pointer-p handle))))))
        (dotimes (time 3)
          (setf *sink* (pixels-of renderer (on-white 16 16 (canvas:draw-image image 4 5 3 2))
                                  16 16)))
        (ok (eql 1 (texture-count renderer)) "drawing the image uses that texture")
        (when (typep texture 'backend:impeller-texture)
          (let ((pixels (pixels-of renderer (on-white 16 16 (canvas:draw-image texture 4 5 3 2))
                                   16 16)))
            (ok (equal '(200 100 50 255) (pixel pixels 5 6))
                "a texture is an image source too")))
        (setf *sink* (pixels-of renderer (on-white 16 16 (canvas:draw-image other 4 5 3 2)) 16 16))
        (ok (eql 2 (texture-count renderer)) "another image, another texture")))))

(deftest a-source-rectangle-takes-no-colour-from-outside
  ;; Left half red, right half green; the right half drawn large. With linear sampling
  ;; over the whole texture the left edge of the picture would take red.
  (with-renderer (renderer)
    (let* ((red '(255 0 0 255)) (green '(0 255 0 255))
           (image (make-rgba-image 4 2 (list red red green green red red green green)))
           (list (on-white 64 32 (canvas:draw-image image 8 4 48 24 :source-rect '(2 0 2 2))))
           (pixels (pixels-of renderer list 64 32)))
      (ok (equal '(0 255 0 255) (pixel pixels 8 16)) "the first column of the picture is green")
      (ok (equal '(0 255 0 255) (pixel pixels 9 5)))
      (ok (equal '(0 255 0 255) (pixel pixels 55 27)))
      (ok (= (* 48 24) (count-pixels pixels (rgb 0 255 0))) "all of it is green")
      (ok (equal *white-pixel* (pixel pixels 7 16)))
      (let ((count (texture-count renderer)))
        (dotimes (time 5)
          (setf *sink* (pixels-of renderer list 64 32)))
        (ok (eql count (texture-count renderer))
            "the same rectangle again makes no new texture")))
    ;; a part of the texture, at its own size
    (let* ((image (make-rgba-image 3 2 *six-texels*))
           (pixels (pixels-of renderer
                              (on-white 16 16
                                        (canvas:draw-image image 4 4 2 1 :source-rect '(1 1 2 1)))
                              16 16)))
      (ok (equal (list *white-pixel* '(200 100 50 255) '(1 2 3 255) *white-pixel*)
                 (loop for x from 3 to 6 collect (pixel pixels x 4)))
          "the rectangle (1 1 2 1) is the second row's last two texels"))))

(deftest an-adopted-texture
  (with-renderer (renderer)
    (let* ((context (backend:impeller-renderer-context renderer))
           (raw (make-raw-texture context 2 1 '((255 0 0 255) (0 0 255 255))))
           (texture (backend:adopt-texture renderer raw 2 1)))
      (ok (typep texture 'backend:impeller-texture))
      (ok (eql 1 (texture-count renderer)) "the renderer owns it now")
      (ok (and (typep texture 'backend:impeller-texture)
               (cffi:pointer-eq raw (backend:impeller-texture-handle texture))))
      (ok (and (typep texture 'backend:impeller-texture)
               (equal '(2 1) (list (backend:impeller-texture-width texture)
                                   (backend:impeller-texture-height texture)))))
      (if (typep texture 'backend:impeller-texture)
          (let ((pixels (pixels-of renderer (on-white 16 16 (canvas:draw-image texture 4 4 2 1))
                                   16 16)))
            (ok (equal (list '(255 0 0 255) '(0 0 255 255) *white-pixel*)
                       (list (pixel pixels 4 4) (pixel pixels 5 4) (pixel pixels 6 4)))))
          ;; nobody took the handle over: it is still the test's to release
          (ffi:impeller-texture-release raw)))))

(deftest releasing-a-texture
  (with-renderer (renderer)
    (let* ((image (make-rgba-image 3 2 *six-texels*))
           (texture (backend:image-texture renderer image)))
      (setf *sink* (pixels-of renderer (on-white 16 16 (canvas:draw-image image 4 5 3 2)) 16 16))
      (ok (eq t (backend:release-impeller-texture texture)) "true the first time")
      (ok (null (backend:release-impeller-texture texture)) "NIL afterwards")
      (ok (eql 0 (texture-count renderer)))
      (ok (typep texture 'backend:impeller-texture))
      (when (typep texture 'backend:impeller-texture)
        (let ((condition (condition-of
                          (lambda ()
                            (pixels-of renderer
                                       (on-white 16 16 (canvas:draw-image texture 4 5 3 2))
                                       16 16)))))
          (ok (typep condition 'backend:impeller-object-released)
              "a released texture in a draw list is refused")
          (ok (and (typep condition 'backend:impeller-object-released)
                   (eq texture (backend:impeller-object-released-object condition))))))
      (ok (typep (condition-of (lambda () (backend:impeller-texture-handle texture)))
                 'backend:impeller-object-released))
      (ok (equal '(3 2) (list (backend:impeller-texture-width texture)
                              (backend:impeller-texture-height texture)))
          "its size is still known")
      (let ((again (backend:image-texture renderer image)))
        (ok (and again (not (eq again texture))) "the image gets a new texture when asked again")
        (ok (equal '(200 100 50 255)
                   (pixel (pixels-of renderer (on-white 16 16 (canvas:draw-image image 4 5 3 2))
                                     16 16)
                          5 6)))
        (ok (eql 1 (texture-count renderer)))))
    (ok (typep (in-other-thread
                (lambda ()
                  (backend:release-impeller-texture
                   (backend:image-texture renderer (make-rgba-image 1 1 '((1 2 3 255)))))))
               'backend:impeller-wrong-thread))))
