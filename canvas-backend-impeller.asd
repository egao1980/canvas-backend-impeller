(defsystem "canvas-backend-impeller"
  :version "0.2.0"
  :description "canvas-protocol draw lists drawn with Impeller: display lists, pixels read back, text measurement on Impeller paragraphs, images as textures"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; No window library here: the caller makes an OpenGL ES context current and gives a
  ;; resolver, or says :METAL (cl-stack-impeller's WITH-IMPELLER-CONTEXT takes the same).
  :depends-on ((:version "canvas-protocol" "0.12.0")
               (:version "cl-stack-impeller" "1.4.0.3")
               (:version "image-protocol" "0.4.0")
               ;; both come with cl-stack-impeller and canvas-protocol already
               "cffi"
               (:version "bordeaux-threads" "0.9.4"))
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "conditions")
                             (:file "lifetime")
                             (:file "foreign")
                             (:file "paragraph")
                             (:file "measurer")
                             (:file "texture")
                             (:file "emit")
                             (:file "renderer"))))
  :in-order-to ((test-op (test-op "canvas-backend-impeller/tests"))))

(defsystem "canvas-backend-impeller/tests"
  :depends-on ("canvas-backend-impeller"
               ;; its conformance cases check that glyphs are drawn since 0.13.0
               (:version "canvas-protocol" "0.13.0")
               ;; the hidden test window and its OpenGL ES context
               (:version "cl-stack-sdl3" "3.4.22.4")
               "cffi"
               (:version "bordeaux-threads" "0.9.4")
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "support-more")
               (:file "measurer-test")
               (:file "renderer-test")
               (:file "conformance-test")
               (:file "unsupported-test")
               (:file "image-test")
               (:file "text-test")
               (:file "chart-test")
               ;; the solver's own, after the sealed ones
               (:file "edge-test")
               (:file "review-test")
               (:file "review2-test")
               (:file "gradient-test")
               (:file "metal-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
