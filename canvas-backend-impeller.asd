(defsystem "canvas-backend-impeller"
  :version "0.0.1"
  :description "canvas-protocol draw lists drawn with Impeller: display lists, text measurement on Impeller paragraphs, images as textures"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ()
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package"))))
  :in-order-to ((test-op (test-op "canvas-backend-impeller/tests"))))

(defsystem "canvas-backend-impeller/tests"
  :depends-on ("canvas-backend-impeller"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
