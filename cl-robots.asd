(defsystem "cl-robots"
  :version "0.2.0"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("esrap" (:version "unicode-protocol" "0.2.0")
               ;; best Unicode backend for this Lisp (cl-stack#932)
               (:version "cl-stack-unicode" "0.1.0"))
  :components ((:module "src"
                :components
                ((:file "main"))))
  :description "Simple robots.txt reader"
  :in-order-to ((test-op (test-op "cl-robots/tests"))))

(defsystem "cl-robots/tests"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("cl-robots"
               "rove")
  :components ((:module "tests"
                :components
                ((:file "main"))))
  :description "Test system for cl-robots"
  :perform (test-op (op c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
