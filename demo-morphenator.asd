(defsystem "demo-morphenator"
  :version "0.0.1"
  :author "https://github.com/bigos"
  :license "Unlicense"
  :depends-on (#:morphenator-core
               #:basic-morphenator
               #:defclass-std
               #:cl-gtk4
               #:cl-gio)
  :pathname "src/"
  :serial t
  :components ((:file "packages")
               (:file "scenes")
               (:file "scene-text-viewer")
               (:file "gtk4-backend")
               (:file "main"))
  :in-order-to ((test-op (test-op "demo-morphenator/tests"))))

(asdf:defsystem "demo-morphenator/tests"
  :depends-on (#:demo-morphenator #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:file "test-packages")
               (:file "demo-morphenator-tests"))
  :perform (test-op (op c)
                    (unless (uiop:symbol-call :demo-morphenator-test :run-the-tests)
                      (error "demo-morphenator tests failed"))))
