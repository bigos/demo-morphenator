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
               (:file "gtk4-backend")
               (:file "main"))
  :in-order-to ((test-op (test-op "demo-morphenator/tests"))))

(defsystem "demo-morphenator/tests"
  :depends-on (#:demo-morphenator #:fiveam)
  :pathname "tests/"
  :serial t
  :components ((:file "test-packages")
               (:file "demo-morphenator-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :fiveam :run!
                                      (uiop:find-symbol*
                                       :demo-morphenator-suite
                                       :demo-morphenator-test))))
