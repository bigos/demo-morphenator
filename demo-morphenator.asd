(defsystem "demo-morphenator"
  :version "0.0.1"
  :author "https://github.com/bigos"
  :license "PUBLIC DOMAIN"
  :depends-on (#:basic-morphenator
               #:clops-gui #:sycamore
               #:cl-gtk4 #:cl-gdk4 #:cl-glib #:cl-cairo2
               #:defclass-std #:boxes)
  :pathname "src/"
  :serial T
  :components ((:file "packages")
               (:file "scenes")
               (:file "main"))
  :in-order-to ((test-op (test-op "demo-morphenator/tests")))
  :description "Demo scenes and GTK entry points for basic-morphenator.")

(defsystem "demo-morphenator/tests"
  :depends-on (#:demo-morphenator #:fiveam)
  :pathname "tests/"
  :serial T
  :components ((:file "test-packages")
               (:file "demo-morphenator-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :fiveam :run!
                                      (uiop:find-symbol*
                                       :demo-morphenator-suite
                                       :demo-morphenator-test))))
