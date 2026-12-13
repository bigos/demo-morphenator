(defsystem "demo-morphenator"
  :version "0.0.1"
  :author "https://github.com/bigos"
  :license "Unlicense"
  :depends-on (#:basic-morphenator
               #:clops-gui/core     ; gui-window:steal-focus, gui-window:window-resize, gui-window:redraw-canvas
               #:clops-gui/boxes    ; boxes:boxes-window (superclass of basic-morphenator-window)
               #:clops-gui/gtk4     ; gui-window-gtk:*, gui-menu:*
               #:defclass-std
               #:cl-gtk4
               #:cl-gio)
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
