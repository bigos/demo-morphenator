(defpackage #:demo-morphenator-test
  (:use #:cl #:basic-morphenator #:demo-morphenator #:fiveam)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:dm #:demo-morphenator))
  (:export
           #:demo-morphenator-suite))
