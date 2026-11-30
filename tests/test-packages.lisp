(defpackage #:demo-morphenator-test
  (:use #:cl #:basic-morphenator #:demo-morphenator #:fiveam)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:dm #:demo-morphenator))
  (:export #:run-all-tests
           #:demo-morphenator-suite))
