(defpackage #:demo-morphenator-test
  (:use #:cl
        #:basic-morphenator
        #:demo-morphenator
        #:fiveam)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:dm #:demo-morphenator))
  (:export #:run!
           #:demo-morphenator-suite)
  (:import-from #:demo-morphenator
                #:process-event
                #:main
                #:*scene*))
