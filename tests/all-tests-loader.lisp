;;; all-tests-loader.lisp

(asdf:load-system :basic-morphenator)
(asdf:load-system :demo-morphenator)

(asdf:load-system :basic-morphenator/tests)
(asdf:load-system :demo-morphenator/tests)

(defun in-repl-p ()
  (or (find-package :swank)
      (find-package :slynk)))

(setf 5am:*on-error* (if (in-repl-p) :debug :backtrace))

(let ((ok (and (5am:run! 'basic-morphenator-test:basic-morphenator-suite)
               ;; we can toggle snapshots without editing demo-morphenator-tests.lisp
               (let ((demo-morphenator-test::*save-test-snapshots* nil))
                 (5am:run! 'demo-morphenator-test:demo-morphenator-suite)))))
  (if (in-repl-p)
      (warn "Finished running the tests in REPL (all passed: ~A)" ok)
      (progn
        (warn "Finished running the tests in the terminal, quitting (all passed: ~A)" ok)
        (sb-ext:exit :code (if ok 0 1)))))
