(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:demo-morphenator-test)

(def-suite demo-morphenator-suite
  :description "GUI / event integration tests for demo-morphenator.")

(in-suite demo-morphenator-suite)

;;; NOTE: this file exercises the real GTK event pathway in one test
;;; (CTRL-A-SELECT-ALL-VIA-GTK-TRANSLATION, which goes through
;;; TRANSLATE-KEY-ARGS) and the simplified pathway in most others
;;; (direct PROCESS-EVENT calls).  The latter is faster and clearer for
;;; exercising HANDLE-KEY-PRESSED logic; the former catches bugs in the
;;; translation layer that the simplified pathway bypasses entirely.

;;; ========================= snapshot helpers =================================
;;; this is supposed to be nil, because all-tests-loader.lisp sets it
(defvar *save-test-snapshots* nil
  "When non-NIL, write canvas snapshots during test runs.")

(defvar *snapshot-step* 0
  "Monotonic per-fixture counter used to order snapshot filenames.")

(defun sanitize-filename-token (x)
  "Convert X into a lowercase hyphen/underscore-safe filename token."
  (let* ((raw (string-downcase (format nil "~A" (or x "none"))))
         (chars (loop for ch across raw
                      collect (if (or (alphanumericp ch) (char= ch #\_) (char= ch #\-))
                                  ch
                                  #\-))))
    (string-trim '(#\-) (coerce chars 'string))))

(defun current-fiveam-test-name ()
  "Return the currently running FiveAM test name when available."
  (let* ((pkg (find-package '#:it.bese.fiveam))
         (sym (and pkg (find-symbol "*CURRENT-TEST*" pkg))))
    (when (and sym (boundp sym))
      (let ((cur (symbol-value sym)))
        (when cur
          (let ((name-fn (find-symbol "NAME" pkg)))
            (when (and name-fn (fboundp name-fn))
              (funcall name-fn cur))))))))

(defun format-snapshot-tag (event &key (prefix nil)
                                    (step (incf *snapshot-step*))
                                    (detail nil))
  "Return a snapshot tag including test name, scene, step, event, and optional detail."
  (let* ((test-part (let ((tname (current-fiveam-test-name)))
                      (and tname (sanitize-filename-token tname))))
         (scene-part (sanitize-filename-token (and (boundp 'dm:*scene*) dm:*scene*)))
         (event-part (sanitize-filename-token event))
         (detail-part (and detail (sanitize-filename-token detail)))
         (parts (remove nil
                        (list (and prefix (sanitize-filename-token prefix))
                              scene-part
                              (format nil "~2,'0D" step)
                              event-part
                              detail-part
                              (format nil "test")
                              test-part
                              ))))
    (string-upcase (format nil "snap-~{~A~^-~}" parts))))

;;; =========================== fixtures =======================================
(defun record-test-snapshot (lisp-window event &key detail)
  (when (and *save-test-snapshots* lisp-window)
    (gui-window:redraw-canvas
     lisp-window
     (format-snapshot-tag event :detail detail))))

(def-fixture with-test-window (&optional (scene :greeting)
                                         (snapshots-p *save-test-snapshots*))
  (let* ((dm:*scene* scene)
         (*save-test-snapshots* snapshots-p)
         (*snapshot-step* 0)
         (dm::*after-redraw-event-hook* #'record-test-snapshot)
         (win (dm:main :testing t)))
    (process-event win :resize 600 400)
    (unwind-protect (&body)
      (setf gui-app:*client* nil
            gui-app:*lisp-app* nil
            bm:*basic-morphenator-model* nil
            boxes:*model* nil
            bm:*environment* nil
            bm:*window-size* nil))))

;;; ======================= event / key handling ===============================
(test process-event-key-and-shortcuts
      "Verify typing requires focused text-model-morph and Return greets."
  (with-fixture with-test-window (:greeting)
    (let* ((model (bm:the-model))
           (world (bm:current-world))
           (tm (bm:find-text-morph world)))
      (is-true tm)
      (is (null (bm:active-text-morph)))

      ;; Unfocused typing should not mutate the text morph or model
      (process-event win :key-pressed "X" "X" 0 nil)
      (is (string= "" (bm:widget-text tm)))
      (is (string= "" (dm:entered model)))

      ;; Focus the text-model-morph and type
      (setf (bm:world-keyboard-focus world) tm)
      (is (eq tm (bm:active-text-morph)))
      (process-event win :key-pressed "H" "H" 0 nil)
      (process-event win :key-pressed "i" "i" 0 nil)
      (is (string= "Hi" (bm:widget-text tm)))

      ;; Trigger greeting via Return
      (process-event win :key-pressed "" "Return" 0 nil)
      (is (string= "Hi" (dm:greeted model))))))

(test greeting-button-greets-model-and-alt-g-is-noop
  "Verify clicking the Greet button triggers greet-me, while Alt+g is a no-op."
  (with-fixture with-test-window (:greeting)
    (let* ((model (bm:the-model))
           (world (bm:current-world))
           (view (first (bm:submorphs world)))
           (row (first (bm:submorphs view)))
           (greet-btn (find-if (lambda (m)
                                 (and (typep m 'bm:pluggable-button-morph)
                                      (string= "Greet" (bm:label m))))
                               (bm:submorphs row))))
      (is-true greet-btn)
      (setf (dm:entered model) "Grace")

      ;; Click the Greet button
      (multiple-value-bind (bx by) (bm:morph-global-offset greet-btn)
        (click-at win (+ bx 10) (+ by 10)))
      (is (string= "Grace" (dm:greeted model)))

      ;; Alt+g is no longer a shortcut, so greeted remains "Grace"
      (setf (dm:entered model) "Alan")
      (process-event win :key-pressed "g" "g" 0 '(:ALT))
      (is (string= "Grace" (dm:greeted model))))))

(test alt-backspace-and-left-reach-text-morph
  "Alt+Backspace deletes; Alt+Left moves cursor; Alt+x is a no-op."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (tm    (bm:find-text-morph world)))
      (setf (bm:world-keyboard-focus world) tm)
      (setf (bm:widget-text tm) "abc"
            (bm:cursor-pos tm) 3)

      ;; Alt+Backspace -> delete before cursor
      (process-event win :key-pressed "" "BackSpace" 0 '(:ALT))
      (is (string= "ab" (bm:widget-text tm)))
      (is (= 2 (bm:cursor-pos tm)))

      ;; Alt+Left -> move cursor
      (process-event win :key-pressed "" "Left" 0 '(:ALT))
      (is (= 1 (bm:cursor-pos tm)))

      ;; Alt+x -> no-op, text unchanged
      (process-event win :key-pressed "x" "x" 0 '(:ALT))
      (is (string= "ab" (bm:widget-text tm))))))

;;; ---- NEW: exercise the real GTK key-translation pathway --------------------
(defun process-gtk-key-pressed (win keyval keycode keymods)
  "Simulate a GTK key-pressed event end-to-end: hand the raw
\(KEYVAL KEYCODE KEYMODS) triple through TRANSLATE-KEY-ARGS and dispatch
the result via PROCESS-EVENT.  This mirrors the path taken by a real GTK
key event and is what catches bugs in the translation layer that direct
PROCESS-EVENT calls (which pass modifiers already in canonical form)
cannot see."
  (apply #'process-event win :key-pressed
         (gui-window-gtk::translate-key-args
          (list keyval keycode keymods))))

(test ctrl-a-select-all-via-gtk-translation
      "Verify Ctrl+A reaches HANDLE-KEY-PRESSED as :CTRL after TRANSLATE-KEY-ARGS.
  This test catches a regression where TRANSLATE-KEY-ARGS emits the wrong
  keyword -- a bug that the direct-dispatch tests below cannot detect
  because they call PROCESS-EVENT with modifiers already spelled :CTRL,
  bypassing the translation layer that GTK actually uses.

  The modifier keyword must stay in sync between GUI-WINDOW-GTK:TRANSLATE-
  KEY-ARGS (which emits it) and DEMO-MORPHENATOR:HANDLE-KEY-PRESSED (which
  consumes it).  If one side is renamed, this test fails and points at the
  mismatch."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (tm (bm:find-text-morph world)))
      (is-true tm)
      (setf (bm:world-keyboard-focus world) tm
            (bm:widget-text tm) "hello"
            (bm:cursor-pos tm) 0
            (bm:selection-start tm) 0)
      ;; GDK_CONTROL_MASK = #x4, keyval for 'a' = 97 (char-code #\a)
      (process-gtk-key-pressed win (char-code #\a) 38 #x4)
      (is (= 0 (bm:selection-start tm))
          "Ctrl+A must set selection-start to 0")
      (is (= 5 (bm:cursor-pos tm))
          "Ctrl+A must move cursor to end of text"))))

;;; ==================== text-morph window tests ===============================
(test text-morph-editing-helpers
  "Verify delete-char-at-cursor and clear-text-morph in a live scene."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (tm (bm:find-text-morph world)))
      (is-true tm)
      (setf (bm:widget-text tm) "abcd"
            (bm:cursor-pos tm) 1)
      (bm:delete-char-at-cursor tm)
      (is (string= "acd" (bm:widget-text tm)))
      (bm:clear-text-morph tm)
      (is (string= "" (bm:widget-text tm)))
      (is (= 0 (bm:cursor-pos tm))))))

(test clicking-non-focusable-clears-text-focus
  "Verify clicking a button clears keyboard focus from an active text-model-morph."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (tm (bm:find-text-morph world))
           (btn (make-instance 'bm:pluggable-button-morph
                               :color "green"
                               :label "Blur"
                               :location (make-instance 'bm:location :x 10 :y 10)
                               :extent (make-instance 'bm:extent :x 80 :y 30))))
      (is-true tm)
      (bm:add-morph world btn)
      (setf (bm:world-keyboard-focus world) tm)
      (is (eq tm (bm:active-text-morph)))

      (process-event win :pressed 1 20 20)
      (is (null (bm:world-keyboard-focus world)))
      (is (null (bm:active-text-morph)))

      (process-event win :key-pressed "Z" "Z" 0 nil)
      (is (string= "" (bm:widget-text tm))))))

(test clicking-empty-world-clears-text-focus
  "Verify clicking non-focusable world space clears keyboard focus."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (tm (bm:find-text-morph world))
           (empty-patch (make-instance 'bm:boxed-morph
                                       :color "gray"
                                       :location (make-instance 'bm:location :x 10 :y 250)
                                       :extent (make-instance 'bm:extent :x 100 :y 40))))
      (is-true tm)
      (bm:add-morph world empty-patch)
      (setf (bm:world-keyboard-focus world) tm)
      (is (eq tm (bm:active-text-morph)))

      (process-event win :pressed 1 30 260)
      (is (null (bm:world-keyboard-focus world)))
      (is (null (bm:active-text-morph)))

      (process-event win :key-pressed "Q" "Q" 0 nil)
      (is (string= "" (bm:widget-text tm))))))

(test text-drag-selection-updates-cursor-and-selection
  "Verify dragging across a focused text-model-morph selects text and clears on release."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (tm (bm:find-text-morph world)))
      (is-true tm)
      (setf (bm:widget-text tm) "abcdef"
            (bm:scroll-x tm) 0
            (bm:x (bm:extent tm)) 300
            (bm:y (bm:extent tm)) 30)
      (multiple-value-bind (dx dy) (bm:morph-global-offset tm)
        (let* ((pad 4)
               (mid-y (+ dy 10))
               (w1 (bm:safe-text-advance-width tm (subseq (bm:widget-text tm) 0 1)))
               (w2 (bm:safe-text-advance-width tm (subseq (bm:widget-text tm) 0 2)))
               (w4 (bm:safe-text-advance-width tm (subseq (bm:widget-text tm) 0 4)))
               (w5 (bm:safe-text-advance-width tm (subseq (bm:widget-text tm) 0 5)))
               (press-target (- (/ (+ w1 w2) 2.0) 0.5))
               (drag-target  (- (/ (+ w4 w5) 2.0) 0.5))
               (press-x (+ dx pad press-target (- (bm:scroll-x tm))))
               (drag-x  (+ dx pad drag-target  (- (bm:scroll-x tm)))))
          (process-event win :pressed 1 press-x mid-y)
          (is (eq tm (bm:world-keyboard-focus world)))
          (is (= 1 (bm:cursor-pos tm)))
          (is (= 1 (bm:selection-start tm)))
          (is-true (bm:is-selecting tm))

          (process-event win :motion drag-x mid-y)
          (is (= 4 (bm:cursor-pos tm)))
          (is (= 1 (bm:selection-start tm)))

          (process-event win :released 1 drag-x mid-y)
          (is-false (bm:is-selecting tm))
          (is (= 1 (bm:selection-start tm)))
          (is (= 4 (bm:cursor-pos tm))))))))

;;; ======================= hit-testing in a live world ========================
(test morphs-at-hit-testing-chain
  "Verify morphs-at returns outermost-to-innermost chain and respects bounds."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (chain-inside (bm:morphs-at world 15 15))
           (chain-outside (bm:morphs-at world 9999 9999)))
      (is-true chain-inside)
      (is (eq world (first chain-inside)))
      (is (null chain-outside)))))

(test nested-morph-hit-testing-returns-innermost-child
  "Verify morphs-at chain order and find-the-morph selecting nested child."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (container (make-instance 'bm:layout-morph
                                     :direction :horizontal
                                     :location (make-instance 'bm:location :x 20 :y 30)
                                     :extent (make-instance 'bm:extent :x 200 :y 60)))
           (button (make-instance 'bm:pluggable-button-morph
                                  :color "green"
                                  :label "Nested"
                                  :location (make-instance 'bm:location :x 10 :y 10)
                                  :extent (make-instance 'bm:extent :x 80 :y 30))))
      (bm:add-morph world container)
      (bm:add-morph container button)
      (let* ((px 45) (py 50)
             (chain (bm:morphs-at world px py))
             (hit (bm:find-the-morph px py)))
        (is (equal chain (list world container button)))
        (is (eq button hit))
        (is (not (eq container hit)))
        (is (not (eq world hit)))))))

(test morphs-at-culls-out-of-viewport-and-offscreen-morphs
  "Verify morphs-at skips points outside the viewport and off-screen morphs."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (offscreen-btn (make-instance 'bm:pluggable-button-morph
                                         :color "green" :label "Offscreen"
                                         :location (make-instance 'bm:location :x 900 :y 50)
                                         :extent (make-instance 'bm:extent :x 80 :y 30)))
           (visible-btn (make-instance 'bm:pluggable-button-morph
                                       :color "green" :label "Visible"
                                       :location (make-instance 'bm:location :x 20 :y 20)
                                       :extent (make-instance 'bm:extent :x 80 :y 30))))
      (bm:add-morph world offscreen-btn)
      (bm:add-morph world visible-btn)

      (is (null (bm:morphs-at world -10 10)))
      (is (null (bm:morphs-at world 5000 5000)))
      (is-false (member offscreen-btn (bm:morphs-at world 920 60)))
      (is-true (member visible-btn (bm:morphs-at world 30 30))))))

;;; ======================= button event tests ================================
(test button-release-triggers-greet-me
  "Pressing then releasing a pluggable-button-morph invokes its action-selector."
  (with-fixture with-test-window (:greeting)
    (let* ((model (bm:the-model))
           (clicked nil)
           (btn (make-instance 'bm:pluggable-button-morph
                               :color "green"
                               :extent (make-instance 'bm:extent :x 100 :y 30)
                               :label "Test"
                               :location (make-instance 'bm:location :x 0 :y 0)
                               :action-selector (lambda ()
                                                  (setf clicked t)
                                                  (dm:greet-me model)))))
      (bm:add-morph (bm:current-world) btn)
      (setf (dm:entered model) "Ada")
      (bm:handle-event-mouse-button btn :pressed 1 10 10)
      (is-false clicked)
      (bm:handle-event-mouse-button btn :released 1 10 10)
      (is-true clicked)
      (is (string= "Ada" (dm:greeted model))))))

(test button-press-and-release-outside-clears-pressed-state
  "Verify pressing a button sets is-pressed, releasing outside cancels the action."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (model (bm:the-model))
           (initial-greeted (dm:greeted model))
           (press-count 0)
           (btn (make-instance 'bm:pluggable-button-morph
                               :color "green" :label "Click"
                               :location (make-instance 'bm:location :x 10 :y 10)
                               :extent (make-instance 'bm:extent :x 80 :y 30)
                               :action-selector (lambda ()
                                                  (incf press-count)
                                                  (dm:greet-me model)))))
      (bm:add-morph world btn)
      (setf (dm:entered model) "Grace")

      (process-event win :pressed 1 20 20)
      (is-true (bm::is-pressed btn))
      (is (eq btn (bm:pressed-morph world)))
      (is (= 0 press-count))
      (is (equal initial-greeted (dm:greeted model)))

      (process-event win :released 1 350 350)
      (is-false (bm::is-pressed btn))
      (is (null (bm:pressed-morph world)))
      (is (= 0 press-count))
      (is (equal initial-greeted (dm:greeted model))))))

;;; ======================= id assignment with live world ======================
(test next-morph-id-increases-within-world
  "Within an existing scene, sequential add-morph calls advance the world's counter."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (counter-before (bm:morph-id-counter world))
           (a (make-instance 'bm:boxed-morph))
           (b (make-instance 'bm:boxed-morph)))
      (is (= 1 (bm:id world)))
      (is (null (bm:id a)))
      (is (null (bm:id b)))
      (bm:add-morph world a)
      (bm:add-morph world b)
      (is (= (1+ counter-before) (bm:id a)))
      (is (= (+ 2 counter-before) (bm:id b)))
      (is (< (bm:id a) (bm:id b))))))

;;; ======================= redraw / visibility / damage =======================
(test noop-events-clear-and-skip-redundant-redraw
  "Verify a handled event sets needs-redraw-p, render clears it, and no-ops leave it nil."
  (with-fixture with-test-window (:greeting)
    (let ((world (bm:current-world)))
      (bm:mark-needs-redraw world)
      (is-true (bm:world-needs-redraw-p world))
      (bm:clear-needs-redraw world)
      (is-false (bm:world-needs-redraw-p world))

      (process-event win :timeout 0)
      (is-false (bm:world-needs-redraw-p world))
      (process-event win :key-pressed "x" "x" 0 nil)
      (is-false (bm:world-needs-redraw-p world)))))

(test morph-visible-p-culls-offscreen-and-keeps-visible
  "Verify morph-visible-p culls morphs outside the viewport and keeps overlapping ones."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (inside (make-instance 'bm:boxed-morph
                                  :location (make-instance 'bm:location :x 20 :y 20)
                                  :extent (make-instance 'bm:extent :x 80 :y 40)))
           (partially-visible (make-instance 'bm:boxed-morph
                                             :location (make-instance 'bm:location :x 580 :y 20)
                                             :extent (make-instance 'bm:extent :x 50 :y 40)))
           (off-right (make-instance 'bm:boxed-morph
                                     :location (make-instance 'bm:location :x 700 :y 20)
                                     :extent (make-instance 'bm:extent :x 50 :y 40)))
           (off-top (make-instance 'bm:boxed-morph
                                   :location (make-instance 'bm:location :x 20 :y -100)
                                   :extent (make-instance 'bm:extent :x 50 :y 40))))
      (bm:add-morph world inside)
      (bm:add-morph world partially-visible)
      (bm:add-morph world off-right)
      (bm:add-morph world off-top)
      (is-true  (bm::morph-visible-p inside 0 0))
      (is-true  (bm::morph-visible-p partially-visible 0 0))
      (is-false (bm::morph-visible-p off-right 0 0))
      (is-false (bm::morph-visible-p off-top 0 0)))))

(test morph-visible-p-respects-accumulated-parent-offsets
  "Verify nested morphs use accumulated parent offsets when checking viewport bounds."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (container (make-instance 'bm:boxed-morph
                                     :location (make-instance 'bm:location :x 500 :y 10)
                                     :extent (make-instance 'bm:extent :x 200 :y 100)))
           (child-in-view (make-instance 'bm:boxed-morph
                                         :location (make-instance 'bm:location :x 10 :y 10)
                                         :extent (make-instance 'bm:extent :x 40 :y 20)))
           (child-offscreen (make-instance 'bm:boxed-morph
                                           :location (make-instance 'bm:location :x 150 :y 10)
                                           :extent (make-instance 'bm:extent :x 50 :y 20))))
      (bm:add-morph world container)
      (bm:add-morph container child-in-view)
      (bm:add-morph container child-offscreen)
      (is-true  (bm::morph-visible-p child-in-view 500 10))
      (is-false (bm::morph-visible-p child-offscreen 500 10)))))

;;; FIXED: this test was previously a no-op.  The fixture never binds a
;;; Cairo context (the testing window uses :testing, not a real GTK window),
;;; so the original (when (and (boundp 'cairo:*context*) cairo:*context*)
;;; ...) guard was always false and no assertion ran.  Now we go through
;;; GUI-WINDOW:REDRAW-CANVAS, which routes through SIMULATE-DRAW-FUNC,
;;; binds cairo:*context*, and calls *client-fn-draw-objects* (= DRAW-WINDOW
;;; = RENDER-WORLD) -- the real draw pathway -- and then assert that
;;; RENDER-WORLD cleared needs-redraw-p.
(test render-world-clears-needs-redraw-flag
      "Verify render-world clears needs-redraw-p after a full draw cycle."
  (with-fixture with-test-window (:greeting)
    (let ((world (bm:current-world)))
      (bm:mark-needs-redraw world)
      (is-true (bm:world-needs-redraw-p world))
      ;; redraw-canvas -> simulate-draw-func binds cairo:*context*
      ;;              -> *client-fn-draw-objects* (draw-window)
      ;;              -> render-world (clears the flag)
      (gui-window:redraw-canvas win)
      (is-false (bm:world-needs-redraw-p world)))))

(test damage-recorder-tracks-and-clears-dirty-rects
  "Verify damage-recorder clamps/records morph damage and clears on clear-needs-redraw."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (btn (make-instance 'bm:pluggable-button-morph
                               :color "green" :label "Damage"
                               :location (make-instance 'bm:location :x 10 :y 20)
                               :extent (make-instance 'bm:extent :x 80 :y 30))))
      (bm:add-morph world btn)
      (bm:clear-needs-redraw world)
      (is (null (bm:damage-recorder world)))
      (is-false (bm:world-needs-redraw-p world))

      (bm:record-morph-damage btn)
      (is-true (bm:world-needs-redraw-p world))
      (is (equal (bm:damage-recorder world)
                 '((:x 10 :y 20 :w 80 :h 30))))

      (bm:record-damage-rect world 580 390 50 40)
      (is (equal (second (bm:damage-recorder world))
                 '(:x 580 :y 390 :w 20 :h 10)))

      (bm:clear-needs-redraw world)
      (is (null (bm:damage-recorder world)))
      (is-false (bm:world-needs-redraw-p world)))))

(test coalesce-damage-rects-merges-overlapping-and-adjacent
  "Verify overlapping and edge-touching dirty rects merge while disjoint rects stay separate."
  (with-fixture with-test-window (:greeting)
    (let ((world (bm:current-world)))
      (bm:clear-needs-redraw world)
      (bm:record-damage-rect world 10 10 40 30)
      (bm:record-damage-rect world 40 10 40 30)
      (bm:record-damage-rect world 30 35 30 25)
      (bm:record-damage-rect world 300 200 50 40)
      (is (equal (bm:damage-recorder world)
                 '((:x 10 :y 10 :w 70 :h 50)
                   (:x 300 :y 200 :w 50 :h 40)))))))

;;; ======================= scene coverage =====================================
(test all-scenes-build-without-error
  "Verify every registered *scene* builds a non-empty world-morph."
  (dolist (scene '(:greeting
                   :row
                   :row-left-center
                   :row-center-center
                   :row-center-top
                   :row-proportional-fill
                   :row-proportional-gaps
                   :nesting
                   :button-demo
                   :menu-demo
                   :selection-menu-demo
                   :checkbox-demo
                   :user-interaction-demo
                   :timer-demo))
    (with-fixture with-test-window (scene)
      (let ((world (bm:current-world)))
        (is (typep world 'bm:world-morph))
        (is-true (bm:submorphs world))))))

;;; NOTE: the Ctrl+A dispatch below passes (:CTRL) directly to PROCESS-EVENT.
;;; That works at this layer because HANDLE-KEY-PRESSED looks for :CTRL --
;;; but it does NOT exercise TRANSLATE-KEY-ARGS, which is what the real GTK
;;; event pathway uses.  See CTRL-A-SELECT-ALL-VIA-GTK-TRANSLATION above for
;;; the test that actually covers the translation layer.
(test user-interaction-demo-greets-full-name-via-button-and-return
  "Verify :user-interaction-demo sets title, accepts first/last name, and greets on click or Return."
  (with-fixture with-test-window (:user-interaction-demo)
    (is (string= "User Interaction Demo" (dm:scene-window-title)))
    (let* ((model (bm:the-model))
           (world (bm:current-world))
           (view (first (bm:submorphs world)))
           (submorphs (bm:submorphs view))
           (first-row (second submorphs))
           (last-row (third submorphs))
           (greet-btn (fourth submorphs))
           (output-lbl (fifth submorphs))
           (first-entry (second (bm:submorphs first-row)))
           (last-entry (second (bm:submorphs last-row))))
      (is (typep model 'dm::user-interaction-model))
      (is (typep first-entry 'bm:text-model-morph))
      (is (typep last-entry 'bm:text-model-morph))
      (is (typep greet-btn 'bm:pluggable-button-morph))
      (is (string= "" (dm:greeted model)))
      (let ((init-out (bm:contents output-lbl)))
        (is (string= "" (if (functionp init-out) (funcall init-out) init-out))))

      ;; Focus First Name entry by clicking it and type "Mark"
      (multiple-value-bind (fx fy) (bm:morph-global-offset first-entry)
        (click-at win (+ fx 8) (+ fy 8)))
      (is (eq first-entry (bm:world-keyboard-focus world)))
      (dolist (ch '("M" "a" "r" "k"))
        (process-event win :key-pressed ch ch 0 nil))
      (is (string= "Mark" (dm::first-name model)))

      ;; Focus Last Name entry by clicking it and type "Volkmann"
      (multiple-value-bind (lx ly) (bm:morph-global-offset last-entry)
        (click-at win (+ lx 8) (+ ly 8)))
      (is (eq last-entry (bm:world-keyboard-focus world)))
      (dolist (ch '("V" "o" "l" "k" "m" "a" "n" "n"))
        (process-event win :key-pressed ch ch 0 nil))
      (is (string= "Volkmann" (dm::last-name model)))

      ;; Click Greet button and verify greeted text
      (multiple-value-bind (bx by) (bm:morph-global-offset greet-btn)
        (click-at win (+ bx 10) (+ by 10)))
      (bm:refresh-world-labels world)
      (is (string= "Hello Mark Volkmann!" (dm:greeted model)))
      (let ((out-val (bm:contents output-lbl)))
        (is (string= "Hello Mark Volkmann!"
                     (if (functionp out-val) (funcall out-val) out-val))))

      ;; Update Last Name and verify Return triggers greet-me
      (multiple-value-bind (lx ly) (bm:morph-global-offset last-entry)
        (click-at win (+ lx 8) (+ ly 8)))
      (process-event win :key-pressed "a" "a" 0 '(:CTRL))
      (dolist (ch '("T" "w" "a" "i" "n"))
        (process-event win :key-pressed ch ch 0 nil))
      (process-event win :key-pressed "" "Return" 0 nil)
      (bm:refresh-world-labels world)
      (is (string= "Hello Mark Twain!" (dm:greeted model)))
      (let ((out-val (bm:contents output-lbl)))
        (is (string= "Hello Mark Twain!"
                     (if (functionp out-val) (funcall out-val) out-val)))))))

(test button-demo-scene-toggles-background-and-shows-tooltip
  "Verify :button-demo sets title, displays tooltip on hover, and toggles view color on click."
  (with-fixture with-test-window (:button-demo)
    (is (string= "Button Demo" (dm:scene-window-title)))
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (row (first (bm:submorphs view)))
           (btn (first (bm:submorphs row))))
      (is (typep btn 'bm:pluggable-button-morph))
      (is (string= "pink" (bm:color view)))

      (multiple-value-bind (bx by) (bm:morph-global-offset btn)
        (let ((cx (+ bx 10))
              (cy (+ by 10)))
          ;; Hovering activates the button's tooltip
          (process-event win :motion cx cy)
          (is (eq btn (bm:active-tooltip-morph world)))

          ;; Clicking toggles background color from pink -> light blue -> pink
          (click-at win cx cy)
          (is (string= "light blue" (bm:color view)))

          (click-at win cx cy)
          (is (string= "pink" (bm:color view))))))))

(test row-alignment-scenes-position-children-correctly
  "Verify :row-left-center, :row-center-center, and :row-center-top alignments."
  (with-fixture with-test-window (:row-left-center)
    (let* ((view (first (bm:submorphs (bm:current-world))))
           (row (first (bm:submorphs view)))
           (boxes (bm:submorphs row)))
      (destructuring-bind (b1 b2 b3) boxes
        ;; Left aligned starting at padding-x = 10
        (is (= 10 (bm:x (bm:location b1))))
        ;; Vertically centered inside inner height 100 (padding-y = 10)
        (is (= 35 (bm:y (bm:location b1))))
        (is (= 22 (bm:y (bm:location b2))))
        (is (= 10 (bm:y (bm:location b3)))))))

  (with-fixture with-test-window (:row-center-center)
    (let* ((view (first (bm:submorphs (bm:current-world))))
           (row (first (bm:submorphs view)))
           (boxes (bm:submorphs row)))
      (destructuring-bind (b1 b2 b3) boxes
        ;; inner-w = 580 - 20 = 560; children-w = 50 + 10 + 75 + 10 + 100 = 245
        ;; start-x = 10 + round((560 - 245) / 2) = 168
        (is (= 168 (bm:x (bm:location b1))))
        (is (= 228 (bm:x (bm:location b2))))
        (is (= 313 (bm:x (bm:location b3))))
        (is (= 35 (bm:y (bm:location b1)))))))

  (with-fixture with-test-window (:row-center-top)
    (let* ((view (first (bm:submorphs (bm:current-world))))
           (row (first (bm:submorphs view)))
           (boxes (bm:submorphs row)))
      (destructuring-bind (b1 b2 b3) boxes
        (is (= 168 (bm:x (bm:location b1))))
        (is (= 10 (bm:y (bm:location b1))))
        (is (= 10 (bm:y (bm:location b2))))
        (is (= 10 (bm:y (bm:location b3))))))))

(test row-proportional-fill-and-gaps-scenes-adapt-on-resize
  "Verify :row-proportional-fill expands box2 and :row-proportional-gaps adjusts spacing."
  (with-fixture with-test-window (:row-proportional-fill)
    (let* ((view (first (bm:submorphs (bm:current-world))))
           (row (first (bm:submorphs view))))
      (destructuring-bind (b1 b2 b3) (bm:submorphs row)
        ;; Initial width: 580; inner-w = 560; fixed = 50 + 100 = 150; gaps = 20 -> b2 = 390
        (is (= 50  (bm:x (bm:extent b1))))
        (is (= 390 (bm:x (bm:extent b2))))
        (is (= 100 (bm:x (bm:extent b3))))
        (process-event win :resize 800 400)
        ;; Resized width: 800; row = 780; inner-w = 760 -> b2 = 760 - 150 - 20 = 590
        (is (= 590 (bm:x (bm:extent b2)))))))

  (with-fixture with-test-window (:row-proportional-gaps)
    (let* ((view (first (bm:submorphs (bm:current-world))))
           (row (first (bm:submorphs view))))
      (destructuring-bind (b1 b2 b3) (bm:submorphs row)
        ;; Squares keep fixed widths across resize while gaps expand evenly
        (is (= 50  (bm:x (bm:extent b1))))
        (is (= 75  (bm:x (bm:extent b2))))
        (is (= 100 (bm:x (bm:extent b3))))
        (let ((initial-gap (- (bm:x (bm:location b2))
                              (+ (bm:x (bm:location b1)) (bm:x (bm:extent b1))))))
          (process-event win :resize 800 400)
          (let ((new-gap (- (bm:x (bm:location b2))
                            (+ (bm:x (bm:location b1)) (bm:x (bm:extent b1))))))
            (is (= 50  (bm:x (bm:extent b1))))
            (is (= 75  (bm:x (bm:extent b2))))
            (is (= 100 (bm:x (bm:extent b3))))
            (is (> new-gap initial-gap))))))))

(test nesting-scene-builds-three-columns-of-labels
  "Verify :nesting creates 3 vertical columns containing the expected label counts."
  (with-fixture with-test-window (:nesting)
    (let* ((view (first (bm:submorphs (bm:current-world))))
           (row (first (bm:submorphs view)))
           (cols (bm:submorphs row)))
      (is (= 3 (length cols)))
      (is (= 3 (length (bm:submorphs (first cols)))))
      (is (= 1 (length (bm:submorphs (second cols)))))
      (is (= 4 (length (bm:submorphs (third cols))))))))

(test menu-demo-scene-selects-item-dismisses-and-reopens
  "Verify :menu-demo opens with a pop-up menu, updates status on click, and reopens via button."
  (with-fixture with-test-window (:menu-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (status-label (second (bm:submorphs view)))
           (toolbar (first (bm:submorphs view)))
           (open-btn (first (bm:submorphs toolbar))))
      (is (null (bm:active-menus world)))
      (is (string= "Choose an item from the menu" (bm:contents status-label)))

      ;; Click "Open Menu" button to pop the menu up
      (multiple-value-bind (bx by) (bm:morph-global-offset open-btn)
        (click-at win (+ bx 10) (+ by 10)))
      (is (= 1 (length (bm:active-menus world))))

      (let* ((menu (first (bm:active-menus world)))
             (items (remove-if-not (lambda (m) (typep m 'bm:menu-item-morph))
                                   (bm:submorphs menu)))
             (inform-item (find "Inform" items :key #'bm:label :test #'string=)))
        (is-true inform-item)

        ;; Click "Inform" inside the pop-up menu
        (multiple-value-bind (ix iy) (bm:morph-global-offset inform-item)
          (click-at win (+ ix 6) (+ iy 6)))
        (is (string= "Selected: Inform" (bm:contents status-label)))
        (is (null (bm:active-menus world)))

        ;; Click "Open Menu" button again to pop the menu back up
        (multiple-value-bind (bx by) (bm:morph-global-offset open-btn)
          (click-at win (+ bx 10) (+ by 10)))
        (is (= 1 (length (bm:active-menus world))))))))

(test tooltip-anchors-on-entry-and-skips-redundant-motion-redraws
  "Verify tooltip anchors at initial hover coordinates without redrawing on intra-widget motion."
  (with-fixture with-test-window (:button-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (row (first (bm:submorphs view)))
           (btn (first (bm:submorphs row)))
           (hand (bm:active-hand world)))
      (multiple-value-bind (bx by) (bm:morph-global-offset btn)
        (let ((x1 (+ bx 10))
              (y1 (+ by 10))
              (x2 (+ bx 25))
              (y2 (+ by 15)))
          ;; First entry anchors tooltip and marks redraw
          (process-event win :motion x1 y1)
          (is (eq btn (bm:active-tooltip-morph world)))
          (is (equal (cons x1 y1) (bm::tooltip-position hand)))

          ;; Clear redraw flag, then move within the same button
          (bm:clear-needs-redraw world)
          (process-event win :motion x2 y2)
          (is (equal (cons x1 y1) (bm::tooltip-position hand)))
          (is-false (bm:world-needs-redraw-p world)))))))

(test checkbox-demo-scene-toggles-options-and-updates-status
  "Verify :checkbox-demo sets title, reflects initial checkbox states, and toggles on click."
  (with-fixture with-test-window (:checkbox-demo)
    (is (string= "Checkbox Demo" (dm:scene-window-title)))
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (panel (first (bm:submorphs view)))
           (status-label (second (bm:submorphs view)))
           (checkboxes (bm:submorphs panel)))
      (destructuring-bind (cb-a cb-b cb-c) checkboxes
        (is-false (funcall (bm:state-selector cb-a)))
        (is-true  (funcall (bm:state-selector cb-b)))
        (is-false (funcall (bm:state-selector cb-c)))
        (is (string= "Selected: Tooltips" (bm:contents status-label)))

        ;;Click first checkbox ("Show Grid")
        (multiple-value-bind (cx cy) (bm:morph-global-offset cb-a)
          (click-at win (+ cx 6) (+ cy 6)))

        (is-true (funcall (bm:state-selector cb-a)))
        (is (string= "Selected: Grid, Tooltips" (bm:contents status-label)))))))

(test checkbox-demo-scene-toggles-second-and-third-checkboxes
  "Verify clicking the second and third checkboxes in :checkbox-demo updates state and status."
  (with-fixture with-test-window (:checkbox-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (panel (first (bm:submorphs view)))
           (status-label (second (bm:submorphs view)))
           (checkboxes (bm:submorphs panel)))
      (destructuring-bind (cb-a cb-b cb-c) checkboxes
        (declare (ignore cb-a))
        (is-true  (funcall (bm:state-selector cb-b)))
        (is-false (funcall (bm:state-selector cb-c)))
        (is (string= "Selected: Tooltips" (bm:contents status-label)))

        ;; Click second checkbox ("Enable Tooltips") to toggle it off
        (multiple-value-bind (bx by) (bm:morph-global-offset cb-b)
          (click-at win (+ bx 6) (+ by 6)))
        (is-false (funcall (bm:state-selector cb-b)))
        (is (string= "Selected: None" (bm:contents status-label)))

        ;; Click third checkbox ("Auto-save") to toggle it on
        (multiple-value-bind (cx cy) (bm:morph-global-offset cb-c)
          (click-at win (+ cx 6) (+ cy 6)))
        (is-true (funcall (bm:state-selector cb-c)))
        (is (string= "Selected: Auto-save" (bm:contents status-label)))))))

(test moving-between-checkboxes-switches-hover-and-tooltip-anchor
  "Verify moving from one checkbox to another transfers hover and updates the tooltip anchor."
  (with-fixture with-test-window (:checkbox-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (panel (first (bm:submorphs view)))
           (checkboxes (bm:submorphs panel)))
      (destructuring-bind (cb-a cb-b cb-c) checkboxes
        (declare (ignore cb-c))
        (multiple-value-bind (ax ay) (bm:morph-global-offset cb-a)
          (multiple-value-bind (bx by) (bm:morph-global-offset cb-b)
            (let ((x1 (+ ax 6))
                  (y1 (+ ay 6))
                  (x2 (+ bx 6))
                  (y2 (+ by 6)))
              (process-event win :motion x1 y1)
              (is-true (bm::mouse-is-over cb-a))
              (is-false (bm::mouse-is-over cb-b))
              (is (eq cb-a (bm:active-tooltip-morph world)))
              (is (equal (cons x1 y1)
                         (bm::tooltip-position (bm:active-hand world))))

              (process-event win :motion x2 y2)
              (is-false (bm::mouse-is-over cb-a))
              (is-true (bm::mouse-is-over cb-b))
              (is (eq cb-b (bm:active-tooltip-morph world)))
              (is (equal (cons x2 y2)
                         (bm::tooltip-position (bm:active-hand world)))))))))))

(defun checkbox-demo-parts ()
  "Return (VALUES WORLD VIEW PANEL STATUS-LABEL CHECKBOXES) for the current :checkbox-demo scene."
  (let* ((world (bm:current-world))
         (view (first (bm:submorphs world)))
         (panel (first (bm:submorphs view)))
         (status-label (second (bm:submorphs view)))
         (checkboxes (bm:submorphs panel)))
    (values world view panel status-label checkboxes)))

(defun click-at (win x y &optional (button 1))
  "Simulate a mouse button press and release at (X, Y) on WIN."
  (process-event win :pressed button x y)
  (process-event win :released button x y))

(test motion-enter-and-leaving-to-empty-space-clears-tooltip
  "Verify :motion-enter activates hover/tooltip and moving to empty space clears them."
  (with-fixture with-test-window (:checkbox-demo)
    (multiple-value-bind (world view panel status-label checkboxes)
        (checkbox-demo-parts)
      (declare (ignore view panel status-label))
      (let ((hand (bm:active-hand world)))
        (destructuring-bind (cb-a cb-b cb-c) checkboxes
          (declare (ignore cb-b cb-c))
          (multiple-value-bind (ax ay) (bm:morph-global-offset cb-a)
            (let ((hover-x (+ ax 6))
                  (hover-y (+ ay 6))
                  ;; Pick a point inside view/world well clear of panel (320x130)
                  (empty-x 550)
                  (empty-y 350))
              (process-event win :motion-enter hover-x hover-y)
              (is-true (bm::mouse-is-over cb-a))
              (is (eq cb-a (bm:active-tooltip-morph world)))
              (is (eq cb-a (bm::tooltip-morph hand)))
              (is (equal (cons hover-x hover-y) (bm::tooltip-position hand)))

              (process-event win :motion empty-x empty-y)
              (is-false (bm::mouse-is-over cb-a))
              (is (null (bm:active-tooltip-morph world)))
              (is (null (bm::tooltip-morph hand)))
              (is (null (bm::tooltip-position hand))))))))))

(test motion-leave-clears-checkbox-hover-and-tooltip
  "Verify :motion-leave clears checkbox hover state and active tooltip anchor."
  (with-fixture with-test-window (:checkbox-demo)
    (multiple-value-bind (world view panel status-label checkboxes)
        (checkbox-demo-parts)
      (declare (ignore view panel status-label))
      (let ((hand (bm:active-hand world)))
        (destructuring-bind (cb-a cb-b cb-c) checkboxes
          (declare (ignore cb-a cb-c))
          (multiple-value-bind (bx by) (bm:morph-global-offset cb-b)
            (process-event win :motion (+ bx 6) (+ by 6))
            (is-true (bm::mouse-is-over cb-b))
            (is (eq cb-b (bm::tooltip-morph hand)))

            (process-event win :motion-leave)
            (is-false (bm::mouse-is-over cb-b))
            (is (null (bm:active-tooltip-morph world)))
            (is (null (bm::tooltip-morph hand)))
            (is (null (bm::tooltip-position hand)))))))))

;;; ======================= resize =============================================
(test process-event-resize-updates-world-and-proportional-children
      "Verify :resize updates *window-size*, world extent, and proportional children."
      (with-fixture with-test-window (:greeting)
        (let* ((world (bm:current-world))
               (panel (make-instance 'bm:boxed-morph
                                     :extent (make-instance 'bm:extent :x 100 :y 100)
                                     :layout-spec (make-instance 'bm:layout-spec
                                                                 :proportional-width 0.5
                                                                 :proportional-height 0.5))))
          (bm:add-morph world panel)
          (process-event win :resize 800 500)
          (is (equal '(800 . 500) bm:*window-size*))
          (is (= 800 (bm:x (bm:extent world))))
          (is (= 500 (bm:y (bm:extent world))))
          (is (= 400 (bm:x (bm:extent panel))))
          (is (= 250 (bm:y (bm:extent panel)))))))

(test resize-updates-damage-clamping-and-visibility-bounds
  "Verify damage clamping and morph-visible-p track viewport changes after :resize."
  (with-fixture with-test-window (:greeting)
    (let* ((world (bm:current-world))
           (m-700 (make-instance 'bm:boxed-morph
                                 :location (make-instance 'bm:location :x 700 :y 20)
                                 :extent (make-instance 'bm:extent :x 50 :y 40))))
      (bm:add-morph world m-700)
      ;; At 600x400: x=700..750 is offscreen, and (580, 390, 50, 40) clamps to w=20, h=10
      (is-false (bm::morph-visible-p m-700 0 0))
      (bm:clear-needs-redraw world)
      (bm:record-damage-rect world 580 390 50 40)
      (is (equal (first (bm:damage-recorder world))
                 '(:x 580 :y 390 :w 20 :h 10)))

      ;; After resize to 800x400: x=700..750 is visible, and (580, 390, 50, 40) keeps w=50 and clamps h=10
      (process-event win :resize 800 400)
      (is-true (bm::morph-visible-p m-700 0 0))
      (bm:clear-needs-redraw world)
      (bm:record-damage-rect world 580 390 50 40)
      (is (equal (first (bm:damage-recorder world))
                 '(:x 580 :y 390 :w 50 :h 10))))))

(test timer-demo-scene-steps-and-fires-alarm
  "Verify :timer-demo steps periodically and updates banner when alarm is due."
  (with-fixture with-test-window (:timer-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (status (first (bm:submorphs view)))
           (banner (second (bm:submorphs view)))
           (t0 (bm:morphic-now-ms)))
      (is (string= "Ticks: 0" (bm:contents status)))
      (is (string= "Alarm: pending" (bm:contents banner)))

      ;; Advance 500ms: first step runs, alarm not yet due
      (process-event win :timeout (+ t0 500))
      (is (string= "Ticks: 1" (bm:contents status)))
      (is (string= "Alarm: pending" (bm:contents banner)))

      ;; Advance to +1500ms: alarm fires and updates banner
      (process-event win :timeout (+ t0 1500))
      (is (string= "Alarm: fired!" (bm:contents banner))))))

(test timer-demo-pause-resume-and-reset-controls
  "Verify Pause/Resume gates stepping and Reset Timer resets ticks and re-arms alarm."
  (with-fixture with-test-window (:timer-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (status (first (bm:submorphs view)))
           (banner (second (bm:submorphs view)))
           (toggle-btn (third (bm:submorphs view)))
           (reset-btn (fourth (bm:submorphs view)))
           (t0 (bm:morphic-now-ms)))
      (process-event win :timeout (+ t0 500))
      (is (= 1 (dm::tick-count status)))

      ;; Pause stepping
      (multiple-value-bind (bx by) (bm:morph-global-offset toggle-btn)
        (click-at win (+ bx 10) (+ by 10)))
      (is (string= "Resume" (bm:label toggle-btn)))
      (process-event win :timeout (+ t0 1000))
      (is (= 1 (dm::tick-count status)))

      ;; Resume stepping and advance to alarm
      (multiple-value-bind (bx by) (bm:morph-global-offset toggle-btn)
        (click-at win (+ bx 10) (+ by 10)))
      (is (string= "Pause" (bm:label toggle-btn)))
      (process-event win :timeout (+ t0 1500))
      (is (string= "Alarm: fired!" (bm:contents banner)))

      ;; Reset timer and verify fresh alarm cycle
      (multiple-value-bind (rx ry) (bm:morph-global-offset reset-btn)
        (click-at win (+ rx 10) (+ ry 10)))
      (is (= 0 (dm::tick-count status)))
      (is (string= "Ticks: 0" (bm:contents status)))
      (is (string= "Alarm: pending" (bm:contents banner)))
      (process-event win :timeout (+ t0 3000))
      (is (string= "Alarm: fired!" (bm:contents banner))))))

(defun step-timeout-event (win now-ms)
  "Send a :timeout event at NOW-MS and return (VALUES REDRAW-CALLED-P DAMAGE-RECTS)."
  (let ((redraw-called-p nil)
        (captured-rects nil)
        (orig-hook dm::*after-redraw-event-hook*)
        (world (bm:current-world)))
    (setf dm::*after-redraw-event-hook*
          (lambda (lisp-window event &key detail)
            (setf redraw-called-p t
                  captured-rects (copy-tree (and world (bm:damage-recorder world))))
            (funcall orig-hook lisp-window event :detail detail)))
    (unwind-protect
        (progn
          (process-event win :timeout now-ms)
          (values redraw-called-p captured-rects))
      (setf dm::*after-redraw-event-hook* orig-hook))))

(test process-event-timeout-end-to-end-damage-and-redraw
  "Verify :timeout records morph damage, triggers redraw hook on updates, and stays quiet when idle."
  (with-fixture with-test-window (:timer-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (status (first (bm:submorphs view)))
           (banner (second (bm:submorphs view)))
           (t0 (bm:morphic-now-ms)))
      (bm:clear-needs-redraw world)

      ;; No-op tick before 500ms interval: no damage and no redraw hook
      (multiple-value-bind (redrawn-p rects)
          (step-timeout-event win (+ t0 200))
        (is-false redrawn-p)
        (is (null rects))
        (is (= 0 (dm::tick-count status))))

      ;; Due step at +500ms: updates status, records its global damage rect, and calls redraw hook
      (multiple-value-bind (sx sy) (bm:morph-global-offset status)
        (let ((expected-status-rect (list :x sx :y sy
                                          :w (bm:x (bm:extent status))
                                          :h (bm:y (bm:extent status)))))
          (multiple-value-bind (redrawn-p rects)
              (step-timeout-event win (+ t0 500))
            (is-true redrawn-p)
            (is (equal (list expected-status-rect) rects))
            (is (string= "Ticks: 1" (bm:contents status))))))

      ;; Clear dirty rects, then advance to +1500ms so alarm fires and damages banner
      (bm:clear-needs-redraw world)
      (multiple-value-bind (bx by) (bm:morph-global-offset banner)
        (let ((expected-banner-rect (list :x bx :y by
                                          :w (bm:x (bm:extent banner))
                                          :h (bm:y (bm:extent banner)))))
          (multiple-value-bind (redrawn-p rects)
              (step-timeout-event win (+ t0 1500))
            (is-true redrawn-p)
            (is (string= "Alarm: fired!" (bm:contents banner)))
            (is-true (find expected-banner-rect rects :test #'equal))))))))

(test render-world-uses-morph-color-or-default-grey
  "Verify render-world paints world-morph's custom color or defaults to grey."
  (let ((w-default (make-instance 'bm:world-morph))
        (w-white   (make-instance 'bm:world-morph :color "white"))
        (drawn-colors '()))
    (let ((orig-fn (symbol-function 'bm::draw-box-rect)))
      (setf (symbol-function 'bm::draw-box-rect)
            (lambda (x y w h color)
              (declare (ignore x y w h))
              (push color drawn-colors)))
      (unwind-protect
           (progn
             (bm:render-world w-default)
             (bm:render-world w-white)
             (is (equal '("white" "grey") drawn-colors)))
        (setf (symbol-function 'bm::draw-box-rect) orig-fn)))))

(test selection-menu-demo-selects-color-updates-ui-and-reopens
  "Verify :selection-menu-demo picks a color, updates button/status/view, and reopens."
  (with-fixture with-test-window (:selection-menu-demo)
    (let* ((world (bm:current-world))
           (view (first (bm:submorphs world)))
           (toolbar (first (bm:submorphs view)))
           (status-label (second (bm:submorphs view)))
           (select-btn (first (bm:submorphs toolbar))))
      (is (null (bm:active-menus world)))
      (is (string= "Select Color" (bm:label select-btn)))
      (is (string= "" (bm:contents status-label)))

      ;; Open the selection menu via the button
      (multiple-value-bind (bx by) (bm:morph-global-offset select-btn)
        (click-at win (+ bx 10) (+ by 10)))
      (is (= 1 (length (bm:active-menus world))))

      (let* ((menu (first (bm:active-menus world)))
             (items (remove-if-not (lambda (m) (typep m 'bm:menu-item-morph))
                                   (bm:submorphs menu)))
             (blue-item (find "The Blue dot" items :key #'bm:label :test #'string=)))
        (is-true blue-item)

        (multiple-value-bind (ix iy) (bm:morph-global-offset blue-item)
          (click-at win (+ ix 6) (+ iy 6)))
        (is (string= "blue" (bm:label select-btn)))
        (is (string= "blue" (bm:color view)))
        (is (string= "You selected The Blue dot." (bm:contents status-label)))
        (is (null (bm:active-menus world)))

        (multiple-value-bind (bx by) (bm:morph-global-offset select-btn)
          (click-at win (+ bx 10) (+ by 10)))
        (is (= 1 (length (bm:active-menus world))))))))

(test greeting-label-expands-for-long-text
      "Verify greeting-label width grows so long greeted text stays within its yellow box."
      (with-fixture with-test-window (:greeting)
        (let* ((model (bm:the-model))
               (world (bm:current-world))
               (view (first (bm:submorphs world)))
               (greeting-lbl (second (bm:submorphs view)))
               (initial-w (bm:x (bm:extent greeting-lbl)))
               (long-msg "Ala ma kota, a Ola ma psa. Azor to pies Ali. ale ala me tez psa. As to pies Ali."))
          (setf (dm:entered model) long-msg)
          (dm:greet-me model)
          (is (> (bm:x (bm:extent greeting-lbl)) initial-w))
          (is (>= (bm:x (bm:extent greeting-lbl))
                  (ceiling (bm:safe-text-advance-width greeting-lbl long-msg)))))))

(test default-after-redraw-hook-flushes-world-damage-rects
  "Verify the default *after-redraw-event-hook* in demo-morphenator flushes
recorded damage rects to gui-drawing:*last-damage-rects* during redraw and clears world damage state."
  (let* ((dm:*scene* :timer-demo)
         (win (dm:main :testing t))
         (orig-draw (gui-app:client-draw gui-app:*client*))
         (seen-rects-during-draw :not-called))
    (setf (gui-app:client-draw gui-app:*client*)
          (lambda (w)
            (setf seen-rects-during-draw gui-drawing:*last-damage-rects*)
            (when orig-draw
              (funcall orig-draw w))))
    (unwind-protect
         (progn
           (process-event win :resize 600 400)
           (let* ((world (bm:current-world))
                  (view (first (bm:submorphs world)))
                  (status (first (bm:submorphs view)))
                  (t0 (bm:morphic-now-ms)))
             (multiple-value-bind (sx sy) (bm:morph-global-offset status)
               (let ((expected-rect (list :x sx :y sy
                                          :w (bm:x (bm:extent status))
                                          :h (bm:y (bm:extent status)))))
                 (process-event win :timeout (+ t0 500))
                 (is (equal (list expected-rect) seen-rects-during-draw))
                 (is-false (bm:world-needs-redraw-p world))
                 (is (null (bm:damage-recorder world)))
                 (is (null (gui-window:pending-damage win)))))))
      (setf gui-app:*client* nil
            gui-app:*lisp-app* nil
            bm:*basic-morphenator-model* nil
            boxes:*model* nil
            bm:*environment* nil
            bm:*window-size* nil))))

(test default-after-redraw-hook-handles-flagged-full-redraw
  "Verify flagged redraw without recorded rects triggers a full redraw (NIL last-damage-rects)
and clears needs-redraw-p."
  (let* ((dm:*scene* :greeting)
         (win (dm:main :testing t)))
    (unwind-protect
         (progn
           (process-event win :resize 600 400)
           (let ((world (bm:current-world)))
             (bm:clear-needs-redraw world)
             (bm:mark-needs-redraw world)
             (setf (bm:damage-recorder world) nil)
             (process-event win :timeout 0)
             (is (null gui-drawing:*last-damage-rects*))
             (is-false (bm:world-needs-redraw-p world))
             (is (null (gui-window:pending-damage win)))))
      (setf gui-app:*client* nil
            gui-app:*lisp-app* nil
            bm:*basic-morphenator-model* nil
            boxes:*model* nil
            bm:*environment* nil
            bm:*window-size* nil))))

(defun list-demo-parts ()
  "Return (VALUES WORLD VIEW COLOR-LIST ENTRY-ROW NEW-COLOR-ENTRY ADD-BTN DELETE-BTN SELECTED-LABEL)
for the current :list-demo scene."
  (let* ((world (bm:current-world))
         (view (first (bm:submorphs world)))
         (submorphs (bm:submorphs view))
         (color-list (first submorphs))
         (entry-row (second submorphs))
         (delete-btn (third submorphs))
         (selected-label (fourth submorphs))
         (row-subs (bm:submorphs entry-row))
         (new-color-entry (first row-subs))
         (add-btn (second row-subs)))
    (values world view color-list entry-row new-color-entry add-btn delete-btn selected-label)))

(test list-demo-initial-state-and-keyboard-navigation
  "Verify :list-demo initializes selection, navigates with arrow/home/end keys,
and marks world damage on selection change."
  (with-fixture with-test-window (:list-demo)
    (is (string= "List Demo" (dm:scene-window-title)))
    (multiple-value-bind (world view color-list entry-row new-color-entry add-btn delete-btn selected-label)
        (list-demo-parts)
      (declare (ignore entry-row new-color-entry add-btn delete-btn))
      (let ((model (bm:the-model)))
        (is (typep model 'dm::list-demo-model))
        (is (typep color-list 'bm:pluggable-list-morph))
        (is (= 1 (bm:list-selected-index color-list)))
        (is (string= "blue" (bm:color view)))
        (is (string= "You selected blue." (bm::label-text selected-label)))

        ;; Focus the list and step down with Down arrow
        (setf (bm:world-keyboard-focus world) color-list)
        (bm:clear-needs-redraw world)
        (process-event win :key-pressed "" "Down" 0 nil)
        (is (= 2 (bm:list-selected-index color-list)))
        (is (string= "green" (bm:color view)))
        (is (string= "You selected green." (bm::label-text selected-label)))
        (is-true (bm:world-needs-redraw-p world))
        (is-true (consp (bm:damage-recorder world)))

        ;; Jump to end with End key
        (process-event win :key-pressed "" "End" 0 nil)
        (is (= (length (bm:list-items color-list))
               (bm:list-selected-index color-list)))
        (is (string= "yellow" (bm:color view)))

        ;; Jump back to start with Home key
        (process-event win :key-pressed "" "Home" 0 nil)
        (is (= 1 (bm:list-selected-index color-list)))
        (is (string= "blue" (bm:color view)))))))

(test list-demo-add-and-delete-colors-updates-list-and-view
  "Verify typing a new color and clicking Add appends and selects it,
and clicking Delete Selected Color removes it and updates selection."
  (with-fixture with-test-window (:list-demo)
    (multiple-value-bind (world view color-list entry-row new-color-entry add-btn delete-btn selected-label)
        (list-demo-parts)
      (declare (ignore world entry-row))
      (let ((initial-count (length (dm::colors (bm:the-model)))))
        ;; Focus text entry, type "teal", and click Add
        (multiple-value-bind (ex ey) (bm:morph-global-offset new-color-entry)
          (click-at win (+ ex 8) (+ ey 8)))
        (dolist (ch '("t" "e" "a" "l"))
          (process-event win :key-pressed ch ch 0 nil))
        (is-true (dm::list-demo-can-add-p (bm:the-model)))

        (multiple-value-bind (ax ay) (bm:morph-global-offset add-btn)
          (click-at win (+ ax 8) (+ ay 8)))
        (is (= (1+ initial-count) (length (dm::colors (bm:the-model)))))
        (is (string= "teal" (nth (1- (bm:list-selected-index color-list))
                                 (dm::colors (bm:the-model)))))
        (is (string= "teal" (bm:color view)))
        (is (string= "You selected teal." (bm::label-text selected-label)))

        ;; Click Delete Selected Color to remove "teal"
        (multiple-value-bind (dx dy) (bm:morph-global-offset delete-btn)
          (click-at win (+ dx 10) (+ dy 10)))
        (is (= initial-count (length (dm::colors (bm:the-model)))))
        (is-false (member "teal" (dm::colors (bm:the-model)) :test #'string=))))))

(test list-demo-keyboard-selection-records-and-flushes-damage
  "Verify pressing Down in :list-demo records non-empty damage rects and flushes
them through *after-redraw-event-hook* to gui-drawing:*last-damage-rects*."
  (with-fixture with-test-window (:list-demo)
    (multiple-value-bind (world view color-list entry-row new-color-entry add-btn delete-btn selected-label)
        (list-demo-parts)
      (declare (ignore view entry-row new-color-entry add-btn delete-btn selected-label))
      (setf (bm:world-keyboard-focus world) color-list)
      (bm:clear-needs-redraw world)
      (multiple-value-bind (redrawn-p pre-flush-rects seen-during-draw)
          (capture-flushed-damage-event
           win
           (lambda ()
             (process-event win :key-pressed "" "Down" 0 nil)))
        (is-true redrawn-p)
        (is-true (consp pre-flush-rects))
        (is (equal pre-flush-rects seen-during-draw))
        (is-false (bm:world-needs-redraw-p world))
        (is (null (bm:damage-recorder world)))
        (is (null (gui-window:pending-damage win)))))))

(test list-demo-add-and-delete-flush-damage-and-clear-state
  "Verify adding and deleting a color in :list-demo triggers redraw, flushes
damage rects, and leaves world and window damage state clean."
  (with-fixture with-test-window (:list-demo)
    (multiple-value-bind (world view color-list entry-row new-color-entry add-btn delete-btn selected-label)
        (list-demo-parts)
      (declare (ignore view color-list entry-row selected-label))
      (let ((model (bm:the-model)))
        (multiple-value-bind (ex ey) (bm:morph-global-offset new-color-entry)
          (click-at win (+ ex 8) (+ ey 8)))
        (dolist (ch '("p" "u" "r" "p" "l" "e"))
          (process-event win :key-pressed ch ch 0 nil))
        (is-true (dm::list-demo-can-add-p model))

        (bm:clear-needs-redraw world)
        (multiple-value-bind (ax ay) (bm:morph-global-offset add-btn)
          (multiple-value-bind (redrawn-p pre-flush-rects seen-during-draw)
              (capture-flushed-damage-event
               win
               (lambda ()
                 (click-at win (+ ax 8) (+ ay 8))))
            (is-true redrawn-p)
            (is-true (consp pre-flush-rects))
            (is (equal pre-flush-rects seen-during-draw))
            (is-false (bm:world-needs-redraw-p world))
            (is (null (bm:damage-recorder world)))
            (is (null (gui-window:pending-damage win)))))

        (bm:clear-needs-redraw world)
        (multiple-value-bind (dx dy) (bm:morph-global-offset delete-btn)
          (multiple-value-bind (redrawn-p pre-flush-rects seen-during-draw)
              (capture-flushed-damage-event
               win
               (lambda ()
                 (click-at win (+ dx 10) (+ dy 10))))
            (is-true redrawn-p)
            (is-true (consp pre-flush-rects))
            (is (equal pre-flush-rects seen-during-draw))
            (is-false (bm:world-needs-redraw-p world))
            (is (null (bm:damage-recorder world)))
            (is (null (gui-window:pending-damage win)))))))))

(defun capture-flushed-damage-event (win fn)
  "Invoke FN while capturing *after-redraw-event-hook* redraws, damage rects
recorded before flushing, and gui-drawing:*last-damage-rects* observed during draw."
  (declare (ignore win))
  (let* ((world (bm:current-world))
         (orig-hook dm::*after-redraw-event-hook*)
         (orig-draw (gui-app:client-draw gui-app:*client*))
         (redraw-called-p nil)
         (pre-flush-rects nil)
         (seen-during-draw :not-called))
    (setf (gui-app:client-draw gui-app:*client*)
          (lambda (w)
            (when gui-drawing:*last-damage-rects*
              (setf seen-during-draw (copy-tree gui-drawing:*last-damage-rects*)))
            (when orig-draw
              (funcall orig-draw w))))
    (setf dm::*after-redraw-event-hook*
          (lambda (lisp-window event &key detail)
            (declare (ignore event detail))
            (setf redraw-called-p t)
            (let ((recorded (and world (bm:damage-recorder world))))
              (when recorded
                (setf pre-flush-rects (copy-tree recorded)))
              (when (and world lisp-window
                         (or recorded
                             (bm:world-needs-redraw-p world)
                             (gui-window:pending-damage lisp-window)))
                (when recorded
                  (bm:flush-world-damage-to-window world lisp-window))
                (gui-window:redraw-canvas lisp-window)))))
    (unwind-protect
         (progn
           (funcall fn)
           (values redraw-called-p pre-flush-rects seen-during-draw))
      (setf dm::*after-redraw-event-hook* orig-hook
            (gui-app:client-draw gui-app:*client*) orig-draw))))
