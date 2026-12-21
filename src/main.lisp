(declaim (optimize (speed 1) (safety 3) (debug 3)))

;; (ql:quickload :demo-morphenator)
(in-package #:demo-morphenator)
;; (main)

(defparameter *default-display-host* nil
  "Active MC:DISPLAY-HOST instance used by DEMO-MORPHENATOR.")

(defun monotonic-ms ()
  (truncate (* 1000 (/ (get-internal-real-time)
                       internal-time-units-per-second))))

(defvar *after-redraw-event-hook*
  (lambda (host event &key detail)
    (declare (ignore event detail))
    (let ((w (bm:current-world)))
      (when (and w host)
        (unless (bm:flush-world-damage-to-window w host)
          (mc:flush-damage host))
        (when (typep host 'gtk4-display-host)
          (mc:request-redraw host)))))
  "Called when PROCESS-EVENT determines a redraw is needed.")

(defun handle-alt-shortcut (entered model text-morph)
  "Run a registered ALT shortcut for ENTERED. Return T if handled, NIL otherwise."
  (cond ((equal entered "r")
         (warn "refresh the init-ui")
         (when (typep model 'greeting-model)
           (activate-world model (init-gui model)))
         t)
        (t nil)))

(defun handle-text-morph-key (text-morph entered key-name shift-p ctrl-p alt-p)
  "Handle keys specific to an active text-morph. Returns T if handled, NIL otherwise."
  (cond
    ((and ctrl-p (string-equal entered "a"))
     (setf (selection-start text-morph) 0
           (cursor-pos text-morph) (length (widget-text text-morph)))
     t)
    ((string-equal key-name "Left")
     (move-text-cursor text-morph (1- (cursor-pos text-morph)) shift-p)
     t)
    ((string-equal key-name "Right")
     (move-text-cursor text-morph (1+ (cursor-pos text-morph)) shift-p)
     t)
    ((string-equal key-name "Home")
     (move-text-cursor text-morph 0 shift-p)
     t)
    ((string-equal key-name "End")
     (move-text-cursor text-morph (length (widget-text text-morph)) shift-p)
     t)
    ((string-equal key-name "Delete")
     (delete-char-at-cursor text-morph)
     t)
    ((backspace-key-p key-name)
     (delete-before-cursor text-morph)
     t)
    ;; Don't insert printable characters while ALT is held — they're app shortcuts.
    ((and (not alt-p)
          (printable-input-p entered ctrl-p))
     (insert-at-cursor text-morph entered)
     t)
    (t nil)))

(defmethod handle-key-pressed (entered key-name key-code mods host)
  (declare (ignore key-code host))
  (let* ((model (the-model))
         (world (current-world))
         (focus (and world (world-keyboard-focus world)))
         (text-morph (active-text-morph))
         (shift-p (and (listp mods) (member :SHIFT mods)))
         (ctrl-p  (and (listp mods) (member :CTRL mods)))
         (alt-p   (and (listp mods) (member :ALT mods))))
    (cond
      ((and alt-p (handle-alt-shortcut entered model text-morph))
       (when text-morph (record-morph-damage text-morph))
       (when world (mark-needs-redraw world))
       t)
      ((and text-morph
            (handle-text-morph-key text-morph entered key-name shift-p ctrl-p alt-p))
       (record-morph-damage text-morph)
       t)
      ((and (typep focus 'pluggable-list-morph)
            (not ctrl-p)
            (not alt-p)
            (handle-list-key-pressed focus entered key-name))
       (record-morph-damage focus)
       (when world (mark-needs-redraw world))
       t)
      ((return-key-p key-name entered)
       (when (typep model 'greeting-model)
         (greet-me model)
         (when world (mark-needs-redraw world))
         t))
      (t nil))))

(defun %teardown-world (world)
  "Unregister steppers, cancel pending alarms, and clear transient state on WORLD."
  (when world
    (when (fboundp 'bm:unregister-all-steps)
      (bm:unregister-all-steps world))
    (when (fboundp 'bm:cancel-all-alarms)
      (bm:cancel-all-alarms world))
    (when (typep world 'world-morph)
      (setf (pressed-morph world) nil)
      (clear-tooltip-anchor world)
      (dolist (m (copy-list (active-menus world)))
        (dismiss-menu m)))))

(defun handle-menu-action (action)
  (cond
    ((equalp action "new")
     (format t "menu selected new~%")
     (let ((model (the-model))
           (old-world (current-world)))
       (%teardown-world old-world)
       (when model
         (let ((new-world (activate-world model (init-gui model))))
           (when (and new-world (consp *window-size*))
             (let ((w (car *window-size*))
                   (h (cdr *window-size*)))
               (when (and (numberp w) (numberp h) (plusp w) (plusp h))
                 (resize new-world w h)
                 (record-damage-rect new-world 0 0 w h))))))))
    ((equalp action "quit")
     (format t "menu selected quit~%")
     (%teardown-world (current-world))
     (let ((host *default-display-host*))
       (when (typep host 'gtk4-display-host)
         (let ((app (gtk-app host))
               (win (gtk-window host)))
           (when win
             (gtk4:window-close win))
           (when app
             (loop for aw = (gtk4:application-active-window app)
                   until (null aw)
                   do (gtk4:window-close aw)))))))
    ((equalp action "about")
     (format t "menu selected about~%")
     (let ((host *default-display-host*))
       (if (typep host 'gtk4-display-host)
           (present-gtk4-about-dialog host)
           (about-dialog))))
    (t
     (format t "unhandled menu action ~S~%" action))))

(defun handle-window-resize (host w h)
  (when (typep host 'mc:display-host)
    (mc:set-host-dimensions host w h))
  (setf *window-size* (cons w h))
  (let ((world (current-world)))
    (when world
      (resize world w h)
      (record-damage-rect world 0 0 w h))))

(defun dispatch-mouse-button (event args)
  (destructuring-bind ((button x y)) args
    (let ((target (or (find-the-morph x y)
                      (current-world))))
      (when target
        (handle-event-mouse-button target event button x y)))))

(defmethod process-event ((host mc:display-host) event &rest args)
  (unless (or (member event '(:timeout :motion))
              (eq *environment* :testing))
    (warn "!!! event ~S ~S" event args))

  (let ((changed-p nil))
    (case event
      (:timeout
       (let* ((w (current-world))
              (first-arg (first args))
              (now-ms (cond
                        ((numberp first-arg) first-arg)
                        ((and (listp first-arg) (numberp (first first-arg)))
                         (first first-arg))
                        (t (monotonic-ms)))))
         (when w
           (when (bm:advance-world-clock w now-ms)
             (setf changed-p t)))))
      ((:motion :motion-enter)
       (destructuring-bind ((x y)) args
         (let* ((w (current-world))
                (drag-changed (update-text-drag-selection x))
                (hover-changed (and w
                                    (process-mouse-over (the-handler)
                                                        (morphs-at w x y))))
                (tooltip-changed (and w (update-tooltip-anchor w x y))))
           (when (or drag-changed hover-changed tooltip-changed)
             (when w (mark-needs-redraw w))
             (setf changed-p t)))))
      (:motion-leave
       (let* ((w (current-world))
              (hover-changed (process-mouse-over (the-handler) nil))
              (tooltip-cleared (clear-tooltip-anchor w)))
         (when (or hover-changed tooltip-cleared)
           (when w (mark-needs-redraw w))
           (setf changed-p t))))
      (:pressed
       (let ((w (current-world)))
         (dispatch-mouse-button event args)
         (setf changed-p (and w (world-needs-redraw-p w)))))
      (:released
       (let* ((w (current-world))
              (fm (and w (world-keyboard-focus w))))
         (when (and fm (typep fm 'text-model-morph) (is-selecting fm))
           (finish-text-selection fm)
           (record-morph-damage fm))
         (dispatch-mouse-button event args)
         (setf changed-p (and w (world-needs-redraw-p w)))))
      (:resize
       (destructuring-bind ((w h)) args
         (handle-window-resize host w h)
         (setf changed-p t)))
      (:key-pressed
       (destructuring-bind ((entered key-name key-code mods)) args
         (format t "~&>>> key pressed ~S~%" (list entered key-name key-code mods))
         (when (handle-key-pressed entered key-name key-code mods host)
           (setf changed-p t))))
      (:menu-simple
       (destructuring-bind ((action)) args
         (handle-menu-action action)
         (mc:focus-host host)
         (let ((w (current-world)))
           (when w
             (mark-needs-redraw w)
             (setf changed-p t)))))
      (otherwise
       (unless (eq event :key-released)
         (warn "not handled event ~S ~S" event args))))

    (let ((w (current-world)))
      (when (or changed-p (and w (world-needs-redraw-p w)))
        (funcall *after-redraw-event-hook* host event)))))

(defmethod draw-window ((host mc:display-host))
  (declare (ignore host))
  (render-world (current-world)))

(defun scene-window-title ()
  (case *scene*
    (:button-demo           "Button Demo")
    (:selection-menu-demo   "Menu Demo")
    (:checkbox-demo         "Checkbox Demo")
    (:radio-demo            "Radio Demo")
    (:timer-demo            "Timer Demo")
    (:user-interaction-demo "User Interaction Demo")
    (:list-demo             "List Demo")
    (otherwise              "Demo of Basic-Morphenator")))

(defun initialize-application-state ()
  (let ((model (make-instance 'greeting-model)))
    (setf *basic-morphenator-model* model)
    (activate-world model (init-gui model))))

(defun start-testing-host (&key (width 600) (height 400))
  (let ((sim-host (make-instance 'mc:headless-host
                                 :width width
                                 :height height)))
    (setf *environment* :testing
          *default-display-host* sim-host
          mc:*default-host* sim-host)
    sim-host))

(defun main (&key (testing nil) (width 600) (height 400))
  (initialize-application-state)
  (if testing
      (start-testing-host :width width :height height)
      (let ((gtk-host (make-instance 'gtk4-display-host
                                     :title (scene-window-title)
                                     :width width
                                     :height height)))
        (setf *environment* :development
              *default-display-host* gtk-host
              mc:*default-host* gtk-host)
        (run-gtk4-backend gtk-host :width width :height height))))

(defun experiment ()
  (let ((sim-host (main :testing t)))
    (process-event sim-host :resize '(400 500))
    (process-event sim-host :motion-enter '(0 0))
    (process-event sim-host :motion '(10 10))
    nil))
