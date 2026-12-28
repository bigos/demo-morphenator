(declaim (optimize (speed 1) (safety 3) (debug 3)))

;; (ql:quickload :demo-morphenator)
(in-package #:demo-morphenator)
;; (main)

#|
We can use REPL to create snapshots of scenes

(render-scene-snapshot "/tmp/user-interaction.png"
:scene :user-interaction-demo
:width 600
:height 400)

(render-scene-snapshot "/tmp/list-demo.png"
:scene :list-demo
:width 600
:height 400)
|#

;;; ================= demo model ===============================================
(defclass/std greeting-model (basic-morphenator-model)
  ((entered :std "")
   (greeted :std ""))
  (:documentation "Model holding entered and greeted text for the greeting scene."))

(defgeneric greet-me (model)
  (:method ((model greeting-model))
    (setf (greeted model) (entered model))
    (refresh-world-labels (world model))))

(defun activate-world (model world)
  "Attach WORLD to MODEL when both are non-NIL, returning WORLD."
  (when (and model world)
    (setf (world model) world))
  world)

;;; ================= scene switcher & morph menu bar ==========================
(defparameter *available-scenes*
  '((:greeting              . "Greeting")
    (:row                   . "Row Default")
    (:row-left-center       . "Row Left-Center")
    (:row-center-center     . "Row Center-Center")
    (:row-center-top        . "Row Center-Top")
    (:row-proportional-fill . "Row Proportional Fill")
    (:row-proportional-gaps . "Row Proportional Gaps")
    (:nesting               . "Nesting")
    (:button-demo           . "Button Demo")
    (:menu-demo             . "Menu Demo")
    (:selection-menu-demo   . "Selection Menu Demo")
    (:checkbox-demo         . "Checkbox Demo")
    (:radio-demo            . "Radio Demo")
    (:user-interaction-demo . "User Interaction Demo")
    (:list-demo             . "List Demo")
    (:timer-demo            . "Timer Demo"))
  "Ordered alist of scene keywords and human-readable labels for the Scene menu.")

(defun switch-scene! (new-scene &key (host *default-display-host*))
  "Switch *SCENE* to NEW-SCENE, tear down the previous world, build a fresh model and
world, update window title/host, and request a redraw."
  (%teardown-world (current-world))
  (setf *scene* new-scene)
  (let* ((model (make-instance 'greeting-model))
         (_ (setf *basic-morphenator-model* model))
         (world (activate-world model (init-gui model))))
    (declare (ignore _))
    (when (and world (consp *window-size*))
      (let ((w (car *window-size*))
            (h (cdr *window-size*)))
        (when (and (numberp w) (numberp h) (plusp w) (plusp h))
          (resize world w h)
          (record-damage-rect world 0 0 w h))))
    (when (typep host 'gtk4-display-host)
      (when (gtk-window host)
        (setf (gtk4:window-title (gtk-window host)) (scene-window-title)))
      (when world
        (mark-needs-redraw world))
      (mc:request-redraw host))
    world))

(defun make-scene-picker-menu (&optional (world (current-world)))
  "Build a popup MENU-MORPH listing *AVAILABLE-SCENES*."
  (declare (ignore world))
  (let ((menu (make-instance 'menu-morph)))
    (add-menu-title menu "Scenes")
    (dolist (entry *available-scenes*)
      (destructuring-bind (scene-key . scene-label) entry
        (add-menu-item
         menu
         (if (eq scene-key *scene*)
             (format nil "* ~A" scene-label)
             scene-label)
         (lambda ()
           (switch-scene! scene-key :host *default-display-host*))
         :tooltip (format nil "Switch to ~S" scene-key))))
    menu))

(defun make-scene-menu-bar ()
  "Create a horizontal morph menu bar with New, Scene, About, and Quit actions."
  (let* ((bar (make-instance 'layout-morph
                             :color "light gray"
                             :direction :horizontal
                             :h-align :left
                             :separation 8
                             :padding-x 8
                             :padding-y 4
                             :extent (make-instance 'extent :x 580 :y 32)
                             :layout-spec (make-layout-spec :proportional-width 1.0
                                                            :fixed-height 32)))
         (new-btn (make-instance 'pluggable-button-morph
                                 :color "white"
                                 :mouse-over-color "yellow"
                                 :font '(:family "Ubuntu Mono" :size 14 :color "black")
                                 :extent (make-instance 'extent :x 72 :y 24)
                                 :label "New"
                                 :tooltip "Reset current scene"
                                 :action-selector (lambda ()
                                                    (handle-menu-action "new")
                                                    (let ((w (current-world)))
                                                      (when w
                                                        (record-morph-damage w))))))
         (scene-btn nil)
         (about-btn (make-instance 'pluggable-button-morph
                                   :color "white"
                                   :mouse-over-color "yellow"
                                   :font '(:family "Ubuntu Mono" :size 14 :color "black")
                                   :extent (make-instance 'extent :x 80 :y 24)
                                   :label "About"
                                   :tooltip "Show application info"
                                   :action-selector (lambda ()
                                                      (handle-menu-action "about")
                                                      (let ((w (current-world)))
                                                        (when w
                                                          (record-morph-damage w))))))
         (quit-btn (make-instance 'pluggable-button-morph
                                  :color "white"
                                  :mouse-over-color "yellow"
                                  :font '(:family "Ubuntu Mono" :size 14 :color "black")
                                  :extent (make-instance 'extent :x 72 :y 24)
                                  :label "Quit"
                                  :tooltip "Close menu action"
                                  :action-selector (lambda ()
                                                     (handle-menu-action "quit")
                                                     (let ((w (current-world)))
                                                       (when w
                                                         (record-morph-damage w)))))))
    (setf scene-btn
          (make-instance 'pluggable-button-morph
                         :color "white"
                         :mouse-over-color "yellow"
                         :font '(:family "Ubuntu Mono" :size 14 :color "black")
                         :extent (make-instance 'extent :x 84 :y 24)
                         :label "Scene"
                         :tooltip "Switch active scene"
                         :action-selector (lambda ()
                                            (let ((w (current-world)))
                                              (when w
                                                (multiple-value-bind (gx gy)
                                                    (morph-global-offset scene-btn)
                                                  (let* ((ext (extent scene-btn))
                                                         (bh (if (and ext (y ext)) (y ext) 24))
                                                         (popup (make-scene-picker-menu w)))
                                                    (pop-up-in-world popup w gx (+ gy bh 2)))))))))
    (add-morph bar new-btn)
    (add-morph bar scene-btn)
    (add-morph bar about-btn)
    (add-morph bar quit-btn)
    bar))

(defun menu-bar (&optional (world (current-world)))
  "Return a morph menu bar attached to WORLD when available."
  (let ((bar (make-scene-menu-bar)))
    (when world
      (add-morph world bar))
    bar))


;;; ================= scene helper =============================================
(defmacro with-scene-world ((world-var view-var
                             &key (h-align :left)
                                  (separation 10)
                                  (refresh-labels-p t)
                                  (include-menu-bar-p t))
                            &body body)
  "Create a root WORLD-MORPH and full-viewport vertical LAYOUT-MORPH VIEW-VAR,
attach an optional top menu bar to WORLD (not VIEW-VAR) so VIEW-VAR contains
only the scene's own children, execute BODY inside WITH-DEFERRED-LAYOUT,
refresh labels if requested, and return WORLD-VAR."
  `(let* ((,world-var (make-instance 'world-morph))
          (,view-var (make-instance 'layout-morph
                                    :color "pink"
                                    :direction :vertical
                                    :h-align ,h-align
                                    :padding-x 10
                                    :padding-y 10
                                    :separation ,separation
                                    :extent (make-instance 'extent :x 600 :y
                                                           ,(if include-menu-bar-p 368 400))
                                    :layout-spec (make-instance 'layout-spec
                                                                :proportional-width 1.0))))
     (with-deferred-layout ()
       (add-morph ,world-var ,view-var)
       ,@(when include-menu-bar-p
           `((let ((bar (make-scene-menu-bar)))
               (setf (location bar) (make-instance 'location :x 0 :y 0)
                     (extent bar) (make-instance 'extent :x 600 :y 32))
               (setf (location ,view-var) (make-instance 'location :x 0 :y 32))
               (add-morph ,world-var bar))))
       ,@body)
     ,@(when refresh-labels-p
         `((refresh-world-labels ,world-var)))
     ,world-var))

;;; ================= init gui =================================================
(defparameter *scene* :timer-demo
  "Scene built by INIT-GUI:
  :greeting, :row, :row-left-center, :row-center-center, :row-center-top,
  :row-proportional-fill, :row-proportional-gaps, :nesting, :button-demo,
  :menu-demo, :selection-menu-demo, :checkbox-demo, :radio-demo,
  :user-interaction-demo, :list-demo, or :timer-demo.")

(defgeneric init-gui (model))

(defmethod init-gui ((model basic-morphenator-model))
  (ecase *scene*
    (:greeting              (build-greeting-scene model))
    (:row                   (build-row-default-scene model))
    (:row-left-center       (build-row-left-center-scene model))
    (:row-center-center     (build-row-center-center-scene model))
    (:row-center-top        (build-row-center-top-scene model))
    (:row-proportional-fill (build-row-proportional-fill-scene model))
    (:row-proportional-gaps (build-row-proportional-gaps-scene model))
    (:nesting               (build-nesting-scene model))
    (:button-demo           (build-button-demo-scene model))
    (:menu-demo             (build-menu-demo-scene model))
    (:selection-menu-demo   (build-selection-menu-demo-scene model))
    (:checkbox-demo         (build-checkbox-demo-scene model))
    (:radio-demo            (build-radio-demo-scene model))
    (:user-interaction-demo (build-user-interaction-demo-scene model))
    (:list-demo             (build-list-demo-scene model))
    (:timer-demo            (build-timer-demo-world))))

;;; https://drcuis.github.io/DesignGUI/Quick-Start.html
(defun build-greeting-scene (model)
  (with-scene-world (world view :h-align :center :separation 10)
    (let ((row (make-instance 'layout-morph
                              :color "orange"
                              :direction :horizontal
                              :separation 8
                              :padding-x 6
                              :extent (make-instance 'extent :x 580 :y 30)
                              :layout-spec (make-layout-spec :proportional-width 1.0
                                                             :fixed-height 30)))
          (label (make-instance 'label-morph
                                :color "blue"
                                :font '(:family "Ubuntu Mono" :size 15 :color "white")
                                :layout-spec (make-layout-spec :fixed-width 80)
                                :contents "Name:"))
          (input (make-instance 'text-model-morph
                                :color "white"
                                :extent (make-instance 'extent :x 50 :y 30)
                                :layout-spec (make-layout-spec :proportional-width 1.0)
                                :model model
                                :text-getter #'entered
                                :text-setter (lambda (val m)
                                               (setf (entered m) val))))
          (button (make-instance 'pluggable-button-morph
                                 :action-selector (lambda ()
                                                    (when (typep model 'greeting-model)
                                                      (greet-me model)))
                                 :color "green"
                                 :font '(:family "Ubuntu Mono" :size 15 :color "yellow")
                                 :mouse-over-color "lime"
                                 :extent (make-instance 'extent :x 60 :y 30)
                                 :label "Greet"))
          (greeting-label (make-instance 'label-morph
                                         :color "yellow"
                                         :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                         :contents (lambda ()
                                                     (let ((g (greeted model)))
                                                       (if (and g (plusp (length g)))
                                                           g
                                                           "Hmm..."))))))
      (add-morph view row)
      (add-morph row label)
      (add-morph row input)
      (add-morph row button)
      (add-morph view greeting-label))))

;;; ------------------------- rows ---------------------------------------------
;; https://drcuis.github.io/DesignGUI/To-row-or-not-to-row.html
;; https://drcuis.github.io/DesignGUI/Proportion.html
(defun build-three-box-row-scene (&key (h-align :left) (v-align :center)
                                    fill-box2 proportional-gaps)
  (with-scene-world (world view :refresh-labels-p nil)
    (let ((row (make-instance 'layout-morph
                              :color "orange"
                              :direction :horizontal
                              :separation 10
                              :padding-x 10
                              :padding-y 10
                              :h-align h-align
                              :v-align v-align
                              :proportional-gaps proportional-gaps
                              :extent (make-instance 'extent :x 580 :y 30)
                              :layout-spec (make-layout-spec :proportional-width 1.0)))
          (box1 (make-instance 'boxed-morph
                               :color "red"
                               :extent (make-instance 'extent :x 50 :y 50)))
          (box2 (make-instance 'boxed-morph
                               :color "green"
                               :extent (make-instance 'extent :x 75 :y 75)
                               :layout-spec (when fill-box2
                                              (make-layout-spec :proportional-width 1.0))))
          (box3 (make-instance 'boxed-morph
                               :color "blue"
                               :extent (make-instance 'extent :x 100 :y 100))))
      (add-morph view row)
      (add-morph row box1)
      (add-morph row box2)
      (add-morph row box3))))

(defun build-row-default-scene (model)
  (declare (ignore model))
  (build-three-box-row-scene))

(defun build-row-left-center-scene (model)
  (declare (ignore model))
  (build-three-box-row-scene :h-align :left :v-align :center))

(defun build-row-center-center-scene (model)
  (declare (ignore model))
  (build-three-box-row-scene :h-align :center :v-align :center))

(defun build-row-center-top-scene (model)
  (declare (ignore model))
  (build-three-box-row-scene :h-align :center :v-align :top))

(defun build-row-proportional-fill-scene (model)
  (declare (ignore model))
  (build-three-box-row-scene :h-align :left :v-align :center :fill-box2 t))

(defun build-row-proportional-gaps-scene (model)
  (declare (ignore model))
  (build-three-box-row-scene :h-align :left :v-align :center :proportional-gaps t))

;;; ---------------------------- nesting ---------------------------------------
;;; see https://drcuis.github.io/DesignGUI/Nesting-layouts.html
;;; A horizontal row containing three vertical columns of labels.
(defun build-nesting-scene (model)
  (declare (ignore model))
  (with-scene-world (world view)
    (let ((row (make-instance 'layout-morph
                              :color "orange"
                              :direction :horizontal
                              :separation 10
                              :padding-x 10
                              :padding-y 10
                              :extent (make-instance 'extent :x 580 :y 150)
                              :layout-spec (make-layout-spec :proportional-width 1.0)))
          (col1 (make-instance 'layout-morph
                               :color nil
                               :direction :vertical
                               :separation 6
                               :padding-x 8
                               :padding-y 8
                               :extent (make-instance 'extent :x 140 :y 120)))
          (col2 (make-instance 'layout-morph
                               :color nil
                               :direction :vertical
                               :separation 6
                               :padding-x 8
                               :padding-y 8
                               :extent (make-instance 'extent :x 240 :y 120)))
          (col3 (make-instance 'layout-morph
                               :color nil
                               :direction :vertical
                               :separation 6
                               :padding-x 8
                               :padding-y 8
                               :extent (make-instance 'extent :x 140 :y 120)))
          (fruit-labels (mapcar (lambda (text)
                                  (make-instance 'label-morph
                                                 :color nil
                                                 :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                                 :contents text))
                                '("Apple" "Banana" "Cherry")))
          (question-label (make-instance 'label-morph
                                         :color "yellow"
                                         :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                         :contents "What are your favourites?"))
          (season-labels (mapcar (lambda (text)
                                   (make-instance 'label-morph
                                                  :color nil
                                                  :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                                  :contents text))
                                 '("Spring" "Winter" "Summer" "Fall"))))
      (add-morph view row)
      (add-morph row col1)
      (add-morph row col2)
      (add-morph row col3)
      (dolist (lbl fruit-labels)
        (add-morph col1 lbl))
      (add-morph col2 question-label)
      (dolist (lbl season-labels)
        (add-morph col3 lbl)))))

;;; ------------------ button demo ---------------------------------------------
;; see https://drcuis.github.io/DesignGUI/Button.html
(defun build-button-demo-scene (model)
  (declare (ignore model))
  (let ((toggled-p nil))
    (with-scene-world (world view)
      (let ((row (make-instance 'layout-morph
                                :color nil
                                :direction :horizontal
                                :padding-x 10
                                :padding-y 10
                                :extent (make-instance 'extent :x 580 :y 380)
                                :layout-spec (make-layout-spec :proportional-width 1.0
                                                               :proportional-height 1.0)))
            (button (make-instance 'pluggable-button-morph
                                   :color "green"
                                   :mouse-over-color "lime"
                                   :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                   :extent (make-instance 'extent :x 140 :y 36)
                                   :label "Toggle Color"
                                   :tooltip "Toggle background color"
                                   :state-selector (lambda () toggled-p)
                                   :action-selector (lambda ()
                                                      (setf toggled-p (not toggled-p)
                                                            (color view) (if toggled-p
                                                                             "light blue"
                                                                             "pink"))
                                                      (record-morph-damage view)))))
        (set-layout-alignment row :horizontal :center :vertical :center)
        (add-morph view row)
        (add-morph row button)))))

;;; ----------------------- menu demo ------------------------------------------
;; see https://drcuis.github.io/DesignGUI/Menu.html
;; see https://drcuis.github.io/DesignGUI/Menu.html (Figure 4.2: A pop up menu to inform)
(defun make-demo-popup-menu (world status-label)
  (let ((menu (make-instance 'menu-morph)))
    (flet ((choose (msg)
             (setf (contents status-label) msg)
             (refresh-world-labels world)
             (record-morph-damage world)))
      (add-menu-title menu "Choices")
      (add-menu-item menu "Inform"
                     (lambda () (choose "Selected: Inform"))
                     :tooltip "Show an informational choice")
      (add-menu-item menu "Confirm"
                     (lambda () (choose "Selected: Confirm"))
                     :tooltip "Confirm the current choice")
      (add-menu-line menu)
      (add-menu-item menu "Reset"
                     (lambda () (choose "Choose an item from the menu"))
                     :tooltip "Reset status message"))
    menu))

(defun build-menu-demo-scene (model)
  (declare (ignore model))
  (let* ((status-label (make-instance 'label-morph
                                      :color "yellow"
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :contents "Choose an item from the menu"))
         (world (with-scene-world (w view :h-align :center :separation 12)
                  (let ((toolbar (make-instance 'layout-morph
                                                :color "orange"
                                                :direction :horizontal
                                                :padding-x 10
                                                :padding-y 8
                                                :separation 10
                                                :extent (make-instance 'extent :x 580 :y 46)
                                                :layout-spec (make-layout-spec :proportional-width 1.0
                                                                               :fixed-height 46)))
                        (open-btn (make-instance 'pluggable-button-morph
                                                 :color "green"
                                                 :mouse-over-color "lime"
                                                 :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                                 :extent (make-instance 'extent :x 130 :y 30)
                                                 :label "Open Menu"
                                                 :tooltip "Pop up the menu"
                                                 :action-selector (lambda ()
                                                                    (let ((m (make-demo-popup-menu w status-label)))
                                                                      (pop-up-in-world m w 210 120))))))
                    (add-morph view toolbar)
                    (add-morph toolbar open-btn)
                    (add-morph view status-label)))))
    world))

;;; --------------------- checkbox demo ----------------------------------------
(defun build-checkbox-demo-scene (model)
  (declare (ignore model))
  (let ((opt-a nil)
        (opt-b t)
        (opt-c nil))
    (flet ((selected-text ()
             (format nil "Selected: ~{~A~^, ~}"
                     (or (append (when opt-a '("Grid"))
                                 (when opt-b '("Tooltips"))
                                 (when opt-c '("Auto-save")))
                         '("None")))))
      (with-scene-world (world view :h-align :center :separation 12)
        (let* ((panel (make-instance 'layout-morph
                                     :color "orange"
                                     :direction :vertical
                                     :h-align :left
                                     :padding-x 14
                                     :padding-y 12
                                     :separation 10
                                     :extent (make-instance 'extent :x 320 :y 130)))
               (status-label (make-instance 'label-morph
                                            :color "yellow"
                                            :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                            :contents (selected-text)))
               (update-status (lambda ()
                                (setf (contents status-label) (selected-text))
                                (refresh-world-labels world)))
               (cb-a (make-instance 'checkbox-morph
                                    :label "Show Grid"
                                    :tooltip "Toggle grid overlay"
                                    :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                    :state-selector (lambda () opt-a)
                                    :action-selector (lambda ()
                                                       (setf opt-a (not opt-a))
                                                       (funcall update-status))))
               (cb-b (make-instance 'checkbox-morph
                                    :label "Enable Tooltips"
                                    :tooltip "Toggle hover tooltips"
                                    :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                    :state-selector (lambda () opt-b)
                                    :action-selector (lambda ()
                                                       (setf opt-b (not opt-b))
                                                       (funcall update-status))))
               (cb-c (make-instance 'checkbox-morph
                                    :label "Auto-save"
                                    :tooltip "Toggle automatic saving"
                                    :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                    :state-selector (lambda () opt-c)
                                    :action-selector (lambda ()
                                                       (setf opt-c (not opt-c))
                                                       (funcall update-status)))))
          (add-morph view panel)
          (add-morph panel cb-a)
          (add-morph panel cb-b)
          (add-morph panel cb-c)
          (add-morph view status-label))))))

;;; --------------------- radio demo -------------------------------------------
(defun build-radio-demo-scene (model)
  (declare (ignore model))
  (let ((group (make-instance 'radio-group)))
    (with-scene-world (world view :h-align :center :separation 12)
      (let* ((panel (make-instance 'layout-morph
                                   :color "orange"
                                   :direction :vertical
                                   :h-align :left
                                   :padding-x 14
                                   :padding-y 12
                                   :separation 10
                                   :extent (make-instance 'extent :x 320 :y 130)))
             (status-label (make-instance 'label-morph
                                          :color "yellow"
                                          :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                          :contents "Selected: Tooltips"))
             (rb-a (make-radio-button group "Show Grid" "Grid"
                                      :tooltip "Select grid mode"))
             (rb-b (make-radio-button group "Enable Tooltips" "Tooltips"
                                      :tooltip "Select tooltips mode"))
             (rb-c (make-radio-button group "Auto-save" "Auto-save"
                                      :tooltip "Select auto-save mode")))
        (setf (on-change group)
              (lambda (val)
                (setf (contents status-label) (format nil "Selected: ~A" (or val "None")))
                (refresh-world-labels world)))
        (select-radio-button group rb-b)
        (add-morph view panel)
        (add-morph panel rb-a)
        (add-morph panel rb-b)
        (add-morph panel rb-c)
        (add-morph view status-label)))))

;;; timer demo -----------------------------------------------------------------
(defclass timer-status-morph (bm:label-morph)
  ((tick-count :initarg :tick-count :initform 0 :accessor tick-count)
   (step-interval-ms :initarg :step-interval-ms :initform 500 :accessor step-interval-ms)
   (paused-p :initarg :paused-p :initform nil :accessor paused-p)))

(defmethod bm:wants-steps-p ((m timer-status-morph))
  (not (paused-p m)))

(defmethod bm:step-time ((m timer-status-morph))
  (step-interval-ms m))

(defmethod bm:step ((m timer-status-morph) &optional now-ms)
  (declare (ignore now-ms))
  (unless (paused-p m)
    (incf (tick-count m))
    (setf (bm:contents m) (format nil "Ticks: ~D" (tick-count m)))
    (bm:record-morph-damage m)
    t))

(defun build-timer-demo-world ()
  "Build a scene demonstrating periodic stepping, scheduled alarms, and interactive controls."
  (let* ((world (make-instance 'bm:world-morph
                               :color "white"
                               :extent (make-instance 'bm:extent :x 600 :y 400)))
         (menu-bar (make-scene-menu-bar))
         (view (make-instance 'bm:boxed-morph
                              :color "light gray"
                              :location (make-instance 'bm:location :x 20 :y 44)
                              :extent (make-instance 'bm:extent :x 560 :y 336)))
         (status (make-instance 'timer-status-morph
                                :contents "Ticks: 0"
                                :location (make-instance 'bm:location :x 20 :y 20)
                                :extent (make-instance 'bm:extent :x 220 :y 30)))
         (banner (make-instance 'bm:label-morph
                                :contents "Alarm: pending"
                                :location (make-instance 'bm:location :x 20 :y 60)
                                :extent (make-instance 'bm:extent :x 260 :y 30)))
         (current-alarm nil)
         (arm-alarm
           (lambda ()
             (when current-alarm
               (bm:cancel-alarm world current-alarm))
             (setf (bm:contents banner) "Alarm: pending"
                   current-alarm (make-instance 'bm:morphic-alarm
                                                :selector (lambda ()
                                                            (setf (bm:contents banner) "Alarm: fired!")
                                                            (bm:record-morph-damage banner))))
             (bm:schedule-alarm world current-alarm :in-ms 1500)
             (bm:record-morph-damage banner)))
         (toggle-btn nil)
         (reset-btn nil))
    (setf (bm:location menu-bar) (make-instance 'bm:location :x 0 :y 0)
          (bm:extent menu-bar) (make-instance 'bm:extent :x 600 :y 32))
    (setf toggle-btn
          (make-instance 'bm:pluggable-button-morph
                         :color "green"
                         :mouse-over-color "lime"
                         :font '(:family "Ubuntu Mono" :size 15 :color "black")
                         :location (make-instance 'bm:location :x 20 :y 110)
                         :extent (make-instance 'bm:extent :x 130 :y 32)
                         :label "Pause"
                         :tooltip "Pause or resume periodic stepping"
                         :state-selector (lambda () (paused-p status))
                         :action-selector (lambda ()
                                            (setf (paused-p status) (not (paused-p status))
                                                  (bm:label toggle-btn) (if (paused-p status)
                                                                            "Resume"
                                                                            "Pause"))
                                            (if (paused-p status)
                                                (bm:unregister-step world status)
                                                (bm:register-step world status))
                                            (bm:record-morph-damage toggle-btn))))
    (setf reset-btn
          (make-instance 'bm:pluggable-button-morph
                         :color "orange"
                         :mouse-over-color "yellow"
                         :font '(:family "Ubuntu Mono" :size 15 :color "black")
                         :location (make-instance 'bm:location :x 165 :y 110)
                         :extent (make-instance 'bm:extent :x 150 :y 32)
                         :label "Reset Timer"
                         :tooltip "Reset tick count and re-arm the 1500ms alarm"
                         :action-selector (lambda ()
                                            (setf (tick-count status) 0
                                                  (bm:contents status) "Ticks: 0")
                                            (bm:record-morph-damage status)
                                            (funcall arm-alarm))))
    (bm:add-morph world view)
    (bm:add-morph world menu-bar)
    (bm:add-morph view status)
    (bm:add-morph view banner)
    (bm:add-morph view toggle-btn)
    (bm:add-morph view reset-btn)
    (bm:register-step world status)
    (funcall arm-alarm)
    (values world
            (list :status status
                  :banner banner
                  :toggle-btn toggle-btn
                  :reset-btn reset-btn))))

;;; ------------------- selection menu demo ------------------------------------
;; see https://drcuis.github.io/DesignGUI/Menu.html (Section 4.2.2: Selection menu)
(defparameter *selection-menu-color-entries*
  '(("Red sky at sunset"   . "red")
    ("A Clockwork Orange"   . "orange")
    ("Yellow submarine"     . "yellow")
    ("Green peace"          . "green")
    ("The Blue dot"         . "blue")
    ("Purple rain"          . "purple"))
  "Alist mapping menu labels to color names for :selection-menu-demo.")

(defun make-color-selection-menu (world view select-btn status-label)
  (let ((menu (make-instance 'menu-morph)))
    (dolist (entry *selection-menu-color-entries*)
      (destructuring-bind (label . color-name) entry
        (add-menu-item
         menu label
         (lambda ()
           (setf (bm:label select-btn) color-name
                 (contents status-label) (format nil "You selected ~A." label)
                 (color view) color-name)
           (refresh-world-labels world)
           (record-morph-damage world))
         :tooltip (format nil "Select ~A" label))))
    menu))

(defun build-selection-menu-demo-scene (model)
  (declare (ignore model))
  (let* ((status-label (make-instance 'label-morph
                                      :color "yellow"
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :contents ""))
         (select-btn nil)
         (world (with-scene-world (w view :h-align :center :separation 12)
                  (let ((toolbar (make-instance 'layout-morph
                                                :color "orange"
                                                :direction :horizontal
                                                :padding-x 10
                                                :padding-y 8
                                                :separation 10
                                                :extent (make-instance 'extent :x 580 :y 46)
                                                :layout-spec (make-layout-spec :proportional-width 1.0
                                                                               :fixed-height 46))))
                    (setf select-btn
                          (make-instance 'pluggable-button-morph
                                         :color "green"
                                         :mouse-over-color "lime"
                                         :border-width 1
                                         :border-color "darkgreen"
                                         :round-button-style t
                                         :font '(:family "Ubuntu Mono" :size 15 :color "yellow")
                                         :extent (make-instance 'extent :x 160 :y 34)
                                         :label "Select Color"
                                         :tooltip "Choose a color from the selection menu"
                                         :action-selector (lambda ()
                                                            (let ((m (make-color-selection-menu
                                                                      w view select-btn status-label)))
                                                              (pop-up-in-world m w 220 110)))))
                    (add-morph view toolbar)
                    (add-morph toolbar select-btn)
                    (add-morph view status-label)))))
    world))

;;; ================= user interaction demo ====================================
(defparameter *balloon-image-path*
  (asdf:system-relative-pathname :demo-morphenator "assets/hot-air-balloon.png")
  "Path to the hot air balloon PNG asset.")

(defclass/std user-interaction-model (greeting-model)
  ((first-name :std "")
   (last-name :std ""))
  (:documentation "Model holding first name, last name, and greeting text."))

(defmethod greet-me ((model user-interaction-model))
  (let ((full (string-trim '(#\Space)
                           (format nil "~A ~A"
                                   (or (first-name model) "")
                                   (or (last-name model) "")))))
    (setf (entered model) full
          (greeted model) (if (plusp (length full))
                              (format nil "Hello ~A!" full)
                              "")))
  (refresh-world-labels (world model)))

(defun make-labeled-entry-row (model label-text text-getter text-setter)
  "Build a horizontal row with LABEL-TEXT and a proportional TEXT-MODEL-MORPH."
  (let ((row (make-instance 'layout-morph
                            :color nil
                            :direction :horizontal
                            :separation 8
                            :padding-x 6
                            :extent (make-instance 'extent :x 420 :y 32)
                            :layout-spec (make-layout-spec :proportional-width 1.0
                                                           :fixed-height 32)))
        (lbl (make-instance 'label-morph
                            :color nil
                            :font '(:family "Ubuntu Mono" :size 15 :color "black")
                            :layout-spec (make-layout-spec :fixed-width 110)
                            :contents label-text))
        (entry (make-instance 'text-model-morph
                              :color "white"
                              :extent (make-instance 'extent :x 200 :y 28)
                              :layout-spec (make-layout-spec :proportional-width 1.0)
                              :model model
                              :text-getter text-getter
                              :text-setter text-setter)))
    (add-morph row lbl)
    (add-morph row entry)
    row))

(defun build-user-interaction-demo-scene (model)
  (let ((ui-model (if (typep model 'user-interaction-model)
                      model
                      (make-instance 'user-interaction-model))))
    (setf *basic-morphenator-model* ui-model)
    (let ((world
            (with-scene-world (w view :h-align :center :separation 12)
              (setf (color view) "light gray")
              (let* ((img-file (and *balloon-image-path* (probe-file *balloon-image-path*)))
                     (balloon-morph
                       (make-instance 'image-morph
                                      :color (if img-file nil "sky blue")
                                      :image-path (and img-file (namestring img-file))
                                      :extent (make-instance 'extent :x 90 :y 110)))
                     (first-row
                       (make-labeled-entry-row
                        ui-model
                        "First Name:"
                        #'first-name
                        (lambda (val m) (setf (first-name m) val))))
                     (last-row
                       (make-labeled-entry-row
                        ui-model
                        "Last Name:"
                        #'last-name
                        (lambda (val m) (setf (last-name m) val))))
                     (greet-btn
                       (make-instance 'pluggable-button-morph
                                      :action-selector (lambda () (greet-me ui-model))
                                      :color "white"
                                      :mouse-over-color "yellow"
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :extent (make-instance 'extent :x 80 :y 30)
                                      :label "Greet"))
                     (greeting-output
                       (make-instance 'label-morph
                                      :color nil
                                      :font '(:family "Ubuntu Mono" :size 16 :color "black")
                                      :contents (lambda () (greeted ui-model)))))
                (add-morph view balloon-morph)
                (add-morph view first-row)
                (add-morph view last-row)
                (add-morph view greet-btn)
                (add-morph view greeting-output)))))
      (activate-world ui-model world))))

;;; ================= list demo ================================================
(defclass/std list-demo-model (basic-morphenator-model)
  ((colors :std (list "blue" "green" "orange" "purple" "red" "yellow"))
   (selected-color-index :std 1 :type integer)
   (new-color-text :std "")
   (view-morph :std nil))
  (:documentation "Model for :list-demo mirroring Cuis DesignGUI Figure 4.12."))

(defmethod initialize-instance :after ((model list-demo-model) &key)
  (setf (colors model) (copy-list '("blue" "green" "orange" "purple" "red" "yellow"))))

(defun selected-color-name (model)
  (let ((idx (selected-color-index model))
        (all (colors model)))
    (when (and (plusp idx) (<= idx (length all)))
      (nth (1- idx) all))))

(defun valid-color-name-p (color-str)
  "Return T if COLOR-STR is a non-empty color string that does not fail color lookup."
  (and (stringp color-str)
       (plusp (length (string-trim '(#\Space #\Tab) color-str)))
       (let ((fn-sym (find-symbol "RGBA" :morphenator-core)))
         (if (and fn-sym (fboundp fn-sym))
             (not (null (ignore-errors (funcall fn-sym color-str))))
             t))))

(defun apply-selected-color (model)
  (let ((chosen (selected-color-name model))
        (view (view-morph model)))
    (when view
      (setf (color view)
            (if (valid-color-name-p chosen)
                chosen
                "cornflower blue"))
      (record-morph-damage view))
    (refresh-world-labels (world model))))

(defun (setf list-demo-selected-index) (idx model)
  (setf (selected-color-index model) idx)
  (apply-selected-color model)
  idx)

(defun list-demo-can-add-p (model)
  (plusp (length (string-trim '(#\Space #\Tab) (or (new-color-text model) "")))))

(defun list-demo-can-delete-p (model)
  (not (null (selected-color-name model))))

(defun add-new-color (model)
  (let ((trimmed (string-trim '(#\Space #\Tab) (or (new-color-text model) ""))))
    (when (plusp (length trimmed))
      (setf (colors model) (append (colors model) (list trimmed))
            (new-color-text model) ""
            (selected-color-index model) (length (colors model)))
      (apply-selected-color model))))

(defun delete-selected-color (model)
  (let ((idx (selected-color-index model))
        (all (colors model)))
    (when (and (plusp idx) (<= idx (length all)))
      (setf (colors model)
            (append (subseq all 0 (1- idx))
                    (subseq all idx))
            (selected-color-index model)
            (min idx (length (colors model))))
      (apply-selected-color model))))

(defun build-list-demo-scene (model)
  (let ((list-model (if (typep model 'list-demo-model)
                        model
                        (make-instance 'list-demo-model))))
    (setf *basic-morphenator-model* list-model)
    (let ((world
            (with-scene-world (w view :h-align :center :separation 12)
              (setf (view-morph list-model) view
                    (color view) (or (selected-color-name list-model) "cornflower blue"))
              (let* ((color-list
                       (make-instance 'pluggable-list-morph
                                      :color "white"
                                      :border-color "gray"
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :extent (make-instance 'extent :x 260 :y 112)
                                      :model list-model
                                      :list-getter #'colors
                                      :index-getter #'selected-color-index
                                      :index-setter (lambda (idx m)
                                                      (setf (list-demo-selected-index m) idx))))
                     (entry-row
                       (make-instance 'layout-morph
                                      :color nil
                                      :direction :horizontal
                                      :separation 8
                                      :extent (make-instance 'extent :x 260 :y 32)
                                      :layout-spec (make-layout-spec :fixed-width 260
                                                                     :fixed-height 32)))
                     (new-color-entry
                       (make-instance 'text-model-morph
                                      :color "white"
                                      :extent (make-instance 'extent :x 180 :y 30)
                                      :layout-spec (make-layout-spec :proportional-width 1.0)
                                      :model list-model
                                      :text-getter #'new-color-text
                                      :text-setter (lambda (val m)
                                                     (setf (new-color-text m) val))))
                     (add-btn
                       (make-instance 'pluggable-button-morph
                                      :color "light gray"
                                      :mouse-over-color "gainsboro"
                                      :border-width 1
                                      :border-color "gray"
                                      :round-button-style t
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :extent (make-instance 'extent :x 64 :y 30)
                                      :label "Add"
                                      :tooltip "Add new color to the list"
                                      :enable-selector (lambda () (list-demo-can-add-p list-model))
                                      :action-selector (lambda ()
                                                         (add-new-color list-model)
                                                         (record-morph-damage w))))
                     (delete-btn
                       (make-instance 'pluggable-button-morph
                                      :color "light gray"
                                      :mouse-over-color "gainsboro"
                                      :border-width 1
                                      :border-color "gray"
                                      :round-button-style t
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :extent (make-instance 'extent :x 220 :y 32)
                                      :label "Delete Selected Color"
                                      :tooltip "Delete the currently selected color"
                                      :enable-selector (lambda () (list-demo-can-delete-p list-model))
                                      :action-selector (lambda ()
                                                         (delete-selected-color list-model)
                                                         (record-morph-damage w))))
                     (selected-label
                       (make-instance 'label-morph
                                      :color nil
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :contents (lambda ()
                                                  (let ((chosen (selected-color-name list-model)))
                                                    (if chosen
                                                        (format nil "You selected ~A." chosen)
                                                        "No color selected."))))))
                (add-morph view color-list)
                (add-morph entry-row new-color-entry)
                (add-morph entry-row add-btn)
                (add-morph view entry-row)
                (add-morph view delete-btn)
                (add-morph view selected-label)))))
      (activate-world list-model world))))

(defun render-scene-snapshot (png-path &key (width 600) (height 400) (scene *scene*))
  "Build SCENE into a fresh WORLD-MORPH, render it offscreen, and write PNG-PATH."
  (let* ((*scene* scene)
         (model (make-instance 'greeting-model))
         (*basic-morphenator-model* model)
         (world (activate-world model (init-gui model))))
    (when (typep world 'world-morph)
      (when (fboundp 'bm:refresh-world-labels)
        (bm:refresh-world-labels world))
      (snapshot-world-png world png-path :width width :height height))))
