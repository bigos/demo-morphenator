(declaim (optimize (speed 1) (safety 3) (debug 3)))
                                        ;
;; (ql:quickload :demo-morphenator)
(in-package #:demo-morphenator)
;; (main)

(defun activate-world (model world)
  "Attach WORLD to MODEL when both are non-NIL, returning WORLD."
  (when (and model world)
    (setf (world model) world))
  world)

;;; ================= init gui =================================================
(defparameter *scene* :menu-demo
  "Scene built by INIT-GUI:
  :greeting, :row, :row-left-center, :row-center-center, :row-center-top,
  :row-proportional-fill, :row-proportional-gaps, :nesting, or :button-demo.")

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
    (:menu-demo             (build-menu-demo-scene model))))

;;; https://drcuis.github.io/DesignGUI/Quick-Start.html
(defun build-greeting-scene (model)
  (let* ((world (make-instance 'world-morph))
         (view (make-instance 'layout-morph
                              :color "pink"
                              :direction :vertical
                              :h-align :center
                              :padding-x 10
                              :padding-y 10
                              :separation 10
                              :extent (make-instance 'extent :x 600 :y 400)
                              :layout-spec (make-layout-spec :proportional-width 1.0
                                                             :proportional-height 1.0)))
         (row (make-instance 'layout-morph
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
                               :model model))
         (button (make-instance 'pluggable-button-morph
                                :action-selector (lambda () (greet-me (the-model)))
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
    (with-deferred-layout ()
      (add-morph world view)
      (add-morph view row)
      (add-morph row label)
      (add-morph row input)
      (add-morph row button)
      (add-morph view greeting-label))
    (refresh-world-labels world)
    world))

;;; ------------------------- rows ---------------------------------------------
;; https://drcuis.github.io/DesignGUI/To-row-or-not-to-row.html
;; https://drcuis.github.io/DesignGUI/Proportion.html
(defun build-three-box-row-scene (&key (h-align :left) (v-align :center)
                                    fill-box2 proportional-gaps)
  (let* ((world (make-instance 'world-morph))
         (view (make-instance 'layout-morph
                              :color "pink"
                              :direction :vertical
                              :padding-x 10
                              :padding-y 10
                              :separation 10
                              :extent (make-instance 'extent :x 600 :y 400)
                              :layout-spec (make-layout-spec :proportional-width 1.0
                                                             :proportional-height 1.0)))
         (row (make-instance 'layout-morph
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
    (with-deferred-layout ()
      (add-morph world view)
      (add-morph view row)
      (add-morph row box1)
      (add-morph row box2)
      (add-morph row box3))
    world))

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
  (let* ((world (make-instance 'world-morph))
         (view (make-instance 'layout-morph
                              :color "pink"
                              :direction :vertical
                              :padding-x 10
                              :padding-y 10
                              :separation 10
                              :extent (make-instance 'extent :x 600 :y 400)
                              :layout-spec (make-layout-spec :proportional-width 1.0
                                                             :proportional-height 1.0)))
         (row (make-instance 'layout-morph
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
    (with-deferred-layout ()
      (add-morph world view)
      (add-morph view row)
      (add-morph row col1)
      (add-morph row col2)
      (add-morph row col3)
      (dolist (lbl fruit-labels)
        (add-morph col1 lbl))
      (add-morph col2 question-label)
      (dolist (lbl season-labels)
        (add-morph col3 lbl)))
    (refresh-world-labels world)
    world))

;;; ------------------ button demo ---------------------------------------------
;; see https://drcuis.github.io/DesignGUI/Button.html
(defun build-button-demo-scene (model)
  (declare (ignore model))
  (let* ((toggled-p nil)
         (world (make-instance 'world-morph))
         (view (make-instance 'layout-morph
                              :color "pink"
                              :direction :vertical
                              :padding-x 10
                              :padding-y 10
                              :separation 10
                              :extent (make-instance 'extent :x 600 :y 400)
                              :layout-spec (make-layout-spec :proportional-width 1.0
                                                             :proportional-height 1.0)))
         (row (make-instance 'layout-morph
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
    (with-deferred-layout ()
      (add-morph world view)
      (add-morph view row)
      (add-morph row button))
    (refresh-world-labels world)
    world))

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
  (let* ((world (make-instance 'world-morph))
         (view (make-instance 'layout-morph
                              :color "pink"
                              :direction :vertical
                              :padding-x 10
                              :padding-y 10
                              :separation 12
                              :extent (make-instance 'extent :x 600 :y 400)
                              :layout-spec (make-layout-spec :proportional-width 1.0
                                                             :proportional-height 1.0)))
         (toolbar (make-instance 'layout-morph
                                 :color "orange"
                                 :direction :horizontal
                                 :padding-x 10
                                 :padding-y 8
                                 :separation 10
                                 :extent (make-instance 'extent :x 580 :y 46)
                                 :layout-spec (make-layout-spec :proportional-width 1.0
                                                                :fixed-height 46)))
         (status-label (make-instance 'label-morph
                                      :color "yellow"
                                      :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                      :contents "Choose an item from the menu"))
         (open-btn (make-instance 'pluggable-button-morph
                                  :color "green"
                                  :mouse-over-color "lime"
                                  :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                  :extent (make-instance 'extent :x 130 :y 30)
                                  :label "Open Menu"
                                  :tooltip "Pop up the menu"
                                  :action-selector (lambda ()
                                                     (let ((m (make-demo-popup-menu world status-label)))
                                                       (pop-up-in-world m world 210 120))))))
    (set-layout-alignment view :horizontal :center)
    (with-deferred-layout ()
      (add-morph world view)
      (add-morph view toolbar)
      (add-morph toolbar open-btn)
      (add-morph view status-label))
    (refresh-world-labels world)
    (pop-up-in-world (make-demo-popup-menu world status-label) world 210 120)
    world))
