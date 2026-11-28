(declaim (optimize (speed 1) (safety 3) (debug 3)))

(defpackage #:demo-morphenator
  (:use #:cl #:basic-morphenator #:boxes)
  (:import-from :basic-morphenator
                ;; things used by scenes/main that are already exported
                #:the-model #:current-world #:add-morph #:layout-submorphs
                #:make-layout-spec #:with-deferred-layout
                #:record-morph-damage #:record-damage-rect
                #:mark-needs-redraw #:world-needs-redraw-p
                #:resize #:render-world
                #:set-location-xy #:x #:y #:extent #:location
                #:properties #:layout-spec #:submorphs
                #:padding-x #:padding-y
                ;; model slot accessors
                #:entered #:greeted #:world)
  (:import-from :defclass-std
                #:defclass/std)
  (:local-nicknames (#:bm #:basic-morphenator)
                     (#:dm #:demo-morphenator))
  (:export
   ;; entry points
   #:main
   #:experiment
   #:process-event
   #:draw-window
   #:menu-bar
   #:handle-key-pressed
   #:handle-menu-action
   #:handle-window-resize
   #:dispatch-mouse-button
   #:init-gui
   #:activate-world
   #:configure-gui-hooks
   #:scene-window-title
   #:*scene*
   #:basic-morphenator-window))

(in-package #:demo-morphenator)

;;; hmm odd
;;; The GTK window class used by MAIN lives here now.
(defclass/std basic-morphenator-window (boxes:boxes-window) ())
