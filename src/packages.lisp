(declaim (optimize (speed 1) (safety 3) (debug 3)))

(defpackage #:demo-morphenator
  (:use #:cl #:basic-morphenator)
  (:import-from :basic-morphenator
                #:the-model #:current-world #:add-morph #:layout-submorphs
                #:make-layout-spec #:with-deferred-layout
                #:record-morph-damage #:record-damage-rect
                #:mark-needs-redraw #:world-needs-redraw-p
                #:resize #:render-world
                #:set-location-xy #:x #:y #:extent #:location
                #:properties #:layout-spec #:submorphs
                #:padding-x #:padding-y
                #:entered #:greeted #:world)
  (:local-nicknames (#:bm #:basic-morphenator)
                     (#:dm #:demo-morphenator))
  (:export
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

;;; The GTK window class used by MAIN lives here now.
(defclass/std basic-morphenator-window (boxes:boxes-window) ())
