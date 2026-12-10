(defpackage #:demo-morphenator
  (:use #:cl #:basic-morphenator)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:import-from #:defclass-std #:defclass/std)
  (:import-from #:boxes
                width
                height)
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
   #:basic-morphenator-window
   #:greeting-model
   #:entered
   #:greeted
   #:greet-me))
