(defpackage #:demo-morphenator
  (:use #:cl #:basic-morphenator #:morphenator-core)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:import-from #:defclass-std #:defclass/std)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:mc #:morphenator-core)
                    (#:dm #:demo-morphenator))
  (:export
   #:main
   #:experiment
   #:process-event
   #:draw-window
   #:menu-bar
   #:make-scene-menu-bar
   #:switch-scene!
   #:handle-key-pressed
   #:handle-menu-action
   #:handle-window-resize
   #:dispatch-mouse-button
   #:init-gui
   #:activate-world
   #:scene-window-title
   #:*scene*
   #:*default-display-host*
   #:greeting-model
   #:entered
   #:greeted
   #:greet-me
   #:render-scene-snapshot))
