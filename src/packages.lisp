(defpackage #:demo-morphenator
  (:use #:cl #:defclass-std #:basic-morphenator)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:dm #:demo-morphenator))
  (:export
   #:main #:experiment #:process-event #:draw-window #:menu-bar
   #:handle-key-pressed #:handle-menu-action #:handle-window-resize
   #:dispatch-mouse-button #:init-gui #:activate-world
   #:configure-gui-hooks #:scene-window-title #:*scene*
   #:basic-morphenator-window))
