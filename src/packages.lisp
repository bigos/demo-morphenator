(defpackage #:demo-morphenator
  (:use #:cl #:basic-morphenator #:morphenator-core)
  (:import-from #:defclass-std #:defclass/std)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:local-nicknames (#:bm #:basic-morphenator)
                    (#:mc #:morphenator-core))
  (:export
   ;; Entry points & display host lifecycle
   #:main
   #:experiment
   #:*default-display-host*
   #:process-event
   #:draw-window
   #:scene-window-title

   ;; Scene management & UI construction
   #:*scene*
   #:init-gui
   #:switch-scene!
   #:make-scene-menu-bar
   #:menu-bar
   #:activate-world
   #:render-scene-snapshot

   ;; Demo model & protocol
   #:greeting-model
   #:entered
   #:greeted
   #:greet-me))
