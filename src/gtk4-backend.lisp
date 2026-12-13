(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:demo-morphenator)

(defclass/std gtk4-display-host (mc:display-host)
  ((title :std "Demo of Basic-Morphenator")
   (gtk-window :std nil)
   (drawing-area :std nil)
   (gtk-app :std nil)))

(defmethod mc:request-redraw ((host gtk4-display-host) &optional damage-rects)
  (declare (ignore damage-rects))
  (let ((area (drawing-area host)))
    (when area
      (gtk:widget-queue-draw area))))

(defmethod mc:focus-host ((host gtk4-display-host))
  (let ((area (drawing-area host)))
    (when area
      (gtk:widget-grab-focus area))))

(defun about-dialog ()
  (list :authors (list "Jacek Podkanski")
        :website "https://github.com/bigos/basic-morphenator"
        :program-name "Basic Morphenator"
        :comments (format nil "~A~%~A"
                          "Basic Morphenator"
                          "A sample morphenator experiment written in SBCL Common Lisp")
        :license "Public Domain"
        :system-information (format nil "~A~%~A~%~A~%~A~%~A~%"
                                    (lisp-implementation-type)
                                    (lisp-implementation-version)
                                    (uiop/os:detect-os)
                                    (uiop/os:architecture)
                                    (uiop/os:implementation-identifier))
        :logo-icon-name "applications-development"))

(defun build-backend-menu-model ()
  "Construct the application menu bar model for the GTK4 backend."
  (let ((menu (g:menu-new))
        (file-section (g:menu-new))
        (file-submenu (g:menu-new))
        (help-section (g:menu-new))
        (help-submenu (g:menu-new)))
    (g:menu-append file-section "Quit" "app.quit")
    (g:menu-append-section file-submenu nil file-section)
    (g:menu-append-submenu menu "File" file-submenu)
    (g:menu-append help-section "About" "app.about")
    (g:menu-append-section help-submenu nil help-section)
    (g:menu-append-submenu menu "Help" help-submenu)
    menu))

(defun install-backend-menu-actions (app host)
  "Attach menu actions to GTK4 APP and wire them through HOST."
  (let ((quit-action (g:simple-action-new "quit" nil))
        (about-action (g:simple-action-new "about" nil)))
    (g:signal-connect quit-action "activate"
                      (lambda (_action _param)
                        (declare (ignore _action _param))
                        (process-event host :menu-simple (list "quit"))
                        (when app
                          (g:application-quit app))))
    (g:signal-connect about-action "activate"
                      (lambda (_action _param)
                        (declare (ignore _action _param))
                        (process-event host :menu-simple (list "about"))
                        (about-dialog)))
    (g:action-map-add-action app quit-action)
    (g:action-map-add-action app about-action)))

(defun run-gtk4-backend (host &key (width 600) (height 400))
  "Start a GTK4 application window backed by HOST (a GTK4-DISPLAY-HOST)."
  (check-type host gtk4-display-host)
  (mc:set-host-dimensions host width height)
  (let ((app (gtk:application-new "org.example.demo-morphenator" :default-flags)))
    (setf (gtk-app host) app)
    (g:signal-connect
     app "activate"
     (lambda (application)
       (let* ((win (gtk:application-window-new application))
              (area (gtk:drawing-area-new)))
         (setf (gtk-window host) win
               (drawing-area host) area)
         (setf (gtk:window-title win) (title host))
         (gtk:window-set-default-size win width height)
         (gtk:widget-set-size-request area width height)
         (gtk:widget-set-focusable area t)
         (gtk:drawing-area-set-draw-func
          area
          (lambda (_area cr w h _data)
            (declare (ignore _area _data))
            (mc:set-host-dimensions host w h)
            (let ((cairo:*context* cr))
              (draw-window host))))
         (install-backend-menu-actions application host)
         (let ((menubar (build-backend-menu-model)))
           (gtk:application-set-menubar application menubar))
         (gtk:window-set-child win area)
         (gtk:window-present win))))
    (g:application-run app nil)))
