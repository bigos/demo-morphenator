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
      (gtk4:widget-queue-draw area))))

(defmethod mc:focus-host ((host gtk4-display-host))
  (let ((area (drawing-area host)))
    (when area
      (gtk4:widget-grab-focus area))))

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
  (let ((menu (gio:make-menu))
        (file-section (gio:make-menu))
        (file-submenu (gio:make-menu))
        (help-section (gio:make-menu))
        (help-submenu (gio:make-menu)))
    (gio:menu-append file-section "Quit" "app.quit")
    (gio:menu-append-section file-submenu nil file-section)
    (gio:menu-append-submenu menu "File" file-submenu)
    (gio:menu-append help-section "About" "app.about")
    (gio:menu-append-section help-submenu nil help-section)
    (gio:menu-append-submenu menu "Help" help-submenu)
    menu))

(defun install-backend-menu-actions (app host)
  "Attach menu actions to GTK4 APP and wire them through HOST."
  (let ((quit-action (gio:make-simple-action :name "quit" :parameter-type nil))
        (about-action (gio:make-simple-action :name "about" :parameter-type nil)))
    (gtk4:connect quit-action "activate"
                  (lambda (_action _param)
                    (declare (ignore _action _param))
                    (process-event host :menu-simple (list "quit"))
                    (when app
                      (gio:application-quit app))))
    (gtk4:connect about-action "activate"
                  (lambda (_action _param)
                    (declare (ignore _action _param))
                    (process-event host :menu-simple (list "about"))
                    (about-dialog)))
    (gio:action-map-add-action app quit-action)
    (gio:action-map-add-action app about-action)))

(defun run-gtk4-backend (host &key (width 600) (height 400))
  "Start a GTK4 application window backed by HOST (a GTK4-DISPLAY-HOST)."
  (check-type host gtk4-display-host)
  (mc:set-host-dimensions host width height)
  (let ((app (gtk4:make-application :application-id "org.example.demo-morphenator"
                                    :flags gio:+application-flags-default-flags+)))
    (setf (gtk-app host) app)
    (gtk4:connect
     app "activate"
     (lambda (application)
       (let* ((win (gtk4:make-application-window :application application))
              (area (gtk4:make-drawing-area)))
         (setf (gtk-window host) win
               (drawing-area host) area)
         (setf (gtk4:window-title win) (title host))
         (gtk4:window-set-default-size win width height)
         (gtk4:widget-set-size-request area width height)
         (gtk4:widget-set-focusable area t)
         (setf (gtk4:drawing-area-draw-func area)
               (lambda (_area cr w h _data)
                 (declare (ignore _area _data))
                 (mc:set-host-dimensions host w h)
                 (let ((cairo:*context* cr))
                   (draw-window host))))
         (install-backend-menu-actions application host)
         (setf (gtk4:application-menubar application) (build-backend-menu-model))
         (gtk4:window-set-child win area)
         (gtk4:window-present win))))
    (gio:application-run app nil)))
