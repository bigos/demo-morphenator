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
      (unless (gtk4:widget-focusable-p area)
        (setf (gtk4:widget-focusable-p area) t))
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

(defun present-gtk4-about-dialog (host)
  (let* ((data (about-dialog))
         (dialog (gtk4:make-about-dialog))
         (parent (gtk-window host)))
    (setf (gtk4:about-dialog-authors dialog) (getf data :authors)
          (gtk4:about-dialog-website dialog) (getf data :website)
          (gtk4:about-dialog-program-name dialog) (getf data :program-name)
          (gtk4:about-dialog-comments dialog) (getf data :comments)
          (gtk4:about-dialog-license dialog) (getf data :license)
          (gtk4:about-dialog-system-information dialog) (getf data :system-information)
          (gtk4:about-dialog-logo-icon-name dialog) (getf data :logo-icon-name)
          (gtk4:window-modal-p dialog) t)
    (when parent
      (setf (gtk4:window-transient-for dialog) parent))
    (gtk4:window-present dialog)
    dialog))

(defun build-backend-menu-model ()
  "Construct the application menu bar model for the GTK4 backend."
  (let ((menu (gio:make-menu))
        (file-submenu (gio:make-menu))
        (help-submenu (gio:make-menu))
        (quit-item (gio:make-menu-item :label "Quit"
                                       :detailed-action "app.quit"))
        (about-item (gio:make-menu-item :label "About"
                                        :detailed-action "app.about")))
    (gio:menu-append-item file-submenu quit-item)
    (gio:menu-append-submenu menu "File" file-submenu)
    (gio:menu-append-item help-submenu about-item)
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
                      (loop for aw = (gtk4:application-active-window app)
                            until (null aw)
                            do (gtk4:window-close aw)))))
    (gtk4:connect about-action "activate"
                  (lambda (_action _param)
                    (declare (ignore _action _param))
                    (process-event host :menu-simple (list "about"))
                    (present-gtk4-about-dialog host)))
    (gio:action-map-add-action app quit-action)
    (gio:action-map-add-action app about-action)
    (gobj:object-unref quit-action)
    (gobj:object-unref about-action)))

(defun %gdk-sym (name)
  (let ((pkg (find-package :gdk)))
    (and pkg (find-symbol (string name) pkg))))

(defun %fallback-keyval-name (keyval)
  (case keyval
    ((#xff08) "BackSpace")
    ((#xff09) "Tab")
    ((#xff0d #xff8d) "Return")
    ((#xff1b) "Escape")
    ((#xff50) "Home")
    ((#xff51) "Left")
    ((#xff53) "Right")
    ((#xff57) "End")
    ((#xffff) "Delete")
    ((#xffe1) "Shift_L")
    ((#xffe2) "Shift_R")
    ((#xffe3) "Control_L")
    ((#xffe4) "Control_R")
    ((#xffe5) "Caps_Lock")
    ((#xffe6) "Shift_Lock")
    ((#xffe7) "Meta_L")
    ((#xffe8) "Meta_R")
    ((#xffe9) "Alt_L")
    ((#xffea) "Alt_R")
    ((#xffeb) "Super_L")
    ((#xffec) "Super_R")
    ((#xffed) "Hyper_L")
    ((#xffee) "Hyper_R")
    ((#xfe03) "ISO_Level3_Shift")
    (otherwise
     (let ((ch (and (integerp keyval)
                    (or (<= 32 keyval 126)
                        (<= 160 keyval 255))
                    (code-char keyval))))
       (if ch
           (string ch)
           (format nil "~A" keyval))))))

(defun %translate-gtk4-key-args (args)
  (destructuring-bind (keyval keycode keymods &rest _extra) args
    (declare (ignore _extra))
    (let* ((to-unicode (%gdk-sym "KEYVAL-TO-UNICODE"))
           (keyval-name (%gdk-sym "KEYVAL-NAME"))
           (escape-sym (%gdk-sym "+KEY-ESCAPE+"))
           (backspace-sym (%gdk-sym "+KEY-BACKSPACE+"))
           (delete-sym (%gdk-sym "+KEY-DELETE+"))
           (escape-val (or (and escape-sym (boundp escape-sym) (symbol-value escape-sym))
                           #xff1b))
           (backspace-val (or (and backspace-sym (boundp backspace-sym) (symbol-value backspace-sym))
                              #xff08))
           (delete-val (or (and delete-sym (boundp delete-sym) (symbol-value delete-sym))
                           #xffff))
           (unicode (cond
                      ((and (integerp keyval) to-unicode (fboundp to-unicode))
                       (funcall to-unicode keyval))
                      ((and (integerp keyval)
                            (or (<= 32 keyval 126)
                                (<= 160 keyval 255)))
                       keyval)
                      (t 0)))
           (ignored-keyvals (list escape-val backspace-val delete-val))
           (ch (and (integerp unicode)
                    (plusp unicode)
                    (not (member keyval ignored-keyvals))
                    (code-char unicode)))
           (entered (if ch (string ch) ""))
           (key-name (if (and keyval-name (fboundp keyval-name))
                         (funcall keyval-name keyval)
                         (%fallback-keyval-name keyval)))
           (mod-bits (if (integerp keymods) keymods 0))
           (mods (remove-if (lambda (m) (member m '(:num-lock)))
                            (loop for modname in '(:shift :caps-lock :ctrl :alt
                                                   :num-lock :k6 :win :alt-gr)
                                  for x = 0 then (1+ x)
                                  for modcode = (mask-field (byte 1 x) mod-bits)
                                  unless (zerop modcode)
                                    collect modname))))
      (list entered key-name keycode mods))))

(defun %xy-from-signal-args (args)
  (cond
    ((and (>= (length args) 2)
          (realp (first args))
          (realp (second args)))
     (list (first args) (second args)))
    ((and (>= (length args) 3)
          (realp (second args))
          (realp (third args)))
     (list (second args) (third args)))
    (t '(0 0))))

(defun %click-coords-from-signal-args (args)
  (cond
    ((and (>= (length args) 3)
          (realp (second args))
          (realp (third args)))
     (list (second args) (third args)))
    ((and (>= (length args) 2)
          (realp (first args))
          (realp (second args)))
     (list (first args) (second args)))
    (t '(0 0))))

(defun %resize-dims-from-signal-args (args host)
  (cond
    ((and (>= (length args) 2)
          (integerp (first args))
          (integerp (second args)))
     (list (first args) (second args)))
    ((and (>= (length args) 3)
          (integerp (second args))
          (integerp (third args)))
     (list (second args) (third args)))
    (t
     (let ((area (drawing-area host)))
       (list (if area (max 1 (gtk4:widget-width area)) 600)
             (if area (max 1 (gtk4:widget-height area)) 400))))))

(defun install-gtk4-event-controllers (win area host)
  "Attach GTK4 key, motion, click, resize, and timeout controllers wired to HOST."
  (let ((key-controller (gtk4:make-event-controller-key))
        (motion-controller (gtk4:make-event-controller-motion))
        (click-controller (gtk4:make-gesture-click)))
    (gtk4:widget-add-controller win key-controller)
    (gtk4:connect key-controller "key-pressed"
                  (lambda (_ctrl &rest args)
                    (declare (ignore _ctrl))
                    (process-event host :key-pressed
                                   (%translate-gtk4-key-args args))))

    (gtk4:widget-add-controller area motion-controller)
    (gtk4:connect motion-controller "enter"
                  (lambda (_ctrl &rest args)
                    (declare (ignore _ctrl))
                    (process-event host :motion-enter
                                   (%xy-from-signal-args args))))
    (gtk4:connect motion-controller "motion"
                  (lambda (_ctrl &rest args)
                    (declare (ignore _ctrl))
                    (process-event host :motion
                                   (%xy-from-signal-args args))))
    (gtk4:connect motion-controller "leave"
                  (lambda (_ctrl &rest args)
                    (declare (ignore _ctrl args))
                    (process-event host :motion-leave)))

    (gtk4:widget-add-controller area click-controller)
    (gtk4:connect click-controller "pressed"
                  (lambda (gesture &rest args)
                    (let ((btn (gtk4:gesture-single-current-button gesture))
                          (xy (%click-coords-from-signal-args args)))
                      (process-event host :pressed (cons btn xy)))))
    (gtk4:connect click-controller "released"
                  (lambda (gesture &rest args)
                    (let ((btn (gtk4:gesture-single-current-button gesture))
                          (xy (%click-coords-from-signal-args args)))
                      (process-event host :released (cons btn xy)))))

    (gtk4:connect area "resize"
                  (lambda (_area &rest args)
                    (declare (ignore _area))
                    (process-event host :resize
                                   (%resize-dims-from-signal-args args host))))

    (glib:timeout-add 250
                      (lambda (&rest args)
                        (declare (ignore args))
                        (process-event host :timeout)
                        glib:+source-continue+))))

(cffi:defcallback %gtk4-backend-draw-cb :void ((area :pointer)
                                              (cr :pointer)
                                              (w :int)
                                              (h :int)
                                              (data :pointer))
  (declare (ignore area data))
  (let ((host *default-display-host*))
    (when (typep host 'gtk4-display-host)
      (mc:set-host-dimensions host w h)
      (let ((cairo:*context* (make-instance 'cairo:context
                                            :pointer cr
                                            :width w
                                            :height h
                                            :pixel-based-p nil)))
        (draw-window host)))))

(defun run-gtk4-backend (host &key (width 600) (height 400))
  "Start a GTK4 application window backed by HOST (a GTK4-DISPLAY-HOST)."
  (check-type host gtk4-display-host)
  (mc:set-host-dimensions host width height)
  (let ((app (gtk4:make-application :application-id "org.example.demo-morphenator"
                                    :flags gio:+application-flags-flags-none+)))
    (setf (gtk-app host) app)
    (gtk4:connect
     app "activate"
     (lambda (application &rest _args)
       (declare (ignore _args))
       (let* ((win (gtk4:make-application-window :application application))
              (area (gtk4:make-drawing-area)))
         (gtk4:application-add-window application win)
         (setf (gtk-window host) win
               (drawing-area host) area
               (gtk4:window-title win) (title host)
               (gtk4:window-default-size win) (list width height)
               (gtk4:widget-vexpand-p area) t
               (gtk4:widget-focusable-p area) t
               (gtk4:drawing-area-draw-func area)
               (list (cffi:callback %gtk4-backend-draw-cb)
                     (cffi:null-pointer)
                     (cffi:null-pointer)))
         (install-backend-menu-actions application host)
         (setf (gtk4:application-menubar application) (build-backend-menu-model)
               (gtk4:window-child win) area)
         (gtk4:widget-grab-focus area)
         (gtk4:window-present win)
         (install-gtk4-event-controllers win area host))))
    (let ((status (gtk4:application-run app nil)))
      (gobj:object-unref app)
      status)))
