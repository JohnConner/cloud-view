(in-package :ast-graph)

;;; The window and its events

;;; Keys from SDL

(defparameter *special-keys*
  '((13 . "RET") (#x40000058 . "RET") (9 . "TAB") (27 . "ESC") (8 . "DEL") (32 . "SPC")
    (127 . "<delete>") (#x4000003A . "<f1>")
    (#x4000004F . "<right>") (#x40000050 . "<left>") (#x40000051 . "<down>")
    (#x40000052 . "<up>") (#x4000004A . "<home>") (#x4000004D . "<end>")
    (#x4000004B . "<prior>") (#x4000004E . "<next>")))

(defparameter *shifted* '((#\, . #\<) (#\. . #\>) (#\= . #\+) (#\- . #\_) (#\/ . #\?)
                          (#\2 . #\@) (#\1 . #\!)))

(defun shift-p (modifiers) (logtest modifiers #x3))
(defun control-p (modifiers) (logtest modifiers #xC0))
(defun meta-p (modifiers) (logtest modifiers #x300))

(defun key-name (code modifiers)
  "Emacs notation for a pressed key, or NIL if it will arrive as text instead."
  (let ((special (cdr (assoc code *special-keys*)))
        (modified (or (control-p modifiers) (meta-p modifiers))))
    (flet ((name (base)
             (format nil "~:[~;C-~]~:[~;M-~]~A" (control-p modifiers) (meta-p modifiers) base)))
      (cond ((and (eql code 32) (not modified)) nil)
            (special (if (and (shift-p modifiers) (string= special "TAB"))
                         (concatenate 'string "S-" (name special))
                         (name special)))
            ((and modified (< 32 code 127))
             (let ((char (code-char code)))
               (name (string (if (shift-p modifiers)
                                 (or (cdr (assoc char *shifted*)) char)
                                 char)))))))))

(defun handle-key-down (app code modifiers)
  (setf (app-modifiers app) modifiers)
  (let ((key (key-name code modifiers)))
    (when key (handle-key app key))))

(defparameter *repeating-keys* "+-<>wn" "What goes on while the key is held.")

(defun handle-text (app text)
  ;; Some systems also send text for keys pressed with Control or Meta.
  (unless (or (control-p (app-modifiers app)) (meta-p (app-modifiers app))
              ;; Most letters go back and forth, so holding one must not run it again.
              (and (app-repeated app) (null (app-minibuffer app))
                   (not (find (char text 0) *repeating-keys*))))
    (loop for char across text
          do (handle-key app (if (char= char #\Space) "SPC" (string char))))))

;;; Mouse

(defparameter *click-slack* 4 "Pixels the mouse may move during a click.")

(defun handle-button-down (app button x y)
  (setf (app-mouse-x app) x (app-mouse-y app) y
        (app-pivot app) (find-pivot app)
        (app-drag app)
        (list button x y nil
              ;; A left drag that starts on a node moves that, and any other the camera.
              (and (eql button 1)
                   (null (app-minibuffer app)) (not (app-help-p app)) (not (region-at app x y))
                   (not (and (app-popup app) (popup-at-p (app-popup app) x y)))
                   (grip-at app x y)))))

(defun handle-motion (app x y dx dy)
  (setf (app-mouse-x app) x (app-mouse-y app) y)
  (let ((drag (app-drag app)))
    (when drag
      (destructuring-bind (button start-x start-y moved grip) drag
        (when (or moved (> (+ (abs (- x start-x)) (abs (- y start-y))) *click-slack*))
          (setf (fourth drag) t)
          (when (and (eql button 1) (on-playback-bar-p app start-x start-y)) (seek app x))
          (unless (region-at app start-x start-y)
            (case button
              (1 (cond (grip (drag-nodes app grip x y))
                       (t (turn-with-mouse app dx dy))))
              (t (setf (app-panning app) nil)
                 (pan app dx dy)))))))))

(defun turn-with-mouse (app dx dy)
  "Turn the cloud the way the mouse went, also when the picture is turned."
  ;; Who drags has another way in mind than what was asked for before.
  (setf (app-turning app) nil)
  (let ((roll (* (app-roll app) (/ (float pi 1.0) 180))))
    (turn-camera app (* 0.5 (+ (* (cos roll) dx) (* (sin roll) dy)))
                 (* 0.5 (- (* (cos roll) dy) (* (sin roll) dx))))))

(defun pan (app dx dy)
  "Move the picture by so many pixels."
  ;; A focused node would go back to the middle.
  (when (app-focus app) (setf (app-focus app) nil (app-auto-fit app) nil))
  (setf (app-pan app) (list (+ (first (app-pan app)) dx) (+ (second (app-pan app)) dy))))

(defun handle-button-up (app button x y)
  (let ((drag (shiftf (app-drag app) nil)))
    (setf (app-mouse-x app) x (app-mouse-y app) y)
    (when (and drag (fifth drag)) (let-go app (fifth drag)))
    (when (and drag (eql button (first drag)) (not (fourth drag)))
      (let ((region (region-at app x y))
            (popup (app-popup app)))
        (when (and popup (not (popup-at-p popup x y))) (setf (app-popup app) nil))
        (cond (region (when (eql button 1) (funcall region app)))
              ((app-minibuffer app)
               (let ((node (node-under-mouse app)))
                 (when (and node (minibuffer-pick (app-minibuffer app)) (not (hub-p node)))
                   (pick-node app node))))
              ((and (eql button 1) (control-p (app-modifiers app)))
               (setf (app-prefix app) '())
               (show-variable app (node-under-mouse app) x y))
              (popup) ; this click only closed it
              (t (let ((node (node-under-mouse app)))
                   (setf (app-prefix app) '())
                   (if (eql button 1)
                       (activate app node)
                       (select app node)))))))))

(defun handle-wheel (app amount &optional (precise amount))
  "AMOUNT is in whole steps, and PRECISE has the parts of a step that a touchpad sends."
  (let ((popup (app-popup app)))
    (cond ((and popup (popup-at-p popup (app-mouse-x app) (app-mouse-y app)))
           (scroll-popup popup (* -3 amount)))
          ((and (app-minibuffer app) (minibuffer-matches (app-minibuffer app)))
           (move-match app (- amount)))
          ((and (app-tracing app)
                (box-at-p (tracing-box (app-tracing app)) (app-mouse-x app) (app-mouse-y app)))
           (scroll-calls (app-tracing app) (* -3 amount)))
          (t (zoom-steps app precise)))))

(defun zoom-steps (app steps)
  "Zoom like so many steps of the wheel: around the mouse, or the middle if it is elsewhere."
  (setf (app-focus app) nil)
  (if (< -1 (app-mouse-x app) (app-width app))
      (zoom-often app *zoom-step* steps (app-mouse-x app) (app-mouse-y app))
      (zoom-often app *zoom-step* steps)))

(defun precise-amount (amount precise)
  "PRECISE if it goes with AMOUNT. Versions of SDL before 2.0.18 don't set it."
  (if (< (abs (- precise amount)) 1.0) precise amount))

;;; Main loop

(defun update (app)
  "Everything that happens between two frames."
  (run-results app)
  (advance-playback app)
  (refresh-shown app)
  (let ((graph (current-graph app)))
    (when graph
      (unless (app-paused app) (step-physics graph))
      ;; What the mouse holds must stay under it.
      (unless (and (app-drag app) (fifth (app-drag app))) (follow-camera app))
      (let ((profile (visit-profile (current-visit app))))
        (when profile (ease-heat profile)))))
  (setf (app-hover app)
        (and (not (app-drag app))
             (or (null (app-minibuffer app)) (minibuffer-pick (app-minibuffer app))) (not (app-help-p app))
             (node-under-mouse app))))

(defun handle-window-event (app event width height)
  "EVENT is the number of one of SDL's window events, and WIDTH and HEIGHT are what it says."
  (cond ((= event sdl2-ffi:+sdl-windowevent-size-changed+)
         (setf (app-width app) (max 1 width) (app-height app) (max 1 height)))
        ((= event sdl2-ffi:+sdl-windowevent-leave+) (setf (app-mouse-x app) -1000))
        ((= event sdl2-ffi:+sdl-windowevent-focus-gained+) (note-focus app t))
        ((or (= event sdl2-ffi:+sdl-windowevent-focus-lost+)
             (= event sdl2-ffi:+sdl-windowevent-minimized+))
         (note-focus app nil))))

(defun window-focused-p (window)
  "Whether WINDOW has the keyboard now. It can open behind others."
  (logtest sdl2-ffi:+sdl-window-input-focus+ (sdl2-ffi.functions:sdl-get-window-flags window)))

(defvar *running-app* nil "The APP whose window opened last.")

(defun run-viewer (app)
  (let ((listener (handler-case (start-listener app)
                    (error (condition)
                      (say app "Emacs can't reach this viewer: ~A" condition)
                      nil))))
    (look-for-projects app)
    (unwind-protect (run-window app)
      (setf (app-window app) nil)
      (end-tracing app)
      (save-layouts app)
      (stop-control app)
      (end-voice app)
      (when listener (stop-listener listener)))))

(defun run-window (app)
  (let ((forget-app-id (set-app-id)))
    (unwind-protect (run-window-events app forget-app-id)
      (funcall forget-app-id))))

(defun run-window-events (app shown)
  "Show APP in a window until the user closes it. Calls SHOWN once the window is there."
  (setf *running-app* app)
  (sdl2:with-init (:video)
    (sdl2:with-window (win :title (window-title) :w (app-width app) :h (app-height app)
                           :flags '(:opengl :shown :resizable))
      (sdl2:with-gl-context (gl-context win)
        (set-window-icon win)
        (gl:enable :point-smooth :blend)
        (gl:blend-func :src-alpha :one-minus-src-alpha)
        (setf (app-font app) (make-gl-font *font-size*)
              (app-window app) win)
        (sdl2-ffi.functions:sdl-start-text-input)
        (funcall shown)
        (note-focus app (window-focused-p win))
        (when (listens-from-start-p) (start-voice app))
        (sdl2:with-event-loop (:method :poll)
          (:windowevent (:event event :data1 width :data2 height)
                        (handle-window-event app event width height))
          (:mousewheel (:y y :precise-y precise)
                       (handle-wheel app y (precise-amount y precise)))
          (:mousemotion (:x x :y y :xrel dx :yrel dy) (handle-motion app x y dx dy))
          (:mousebuttondown (:button button :x x :y y) (handle-button-down app button x y))
          (:mousebuttonup (:button button :x x :y y)
                          ;; The window may have missed the key going down or up.
                          (setf (app-modifiers app) (sdl2-ffi.functions:sdl-get-mod-state))
                          (handle-button-up app button x y))
          (:keydown (:keysym keysym :repeat repeat)
                    (setf (app-repeated app) (plusp repeat))
                    (handle-key-down app (sdl2:sym-value keysym) (sdl2:mod-value keysym)))
          (:keyup (:keysym keysym)
                  (setf (app-modifiers app) (sdl2:mod-value keysym)))
          (:textinput (:text text) (handle-text app text))
          (:idle ()
                 (when (app-quit app) (sdl2:push-event :quit))
                 (update app)
                 (when (app-image app) (save-image app))
                 (draw-frame app)
                 (when (app-picture app) (save-window app))
                 (sdl2:gl-swap-window win)
                 (sdl2:delay 10))
          (:quit ()
                 (let ((job (app-job app)))
                   (when (and job (job-stop job)) (ignore-errors (funcall (job-stop job)))))
                 t))))))

(defun view (&optional designator)
  "Open the viewer on DESIGNATOR: a system name, a package name, or the path of
a directory, .asd file or .lisp file. Without one, ask in the window."
  (let ((app (make-app)))
    (if designator
        (visit-designator app (if (pathnamep designator)
                                  (uiop:native-namestring designator)
                                  (string-downcase-name designator)))
        (find-project app))
    (run-viewer app)))

(defun string-downcase-name (designator)
  (if (symbolp designator) (string-downcase designator) designator))

(defun visualize-file (filepath)
  "Show one file with the syntax tree of every definition in it."
  (let ((app (make-app)))
    (visit-designator app (uiop:native-namestring (truename filepath))
                      :after (lambda (graph)
                               (loop for node across (copy-seq (graph-nodes graph))
                                     when (definition-node-p node)
                                       do (expand-node graph node))))
    (run-viewer app)))

(defun main ()
  "Entry point of the cloud-view script, which passes its argument in the environment."
  ;; When stopping, SBCL waits a minute for the window's thread, which never
  ;; ends by itself. Close the window instead, and don't wait long after errors.
  #+sbcl
  (setf sb-ext:*exit-timeout* 2)
  #+sbcl
  (sb-sys:enable-interrupt sb-unix:sigterm
                           (lambda (&rest arguments)
                             (declare (ignore arguments))
                             (if *running-app*
                                 (setf (app-quit *running-app*) t)
                                 (sb-ext:exit :code 143 :abort t))))
  (let ((argument (uiop:getenvp "CLOUD_VIEW_PROJECT")))
    (unless (run-option argument) (view argument))))
