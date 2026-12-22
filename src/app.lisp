(in-package :ast-graph)

;;; The state of the viewer, and moving from one project to the next.

(defstruct app
  ;; Where the user is. The first of VISITS is on screen and the rest is the
  ;; trail behind it. FORWARD holds what PREVIOUS-PACKAGE left.
  (visits '()) (forward '())
  ;; Camera
  (rot-x 20.0) (rot-y 0.0)
  (distance 15.0)
  (auto-fit t)           ; follow the size of the cloud until the user zooms
  (center (list 0.0 0.0 0.0))
  (pan (list 0.0 0.0))   ; offset of the view, from dragging with the right button
  (focus nil)            ; node to keep in the middle
  (aim nil)              ; point to keep in the middle, from zooming in with the mouse
  (aim-moving nil)       ; true while the view may still be drifting to AIM
  (aim-mouse nil)        ; (x y time) of the last turn of the wheel towards AIM
  (radius 5.0)
  ;; Window and mouse
  (width 1200) (height 800) font
  (mouse-x -1) (mouse-y -1) hover
  (drag nil)             ; (button x y moved-p) while a button is down
  (regions '())          ; clickable parts of the overlay: (x y w h function)
  ;; Keyboard
  (prefix '())           ; keys of an unfinished chord, latest first
  (modifiers 0)
  minibuffer
  (message "") (help-p nil)
  ;; Everything else
  (paused nil) (quit nil)
  (loading nil)          ; name of the project being read, while that runs
  (load-id 0)
  (stop-loading nil)     ; function that stops the profiled Lisp, while one runs
  (profile-place "new Lisp") (profile-work '()) ; last answers; work by project name
  (results '())          ; functions from other threads, run by the event loop
  (lock (bt:make-lock "cloud-view"))
  (system-names :unknown))

(defun current-visit (app) (first (app-visits app)))

(defun current-graph (app)
  (let ((visit (current-visit app)))
    (and visit (visit-graph visit))))

(defun selected (app)
  (let ((visit (current-visit app)))
    (and visit (visit-selected visit))))

(defun say (app control &rest arguments)
  "Show a message in the echo area."
  (setf (app-message app) (apply #'format nil control arguments)))

;;; Work in other threads

(defun run-in-viewer (app function)
  "Have the event loop call FUNCTION. For use from other threads."
  (bt:with-lock-held ((app-lock app))
    (push function (app-results app))))

(defun run-results (app)
  (let ((functions (bt:with-lock-held ((app-lock app))
                     (shiftf (app-results app) '()))))
    (mapc #'funcall (reverse functions))))

(defun load-in-background (app label load show &key (message "Reading ~A..."))
  "Call LOAD in another thread, then SHOW with its value in the event loop."
  (cancel-loading app)
  (let ((id (app-load-id app)))
    (setf (app-loading app) label)
    (say app message label)
    (bt:make-thread
     (lambda ()
       (let* ((failure nil)
              (value (handler-case (funcall load)
                       (error (condition)
                         (setf failure (substitute #\Space #\Newline
                                                   (princ-to-string condition)))
                         nil))))
         (run-in-viewer app
                        (lambda ()
                          (when (= id (app-load-id app)) ; not cancelled with C-g
                            (setf (app-loading app) nil (app-stop-loading app) nil)
                            (if failure
                                (say app "~A" (clip failure 140))
                                (funcall show value)))))))
     :name "cloud-view reader")))

(defun cancel-loading (app)
  (incf (app-load-id app))
  (setf (app-loading app) nil)
  (let ((stop (shiftf (app-stop-loading app) nil)))
    (when stop
      ;; Reaching another Lisp can take a while.
      (bt:make-thread (lambda () (ignore-errors (funcall stop)))
                      :name "cloud-view stop"))))

(defparameter *large-graph* 2000
  "Graphs with more nodes than this move too slowly to watch, so they arrive finished.")

(defun settle (graph)
  "Untangle GRAPH before it is first shown."
  (let ((large (> (length (graph-nodes graph)) *large-graph*)))
    (loop with end = (+ (get-internal-real-time)
                        (* (if large 6 3/2) internal-time-units-per-second))
          repeat 150
          while (< (get-internal-real-time) end)
          do (step-physics graph))
    (when large (setf (graph-heat graph) 0.0))))

;;; Moving between projects

(defun reset-camera (app)
  (setf (app-auto-fit app) t
        (app-focus app) nil
        (app-aim app) nil
        (app-aim-moving app) nil
        (app-aim-mouse app) nil
        (app-pan app) (list 0.0 0.0)))

(defun describe-visit (app)
  (let ((project (visit-project (current-visit app))))
    (say app "~A: ~D definition~:P, ~D dependenc~:@P~@[, ~D form~:P not readable~]"
         (project-name project)
         (length (project-definitions project))
         (length (project-dependencies project))
         (and (plusp (project-skipped project)) (project-skipped project)))))

(defun arrive (app)
  "Call after the first of VISITS has changed."
  (reset-camera app)
  ;; Start close and let the camera pull back, as if coming out of the cube.
  (setf (app-distance app) 3.0
        (app-hover app) nil)
  (describe-visit app))

(defun return-to (app visit)
  "Go back along the trail to VISIT."
  (loop until (or (eq visit (current-visit app)) (null (rest (app-visits app))))
        do (push (pop (app-visits app)) (app-forward app)))
  (arrive app))

(defun find-visit (app name)
  (find name (app-visits app) :test #'string=
        :key (lambda (visit) (project-name (visit-project visit)))))

(defun visit-designator (app designator &key (after #'identity))
  "Make the project that DESIGNATOR names the primary one on screen.
What was on screen becomes the first cube of its trail."
  (let ((known (find-visit app designator)))
    (if known
        (unless (eq known (current-visit app))
          (return-to app known))
        (let ((trail (app-visits app)))
          (load-in-background
           app designator
           (lambda ()
             (let* ((project (load-project designator))
                    (graph (build-graph project trail)))
               (funcall after graph)
               (settle graph)
               (make-visit :project project :graph graph)))
           (lambda (visit)
             ;; A path or a package name can turn out to be a project we have.
             (let ((known (find-visit app (project-name (visit-project visit)))))
               (cond (known (return-to app known))
                     (t (push visit (app-visits app))
                        (setf (app-forward app) '())
                        (arrive app))))))))))

(defun refresh (app)
  "Read the current project again, keeping the layout."
  (let ((old (current-visit app)))
    (when old
      (let* ((trail (rest (app-visits app)))
             (project (visit-project old))
             (selected (visit-selected old)))
        (load-in-background
         app (project-name project)
         (lambda ()
           (let* ((new (load-project (project-designator project)))
                  (graph (build-graph new trail)))
             (make-visit :project new :graph graph)))
         (lambda (visit)
           (when (eq old (current-visit app))
             (copy-layout (visit-graph old) (visit-graph visit))
             (setf (first (app-visits app)) visit
                   (app-focus app) nil
                   (app-hover app) nil)
             (when selected
               (select app (find-if (lambda (node)
                                      (and (eq (node-kind node) (node-kind selected))
                                           (string= (node-label node) (node-label selected))))
                                    (graph-nodes (visit-graph visit)))))
             (describe-visit app))))))))

;;; Profiling

(defun parse-place (text)
  "Where to profile, from the user's answer: :NEW, :EMACS or a port."
  (let ((port (ignore-errors (parse-integer (string-left-trim "localhost:" text)))))
    (cond ((and port (< 0 port 65536)) port)
          ((search "emacs" (string-downcase text)) :emacs)
          ((search "new" (string-downcase text)) :new)
          (t (error "~A is not a place to profile. Use a new Lisp, Emacs, or a Swank port."
                    text)))))

(defun parse-work (text)
  "What to run: NIL for the test suite, seconds to watch, or an expression."
  (cond ((string= text "") nil)
        ((every #'digit-char-p text) (max 1 (parse-integer text)))
        (t text)))

(defun profile-visit (app visit work place)
  "Run WORK in PLACE and show the time it takes on the lines of VISIT."
  (let* ((project (visit-project visit)) (name (project-name project))
         (id nil) (stop nil))
    (load-in-background
     app name
     (lambda ()
       (run-job project work place
                (lambda (stopper)
                  (run-in-viewer app
                                 (lambda ()
                                   (setf stop stopper)
                                   (if (eql id (app-load-id app))
                                       (setf (app-stop-loading app) stop)
                                       ;; Cancelled before the job had started.
                                       (bt:make-thread
                                        (lambda () (ignore-errors (funcall stop))))))))))
     (lambda (result) (show-samples app visit result))
     :message "Compiling and profiling ~A... (C-g stops it)")
    (setf id (app-load-id app))))

(defun show-samples (app visit result)
  (destructuring-bind (&key failure (seconds 0) traces &allow-other-keys) result
    (let ((name (project-name (visit-project visit))))
      (remove-profile visit)
      (let ((profile (and traces
                          (apply-samples (visit-graph visit) (visit-project visit) traces))))
        (setf (visit-profile visit) profile)
        (cond ((and failure (null profile)) (say app "~A" (clip failure 150)))
              ((null profile)
               (say app "Nothing in ~A ran for long enough to measure. ~
                         Try C-c p with an expression that calls it" name))
              (t (say app "~A: ~,1F s, ~D samples in this code~@[. It stopped with: ~A~]. ~
                           q hides the timings"
                      name seconds (profile-samples profile)
                      (and failure (clip failure 60)))))))))

;;; Acting on nodes

(defun node-place (node)
  (format nil "~A:~D" (file-namestring (node-file node)) (node-line node)))

(defun select (app node &key focus)
  (let ((visit (current-visit app)))
    (when visit
      (setf (visit-selected visit) node)
      (when focus (setf (app-focus app) node))
      (when node
        (say app "~A~@[  ~A~]" (node-label node) (and (node-file node) (node-place node)))))))

(defun edit-node (app node)
  (say app "Opening ~A in Emacs" (node-place node))
  (open-in-emacs (node-file node) (node-line node) (node-column node)
                 (lambda (message)
                   (run-in-viewer app (lambda () (say app "~A" message))))))

(defun open-cube (app node)
  (if (eq :trail (node-kind node))
      (return-to app (node-visit node))
      (let* ((dependency (node-dependency node))
             (name (dependency-name dependency)))
        (ecase (dependency-status dependency)
          (:openable (visit-designator app name))
          (:builtin (say app "~A is part of the Lisp system, with no project source to show" name))
          (:missing (say app "~A is not installed. Try (ql:quickload ~S)" name name))))))

(defun activate (app node)
  "What clicking NODE does."
  (cond ((null node))
        ((cube-p node) (select app node) (open-cube app node))
        (t (select app node)
           (when (end-node-p node) (edit-node app node)))))
