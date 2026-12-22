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
  (popup nil)            ; the POPUP with a variable's value
  ;; Everything else
  (paused nil) (quit nil)
  (loading nil)          ; name of the project being read, while that runs
  (load-id 0)
  (job nil)              ; the JOB that is being profiled
  (profile-place "new Lisp") (profile-work '()) ; last answers; work by project name
  (attached nil)         ; running Lisp to read variables in: :EMACS or a port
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

(defun load-in-background (app label load show)
  "Call LOAD in another thread, then SHOW with its value in the event loop."
  (cancel-loading app)
  (let ((id (app-load-id app)))
    (setf (app-loading app) label)
    (say app "Reading ~A..." label)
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
                            (setf (app-loading app) nil)
                            (if failure
                                (say app "~A" (clip failure 140))
                                (funcall show value)))))))
     :name "cloud-view reader")))

(defun cancel-loading (app)
  (incf (app-load-id app))
  (setf (app-loading app) nil))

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
        (app-hover app) nil
        (app-popup app) nil)
  (describe-visit app)
  (inherit-timings app (current-visit app) (second (app-visits app)))
  (describe-inherited-timings app))

(defun return-to (app visit)
  "Go back along the trail to VISIT."
  (loop until (or (eq visit (current-visit app)) (null (rest (app-visits app))))
        do (push (pop (app-visits app)) (app-forward app)))
  (arrive app))

(defun find-visit (app name)
  (find name (app-visits app) :test #'string=
        :key (lambda (visit) (project-name (visit-project visit)))))

(defun visit-designator (app designator &key (after #'identity) (then #'identity))
  "Make the project that DESIGNATOR names the primary one on screen.
What was on screen becomes the first cube of its trail. Calls AFTER with a new graph
before it is laid out, and THEN with the visit when it is on screen."
  (let ((known (find-visit app designator)))
    (if known
        (progn
          (unless (eq known (current-visit app))
            (return-to app known))
          (funcall then known))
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
                        (arrive app)))
               (funcall then (current-visit app)))))))))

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
             ;; The code that is running is not this code any more.
             (when (and (app-job app) (eq old (job-visit (app-job app)))) (stop-job app))
             (setf (first (app-visits app)) visit
                   (app-focus app) nil
                   (app-hover app) nil)
             (when selected
               (select app (find-if (lambda (node)
                                      (and (eq (node-kind node) (node-kind selected))
                                           (string= (node-label node) (node-label selected))))
                                    (graph-nodes (visit-graph visit)))))
             (describe-visit app)
             (inherit-timings app visit (first trail)))))))))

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
  "What to run: NIL for the test suite, seconds to watch, :WATCH, or an expression."
  (cond ((string= text "") nil)
        ((string-equal text "watch") :watch)
        ((every #'digit-char-p text) (max 1 (parse-integer text)))
        (t text)))

(defstruct job
  "A profiler run."
  visit
  stop       ; function that stops the profiled Lisp, once there is one
  stopped    ; true when the user has stopped it
  ;; VISIT shows this as soon as there are samples in its project.
  (profile (make-profile :live t)))

(defun job-shown-p (job)
  (eq (job-profile job) (visit-profile (job-visit job))))

(defun halt (job)
  "Stop JOB in another thread, because reaching another Lisp can take a while."
  (bt:make-thread (lambda () (ignore-errors (funcall (job-stop job))))
                  :name "cloud-view stop"))

(defun stop-job (app)
  "Stop profiling. The timings so far stay on screen."
  (let ((job (shiftf (app-job app) nil)))
    (when job
      (setf (job-stopped job) t)
      (when (job-stop job) (halt job))
      (set-live app job nil)
      (say app "Stopped profiling ~A~:[~;. q hides the timings~]"
           (project-name (visit-project (job-visit job))) (job-shown-p job)))))

(defun set-live (app job live)
  (setf (profile-live (job-profile job)) live)
  (update-inherited-timings app (job-visit job)))

(defun profile-visit (app visit work place)
  "Run WORK in PLACE and show the time it takes on the lines of VISIT, while it runs."
  (stop-job app)
  (let* ((project (visit-project visit)) (name (project-name project))
         (job (make-job :visit visit)))
    (setf (app-job app) job
          (profile-work (job-profile job)) (describe-work work)
          (visit-selected visit) nil)  ; or the lines would show only the time beneath it
    (say app "Compiling ~A to profile it~@[ as ~A~]... (C-g stops it)" name
         (and (eq place :new) (profile-user project)))
    (flet ((deliver (result show)
             (run-in-viewer app (lambda ()
                                  (cond ((not (eq job (app-job app)))) ; stopped
                                        ((or (member visit (app-visits app))
                                             (member visit (app-forward app)))
                                         (funcall show app job result))
                                        ;; The user has closed the project.
                                        (t (stop-job app)))))))
      (bt:make-thread
       (lambda ()
         (deliver (handler-case
                      (run-job project work place
                               (lambda (stop)
                                 (run-in-viewer app (lambda ()
                                                      (unless (eq place :new)
                                                        (setf (app-attached app) place))
                                                      (setf (job-stop job) stop)
                                                      (when (job-stopped job) (halt job)))))
                               (lambda (result) (deliver result #'show-progress)))
                    (error (condition)
                      (list :failure (substitute #\Space #\Newline (princ-to-string condition)))))
                  #'show-end))
       :name "cloud-view profiler"))))

(defun describe-work (work)
  (etypecase work
    (null "test suite")
    (string work)
    ((eql :watch) "watched")
    (integer (format nil "watched for ~D s" work))))

(defun show-samples (app job result)
  "Show the samples so far, once there are any in this project."
  (let* ((visit (job-visit job)) (profile (job-profile job)))
    (when (getf result :traces)
      (add-samples profile (getf result :seconds) (getf result :traces))
      (unless (job-shown-p job)
        (when (trace-paths (project-node-finder (visit-graph visit) (visit-project visit))
                           (getf result :traces))
          (remove-profile visit)
          (setf (visit-profile visit) profile)))
      (when (job-shown-p job) (update-counts app visit)))))

(defun update-counts (app visit)
  "Show what the profile of VISIT has now, there and in the projects opened from it."
  (let ((graph (visit-graph visit)) (profile (visit-profile visit)))
    (show-counts graph (visit-project visit) profile)
    ;; The selection may have had no time to show until now.
    (set-scope graph profile (visit-selected visit))
    (update-inherited-timings app visit)))

(defun show-progress (app job result)
  (let ((shown (job-shown-p job)))
    (show-samples app job result)
    (when (and (job-shown-p job) (not shown))
      (say app "~A is running, and the lines follow it. C-g stops it"
           (project-name (visit-project (job-visit job)))))))

(defun show-end (app job result)
  (let ((name (project-name (visit-project (job-visit job))))
        (failure (getf result :failure)))
    ;; When the Lisp died there are no samples, but we have those from before.
    (show-samples app job result)
    (set-live app job nil)
    (setf (app-job app) nil)
    (let ((profile (and (job-shown-p job) (job-profile job))))
      (cond ((and failure (null profile)) (say app "~A" (clip failure 150)))
            ((null profile)
             (say app "Nothing in ~A ran for long enough to measure. ~
                       Try C-c p with an expression that calls it" name))
            (t (say app "~A: ~,1F s, ~D samples in this code~@[. It stopped with: ~A~]. ~
                         q hides the timings"
                    name (profile-seconds profile) (profile-samples profile)
                    (and failure (clip failure 60))))))))

;;; Timings of a dependency, from profiling the project that uses it

(defun inherit-timings (app visit parent)
  "Show in VISIT the time that PARENT, the project before it, spent there. A run of
VISIT's own takes precedence."
  (let ((from (and parent (visit-profile parent))) (old (visit-profile visit)))
    (when (and from
               (or (null old) (profile-entry old))
               (not (and (app-job app) (eq visit (job-visit (app-job app))))))
      (let* ((graph (visit-graph visit)) (project (visit-project visit))
             (traces (traces-beneath (profile-finder from) (profile-traces from)))
             (cube (find parent (graph-nodes graph) :key #'node-visit)))
        (when (and cube (or old (trace-paths (project-node-finder graph project) traces)))
          (unless old
            (setf old (make-profile :entry cube) (visit-profile visit) old))
          (setf (profile-seconds old) (profile-seconds from)
                (profile-recent old) (profile-recent from)
                (profile-live old) (profile-live from))
          (show-traces graph project old traces)
          (set-scope graph old (visit-selected visit)))))))

(defun update-inherited-timings (app visit)
  "VISIT has new timings. Pass them on to the projects opened from it."
  (let ((visits (app-visits app)))
    (when (member visit visits)
      (dolist (next (reverse (ldiff visits (member visit visits))))
        (inherit-timings app next visit)
        (setf visit next)))))

(defun describe-inherited-timings (app)
  (let* ((visit (current-visit app)) (profile (visit-profile visit))
         (parent (second (app-visits app))))
    (when (and profile (profile-entry profile) parent (visit-profile parent))
      (say app "~A spent ~,1F% of its time in ~A. q hides the timings"
           (project-name (visit-project parent))
           (* 100.0 (/ (profile-samples profile)
                       (max 1 (profile-samples (visit-profile parent)))))
           (project-name (visit-project visit))))))

;;; Recent time, resetting, saving

(defun measured-visit (app)
  "The visit whose own profile is on screen: the current one, or in a dependency the
one that its timings come from. Signals an error when there is none."
  (let ((visit (find-if-not (lambda (visit)
                              (and (visit-profile visit) (profile-entry (visit-profile visit))))
                            (app-visits app))))
    (unless (and visit (visit-profile visit))
      (error "There are no timings here. C-c p makes them, and C-c o opens saved ones"))
    visit))

(defun toggle-recent (app)
  (let* ((visit (measured-visit app)) (profile (visit-profile visit)))
    (when (null (profile-history profile))
      (error "There is only a total of these timings"))
    (setf (profile-recent profile) (not (profile-recent profile)))
    (update-counts app visit)
    (say app "Showing ~:[all the time so far~;only the last ~D seconds~]. C-c r switches"
         (profile-recent profile) *recent-seconds*)))

(defun reset-timings (app)
  "Count from zero again. A program that is running goes on."
  (let* ((job (app-job app))
         (visit (if (and job (job-shown-p job)) (job-visit job) (measured-visit app)))
         (profile (visit-profile visit))
         (name (project-name (visit-project visit))))
    (cond ((and job (eq job (app-job app)) (job-shown-p job))
           (reset-counts (visit-graph visit) (visit-project visit) profile)
           (update-counts app visit)
           (say app "Counting ~A from zero" name))
          (t
           (dolist (other (ldiff (app-visits app) (member visit (app-visits app))))
             (when (and (visit-profile other) (profile-entry (visit-profile other)))
               (remove-profile other)))
           (remove-profile visit)
           (say app "Cleared the timings of ~A" name)))))

(defun save-timings (app visit name)
  (let ((file (saved-profile-file name)))
    (save-profile (visit-profile visit) (visit-project visit) file)
    (say app "Saved ~A" (uiop:native-namestring file))))

(defun open-timings (app name)
  "Open the project that saved timings are of, and show them."
  (let* ((saved (read-saved-profile (saved-profile-file name)))
         (seconds (getf saved :seconds)))
    (visit-designator
     app (getf saved :project)
     :then (lambda (visit)
             (when (and (app-job app) (eq visit (job-visit (app-job app)))) (stop-job app))
             (remove-profile visit)
             (setf (visit-selected visit) nil)
             (let ((profile (make-profile :all-traces (getf saved :traces) :all-seconds seconds
                                          :work (getf saved :work))))
               (setf (visit-profile visit) profile)
               (update-counts app visit)
               (say app "~A, saved ~A (~A): ~,1F s, ~D samples in this code. q hides them"
                    (project-name (visit-project visit)) (getf saved :date)
                    (clip (getf saved :work) 40) seconds (profile-samples profile)))))))

;;; Acting on nodes

(defun node-place (node)
  (format nil "~A:~D" (file-namestring (node-file node)) (node-line node)))

(defun select (app node &key focus)
  (let ((visit (current-visit app)))
    (when visit
      (setf (visit-selected visit) node)
      (when focus (setf (app-focus app) node))
      (when (visit-profile visit)
        (set-scope (visit-graph visit) (visit-profile visit) node))
      (when node
        (say app "~A~@[  ~A~]~@[  ~A~]" (node-label node)
             (and (node-file node) (node-place node))
             (and (visit-profile visit) (node-definition node)
                  (describe-time (visit-profile visit) (or (node-owner node) node))))))))

(defun describe-time (profile node)
  (multiple-value-bind (all own) (time-at profile node)
    (if (zerop all)
        (if (profile-recent profile)
            "no recent time"
            "no time measured, so the lines show the whole project")
        (format nil "~,1F% of the CPU time, ~,1F% in its own code" (* 100 all) (* 100 own)))))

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
        ;; SYS may have been set since the project was read.
        (when (string= name "sbcl")
          (setf (dependency-status dependency) (system-status name)))
        (ecase (dependency-status dependency)
          (:openable (visit-designator app name))
          (:builtin (say app "~:[~A is part of the Lisp system, with no project source to show~;~*~A~]"
                         (string= name "sbcl") name (sbcl-source-advice)))
          (:missing (say app "~A is not installed. Try (ql:quickload ~S)" name name))))))

(defun activate (app node)
  "What clicking NODE does. While timings are on screen, the first click on a
definition shows the time beneath it, and the next one opens Emacs."
  (cond ((null node)
         (when (visit-profile (current-visit app)) (select app nil)))
        ((cube-p node) (select app node) (open-cube app node))
        ((and (visit-profile (current-visit app)) (not (eq node (selected app))))
         (select app node))
        (t (select app node)
           (when (end-node-p node) (edit-node app node)))))
