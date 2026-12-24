(in-package :ast-graph)

;;; The state of the viewer, and moving from one project to the next.

(defparameter *focus-size* 2.5)

(defstruct turning
  "A turn that takes several frames, to these angles in degrees around PIVOT or the APP-CENTER."
  (frame 0) across tilt roll pivot)

(defstruct app
  ;; Where the user is. The first of VISITS is on screen and the rest is the
  ;; trail behind it. FORWARD holds what PREVIOUS-PACKAGE left.
  (visits '()) (forward '())
  ;; Camera
  (rot-x 20.0) (rot-y 0.0)
  (roll 0.0)             ; how far the picture is turned, clockwise in degrees
  (distance 15.0)
  (auto-fit t)           ; follow the size of the cloud until the user zooms
  (center (list 0.0 0.0 0.0))
  (pan (list 0.0 0.0))   ; offset of the view, from dragging with the right button
  (focus nil)            ; node to keep in the middle
  (focus-size *focus-size*) ; how much to enlarge the picture for that
  (magnification 1.0)    ; how much the picture is enlarged, from zooming
  (zoom-left 0.0)        ; logarithm of the zoom that the next frames still have to do
  (zoom-place nil)       ; (x y) in the window that stays where it is meanwhile
  (pivot nil)            ; point that a drag turns the cloud around, or NIL for CENTER
  (turning nil)          ; the TURNING that the next frames still have to do, or NIL
  (turned-around nil)    ; the pivot of the last one
  (panning nil)          ; (FRAME X Y): how far the next frames still have to pan, or NIL
  (radius 5.0)
  ;; Window and mouse
  (width 1200) (height 800) font
  (window nil)           ; the SDL window, once there is one
  (focused t)            ; whether that has the keyboard
  (mouse-x -1) (mouse-y -1) hover
  (drag nil)             ; (button x y moved-p grip) while a button is down
  (regions '())          ; clickable parts of the overlay: (x y w h function)
  ;; Keyboard
  (prefix '())           ; keys of an unfinished chord, latest first
  (modifiers 0)
  minibuffer
  (message "") (help-p nil)
  (popup nil)            ; the POPUP with a variable's value
  ;; Everything else
  (paused nil) (quit nil)
  (loading nil)          ; the LOADING that is going on, or NIL
  (opened (make-hash-table :test 'equal)) ; designator -> OPENED, for the whole session
  (closed '())           ; (NAME . DESIGNATOR) of those that were closed for an unrelated one
  (load-id 0)
  (job nil)              ; the JOB that is being profiled
  (job-ended nil)        ; when one that has timings ended by itself, until the next q
  (repeated nil)         ; whether the last key went down again by being held
  (profile-place "new Lisp") (profile-work '()) ; last answers; work by project name
  (checking nil)         ; function that stops the check of an .asd file that is going on
  (attached nil)         ; running Lisp to read variables in: :EMACS or a port
  (image nil)            ; file to save the next frame to
  (picture nil)          ; (FILE . FUNCTION) for a picture that another program wants, or NIL
  (control nil)          ; the LISTENER for programs that drive the viewer, while that is on
  (control-last nil)     ; the last thing that one of them did
  (voice nil)            ; the VOICE that listens for spoken commands, while that is on
  (ticker (make-ticker)) ; the tips at the bottom, while VOICE is there
  (tracing nil)          ; the TRACING whose calls are shown
  (bookmarks :unknown)   ; list of BOOKMARKs once the file has been read
  (search-index (make-hash-table :test 'equal :synchronized t)) ; designator -> SEARCHED
  (use-index (make-hash-table :test 'equal :synchronized t)) ; designator -> USED-NAMES
  (results '())          ; functions from other threads, run by the event loop
  (lock (bt:make-lock "cloud-view")))

(defun current-visit (app) (first (app-visits app)))

(defun shown-graph (visit)
  "The part of the graph of VISIT that is on screen."
  (cond ((visit-circle visit) (circle-graph (visit-circle visit)))
        ((visit-busy visit) (busy-graph (visit-busy visit)))
        (t (visit-graph visit))))

(defun current-graph (app)
  (let ((visit (current-visit app)))
    (and visit (shown-graph visit))))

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

(defstruct loading
  "Work on opening a project, for the loading bar."
  name
  (start (get-internal-real-time))
  (done 0.0)  ; from 0 to 1
  (stage ""))

(defun load-in-background (app label load show)
  "Call LOAD in another thread, then SHOW with its value in the event loop."
  (cancel-loading app)
  (let ((id (app-load-id app)) (loading (make-loading :name label))
        (directory *data-directory*)) ; which other threads would not see
    (setf (app-loading app) loading)
    (say app "Loading ~A... (C-g cancels)" label)
    (bt:make-thread
     (lambda ()
       (catch 'cancelled
         (let* ((failure nil)
                (*data-directory* directory)
                (*report-progress*
                  (lambda (done stage)
                    (unless (= id (app-load-id app)) (throw 'cancelled nil))
                    (setf (loading-stage loading) stage
                          (loading-done loading) done)))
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
                                  (funcall show value))))))))
     :name "cloud-view reader")))

(defun cancel-loading (app)
  (incf (app-load-id app))
  (setf (app-loading app) nil))

(defparameter *large-graph* 2000
  "Graphs with more nodes than this move too slowly to watch, so they arrive finished.")

(defun settle (graph)
  "Untangle GRAPH before it is first shown."
  (let* ((large (> (length (graph-nodes graph)) *large-graph*))
         (start (get-internal-real-time))
         (limit (* (if large 6 3/2) internal-time-units-per-second))
         (steps 150))
    (loop for step below steps
          for time = (- (get-internal-real-time) start)
          while (< time limit)
          do (note-progress :layout (max (/ step steps) (/ time limit)) 1)
             (step-physics graph))
    (when large (setf (graph-heat graph) 0.0))))

;;; Keeping what has been opened

(defstruct opened
  visit   ; the last one of the project
  since)  ; when reading it began

(defun keep-opened (app designator visit since)
  (let ((opened (make-opened :visit visit :since since)))
    (setf (gethash designator (app-opened app)) opened
          (gethash (project-designator (visit-project visit)) (app-opened app)) opened)))

(defun up-to-date-p (opened)
  "True unless a file of the project has changed or gone since it was read."
  (let* ((project (visit-project (opened-visit opened)))
         (designator (project-designator project))
         (system (and (not (project-live-p project))
                      (not (path-designator-p designator))
                      (find-system designator))))
    (every (lambda (file)
             (let ((date (and (probe-file file) (file-write-date file))))
               (and date (< date (opened-since opened)))))
           (append (and system (list (system-asd system))) (project-files project)))))

(defun visit-again (opened trail)
  "A new visit of a project that has been read already, with its cloud as it was."
  (let* ((old (opened-visit opened)) (project (visit-project old))
         (graph (build-graph project trail)))
    (leave-circle old)
    (copy-layout (visit-graph old) graph)
    (when (> (length (graph-nodes graph)) *large-graph*) (setf (graph-heat graph) 0.0))
    (make-visit :project project :graph graph :coverage (visit-coverage old))))

;;; Moving between projects

(defun reset-camera (app)
  (setf (app-auto-fit app) t
        (app-focus app) nil
        (app-magnification app) 1.0
        (app-roll app) 0.0
        (app-zoom-left app) 0.0
        (app-panning app) nil
        (app-pan app) (list 0.0 0.0))
  (when (app-turning app) (setf (turning-roll (app-turning app)) 0.0)))

(defun reset-view (app)
  "RESET-CAMERA, and look at a flat view straight, but at a cloud from above."
  (let ((flat (flat-view (current-visit app))))
    (finish-gliding app)
    (reset-camera app)
    (setf (app-hover app) nil
          (app-turned-around app) nil)
    (cond (flat (setf (app-rot-x app) 0.0 (app-rot-y app) 0.0))
          ((zerop (app-rot-x app)) (setf (app-rot-x app) 20.0)))))

(defun describe-visit (app)
  (let ((project (visit-project (current-visit app))))
    (say app "~A: ~D definition~:P, ~D dependenc~:@P~@[, ~D form~:P not readable~]"
         (project-name project)
         (length (project-definitions project))
         (length (project-dependencies project))
         (and (plusp (project-skipped project)) (project-skipped project)))))

(defun arrive (app)
  "Call after the first of VISITS has changed."
  (reset-view app)
  ;; Start close and let the camera pull back, as if coming out of the cube.
  (setf (app-distance app) 3.0
        (app-hover app) nil
        (app-popup app) nil)
  (describe-visit app)
  (inherit-timings app (current-visit app) (second (app-visits app)))
  (describe-inherited-timings app)
  (check-visit app (current-visit app)))

(defun return-to (app visit)
  "Go back along the trail to VISIT."
  (loop until (or (eq visit (current-visit app)) (null (rest (app-visits app))))
        do (push (pop (app-visits app)) (app-forward app)))
  (arrive app))

(defun find-visit (app name)
  (find name (app-visits app) :test #'string=
        :key (lambda (visit) (project-name (visit-project visit)))))

(defun visit-designator (app designator &key (after #'identity) (then #'identity) from-graph)
  "Make the project that DESIGNATOR names the primary one on screen.
What was on screen becomes the first cube of its trail, or is closed if it has nothing to do
with that project. FROM-GRAPH is true for what the graph on screen led to, which always
goes with it. Calls AFTER with a new graph before it is laid out, and THEN with the visit
when it is on screen."
  (let ((known (find-visit app designator)))
    (if known
        (progn
          (unless (eq known (current-visit app))
            (return-to app known))
          (unless from-graph (setf (visit-named known) t))
          (funcall then known))
        (let ((trail (app-visits app))
              (opened (gethash designator (app-opened app)))
              (since (get-universal-time)))
          (load-in-background
           app designator
           (lambda ()
             (let* ((again (and opened (up-to-date-p opened)))
                    (project (if again
                                 (visit-project (opened-visit opened))
                                 (load-project designator)))
                    (related (or from-graph (goes-with-trail-p project trail)))
                    (trail (if related trail '())))
               (cons related
                     (if again
                         (progn (setf since (opened-since opened))
                                (visit-again opened trail))
                         (let ((graph (build-graph project trail)))
                           (funcall after graph)
                           (unless (lay-out-as-saved project graph) (settle graph))
                           (make-visit :project project :graph graph))))))
           (lambda (loaded)
             (destructuring-bind (related . visit) loaded
               ;; A path or a package name can turn out to be a project we have.
               (let* ((project (visit-project visit))
                      (known (find-visit app (project-name project))))
                 (flet ((show (closed)
                          (keep-opened app designator visit since)
                          (cond (known (return-to app known))
                                (t (push visit (app-visits app))
                                   (setf (app-forward app) '())
                                   (arrive app)))
                          (unless from-graph (setf (visit-named (current-visit app)) t))
                          (when closed
                            (say app "~A. Closed ~{~A~^, ~}" (app-message app) closed))
                          (funcall then (current-visit app))))
                   (if (or known related)
                       (show '())
                       (close-unrelated app project #'show)))))))))))

(defun refresh (app)
  "Read the current project again, keeping the layout."
  (let ((old (current-visit app)))
    (when old
      (let* ((trail (rest (app-visits app)))
             (project (visit-project old))
             (since (get-universal-time)))
        (load-in-background
         app (project-name project)
         (lambda ()
           (let* ((new (load-project (project-designator project)))
                  (graph (build-graph new trail)))
             (make-visit :project new :graph graph)))
         (lambda (visit)
           (when (eq old (current-visit app))
             (keep-opened app (project-designator project) visit since)
             (setf (visit-circle visit) (visit-circle old)
                   (visit-named visit) (visit-named old)
                   (visit-marks visit) (visit-marks old)
                   (visit-coverage visit) (visit-coverage old)
                   (visit-selected visit) (visit-selected old))
             (let ((project (visit-project visit)) (graph (visit-graph visit)))
               (leave-busy old)
               (setf (visit-graph visit) (visit-graph old)
                     (visit-all visit) (visit-all old)
                     (visit-level visit) (visit-level old))
               (change-graph visit project graph))
             ;; The code that is running is not this code any more.
             (when (and (app-job app) (eq old (job-visit (app-job app)))) (stop-job app))
             (setf (first (app-visits app)) visit
                   (app-focus app) nil
                   (app-hover app) nil)
             (when (selected app) (select app (selected app)))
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
  place      ; :NEW, :EMACS or a port
  (then nil) ; function to call at the end instead of saying how it went, if there are timings
  (checked nil) ; true once its Lisp has said what ASDF knows
  ;; VISIT shows this as soon as there are samples in its project.
  (profile (make-profile :live t)))

(defun job-shown-p (job)
  (eq (job-profile job) (visit-profile (job-visit job))))

(defun halt (job)
  "Stop JOB in another thread, because reaching another Lisp can take a while."
  (bt:make-thread (lambda () (ignore-errors (funcall (job-stop job))))
                  :name "cloud-view stop"))

(defparameter *just-ended* 2 "Seconds in which q may still be meant to stop a run.")

(defun just-ended-p (app)
  "Whether a run has ended by itself a moment ago. True only once for each."
  (let ((time (shiftf (app-job-ended app) nil)))
    (and time (< (- (get-internal-real-time) time)
                 (* *just-ended* internal-time-units-per-second)))))

(defun hide-timings (app visit)
  "Hide the timings of VISIT, or show again those that this has hidden."
  (let ((profile (visit-profile visit)) (hidden (visit-hidden visit))
        (name (project-name (visit-project visit))))
    (cond ((and profile (profile-entry profile))
           (remove-profile visit)
           (say app "Hid the timings of ~A" name))
          (profile
           (setf (profile-playback profile) nil)
           (remove-profile visit)
           (setf (visit-hidden visit) profile)
           (say app "Hid the timings of ~A. q shows them again" name))
          (hidden
           (forget-nodes hidden)
           (setf (visit-hidden visit) nil (visit-profile visit) hidden)
           (update-counts app visit)
           (say app "~A: ~,1F s, ~:[~D samples in this code~;~*~A allocated~]. q hides the timings"
                name (profile-seconds hidden) (eq :memory (profile-measure hidden))
                (profile-samples hidden)
                (bytes-text (profile-samples hidden))))
          (t (say app "~A has no timings to show. C-c p profiles it" name)))))

(defun stop-job (app)
  "Stop profiling. The timings so far stay on screen."
  (let ((job (shiftf (app-job app) nil)))
    (when job
      (setf (job-stopped job) t)
      (when (job-stop job) (halt job))
      (set-live app job nil)
      (say app "Stopped profiling ~A~:[ before any of its code was seen running~;~
                . q hides the timings~]"
           (project-name (visit-project (job-visit job))) (job-shown-p job)))))

(defun set-live (app job live)
  (setf (profile-live (job-profile job)) live)
  (update-inherited-timings app (job-visit job)))

(defun profile-visit (app visit work place &optional then)
  "Run WORK in PLACE and show the time it takes on the lines of VISIT, while it runs. THEN is
for JOB-THEN."
  (stop-job app)
  (let* ((project (visit-project visit)) (name (project-name project))
         (job (make-job :visit visit :place place :then then)))
    (setf (app-job app) job
          (profile-work (job-profile job)) (describe-work work)
          (visit-selected visit) nil   ; or the lines would show only the time beneath it
          (visit-hidden visit) nil)
    (say app "Compiling ~A to profile it~@[ as ~A~]... (q stops it)" name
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
                                                        (attach app place))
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
      (add-samples profile (getf result :seconds) (getf result :traces)
                   (getf result :memory) (getf result :memory-samples 0)
                   (getf result :timeline))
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
    (set-scope graph profile (scope-node visit))
    (update-inherited-timings app visit)))

(defun show-progress (app job result)
  (let ((shown (job-shown-p job)))
    (take-facts app job result)
    (show-samples app job result)
    (when (and (job-shown-p job) (not shown))
      (say app "~A is running, and the lines follow it. q stops it"
           (project-name (visit-project (job-visit job)))))))

(defun show-end (app job result)
  (let ((name (project-name (visit-project (job-visit job))))
        (failure (getf result :failure)))
    (take-facts app job result)
    ;; Watching a program says nothing about how much work it did.
    (unless (or failure (uiop:string-prefix-p "watched" (profile-work (job-profile job))))
      (setf (profile-runs (job-profile job)) (getf result :runs)))
    ;; When the Lisp died there are no samples, but we have those from before.
    (show-samples app job result)
    (set-live app job nil)
    (setf (app-job app) nil)
    (let ((profile (and (job-shown-p job) (job-profile job))))
      (when profile (setf (app-job-ended app) (get-internal-real-time)))
      (let ((then (shiftf (job-then job) nil)))
        (when (and then profile) (return-from show-end (funcall then))))
      (cond ((and failure (null profile)) (say-failure app result))
            ((null profile)
             (say app "Nothing in ~A ran for long enough to measure. ~
                       Try C-c p with an expression that calls it" name))
            (t (say app "~A: ~,1F s, ~D samples in this code~@[. It stopped with: ~A~]. ~
                         q hides the timings~:[~;, C-c m shows memory~]"
                    name (profile-seconds profile) (profile-samples profile)
                    (and failure (clip failure 60)) (profile-all-memory profile)))))))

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
          (inherit-comparison old from)
          (setf (profile-measure old) (profile-measure from)
                (profile-seconds old) (profile-seconds from)
                (profile-recent old) (profile-recent from)
                (profile-live old) (profile-live from)
                (profile-notes-calls old) (profile-notes-calls from))
          (show-traces graph project old traces)
          (set-scope graph old (scope-node visit)))))))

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
      (say app "~A ~:[spent ~,1F% of its time~;allocated ~,1F% of its memory~] in ~A. ~
                q hides the timings"
           (project-name (visit-project parent)) (eq :memory (profile-measure profile))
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
    (when (profile-playback profile) (error "This is being played back. m ends that"))
    (when (null (profile-history profile))
      (error "There is only a total of these timings"))
    (setf (profile-recent profile) (not (profile-recent profile)))
    (update-counts app visit)
    (say app "Showing ~:[all the time so far~;only the last ~D seconds~]. C-c r switches"
         (profile-recent profile) *recent-seconds*)))

(defun toggle-memory (app)
  "Switch between CPU time and memory, also in a comparison."
  (let* ((visit (measured-visit app)) (profile (visit-profile visit))
         (comparison (profile-comparison profile))
         (memory (eq :time (profile-measure profile))))
    (when (profile-playback profile)
      (error "Only CPU time can be played back. m ends that"))
    (when (and memory (null (profile-all-memory profile)))
      (error "~:[These timings have CPU time only. Memory is measured in a new Lisp, and ~
              older saved timings lack it~;No memory use yet. It is measured only in a new Lisp~]"
             (profile-live profile)))
    (when (and memory comparison (null (comparison-memory comparison)))
      (error "The earlier timings have CPU time only, so memory can't be compared"))
    (setf (profile-measure profile) (if memory :memory :time))
    (choose-comparison profile)
    (update-counts app visit)
    (say app "Showing ~:[CPU time~;the memory that was allocated~]. C-c m switches~@[. ~A~]"
         memory (and comparison (describe-whole-change profile)))))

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
           (setf (visit-hidden visit) nil)
           (say app "Cleared the timings of ~A" name)))))

(defun timings-name (visit)
  "A name for the file with the timings of VISIT."
  (substitute-if #\- (lambda (char) (find char "/: "))
                 (format nil "~A ~A" (project-name (visit-project visit)) (date-text))))

(defun save-timings (app visit name)
  (let ((file (saved-profile-file name)))
    (save-profile (visit-profile visit) (visit-project visit) file)
    (say app "Saved ~A" (uiop:native-namestring file))))

(defun open-timings (app name &key (then #'identity))
  "Open the project that saved timings are of, show them, and call THEN with the visit."
  (let* ((saved (read-saved-profile (saved-profile-file name)))
         (seconds (getf saved :seconds)))
    (visit-designator
     app (getf saved :project)
     :then (lambda (visit)
             (when (and (app-job app) (eq visit (job-visit (app-job app)))) (stop-job app))
             (remove-profile visit)
             (setf (visit-selected visit) nil (visit-hidden visit) nil)
             (let ((profile (make-profile :all-traces (getf saved :traces) :all-seconds seconds
                                          :notes-calls (notes-calls-p saved)
                                          :all-memory (getf saved :memory)
                                          :memory-samples (getf saved :memory-samples 0)
                                          :work (getf saved :work) :saved seconds
                                          :runs (getf saved :runs))))
               (add-timeline profile (getf saved :timeline))
               (setf (visit-profile visit) profile)
               (update-counts app visit)
               (say app "~A, saved ~A (~A): ~,1F s, ~D samples in this code. q hides them"
                    (project-name (visit-project visit)) (getf saved :date)
                    (clip (getf saved :work) 40) seconds (profile-samples profile)))
             (funcall then visit)))))

(defun compare-timings (app visit name)
  "Compare the timings of VISIT with the earlier ones saved as NAME."
  (let* ((saved (read-saved-profile (saved-profile-file name)))
         (project (visit-project visit)) (profile (visit-profile visit)))
    (unless (equal (getf saved :project) (project-designator project))
      (error "Those timings are of ~A, and these of ~A" (getf saved :project)
             (project-name project)))
    (setf (profile-playback profile) nil)
    (compare-profile (visit-graph visit) project profile saved)
    (update-counts app visit)
    (say app "~A.~{ ~A~^,~}. C-c c shows the plain timings" (describe-whole-change profile)
         (or (loop for (node . change) in (largest-changes (profile-comparison profile) 3)
                   collect (format nil "~A ~,1F% to ~,1F%" (node-label node)
                                   (* 100 (change-before change)) (* 100 (change-now change))))
             (list "No definition clearly changed")))))

(defun stop-comparing (app visit)
  (setf (profile-comparison (visit-profile visit)) nil)
  (clrhash (profile-shown (visit-profile visit)))
  (update-counts app visit)
  (say app "Showing only the later timings"))

;;; Acting on nodes

(defun node-place (node)
  (format nil "~A:~D" (file-namestring (node-file node)) (node-line node)))

(defun select (app node &key focus (size *focus-size*))
  (let ((visit (current-visit app)))
    (when visit
      (setf (visit-selected visit) node)
      ;; Inside a file or a definition all is in the window already.
      (when focus
        ;; It may be at another level of detail, or not have taken time. Later that would fit the window.
        (refresh-busy visit)
        (setf (app-focus app) (if (current-inside visit) nil node)
              (app-focus-size app) size))
      (when (visit-profile visit)
        (set-scope (visit-graph visit) (visit-profile visit) (scope-node visit)))
      (follow-selection app)
      (when node
        (say app "~A~@[  ~A~]~@[  ~A~]~@[  ~A~]~@[  ~A~]" (node-label node)
             (and (node-file node) (node-place node))
             (and (visit-profile visit) (eq :file (node-kind node))
                  (describe-file-time (visit-profile visit) node))
             (or (describe-mark visit node) (describe-sums visit node))
             (and (visit-profile visit) (node-definition node)
                  (describe-time (visit-profile visit) (or (node-owner node) node))))))))

(defun describe-file-time (profile node)
  "The time in the file NODE, and which of its definitions it was spent in."
  (unless (profile-comparison profile)
    (multiple-value-bind (all busiest own) (time-in-file profile (node-file node))
      (if (null busiest)
          "nothing measured in this file"
          (format nil "~,1F% of the ~A, ~,1F% in its own code: ~{~A ~D%~^, ~}~:[~;, ...~]"
                  (* 100 all) (measure-name profile) (* 100 own)
                  (loop for (node . share) in busiest
                        repeat 3
                        collect (node-label node) collect (round (* 100 share)))
                  (nthcdr 3 busiest))))))

(defun describe-time (profile node)
  (when (profile-comparison profile)
    (return-from describe-time (or (describe-change (profile-comparison profile) node)
                                   "nothing measured in either")))
  (multiple-value-bind (all own) (time-at profile node)
    (if (zerop all)
        (if (profile-recent profile)
            "nothing recent"
            "nothing measured, so the lines show the whole project")
        (format nil "~,1F% of the ~A, ~,1F% in its own code~@[, ~A~]" (* 100 all)
                (measure-name profile) (* 100 own) (describe-recursion profile node)))))

(defun measure-name (profile)
  (if (eq :memory (profile-measure profile)) "memory" "CPU time"))

(defun edit-node (app node)
  (say app "Opening ~A in Emacs" (node-place node))
  (open-in-emacs (node-file node) (node-line node) (node-column node)
                 (lambda (message)
                   (run-in-viewer app (lambda () (say app "~A" message))))))

(defun open-cube (app node)
  (cond
    ((node-opens node) (funcall (node-opens node) app))
    ((eq :trail (node-kind node)) (return-to app (node-visit node)))
    (t
     (let* ((dependency (node-dependency node))
            (name (dependency-name dependency)))
       ;; SYS may have been set since the project was read.
       (when (string= name "sbcl")
         (setf (dependency-status dependency) (system-status name)))
       (ecase (dependency-status dependency)
         (:openable (let ((from (current-visit app)))
                      (visit-designator app name
                                        :from-graph t
                                        :then (lambda (visit)
                                                (enter-dependency app visit from)))))
         (:builtin (say app "~:[~A is part of the Lisp system, with no project source to show~;~*~A~]"
                        (string= name "sbcl") name (sbcl-source-advice)))
         (:missing (say app "~A is not installed. Try (ql:quickload ~S)" name name)))))))

(defun goes-in-p (app node)
  "True if a click on NODE goes into it, or back to the loop that it is part of."
  (let* ((visit (current-visit app)) (inside (current-inside visit)))
    (cond ((and inside (eq node (inside-center inside))) nil)
          ((and inside (in-center-p inside node)) (leaves-loop-p visit node))
          ((and inside (in-part-p inside node)) t)
          ((eq :file (node-kind node))
           ;; In other drawings of files, the first click says what there is to say.
           (or inside (null (flat-view visit)) (eq node (selected app))))
          (t (and inside (visit-profile visit) (node-definition node) (null (node-owner node))
                  ;; Or there is nothing to see.
                  (plusp (time-at (visit-profile visit) node))
                  (goes-on-p visit node))))))

(defun goes-on-p (visit node)
  "True if the profile of VISIT has time in something that NODE calls."
  (loop for (nil . path) in (profile-paths (visit-profile visit))
          thereis (rest (member node path))))

(defun leaves-loop-p (visit node)
  "True if the profile of VISIT has time in something that NODE calls outside its loop."
  (let* ((profile (visit-profile visit)) (recursion (recursion-of profile node)))
    (loop for (nil . path) in (profile-paths profile)
            thereis (loop for (caller callee) on path
                            thereis (and callee (eq caller node)
                                         (not (eq recursion (recursion-of profile callee))))))))

(defun activate (app node)
  "What clicking NODE does. While timings are on screen, the first click on a
definition shows the time beneath it, and the next one opens Emacs. Inside something, a
click goes on to what the definition calls, or else opens Emacs. A click on a file goes into
it."
  (cond ((null node)
         (when (visit-profile (current-visit app)) (select app nil)))
        ((cube-p node) (select app node) (open-cube app node))
        ((outside-class-p node) (select app node) (open-class app node))
        ((goes-in-p app node) (go-in app node))
        ((and (visit-profile (current-visit app)) (not (eq node (selected app)))
              (null (current-inside (current-visit app))))
         (select app node))
        (t (select app node)
           (when (or (end-node-p node) (eq :file (node-kind node))) (edit-node app node)))))
