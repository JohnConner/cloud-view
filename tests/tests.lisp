(defpackage :ast-graph/tests
  (:use :cl :ast-graph :fiveam)
  (:import-from :ast-graph
                #:load-project #:build-graph #:make-visit #:graph-nodes #:graph-edges
                #:node-label #:node-kind #:node-x #:project-definitions #:project-dependencies
                #:definition-label #:definition-line #:definition-local-uses
                #:definition-dependency-uses #:dependency-name #:dependency-status
                #:step-physics #:expand-node #:contract-node #:make-app #:handle-key
                #:app-message #:app-visits #:app-forward #:app-minibuffer #:minibuffer-text
                #:selected #:key-name #:edge-from #:edge-to #:edge-kind #:read-forms
                #:emacs-command #:app-quit #:project-name #:visit-project))
(in-package :ast-graph/tests)

(def-suite :cloud-view)
(in-suite :cloud-view)

(defun fixture (path)
  (asdf:system-relative-pathname "cloud-view" (concatenate 'string "tests/fixtures/" path)))

(defun nowhere (&optional (name ""))
  "NAME in a directory that doesn't exist, as a string."
  (concatenate 'string (uiop:native-namestring (fixture "no such directory/")) name))

(defun outer ()
  (ast-graph::open-asd (fixture "inner/inner.asd"))
  (load-project (uiop:native-namestring (fixture "outer/"))))

(defun definition (project label)
  (find label (project-definitions project) :key #'definition-label :test #'string=))

(defun node (graph label)
  (find label (graph-nodes graph) :key #'node-label :test #'string=))

(defun app-at (&rest projects)
  "An app that went through PROJECTS, the last one being on screen."
  (let ((app (make-app)))
    (dolist (project projects app)
      (push (make-visit :project project :graph (build-graph project (app-visits app)))
            (app-visits app)))))

(defun current-name (app)
  (project-name (visit-project (first (app-visits app)))))

(defun press (app &rest keys)
  (dolist (key keys) (handle-key app key)))

(test only-own-definitions
  (let ((labels (mapcar #'definition-label (project-definitions (outer)))))
    (is (equal '("*count*" "helper" "run" "broken-syntax" "draw circle =?") labels))
    (is (not (member "measure" labels :test #'string=)))))

(test uses-stop-at-the-boundary
  (let* ((project (outer)) (run (definition project "run")))
    (is (equal (list (definition project "helper")) (definition-local-uses run)))
    (is (equal '("inner") (definition-dependency-uses run)))
    (is (equal '(("inner" . :openable) ("not-installed-anywhere" . :missing))
               (mapcar (lambda (d) (cons (dependency-name d) (dependency-status d)))
                       (project-dependencies project))))))

(test systems-with-a-slash
  (ast-graph::open-asd (asdf:system-relative-pathname "cloud-view" "cloud-view.asd"))
  (is (ast-graph::path-designator-p "tests/fixtures"))
  (is (ast-graph::path-designator-p "./cloud-view/tests"))
  (is (string= "cloud-view/tests" (project-name (load-project "cloud-view/tests")))))

(test source-positions
  (is (= 8 (definition-line (definition (outer) "run")))))

(test unreadable-forms-do-not-hide-the-rest
  (multiple-value-bind (forms skipped)
      (read-forms (format nil "(defun a ())~%(defun b (~%(defun c ())~%"))
    (is (= 2 (length forms)))
    (is (= 1 skipped))))

(test reading-runs-nothing
  (is (= 1 (length (read-forms "#.(error \"evaluated\")")))))

(test cubes
  (let* ((outer (outer)) (inner (load-project "inner"))
         (graph (build-graph outer '())) (cube (node graph "inner")))
    (is (eq :dependency (node-kind cube)))
    (is (find-if (lambda (edge) (and (eq cube (edge-to edge))
                                     (eq :boundary (edge-kind edge))
                                     (string= "run" (node-label (edge-from edge)))))
                 (graph-edges graph)))
    (let* ((next (build-graph inner (list (make-visit :project outer :graph graph))))
           (back (node next "outer")))
      (is (eq :trail (node-kind back)))
      (is (> (reduce #'+ (ast-graph::node-color back))
             (reduce #'+ (ast-graph::node-color cube)))))))

(test layout-stays-finite
  (let ((graph (build-graph (load-project "alexandria") '())))
    (dotimes (i 200) (step-physics graph))
    (is (every (lambda (node) (< (abs (node-x node)) 1e4)) (graph-nodes graph)))))

(test expand-and-contract
  (let* ((graph (build-graph (outer) '())) (count (length (graph-nodes graph)))
         (edges (length (graph-edges graph))))
    (expand-node graph (node graph "run"))
    (is (> (length (graph-nodes graph)) count))
    (contract-node graph (node graph "run"))
    (is (= count (length (graph-nodes graph))))
    (is (= edges (length (graph-edges graph))))))

(test key-names
  (is (string= "C-x" (key-name 120 #x40)))
  (is (string= "M-." (key-name 46 #x100)))
  (is (string= "M-<" (key-name 44 #x101)))
  (is (string= "S-TAB" (key-name 9 1)))
  (is (null (key-name 98 0))))

(test trail-chords
  (let ((app (app-at (outer) (load-project "inner"))))
    (press app "M-,")
    (is (string= "outer" (current-name app)))
    (press app "C-x" "<right>")
    (is (string= "inner" (current-name app)))
    (press app "C-x" "b")
    (is-true (app-minibuffer app))
    (press app "RET")
    (is (string= "outer" (current-name app)))
    (press app "C-x" "b" "RET")
    (is (string= "inner" (current-name app)))
    (press app "ESC" ",")
    (is (string= "outer" (current-name app)))))

(test chords
  (let ((app (app-at (outer))))
    (press app "C-x")
    (is (string= "C-x-" (app-message app)))
    (press app "C-g")
    (is (string= "Quit" (app-message app)))
    (press app "C-x" "C-z")
    (is (string= "C-x C-z is undefined" (app-message app)))
    (press app "C-n" "C-n")
    (is (string= "helper" (node-label (selected app))))
    (press app "C-f")
    (is (string= "inner" (node-label (selected app))))
    (press app "TAB")
    (is (string= "TAB is undefined" (app-message app)))
    (press app "C-s" "r" "u" "n" "RET")
    (is (string= "run" (node-label (selected app))))
    (press app "C-x" "C-c")
    (is-true (app-quit app))))

(defun on-screen (app node)
  (multiple-value-list (funcall (ast-graph::make-projector app) (node-x node)
                                (ast-graph::node-y node) (ast-graph::node-z node))))

(defun aimed-app ()
  "An app with a turned and panned view, and its node run away from the middle."
  (let* ((app (app-at (outer)))
         (run (node (ast-graph::current-graph app) "run")))
    (dotimes (i 100) (step-physics (ast-graph::current-graph app)))
    (setf (ast-graph::app-rot-y app) 35.0
          (ast-graph::app-distance app) 40.0
          (ast-graph::app-pan app) (list 60.0 -45.0))
    (destructuring-bind (x y depth) (on-screen app run)
      (declare (ignore depth))
      (setf (ast-graph::app-mouse-x app) x (ast-graph::app-mouse-y app) y))
    (values app run)))

(test point-under-mouse
  (multiple-value-bind (app run) (aimed-app)
    (destructuring-bind (x y depth) (on-screen app run)
      (is (every (lambda (a b) (< (abs (- a b)) 0.01))
                 (ast-graph::point-at app x y depth)
                 (list (node-x run) (ast-graph::node-y run) (ast-graph::node-z run)))))))

(test the-wheel-zooms-around-the-mouse
  (multiple-value-bind (app run) (aimed-app)
    (let* ((graph (ast-graph::current-graph app)) (mouse-x (ast-graph::app-mouse-x app))
           (mouse-y (ast-graph::app-mouse-y app)))
      (flet ((places () (map 'list (lambda (node) (subseq (on-screen app node) 0 2))
                             (graph-nodes graph)))
             (frames (count) (dotimes (i count) (ast-graph::follow-camera app)))
             (scaled-p (before after factor x y)
               ;; All of it by the same factor, near or far
               (every (lambda (old new)
                        (and (< (abs (- (first new) x (* factor (- (first old) x)))) 0.1)
                             (< (abs (- (second new) y (* factor (- (second old) y)))) 0.1)))
                      before after)))
        ;; Far enough away, as after fitting
        (ast-graph::follow-camera app)
        (setf (ast-graph::app-distance app) (* 1.9 (ast-graph::app-radius app))
              (ast-graph::app-auto-fit app) nil)
        (let ((step ast-graph::*zoom-step*) (start (places)))
          (ast-graph::handle-wheel app 1)
          (is (equal start (places)) "It begins with the next frame")
          (let ((sizes (loop repeat 25
                             do (frames 1)
                             collect (ast-graph::app-magnification app))))
            (is (apply #'<= 1.0 sizes) "Never back")
            (is (near step (first (last sizes)))))
          (is (scaled-p start (places) step mouse-x mouse-y))
          ;; Fast turns, over empty space, and the parts of a step from a touchpad
          (let ((before (places)))
            (setf (ast-graph::app-mouse-x app) 100 (ast-graph::app-mouse-y app) 700)
            (dotimes (i 5) (ast-graph::handle-wheel app 1) (frames 1))
            (ast-graph::handle-wheel app 0 0.25)
            (frames 40)
            (is (scaled-p before (places) (expt step 5.25) 100 700))
            (ast-graph::handle-wheel app -5 -5.25)
            (frames 40)
            (is (scaled-p before (places) 1.0 100 700) "Out again to where it was"))
          ;; Around the middle with keys
          (let ((before (places)))
            (press app "C-v")
            (frames 40)
            (is (scaled-p before (places) 1.25 600 400))
            ;; Turning keeps what is in the middle there.
            (let* ((pivot (ast-graph::find-pivot app)))
              (flet ((place () (subseq (multiple-value-list
                                        (apply (ast-graph::make-projector app) pivot))
                                       0 2)))
                (is (every (lambda (a b) (< (abs (- a b)) 0.1)) '(600 400) (place)))
                (ast-graph::handle-button-down app 1 3 300)
                (ast-graph::handle-motion app 90 340 87 40)
                (frames 3)
                (is (every (lambda (a b) (< (abs (- a b)) 0.5)) '(600 400) (place)))
                (ast-graph::handle-button-up app 1 90 340))))
          (press app "C-l")
          (is (= 1.0 (ast-graph::app-magnification app)))
          ;; Too close to see all of it, as right after opening
          (setf (ast-graph::app-distance app) 1.0)
          (ast-graph::handle-wheel app -1)
          (frames 100)
          (is (< (ast-graph::app-radius app) (ast-graph::app-distance app)))
          ;; A focused node comes to the middle, however far it was panned.
          (setf (ast-graph::app-focus app) run (ast-graph::app-pan app) (list 9000.0 -4000.0))
          (frames 150)
          (is (every (lambda (a b) (< (abs (- a b)) 1)) '(600 400) (on-screen app run)))
          (is (= 0.25 (ast-graph::precise-amount 0 0.25)))
          (is (= 1 (ast-graph::precise-amount 1 0.0)) "An old SDL"))))))

(defun frames (app count)
  (dotimes (i count) (ast-graph::refresh-shown app) (ast-graph::follow-camera app)))

(defun in-the-middle-p (app node)
  (and (find node (graph-nodes (ast-graph::current-graph app)))
       (every (lambda (goal place) (< (abs (- goal place)) 1)) '(600 400) (on-screen app node))))

(defun size-of-things (app)
  "How large something is drawn that is as far away as what the camera looks at."
  (/ (ast-graph::app-magnification app) (ast-graph::app-distance app)))

(defun ask-focus (app &optional (name ""))
  (ast-graph::carry-out-spoken app "focus" name))

(defun same-size-p (a b) (< (abs (- 1 (/ a b))) 0.01))

(test focus-brings-something-to-the-middle
  (loop for (how change)
          in (list (list "as it was" (constantly nil))
                   (list "wheel" (lambda (app)
                                   (setf (ast-graph::app-mouse-x app) 100 (ast-graph::app-mouse-y app) 700)
                                   (dotimes (i 9) (ast-graph::handle-wheel app 1))))
                   (list "smaller" (lambda (app) (ast-graph::handle-wheel app -6)))
                   (list "panned" (lambda (app) (ast-graph::carry-out-spoken app "pan" "left 180")))
                   (list "tilted" (lambda (app) (ast-graph::turn-camera app 130.0 -50.0)))
                   (list "rolled" (lambda (app) (ast-graph::carry-out-spoken app "rotate" "clockwise 70")))
                   (list "all" (lambda (app)
                                 (ast-graph::handle-wheel app 12)
                                 (frames app 5)
                                 (ast-graph::carry-out-spoken app "pan" "up 90")
                                 (ast-graph::turn-camera app 40.0 25.0 200.0))))
        do (multiple-value-bind (app run) (aimed-app)
             (setf (ast-graph::app-pan app) (list 0.0 0.0))
             (frames app 300)
             (funcall change app)
             (frames app 100)
             (let ((size (size-of-things app)) (helper (node (ast-graph::current-graph app) "helper"))
                   (turned (list (ast-graph::app-rot-x app) (ast-graph::app-rot-y app)
                                 (ast-graph::app-roll app))))
               (dolist (node (list run helper))
                 (ask-focus app node)
                 (is (eq node (selected app)))
                 (is (loop repeat 300 do (frames app 1) always (same-size-p size (size-of-things app)))
                     "~A: the size stays on the way" how)
                 (is (in-the-middle-p app node) "~A" how)
                 (is (equal turned (list (ast-graph::app-rot-x app) (ast-graph::app-rot-y app)
                                         (ast-graph::app-roll app))) "~A" how))))))

(test focus-takes-the-selection
  (let* ((app (app-at (outer))) (run (node (ast-graph::current-graph app) "run"))
         (voice (ast-graph::make-voice :mode :commands)))
    (signals error (ask-focus app))
    (ignore-errors (ast-graph::take-text app voice "Focus."))
    (is (search "Nothing is selected" (ast-graph::voice-trouble voice)))
    (ast-graph::select app run)
    (ast-graph::take-text app voice "Focus on this.")
    (is (null (ast-graph::voice-trouble voice)))
    (frames app 300)
    (is (in-the-middle-p app run))
    ;; A piece of a definition is not its definition.
    (ast-graph::expand-node (ast-graph::current-graph app) run)
    (let ((form (find run (graph-nodes (ast-graph::current-graph app)) :key #'ast-graph::node-owner)))
      (ast-graph::select app form)
      (ask-focus app)
      (frames app 300)
      (is (eq form (selected app)))
      (is (in-the-middle-p app form)))
    ;; Not quite the name, so it asks.
    (ast-graph::take-text app voice "Focus halper.")
    (is (app-minibuffer app))
    (ast-graph::take-text app voice "One.")
    (is (string= "helper" (node-label (selected app))))
    ;; What was large stays so, also while it is still on its way.
    (ast-graph::carry-out-spoken app "zoom-on" run)
    (frames app 3)
    (ask-focus app "helper")
    (frames app 300)
    (is (= 5.0 (ast-graph::app-focus-size app)))
    (is (< 4.9 (ast-graph::app-magnification app)))
    (is (in-the-middle-p app (selected app)))))

(test focus-finds-what-is-not-on-screen
  (dolist (level '(1 2 4))
    (dolist (zoomed '(nil t))
      (let ((app (app-at (outer))))
        (ast-graph::show-level app level)
        (frames app 200)
        (when zoomed (ast-graph::handle-wheel app 9) (frames app 50))
        (ask-focus app "helper")
        (frames app 400)
        (is (in-the-middle-p app (selected app)) "Level ~D ~A" level zoomed)
        (is (string= "helper" (node-label (selected app)))))))
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (frames app 200)
    (let ((graph (ast-graph::visit-graph visit)))
      ;; It took no time, so it is hidden.
      (is (not (find (node graph "broken-syntax") (graph-nodes (ast-graph::current-graph app)))))
      (ask-focus app "broken syntax")
      (frames app 400)
      (is (in-the-middle-p app (node graph "broken-syntax")))
      ;; In the drawing of a file, what is there stays there.
      (ast-graph::carry-out-spoken app "enter" "file main")
      (let ((inside (ast-graph::current-inside visit)))
        (is-true inside)
        (frames app 300)
        (let ((size (size-of-things app)))
          (ask-focus app "helper")
          (is (loop repeat 300 do (frames app 1) always (same-size-p size (size-of-things app)))))
        (is (eq inside (ast-graph::current-inside visit)))
        (is (in-the-middle-p app (node graph "helper"))))
      ;; Out again, it looks at what it looked at before, as large as before.
      (let ((size (ast-graph::app-focus-size app)))
        (ask-focus app "run")
        (ast-graph::go-in app (selected app))
        (ast-graph::carry-out-spoken app "out" "")
        (is (= size (ast-graph::app-focus-size app)))))
    ;; What isn't in the drawing is in the whole project.
    (let ((other (find-if (lambda (node) (not (find node (graph-nodes (ast-graph::current-graph app)))))
                          (graph-nodes (ast-graph::visit-graph visit)))))
      (is-true (ast-graph::current-inside visit))
      (ask-focus app other)
      (frames app 400)
      (is (null (ast-graph::current-inside visit)))
      (is (in-the-middle-p app other)))))

(test selecting-by-name-from-any-level
  (flet ((look (command level &optional zoomed)
           (let ((app (app-at (outer))))
             (ast-graph::show-level app level)
             (frames app 200)
             (when zoomed
               (ast-graph::zoom app 6)
               (frames app 100))
             (ast-graph::carry-out-spoken app command "helper")
             (frames app 400)
             (is (string= "helper" (node-label (selected app))))
             (is (in-the-middle-p app (selected app)) "~A at level ~D ~A" command level zoomed)
             (ast-graph::app-magnification app))))
    (loop for (command size) in '(("select" 2.5) ("zoom-on" 5.0))
          do (dolist (level '(1 2 3))
               (is (near size (look command level)) "~A at level ~D" command level))
             (dolist (level '(1 2))
               (is (<= (- size 0.01) (look command level t))))))
  ;; What took no time is hidden until it is selected.
  (dolist (command '("select" "zoom-on"))
    (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
      (frames app 200)
      (let ((node (node (ast-graph::visit-graph visit) "broken-syntax")))
        (is (not (find node (graph-nodes (ast-graph::current-graph app)))))
        (ast-graph::carry-out-spoken app command "broken syntax")
        (frames app 400)
        (is (in-the-middle-p app node) "~A" command)
        (is (< 2.4 (ast-graph::app-magnification app)))))))

(test minibuffer-editing
  (let ((app (make-app)))
    (press app "C-x" "C-f" "a" "b" "/" "c" "d" "C-b" "DEL")
    (is (string= "ab/d" (minibuffer-text (app-minibuffer app))))
    (press app "C-e" "M-DEL")
    (is (string= "ab/" (minibuffer-text (app-minibuffer app))))
    (press app "C-g")
    (is (null (app-minibuffer app)))))

(test emacs-arguments
  (is (equal (list "+12:3" (nowhere "a b.lisp"))
             (last (emacs-command (uiop:parse-native-namestring (nowhere "a b.lisp")) 12 3) 2))))

;;; Profiling

(defun edge-share (graph profile from to)
  (gethash (find-if (lambda (edge) (and (string= from (node-label (edge-from edge)))
                                        (string= to (node-label (edge-to edge)))))
                    (graph-edges graph))
           (ast-graph::profile-edges profile)))

(test samples-land-on-lines
  (let* ((project (outer)) (graph (build-graph project '()))
         (edges (length (graph-edges graph)))
         (profile (ast-graph::apply-samples
                   graph project
                   ;; Innermost frame first
                   '((3 ("COMMON-LISP" "+") ("OUTER" "HELPER") ("OUTER" "RUN") ("SB-IMPL" "EVAL"))
                     (4 ("INNER" "MEASURE") ("OUTER" "RUN"))
                     (1 ("OUTER" "HELPER") ("OUTER" "RUN") ("OUTER" "HELPER") ("OUTER" "RUN"))
                     (2 ("OUTER" "HELPER") ("OUTER" "DRAW" :METHOD "circle" "="))
                     (90 ("COMMON-LISP" "+") ("ELSEWHERE" "F"))
                     (50 ("INNER" "MEASURE"))))))
    (flet ((share (from to) (or (edge-share graph profile from to) 0)))
      (is (= 10 (ast-graph::profile-samples profile)) "Only this project's time counts")
      (is (< (abs (- 0.4 (share "run" "helper"))) 0.001) "Recursion counts once")
      (is (< (abs (- 0.4 (share "run" "inner"))) 0.001))
      (is (< (abs (- 0.8 (share "main.lisp" "run"))) 0.001))
      (is (< (abs (- 0.2 (share "draw circle =?" "helper"))) 0.001) "A call the source hides"))
    (let ((visit (make-visit :project project :graph graph)))
      (setf (ast-graph::visit-profile visit) profile)
      (ast-graph::remove-profile visit)
      (is (= edges (length (graph-edges graph)))))))

(test busier-lines-are-brighter-wider-and-more-opaque
  (let ((quiet (multiple-value-list (ast-graph::heat-style 0.1)))
        (busy (multiple-value-list (ast-graph::heat-style 0.9))))
    (is (every #'< quiet busy))))

(test answers-to-the-profile-prompts
  (is (eq :new (ast-graph::parse-place "new Lisp")))
  (is (eq :emacs (ast-graph::parse-place "Lisp in Emacs (SLIME or Sly)")))
  (is (eql 4005 (ast-graph::parse-place "4005")))
  (signals error (ast-graph::parse-place "somewhere"))
  (is (null (ast-graph::parse-work "")))
  (is (eql 20 (ast-graph::parse-work "20")))
  (is (string= "(run)" (ast-graph::parse-work "(run)")))
  (let ((app (app-at (outer))))
    (press app "C-c" "p" "RET")
    (is (search "test suite" (ast-graph::minibuffer-prompt (app-minibuffer app))))))

(test profile-in-a-new-lisp
  (let* ((project (load-project "alexandria"))
         (result (ast-graph::run-job
                  project "(median (iota 100))" :new #'identity)))
    (is (null (getf result :failure)))
    (let* ((graph (build-graph project '()))
           (profile (ast-graph::apply-samples graph project (getf result :traces))))
      (is-true profile)
      (is (< 0.1 (gethash (node graph "median") (ast-graph::profile-nodes profile)))))))

(defparameter *traces*
  ;; Innermost frame first
  '((3 ("OUTER" "HELPER") ("OUTER" "RUN") ("SB-IMPL" "EVAL"))
    (4 ("COMMON-LISP" "+") ("INNER" "MEASURE") ("OUTER" "RUN") ("ELSEWHERE" "F"))
    (1 ("OUTER" "RUN"))
    (2 ("OUTER" "HELPER"))
    (50 ("INNER" "MEASURE") ("ELSEWHERE" "F"))))

(defun profiled-app (job)
  "An app showing the outer project, with JOB's samples arriving."
  (let* ((app (app-at (outer))) (visit (first (app-visits app))))
    (setf (ast-graph::job-visit job) visit (ast-graph::app-job app) job)
    (receive app job *traces* #'ast-graph::show-progress)
    (values app visit)))

(defun receive (app job traces show &optional (seconds 1.0))
  (funcall show app job (list :seconds seconds :traces traces)))

(defun near (expected actual) (< (abs (- expected (or actual 0))) 0.001))

(test selecting-a-definition-shows-the-time-beneath-it
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((graph (ast-graph::visit-graph visit)) (profile (ast-graph::visit-profile visit))
           (run (node graph "run")) (opened '()))
      (flet ((share (from to) (edge-share graph profile from to)))
        (is (near 0.3 (share "run" "helper")) "Of the whole project")
        (ast-graph::activate app run)
        (is (eq run (selected app)))
        (is (near 0.375 (share "run" "helper")) "Of the time beneath RUN")
        (is (near 0.5 (share "run" "inner")))
        (is (null (share "main.lisp" "run")))
        (is (search "80.0% of the CPU time, 10.0% in its own code" (app-message app)))
        (let ((original #'ast-graph::edit-node))
          (unwind-protect
               (progn (setf (fdefinition 'ast-graph::edit-node)
                            (lambda (app node) (declare (ignore app)) (push node opened)))
                      (ast-graph::activate app run))
            (setf (fdefinition 'ast-graph::edit-node) original)))
        (is (equal (list run) opened) "The second click opens Emacs")
        (ast-graph::activate app nil)
        (is (near 0.3 (share "run" "helper")))))))

(test selecting-a-file-names-its-busiest-code
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let ((graph (ast-graph::visit-graph visit)) (profile (ast-graph::visit-profile visit)))
      (ast-graph::activate app (node graph "main.lisp"))
      (is (search "of the CPU time, 60.0% in its own code: " (app-message app)))
      (is (search "run 80%" (app-message app)))
      (multiple-value-bind (all busiest)
          (ast-graph::time-in-file profile (ast-graph::node-file (node graph "main.lisp")))
        (is (<= 0.8 all 1.0))
        (is (apply #'>= (mapcar #'cdr busiest))))
      (is (null (nth-value 1 (ast-graph::time-in-file profile #p"none.lisp")))))))

(test busy-code-gets-its-name-first
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let ((graph (ast-graph::visit-graph visit)))
      (is (< (ast-graph::label-order app (node graph "run") 1.5 90.0)
             (ast-graph::label-order app (node graph "helper") 1.5 1.0))
          "However far away it is")
      (is (< (ast-graph::label-order app (node graph "run") 6 1.0)
             (ast-graph::label-order app (node graph "helper") 6 2.0)))))
  (is (= 9 (ast-graph::label-place '(9 -50) 0 40 14 '((60 0 20)))))
  (is (= -50 (ast-graph::label-place '(9 -50) 0 40 14 '((20 0 20)))) "On the other side")
  (is (null (ast-graph::label-place '(9 -50) 0 40 14 '((20 0 20) (-40 0 9))))))

(defun shown-labels (app)
  (sort (map 'list #'node-label (graph-nodes (ast-graph::current-graph app))) #'string<))

(test going-into-a-file-and-back-out
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((graph (ast-graph::visit-graph visit)) (profile (ast-graph::visit-profile visit))
           (file (node graph "main.lisp")) (run (node graph "run"))
           (count (length (graph-nodes graph))) (place (ast-graph::node-position run)))
      (flet ((share (from to)
               (loop for edge across (graph-edges (ast-graph::current-graph app))
                     when (and (string= from (node-label (edge-from edge)))
                               (string= to (node-label (edge-to edge))))
                       return (gethash edge (ast-graph::profile-edges profile)))))
        (setf (ast-graph::app-distance app) 7.0 (ast-graph::app-auto-fit app) nil)
        (ast-graph::activate app file)
        (is (equal '("helper" "inner" "main.lisp" "run") (shown-labels app))
            "Only what took time")
        (is (near 0.8 (share "main.lisp" "run")))
        (is (near 0.2 (share "main.lisp" "helper")))
        (is (near 0.4 (share "run" "inner")))
        (is (search "main.lisp: 3 of 6 shown" (ast-graph::circle-title (ast-graph::visit-circle visit))))
        (press app "C-n")
        (is (near 0.8 (share "main.lisp" "run")) "Moving about doesn't change the lines")
        (is (null (ast-graph::app-focus app)) "Nor what is in the window")
        ;; Everything, and only the busy code again
        (press app "h")
        (is (member "*count*" (shown-labels app) :test #'string=))
        (press app "h")
        (is (= 4 (length (shown-labels app))))
        ;; Into a function, by a click
        (ast-graph::activate app run)
        (is (equal '("helper" "inner" "run") (shown-labels app)))
        (is (near 0.375 (share "run" "helper")) "Of the time beneath RUN")
        (is (search "main.lisp > run" (ast-graph::circle-title (ast-graph::visit-circle visit))))
        (press app "^")
        (is (= 4 (length (shown-labels app))))
        (is (near 0.8 (share "main.lisp" "run")))
        (press app "^")
        (is (null (ast-graph::visit-circle visit)))
        (is (= count (length (shown-labels app))))
        (is (equal place (ast-graph::node-position run)) "All is where it was")
        (is (= 7.0 (ast-graph::app-distance app)) "And the camera, too")
        (is (near 0.3 (edge-share graph profile "run" "helper")))
        (press app "^")
        (is (string= "This is the whole project" (app-message app)))))))

(test the-inside-follows-the-timings
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((graph (ast-graph::visit-graph visit)) (file (node graph "main.lisp")))
      (ast-graph::activate app file)
      ;; Another function turns up in a run that goes on.
      (receive app (ast-graph::app-job app)
               (cons '(6 ("OUTER" "DRAW" :METHOD "circle" "=")) *traces*)
               #'ast-graph::show-progress)
      (ast-graph::refresh-inside visit)
      (is (member "draw circle =?" (shown-labels app) :test #'string=))
      ;; Without timings everything is there, and with them again only the busy code.
      (press app "q") (press app "q")
      (is (null (ast-graph::visit-profile visit)))
      (ast-graph::refresh-inside visit)
      (is (member "*count*" (shown-labels app) :test #'string=))
      (press app "q")
      (ast-graph::refresh-inside visit)
      (is (not (member "*count*" (shown-labels app) :test #'string=)))
      ;; Reading the project again keeps it.
      (let ((project (outer)))
        (ast-graph::change-graph visit project (build-graph project '())))
      (is-true (ast-graph::current-inside visit))
      (press app "^")
      (is (null (ast-graph::visit-circle visit)))
      (is (null (ast-graph::profile-view (ast-graph::visit-profile visit)))))))

(test going-inside-without-timings
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (graph (ast-graph::visit-graph visit)))
    (signals error (ast-graph::go-in app nil))
    (ast-graph::activate app (node graph "main.lisp"))
    (is (subsetp '("*count*" "helper" "run" "inner") (shown-labels app) :test #'string=))
    (press app "h")
    (is (string= "Nothing is left out here" (app-message app)))
    ;; What a function uses, from a circle and back to it
    (press app "^")
    (ast-graph::select app (node graph "run"))
    (press app "f")
    (let ((around (shown-labels app)))
      (press app "z")
      (is-true (ast-graph::current-inside visit))
      (is (not (member "main.lisp" (shown-labels app) :test #'string=)))
      (press app "^")
      (is (equal around (shown-labels app)))
      (press app "^")
      (is (null (ast-graph::visit-circle visit))))
    ;; Nothing to see leaves all as it was.
    (ast-graph::select app (node graph "*count*"))
    (press app "z")
    (is (search "uses nothing" (app-message app)))
    (is (null (ast-graph::visit-circle visit)))))

(defun open-inner (app)
  "Click the cube of the inner project, and wait for that."
  (ast-graph::open-cube app (node (ast-graph::current-graph app) "inner"))
  (loop repeat 400
        until (string= "inner" (current-name app))
        do (sleep 0.05) (ast-graph::run-results app)))

(test going-on-inside-a-dependency
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let ((graph (ast-graph::visit-graph visit)))
      (ast-graph::activate app (node graph "main.lisp"))
      (open-inner app)
      (let ((inner (first (app-visits app))))
        (is-true (ast-graph::current-inside inner))
        (is (equal '("measure" "outer") (shown-labels app)) "Only what outer called")
        (is (search "Used by outer" (ast-graph::circle-title (ast-graph::visit-circle inner))))
        (is (search "40.0%" (app-message app)))
        ;; A step out leads back to where the user was.
        (press app "^")
        (is (eq visit (first (app-visits app))))
        (is (string= "main.lisp" (node-label (ast-graph::inside-center
                                              (ast-graph::current-inside visit)))))
        (is (string= "Back in main.lisp of outer" (app-message app)))
        ;; The whole project, from there and from the dependency
        (press app "y")
        (is (null (ast-graph::visit-circle visit)))
        (open-inner app)
        (press app "y")
        (is (null (ast-graph::visit-circle (first (app-visits app)))))
        (press app "^")
        (is (eq visit (first (app-visits app))) "Also from the whole of it")))))

(test a-dependency-without-timings
  (let* ((app (app-at (outer))) (visit (first (app-visits app))))
    ;; From the whole project all of it opens, as before.
    (open-inner app)
    (is (null (ast-graph::visit-circle (first (app-visits app)))))
    (press app "^")
    (ast-graph::activate app (node (ast-graph::visit-graph visit) "main.lisp"))
    (open-inner app)
    (is (member "measure" (shown-labels app) :test #'string=))
    (is-true (ast-graph::current-inside (first (app-visits app))))))

(test the-files-of-a-project
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (press app "z")
    (is (eq :project (node-kind (ast-graph::inside-center (ast-graph::current-inside visit)))))
    (is (equal '("inner" "main.lisp" "outer") (shown-labels app)))
    (let ((names (ast-graph::longer-names
                  (let ((graph (ast-graph::make-graph)))
                    (dolist (file '(#p"/x/a/read.lisp" #p"/x/b/read.lisp" #p"/x/b/other.lisp")
                                  graph)
                      (vector-push-extend
                       (ast-graph::make-node :kind :file :file file :label (file-namestring file))
                       (graph-nodes graph)))))))
      (is (equal '("a/read.lisp" "b/read.lisp")
                 (sort (loop for name being the hash-values of names collect name)
                       #'string<))))))

(test the-top-level-with-timings
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((graph (ast-graph::visit-graph visit)) (all (length (graph-nodes graph)))
           (run (node graph "run")) (place (ast-graph::node-position run))
           (busy '("helper" "inner" "main.lisp" "run")))
      (flet ((frame () (ast-graph::refresh-shown app)))
        (is (= all (length (shown-labels app))))
        (frame)
        (is (equal busy (shown-labels app)) "Once there are timings, only what took time")
        (is (every (lambda (edge) (and (find (edge-from edge) (graph-nodes (ast-graph::shown-graph visit)))
                                       (find (edge-to edge) (graph-nodes (ast-graph::shown-graph visit)))))
                   (graph-edges (ast-graph::shown-graph visit))))
        (is (search "3 of 7 shown" (ast-graph::describe-top-level visit)))
        (multiple-value-bind (lines hidden) (ast-graph::describe-hidden visit)
          (is-true hidden)
          (is (string= "UNUSED CODE IS HIDDEN.  Press h to show it" (first lines)))
          (is (string= "4 definitions and cubes took less than 0.5% of the time" (second lines))))
        ;; The rest, and back
        (press app "h") (frame)
        (is (= all (length (shown-labels app))))
        (is (equal '(("UNUSED CODE IS SHOWN.  Press h to hide it"))
                   (multiple-value-list (ast-graph::describe-hidden visit))))
        (is (equal place (ast-graph::node-position run)) "All is where it was")
        (press app "h") (frame)
        (is (equal busy (shown-labels app)))
        ;; From inside, one level at a time and at once
        (let ((here (ast-graph::node-position run)))
          (ast-graph::activate app (node graph "main.lisp"))
          (is-true (ast-graph::current-inside visit))
          (is-true (nth-value 1 (ast-graph::describe-hidden visit)) "It says so inside as well")
          (press app "h")
          (is (search "IS SHOWN" (first (ast-graph::describe-hidden visit))))
          (press app "h")
          (press app "^") (frame)
          (is (equal busy (shown-labels app)))
          (is (equal here (ast-graph::node-position run)) "It looks the same as before"))
        (ast-graph::activate app (node graph "main.lisp"))
        (press app "y")
        (is (search "only what took time" (app-message app)))
        (is (equal busy (shown-labels app)))
        ;; A scope changes the lines and not what is there.
        (ast-graph::activate app run) (frame)
        (is (equal busy (shown-labels app)))
        ;; What the user looks for shows, also when it took no time.
        (press app "C-s" "c" "o" "u" "n" "t" "RET") (frame)
        (is (string= "*count*" (node-label (selected app))))
        (is (member "*count*" (shown-labels app) :test #'string=))
        ;; Moving something here doesn't change where it is in the whole project.
        (ast-graph::move-node run '(50.0 50.0 50.0))
        (is (equal place (cdr (find "run" (ast-graph::node-places visit)
                                    :key (lambda (entry) (third (first entry)))
                                    :test #'equal))))
        ;; Without timings all of it is there, and with them again only the busy code.
        (ast-graph::select app nil)
        (setf (ast-graph::app-job app) nil)
        (press app "q") (frame)
        (is (null (ast-graph::visit-profile visit)))
        (is (= all (length (shown-labels app))))
        (is (null (ast-graph::describe-hidden visit)) "Nothing is hidden without timings")
        (is (equal place (ast-graph::node-position run)))
        (press app "q") (frame)
        (is (equal busy (shown-labels app)))))))

;;; Levels of detail

(defun level-lines (visit)
  "The lines on screen that stand for uses: (FROM TO COUNT)."
  (sort (loop for edge being the hash-keys of (ast-graph::busy-weights (ast-graph::visit-busy visit))
                using (hash-value count)
              collect (list (node-label (edge-from edge)) (node-label (edge-to edge)) count))
        #'string< :key #'prin1-to-string))

(defun call-with-layers (function)
  "Call FUNCTION with a project of three packages in four files."
  (call-with-systems
   (lambda (directory) (declare (ignore directory)) (funcall function (load-project "layers")))
   '("layers.asd" "(defsystem \"layers\" :depends-on (\"alexandria\") :components"
     " ((:file \"low\") (:file \"more\") (:file \"methods\") (:file \"top\")))")
   '("low.lisp" "(defpackage :l-low (:use :cl) (:nicknames :low) (:export #:one #:size))"
     "(defpackage :l-empty (:use :l-low))"
     "(in-package :l-low)" "(defun one () 1)" "(defgeneric size (x))"
     "(defun main () (one))")
   '("more.lisp" "(in-package :low)" "(defun two () (list (one) (one)))"
     "(defun three () (let ((x (one))) (if x (print (two)) 1)))")
   '("methods.lisp" "(in-package :l-low)" "(defmethod size ((x list)) (length x))")
   '("top.lisp" "(defpackage :l-top (:use :cl :l-low))" "(in-package :l-top)"
     "(defun top () (alexandria:flatten (list (one) (size '()))))")))

(test levels-of-detail
  (call-with-layers
   (lambda (project)
     (let* ((app (app-at project)) (visit (first (app-visits app)))
            (graph (ast-graph::visit-graph visit)) (all (shown-labels app))
            (places (map 'list #'ast-graph::node-position (graph-nodes graph))))
       (flet ((said (label) (ast-graph::describe-sums visit (shown-node app label))))
         (ast-graph::select app (node graph "two"))
         (press app "[")
         (is (equal '("alexandria" "l-empty" "l-low" "l-top" "low.lisp" "methods.lisp" "more.lisp"
                      "top.lisp")
                    (shown-labels app)))
         (is (equal '(("methods.lisp" "low.lisp" 1) ("more.lisp" "low.lisp" 2)
                      ("top.lisp" "alexandria" 1) ("top.lisp" "low.lisp" 2))
                    (level-lines visit)))
         (is (string= "layers: 3 packages, 4 files, 1 dependency"
                      (ast-graph::describe-top-level visit)))
         (is (string= "more.lisp" (node-label (selected app))) "The file of what was selected")
         (is (string= "uses low.lisp 2" (said "more.lisp")))
         (press app "[")
         (is (equal '("alexandria" "l-empty" "l-low" "l-top") (shown-labels app)))
         (is (equal '(("l-empty" "l-low" 0) ("l-top" "alexandria" 1) ("l-top" "l-low" 2))
                    (level-lines visit)))
         (is (string= "uses l-low 2, alexandria 1" (said "l-top")))
         (is (string= "used by l-top 2, l-empty" (said "l-low")))
         (is (string= "l-low" (node-label (selected app))))
         (press app "[")
         (is (search "These are the packages" (app-message app)))
         (is (= 1 (ast-graph::visit-level visit)))
         ;; Keys that go from one definition to the next do so for packages.
         (press app "C-n")
         (is (string= "l-empty" (node-label (selected app))))
         (ast-graph::select app (shown-node app "l-low"))
         ;; Back, to what was selected in the first place
         (press app "]" "]")
         (is (equal all (shown-labels app)))
         (is (string= "two" (node-label (selected app))))
         (is (null (ast-graph::visit-busy visit)))
         (is (equal places (map 'list #'ast-graph::node-position (graph-nodes graph)))
             "All is where it was"))))))

(test forms-as-levels-of-detail
  (call-with-layers
   (lambda (project)
     (let* ((app (app-at project)) (visit (first (app-visits app)))
            (graph (ast-graph::visit-graph visit)) (count (length (graph-nodes graph)))
            (places (map 'list #'ast-graph::node-position (graph-nodes graph))))
       (flet ((forms (label)
                (loop for node across (graph-nodes (ast-graph::current-graph app))
                      for owner = (ast-graph::node-owner node)
                      when (and owner (string= label (node-label owner)))
                        collect (node-label node))))
         (press app "]")
         (is (equal '("(let ...)") (forms "three")) "Without the name and the parameters")
         (is (equal '("(length ...)") (forms "size list")))
         (is (equal '() (forms "one")))
         (press app "]")
         (is (equal '("(let ...)" "((x ...) ...)" "(if ...)") (forms "three")))
         (is (= 5 (ast-graph::visit-level visit)))
         (press app "]" "]")
         (is (member "(two ...)" (forms "three") :test #'string=))
         (is (search "That is all there is" (app-message app)))
         (press app "]")
         (is (search "nothing more" (app-message app)))
         (is (= 7 (ast-graph::visit-level visit)))
         ;; One definition with all that is in it, names too
         (ast-graph::select app (shown-node app "one"))
         (press app "+")
         (is (equal '("defun" "one" "NIL" "1") (forms "one")))
         (press app "-")
         (is (equal '() (forms "one")))
         ;; Not more than there is room for, and first what the user looks at
         (press app "[" "[" "[" "[")
         (ast-graph::select app (node graph "top"))
         (let ((ast-graph::*form-limit* 1))
           (press app "]")
           (is (equal '("(flatten ...)") (forms "top")))
           (is (equal '() (forms "two")))
           (is (search "There is room for those of 3 of 7 definitions" (app-message app)))
           (press app "]")
           (is (search "no room for more" (app-message app)))
           (press app "["))
         (is (= count (length (graph-nodes graph))))
         (is (equal places (map 'list #'ast-graph::node-position (graph-nodes graph)))))))))

(test levels-and-other-views
  (call-with-layers
   (lambda (project)
     (let* ((app (app-at project)) (visit (first (app-visits app)))
            (graph (ast-graph::visit-graph visit)) (all (length (graph-nodes graph))))
       (flet ((level () (ast-graph::visit-level visit)) (frame () (ast-graph::refresh-shown app)))
         ;; What is found shows, and C-g goes back.
         (press app "[" "[" "C-s" "t" "w" "o") (frame)
         (is (= 3 (level)))
         (is (= all (length (shown-labels app))))
         (press app "C-g") (frame)
         (is (= 1 (level)))
         (is (= 4 (length (shown-labels app))))
         (press app "C-s" "m" "o" "r" "e" "RET") (frame)
         (is (= 2 (level)) "That is a file")
         ;; Into a file and back out to the same level
         (press app "RET")
         (is-true (ast-graph::current-inside visit))
         (press app "]")
         (is (search "y goes there" (app-message app)))
         (press app "^") (frame)
         (is (= 8 (length (shown-labels app))))
         (press app "RET" "[")
         (is (= 2 (level)) "From inside, that shows the whole project")
         (is (null (ast-graph::visit-circle visit)))
         (is (= 8 (length (shown-labels app))))
         ;; Marks are on definitions, so those have to show.
         (press app "k" "k") (frame)
         (is (= 8 (length (shown-labels app))))
         (ast-graph::show-marks app visit (ast-graph::make-marks :key "x" :title "Some"))
         (frame)
         (is (= all (length (shown-labels app))))
         (press app "[") (frame)
         (is (null (current-marks app)))
         (is (= 8 (length (shown-labels app))))
         ;; The layout that is saved is that of the whole project.
         (is (= all (length (ast-graph::node-places visit))))
         ;; Reading the project again changes nothing here.
         (press app "g")
         (is (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
         (frame)
         (is (= 8 (length (shown-labels app))))
         ;; The buttons do the same as the keys, and go to any level.
         (ast-graph::show-level app 1)
         (is (= 4 (length (shown-labels app)))))))))

(test levels-with-timings
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((graph (ast-graph::visit-graph visit)) (profile (ast-graph::visit-profile visit))
           (all (length (graph-nodes graph))))
      (flet ((frame () (ast-graph::refresh-shown app))
             (share (label) (gethash (shown-node app label) (ast-graph::profile-nodes profile)))
             (own (label) (gethash (shown-node app label) (ast-graph::profile-own profile)))
             (line (from to)
               (loop for edge being the hash-keys of (ast-graph::profile-edges profile)
                       using (hash-value share)
                     when (and (string= from (node-label (edge-from edge)))
                               (string= to (node-label (edge-to edge))))
                       return share)))
        (frame)
        (press app "[") (frame)
        (is (equal '("inner" "main.lisp" "outer") (shown-labels app)) "Only what took time")
        (is (near 1.0 (share "main.lisp")))
        (is (near 1.0 (share "outer")) "A package has the time of its files")
        (is (near 0.4 (share "inner")))
        (is (near 0.6 (own "main.lisp")))
        (is (near 0.4 (line "main.lisp" "inner")))
        (is-true (nth-value 1 (ast-graph::describe-hidden visit)))
        (press app "[") (frame)
        (is (equal '("inner" "outer") (shown-labels app)))
        (is (near 0.4 (line "outer" "inner")))
        ;; More samples, of something else
        (receive app (ast-graph::app-job app) '((10 ("OUTER" "HELPER"))) #'ast-graph::show-progress)
        (frame)
        (is (near 1.0 (share "outer")))
        (press app "h") (frame)
        (is (< 2 (length (shown-labels app))) "Also what took no time")
        (press app "h" "]" "]") (frame)
        (is (member "helper" (shown-labels app) :test #'string=))
        (is (null (ast-graph::profile-view profile)) "The timings are those of definitions again")
        (press app "]") (frame)
        (is (member "(incf ...)" (shown-labels app) :test #'string=))
        (is (null (member "(with-thing ...)" (shown-labels app) :test #'string=)))
        ;; Without timings the level stays.
        (press app "[" "[" "[")
        (setf (ast-graph::app-job app) nil)
        (press app "q") (frame)
        (is (= 1 (ast-graph::visit-level visit)))
        (is (null (ast-graph::describe-hidden visit)))
        (press app "]" "]") (frame)
        (is (= all (length (shown-labels app))))))))

(test code-that-gets-busy-shows-at-the-top-level
  (let* ((app (app-at (outer))) (visit (first (app-visits app))) (job (ast-graph::make-job)))
    (setf (ast-graph::job-visit job) visit (ast-graph::app-job app) job)
    (receive app job '((3 ("OUTER" "HELPER"))) #'ast-graph::show-progress)
    (ast-graph::refresh-shown app)
    (is (equal '("helper" "main.lisp") (shown-labels app)))
    (receive app job '((3 ("OUTER" "HELPER")) (4 ("INNER" "MEASURE") ("OUTER" "RUN")))
             #'ast-graph::show-progress)
    (ast-graph::refresh-shown app)
    (is (equal '("helper" "inner" "main.lisp" "run") (shown-labels app)))))

(defparameter *looping-traces*
  ;; RUN and HELPER call each other. One that was called again is there twice.
  '((3 ("OUTER" "HELPER") ("OUTER" "HELPER") ("OUTER" "RUN") ("OUTER" "RUN")
     ("OUTER" "HELPER") ("OUTER" "RUN"))
    (4 ("INNER" "MEASURE") ("OUTER" "RUN") ("OUTER" "RUN") ("OUTER" "HELPER") ("OUTER" "RUN"))
    (1 ("OUTER" "RUN"))
    (2 ("OUTER" "HELPER"))))

(test code-that-calls-itself
  (let* ((app (app-at (outer))) (visit (first (app-visits app))) (job (ast-graph::make-job))
         (graph (ast-graph::visit-graph visit)) (run (node graph "run"))
         (helper (node graph "helper")))
    (setf (ast-graph::job-visit job) visit (ast-graph::app-job app) job)
    (receive app job *looping-traces* #'ast-graph::show-progress)
    (let* ((profile (ast-graph::visit-profile visit))
           (recursion (ast-graph::recursion-of profile helper)))
      (is (eq run (ast-graph::recursion-head recursion)))
      (is (equal (list run helper) (ast-graph::recursion-members recursion)))
      (is (= 2 (ast-graph::recursion-depth recursion)))
      (is (string= "in the loop of run" (ast-graph::describe-recursion profile helper)))
      (is (string= "recursive" (ast-graph::recursion-mark visit run)))
      ;; In the file, one name stands for the loop.
      (ast-graph::activate app (node graph "main.lisp"))
      (is (equal '("inner" "main.lisp" "run") (shown-labels app)))
      (is-true (ast-graph::loops-to-itself-p visit run))
      (is (near 1.0 (gethash run (ast-graph::profile-nodes profile))))
      (is (near 0.6 (gethash run (ast-graph::profile-own profile))) "Of the whole loop")
      (is (= 60 (ast-graph::own-percent app run)))
      ;; Inside it is all of the loop, and what that calls.
      (ast-graph::activate app run)
      (is (equal '("helper" "inner" "run") (shown-labels app)))
      (is (search "run (calls itself, 2 functions, up to 2 deep)"
                  (ast-graph::circle-title (ast-graph::visit-circle visit))))
      ;; A curve leads back to where the loop begins.
      (let ((curves (ast-graph::inside-curves (ast-graph::current-inside visit))))
        (is (= 1 (length curves)))
        (is (eq helper (ast-graph::curve-from (first curves))))
        (is (eq run (ast-graph::curve-to (first curves))))
        (is (> (ast-graph::curve-top (first curves)) (ast-graph::node-y run)))
        (let ((points (ast-graph::curve-points (first curves))))
          (is (near (node-x helper) (first (first points))))
          (is (near (node-x run) (first (first (last points)))))
          (is (near (ast-graph::curve-top (first curves))
                    (second (nth 20 points))))))
      (is (null (ast-graph::loops-to-itself-p visit run)) "One curve is enough")
      (is (near 0.5 (gethash helper (ast-graph::profile-own profile))))
      (is (null (find-if (lambda (edge) (eq run (edge-to edge)))
                         (graph-edges (ast-graph::current-graph app))))
          "Nothing leads back to the left")
      ;; Going on in the loop would only lead around in it.
      (ast-graph::select app helper)
      (press app "z")
      (is (search "nothing outside the loop" (app-message app)))
      (is (eq run (ast-graph::inside-center (ast-graph::current-inside visit))))
      ;; From file to file, the loop shows instead of the files.
      (press app "y")
      (ast-graph::select app nil)
      (press app "z")
      (is (equal '("inner" "main.lisp" "outer") (shown-labels app)) "It is within one file")
      (press app "y")
      (setf (ast-graph::node-file helper) #p"/elsewhere/other.lisp")
      (ast-graph::select app nil)
      (press app "z")
      (is (equal '("inner" "outer" "run") (shown-labels app)))
      (ast-graph::activate app run)
      (is (equal '("helper" "inner" "run") (shown-labels app))))))

(defmacro with-opened-code ((opened) &body body)
  "Run BODY, with the nodes that it would open in Emacs in OPENED, the latest first."
  `(let ((,opened '()) (original #'ast-graph::edit-node))
     (unwind-protect
          (progn (setf (fdefinition 'ast-graph::edit-node)
                       (lambda (app node) (declare (ignore app)) (push node ,opened)))
                 ,@body)
       (setf (fdefinition 'ast-graph::edit-node) original))))

(test clicks-in-a-loop
  (let* ((app (app-at (outer))) (visit (first (app-visits app))) (job (ast-graph::make-job))
         (graph (ast-graph::visit-graph visit)) (run (node graph "run"))
         (helper (node graph "helper")) (counter (node graph "*count*")))
    (setf (ast-graph::job-visit job) visit (ast-graph::app-job app) job)
    ;; HELPER also leads to *COUNT*, which calls nothing.
    (receive app job (cons '(2 ("OUTER" "*COUNT*") ("OUTER" "HELPER") ("OUTER" "RUN"))
                           *looping-traces*)
             #'ast-graph::show-progress)
    (with-opened-code (opened)
      (ast-graph::go-in app run)
      ;; It calls something outside the loop, so a click shows that.
      (ast-graph::activate app helper)
      (is (null opened))
      (is (equal '("*count*" "helper" "run") (shown-labels app)))
      (is (string= "in the loop" (ast-graph::recursion-mark visit run)))
      (is (null (ast-graph::inside-curves (ast-graph::current-inside visit))))
      ;; What leads on in the loop goes back to it, and not around once more.
      (ast-graph::activate app run)
      (is (eq run (ast-graph::inside-center (ast-graph::current-inside visit))))
      (is (= 1 (length (ast-graph::inside-levels (ast-graph::current-inside visit)))))
      ;; What calls nothing opens in Emacs with one click.
      (ast-graph::activate app counter)
      (is (equal (list counter) opened)))
    ;; HELPER calls only RUN here.
    (receive app job *looping-traces* #'ast-graph::show-progress)
    (with-opened-code (opened)
      (ast-graph::activate app helper)
      (is (equal (list helper) opened))
      (is (eq run (ast-graph::inside-center (ast-graph::current-inside visit)))))))

(test files-that-use-each-other
  ;; Coming from other.lisp, what main.lisp uses there shows as itself.
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (graph (ast-graph::visit-graph visit)) (helper (node graph "helper"))
         (file #p"/elsewhere/other.lisp")
         (other (ast-graph::make-node :kind :file :file file :label "other.lisp")))
    (setf (ast-graph::node-file helper) file)
    (vector-push-extend other (graph-nodes graph))
    (ast-graph::go-in app (node graph "main.lisp"))
    (is (member "other.lisp" (shown-labels app) :test #'string=))
    (press app "y")
    (ast-graph::go-in app other)
    (ast-graph::go-in app (node graph "main.lisp"))
    (is (member "helper" (shown-labels app) :test #'string=))
    (is (not (member "other.lisp" (shown-labels app) :test #'string=)))))

(test timings-without-recursion
  (is (null (ast-graph::notes-calls-p '(:traces ((1 ("A" "F") ("A" "G")))))))
  (is-true (ast-graph::notes-calls-p '(:traces ((1 ("A" "F") ("A" "F"))))))
  (is-true (ast-graph::notes-calls-p '(:notes-calls t :traces ())))
  (let* ((app (app-at (outer))) (visit (first (app-visits app))) (job (ast-graph::make-job))
         (run (node (ast-graph::visit-graph visit) "run")))
    (setf (ast-graph::job-visit job) visit (ast-graph::app-job app) job)
    (receive app job (loop for (count . frames) in *looping-traces*
                           collect (cons count (loop for (a b) on frames
                                                     unless (equal a b) collect a)))
             #'ast-graph::show-progress)
    (setf (ast-graph::profile-notes-calls (ast-graph::visit-profile visit)) nil)
    (is (string= "loop" (ast-graph::recursion-mark visit run)) "Still one step")))

(test going-in-again-goes-back
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((graph (ast-graph::visit-graph visit)) (file (node graph "main.lisp")))
      (ast-graph::activate app file)
      (ast-graph::activate app (node graph "run"))
      (ast-graph::go-in app file)
      (is (search "which you came through" (app-message app)))
      (is (eq file (ast-graph::inside-center (ast-graph::current-inside visit))))
      (is (= 1 (length (ast-graph::inside-levels (ast-graph::current-inside visit))))))))

(test calling-back-is-not-recursion
  ;; Without the second call that the runner notes, F is there twice for a lambda of it.
  ;; Following the calls leads around all the same, so it is a loop.
  (let ((f (ast-graph::make-node :kind :function :label "f"))
        (g (ast-graph::make-node :kind :function :label "g")))
    (flet ((recursion (repeated)
             (gethash g (ast-graph::find-recursions (list (list 1 f g f)) repeated))))
      (is (null (ast-graph::recursion-called-again (recursion '()))))
      (is-true (ast-graph::recursion-called-again (recursion (list (cons f 1)))))
      (is (= 2 (length (ast-graph::recursion-members (recursion '()))))))
    ;; In different samples, too
    (is (= 2 (hash-table-count (ast-graph::find-recursions (list (list 1 f g) (list 1 g f)) '()))))
    (is (zerop (hash-table-count (ast-graph::find-recursions (list (list 1 f g)) '()))))
    (is (= 1 (hash-table-count (ast-graph::find-recursions (list (list 1 f g))
                                                           (list (cons f 1)))))))
  (unless (find-package :cloud-view-runner) (load ast-graph::*profile-runner*))
  (flet ((frames (&rest names)
           (let ((frames '()) (seen (make-hash-table :test 'equal)))
             (dolist (name names (mapcar #'second frames))
               (setf frames (uiop:symbol-call
                             :cloud-view-runner :add-frame name
                             (uiop:symbol-call :cloud-view-runner :describe-frame name)
                             frames seen))))))
    (is (equal '("OUTER" "OUTER") (frames 'outer 'outer 'outer)))
    (is (equal '("OUTER") (frames 'outer '(lambda (x) :in outer))) "Its own lambda")
    (is (equal '("OUTER" "NODE" "OUTER") (frames 'outer 'node '(lambda (x) :in outer))))
    ;; A local function of a method belongs to that and not to the generic function.
    (is (equal '("OUTER") (frames '(sb-pcl::fast-method outer (t)) '(labels walk :in outer))))
    (is (equal '("OUTER" "OUTER" "NODE" "OUTER") (frames 'outer 'node 'outer)))))

(test the-icon
  (let* ((size 32) (pixels (ast-graph::icon-pixels size)))
    (flet ((pixel (x y) (coerce (subseq pixels (* 4 (+ x (* y size))) (* 4 (+ x 1 (* y size))))
                                'list)))
      (is (zerop (fourth (pixel 0 0))) "Round corners")
      (is (equal '(255 230 97 255) (pixel 16 13)) "The top of the cube")
      (is (= 255 (fourth (pixel 16 2))))))
  (is-true (probe-file ast-graph::*icon-file*)))

(defmacro with-data-home ((directory) &body body)
  "Run BODY with an empty DIRECTORY as the user's data directory."
  `(let ((,directory (uiop:ensure-directory-pathname
                      (merge-pathnames (format nil "cloud-view-home-~36R" (random (expt 36 8)))
                                       (uiop:temporary-directory))))
         (before (uiop:getenv "XDG_DATA_HOME")))
     (unwind-protect
          (progn (setf (uiop:getenv "XDG_DATA_HOME") (uiop:native-namestring ,directory))
                 ,@body)
       (if before (setf (uiop:getenv "XDG_DATA_HOME") before) (sb-posix:unsetenv "XDG_DATA_HOME"))
       (uiop:delete-directory-tree ,directory :validate t :if-does-not-exist :ignore))))

(test the-desktop-entry
  (with-data-home (home)
    (let ((file (ast-graph::desktop-entry-file)))
      (is-true (uiop:subpathp file home))
      (is (search "Wrote" (with-output-to-string (*standard-output*)
                            (is-true (ast-graph::run-option "--install")))))
      (let ((lines (uiop:read-file-lines file)))
        (is (member "StartupWMClass=cloud-view" lines :test #'string=))
        (is (member (format nil "Icon=~A" (uiop:native-namestring ast-graph::*icon-file*)) lines
                    :test #'string=)))
      (ast-graph::install-desktop-entry)
      (with-output-to-string (*standard-output*) (ast-graph::run-option "--uninstall"))
      (is (null (probe-file file)))
      ;; Someone else's is left alone.
      (with-open-file (out file :direction :output) (write-line "[Desktop Entry]" out))
      (signals error (ast-graph::install-desktop-entry))
      (is (null (ast-graph::remove-desktop-entry)))
      (is-true (probe-file file))))
  (is (null (ast-graph::run-option "alexandria")))
  (is (null (ast-graph::run-option nil)))
  (is (string= "\"a b\\\\\"c%%\"" (ast-graph::entry-argument "a b\"c%")))
  (signals error (ast-graph::entry-string (format nil "a~%Exec=b"))))

(test the-app-id
  (let ((forget (ast-graph::set-app-id)))
    (is (string= "cloud-view" (uiop:getenv "SDL_VIDEO_WAYLAND_WMCLASS")))
    (funcall forget)
    (is (null (uiop:getenv "SDL_VIDEO_WAYLAND_WMCLASS")))))

(test columns-of-a-flow
  (let* ((nodes (loop for name in '("a" "b" "c" "d")
                      collect (ast-graph::make-node :label name :kind :function)))
         (lines (loop for (from to) in '((0 1) (1 2) (0 2) (2 1) (2 3))
                      collect (ast-graph::make-edge :from (nth from nodes) :to (nth to nodes)))))
    (is (equal '(("a") ("b" "c") ("d"))
               (loop for column in (ast-graph::flow-columns (first nodes) nodes lines)
                     collect (sort (mapcar #'node-label column) #'string<)))
        "Those that need each other are side by side")
    ;; Code that calls itself around a corner still goes from left to right.
    (let ((lines (loop for (from to) in '((0 1) (1 2) (2 3) (3 1))
                       collect (ast-graph::make-edge :from (nth from nodes)
                                                     :to (nth to nodes)))))
      (is (= 4 (length (ast-graph::flow-columns (first nodes) nodes lines)))))
    (let ((places (ast-graph::flow-places (list (list (first nodes))
                                                (loop repeat 30 collect (ast-graph::make-node))))))
      (is (= 31 (length places)))
      (is (= 3 (length (remove-duplicates (mapcar #'second places)))) "Long columns are split"))))

(test timings-carry-over-into-a-dependency
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (let* ((project (load-project "inner"))
           (inner (make-visit :project project :graph (build-graph project (list visit)))))
      (push inner (app-visits app))
      (ast-graph::arrive app)
      (let ((profile (ast-graph::visit-profile inner)))
        (is (= 4 (ast-graph::profile-samples profile)) "Not what others spent there")
        (is (near 1.0 (edge-share (ast-graph::visit-graph inner) profile
                                  (project-name (visit-project visit)) "measure")))
        (is (search "40.0%" (app-message app)))
        ;; More samples arrive while the user is looking at the dependency.
        (receive app (ast-graph::app-job app)
                 (cons '(6 ("INNER" "MEASURE") ("OUTER" "HELPER")) *traces*)
                 #'ast-graph::show-progress)
        (is (= 10 (ast-graph::profile-samples (ast-graph::visit-profile inner))))
        (is-true (ast-graph::profile-live (ast-graph::visit-profile inner)))
        (press app "q")
        (is (null (ast-graph::profile-live (ast-graph::visit-profile inner))))))))

(test stopping-keeps-the-timings
  (let ((stopped nil) (job (ast-graph::make-job)))
    (setf (ast-graph::job-stop job) (lambda () (setf stopped t)))
    (multiple-value-bind (app visit) (profiled-app job)
      (is-true (ast-graph::profile-live (ast-graph::visit-profile visit)))
      (ast-graph::activate app (node (ast-graph::visit-graph visit) "run"))
      (press app "C-g")
      (is (eq job (ast-graph::app-job app)) "The first C-g only drops the selection")
      (press app "C-g")
      (is (null (ast-graph::app-job app)))
      (loop repeat 100 until stopped do (sleep 0.02))
      (is-true stopped)
      (is (= 10 (ast-graph::profile-samples (ast-graph::visit-profile visit))))
      (press app "q")
      (is (null (ast-graph::visit-profile visit))))))

(test q-stops-and-then-hides
  (let ((job (ast-graph::make-job)) (samples nil))
    (multiple-value-bind (app visit) (profiled-app job)
      (flet ((shown () (let ((profile (ast-graph::visit-profile visit)))
                         (and profile (ast-graph::profile-samples profile))))
             (share () (edge-share (ast-graph::visit-graph visit)
                                   (ast-graph::visit-profile visit) "run" "helper")))
        (setf samples (shown))
        (press app "q")
        (is (null (ast-graph::app-job app)))
        (is (= 10 samples (shown)) "The first only stops")
        (is (search "q hides" (app-message app)))
        ;; What the stopped Lisp still sends changes nothing.
        (press app "q")
        (is (null (shown)))
        (is (search "q shows them again" (app-message app)))
        (press app "q")
        (is (eql samples (shown)))
        (is (near 0.3 (share)))
        ;; Also when the source has been read again in the meantime.
        (press app "q")
        (let ((project (ast-graph::visit-project visit)))
          (ast-graph::replace-content app visit project (build-graph project '())))
        (press app "q")
        (is (eql samples (shown)))
        (is (near 0.3 (share)))
        (press app "C-c" "z" "q")
        (is (null (shown)) "What was cleared doesn't come back")
        (is (search "no timings" (app-message app)))))))

(test q-just-after-a-run-has-ended
  (let ((job (ast-graph::make-job)))
    (multiple-value-bind (app visit) (profiled-app job)
      (receive app job *traces* #'ast-graph::show-end)
      (is (null (ast-graph::app-job app)))
      (press app "q")
      (is-true (ast-graph::visit-profile visit))
      (is (search "just ended by itself" (app-message app)))
      (press app "q")
      (is (null (ast-graph::visit-profile visit)))))
  (let ((job (ast-graph::make-job)) (ast-graph::*just-ended* 0))
    (multiple-value-bind (app visit) (profiled-app job)
      (receive app job *traces* #'ast-graph::show-end)
      (press app "q")
      (is (null (ast-graph::visit-profile visit)) "Later it hides at once")))
  ;; Before there is anything to show.
  (let* ((app (app-at (outer))) (visit (first (app-visits app))))
    (setf (ast-graph::app-job app) (ast-graph::make-job :visit visit))
    (press app "q")
    (is (null (ast-graph::app-job app)))
    (is (search "before any of its code" (app-message app)))))

(test holding-a-key
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (ast-graph::handle-text app "q")
    (setf (ast-graph::app-repeated app) t)
    (dotimes (i 3) (ast-graph::handle-text app "q"))
    (is-true (ast-graph::visit-profile visit) "Held, q only stops the run")
    ;; Typing repeats as usual.
    (setf (ast-graph::app-repeated app) nil)
    (press app "C-s")
    (setf (ast-graph::app-repeated app) t)
    (dotimes (i 3) (ast-graph::handle-text app "q"))
    (is (string= "qqq" (ast-graph::minibuffer-text (app-minibuffer app))))))

(test samples-arrive-while-the-code-runs
  (let* ((counts '())
         (result (ast-graph::run-job (load-project "alexandria") "(median (iota 100))" :new
                                     #'identity
                                     (lambda (result) (push (getf result :samples) counts)))))
    (is (< 1 (length counts)))
    (is (apply #'>= (getf result :samples) counts) "Totals only grow")))

(defun counted (visit)
  (ast-graph::profile-samples (ast-graph::visit-profile visit)))

(defun more (count)
  "*TRACES* after more samples of the first one."
  (cons (cons (+ count (first (first *traces*))) (rest (first *traces*))) (rest *traces*)))

(test recent-time-and-resetting
  (let ((job (ast-graph::make-job)))
    (multiple-value-bind (app visit) (profiled-app job)
      (flet ((receive-more (count seconds)
               (receive app job (more count) #'ast-graph::show-progress seconds)))
        (receive-more 5 4.0)
        (is (= 15 (counted visit)))
        (press app "C-c" "r")
        (is (= 15 (counted visit)) "Nothing is old enough to leave out")
        (receive-more 7 7.0)
        (is (= 7 (counted visit)) "Without the samples of the first second")
        (press app "C-c" "r")
        (is (= 17 (counted visit)))
        (press app "C-c" "z")
        (is (= 0 (counted visit)))
        (is (eq job (ast-graph::app-job app)) "The program goes on")
        (receive-more 9 8.0)
        (is (= 2 (counted visit)))
        (is (near 1.0 (ast-graph::profile-seconds (ast-graph::visit-profile visit))))
        (press app "C-c" "r")
        (is (= 2 (counted visit)) "Recent time doesn't go back past the reset")
        (press app "q" "C-c" "z")
        (is (null (ast-graph::visit-profile visit)) "Without a program, nothing is left")))))

(test saving-and-opening-timings
  (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
    (uiop:with-temporary-file (:pathname file :type "timings")
      (delete-file file)
      (let ((name (uiop:native-namestring file)))
        (press app "C-c" "z")
        (receive app (ast-graph::app-job app) (more 6) #'ast-graph::show-progress 3.0)
        (ast-graph::save-timings app visit name)
        (signals error (ast-graph::save-timings app visit name) "Never overwrites")
        (let ((other (app-at (load-project "inner") (outer))))
          (ast-graph::open-timings other name)
          (is (string= "outer" (current-name other)))
          (is (= 6 (counted (first (app-visits other)))) "Only since the reset")
          (is (near 2.0 (ast-graph::profile-seconds
                         (ast-graph::visit-profile (first (app-visits other))))))
          (press other "C-c" "r")
          (is (search "only a total" (app-message other)))))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string "(1 2 #.(error \"evaluated\"))" out))
      (signals error (ast-graph::read-saved-profile file)))))

(test help-page
  (let ((page (ast-graph::help-page)))
    (is (string= page (uiop:read-file-string ast-graph::*help-file* :external-format :utf-8))
        "help.html is out of date. Run (ast-graph::write-help-file)")
    (dolist (command ast-graph::*commands*)
      (is (search (ast-graph::escape-html (ast-graph::command-documentation command)) page)))
    (is (search "<kbd>C-x</kbd> <kbd>&lt;right&gt;</kbd>" page))
    (is (search "<kbd>C-n</kbd></span> <span class=\"or\">or</span>" page)
        "Alternatives don't look like one long chord")
    (is (null (search "<left>" page)))))

(test help-chord-opens-the-page
  (let ((app (make-app)) (original #'ast-graph::run-outside) (command nil))
    (unwind-protect
         (progn (setf (fdefinition 'ast-graph::run-outside)
                      (lambda (name words report) (declare (ignore name report))
                        (setf command words)))
                (press app "C-h" "r"))
      (setf (fdefinition 'ast-graph::run-outside) original))
    (is (uiop:string-suffix-p (first (last command)) "help.html"))
    (press app "?")
    (is-true (ast-graph::app-help-p app) "The list in the window is still there")))

(test one-chord-for-each-command
  ;; Opening the selection has both RET and M-. on purpose.
  (dolist (command (remove "find-definition" ast-graph::*commands*
                           :key #'ast-graph::command-name :test #'string=))
    (is (= 1 (count-if-not (lambda (keys) (and (rest (coerce keys 'list)) ; < is a key, <up> an arrow
                                                (uiop:string-prefix-p "<" keys)))
                           (ast-graph::command-keys command)))
        "~A has more than one chord besides arrow and page keys"
        (ast-graph::command-name command))))

;;; The source of SBCL

(defun call-with-sys (directory function)
  "Call FUNCTION while the logical host SYS says that SBCL's source is in DIRECTORY, and
none has been found elsewhere."
  (let ((before (logical-pathname-translations "SYS")) (ast-graph::*found-sbcl-source* nil))
    (unwind-protect
         (progn
           (setf (logical-pathname-translations "SYS")
                 (list (list "SYS:SRC;**;*.*.*"
                             (merge-pathnames "src/**/*.*" directory))))
           (funcall function))
      (setf (logical-pathname-translations "SYS") before))))

(test sbcl-opens-from-sys
  (call-with-sys
   (fixture "sbcl/")
   (lambda ()
     (is (eq :openable (ast-graph::system-status "sbcl")))
     (is (eq :builtin (ast-graph::system-status "sb-posix")))
     (let* ((project (load-project "sbcl"))
            (user (definition project "user")) (map1 (definition project "map1")))
       (is (string= "sbcl" (project-name project)))
       ;; Not what is only for building it, and only this kind of machine.
       (is (equal '("mapcar" "map1" "*some-table*" "here" "something" "user")
                  (mapcar #'definition-label (project-definitions project))))
       (is (eq :variable (ast-graph::definition-kind (definition project "*some-table*"))))
       (is (eq :generic (ast-graph::definition-kind (definition project "something"))))
       (is (equal (list map1) (definition-local-uses user)))
       (is (null (project-dependencies project)))
       ;; The profiler sees MAPCAR in its home package.
       (let* ((graph (build-graph project '()))
              (find-node (ast-graph::project-node-finder graph project)))
         (is (eq (node graph "mapcar") (funcall find-node '("COMMON-LISP" "MAPCAR")))))
       (is (null (gethash "SB-IMPL" ast-graph::*package-index*)))))))

(test sbcl-without-source
  (call-with-sys
   (pathname (nowhere))
   (lambda ()
     (is (eq :builtin (ast-graph::system-status "sbcl")))
     (is (uiop:string-prefix-p (format nil "No SBCL source in ~A" (subseq (nowhere) 0 20))
                               (ast-graph::sbcl-source-advice)))
     (signals error (load-project "sbcl"))
     (let* ((app (app-at (outer)))
            (cube (ast-graph::make-node
                   :label "sbcl" :kind :dependency
                   :dependency (ast-graph::make-dependency :name "sbcl" :status :builtin))))
       (ast-graph::open-cube app cube)
       (is (search "set-sbcl-source-location" (app-message app)))))))

(test looking-for-the-source-of-sbcl
  (is (string= "2.2.9" (ast-graph::version-number "2.2.9.debian")))
  (is (string= "2.6.11" (ast-graph::version-number "2.6.11")))
  (is (null (ast-graph::look-for-sbcl-source (list (pathname (nowhere))))))
  ;; By its name, and then as a place itself.
  (is (equal (fixture "sbcl/") (ast-graph::look-for-sbcl-source (list (fixture "")))))
  (is (equal (fixture "sbcl/") (ast-graph::look-for-sbcl-source (list (fixture "sbcl/")))))
  (is (member (user-homedir-pathname) (ast-graph::sbcl-places) :test #'equal))
  (is (member (uiop:pathname-directory-pathname (truename sb-ext:*runtime-pathname*))
              (ast-graph::sbcl-places) :test #'equal))
  (uiop:with-temporary-file (:pathname temporary)
    (let ((source (uiop:ensure-directory-pathname
                   (format nil "~A-source" (uiop:native-namestring temporary)))))
      (flet ((write-file (name text)
               (let ((file (merge-pathnames name source)))
                 (ensure-directories-exist file)
                 (with-open-file (out file :direction :output :if-exists :supersede)
                   (write-string text out)))))
        (unwind-protect
             (progn
               (write-file "src/sbcl/src/code/list.lisp" "")
               (is-true (ast-graph::look-for-sbcl-source (list source)))
               (write-file "src/sbcl/version.lisp-expr" "\"0.0.1\"")
               (is (null (ast-graph::look-for-sbcl-source (list source))))
               (write-file "src/sbcl/version.lisp-expr"
                           (format nil "~S" (lisp-implementation-version)))
               (is-true (ast-graph::look-for-sbcl-source (list source)))
               ;; What was found opens, while SYS leads nowhere.
               (call-with-sys (pathname (nowhere))
                              (lambda ()
                                (setf ast-graph::*found-sbcl-source* (fixture "sbcl/"))
                                (is (eq :openable (ast-graph::system-status "sbcl")))
                                (is (string= "sbcl" (project-name (load-project "sbcl")))))))
          (uiop:delete-directory-tree source :validate t))))))

(test directories-come-from-the-environment
  ;; Relative paths start where SBCL says it is.
  (let ((*default-pathname-defaults* (fixture "")))
    (is (string= (uiop:native-namestring (fixture "inner/inner.asd"))
                 (ast-graph::expand-path "inner/inner.asd"))))
  (is (string= (concatenate 'string (uiop:native-namestring (user-homedir-pathname)) "a")
               (ast-graph::expand-path "~/a")))
  ;; Where the desktop keeps pictures.
  (uiop:with-temporary-file (:pathname file :stream out)
    (format out "# A comment~%XDG_MUSIC_DIR=\"$HOME/Music\"~%XDG_PICTURES_DIR=\"$HOME/My art\"~%")
    :close-stream
    (is (equal (merge-pathnames "My art/" (user-homedir-pathname))
               (ast-graph::pictures-directory file))))
  (is (null (ast-graph::pictures-directory (pathname (nowhere)))))
  ;; Where another account finds the runner.
  (uiop:with-temporary-file (:pathname temporary)
    (let ((closed (uiop:ensure-directory-pathname
                   (format nil "~A-closed" (uiop:native-namestring temporary)))))
      (sb-posix:mkdir (uiop:native-namestring closed) #o700)
      (unwind-protect
           (let ((uiop:*temporary-directory* closed))
             (is (not (ast-graph::open-to-others-p closed)))
             (signals error (ast-graph::shared-directory))
             (is (null (uiop:subdirectories closed))))
        (uiop:delete-directory-tree closed :validate t))))
  ;; None is written into the program. These are the usual places at the root.
  (let ((roots (mapcar (lambda (name) (format nil "/~A/" name))
                       '("home" "usr" "tmp" "opt" "etc" "var" "root" "path"))))
    (dolist (file (append (mapcar #'fixture '("../../README.md" "../../docs/manual.md"
                                              "../../ast-cloud.lisp" "../../cloud-view"
                                              "../../help.html" "../../emacs/cloud-view.el"))
                          (uiop:directory-files (fixture "../../src/") "*.lisp")))
      (let ((text (uiop:read-file-string file)))
        (is (null (find-if (lambda (root) (search root text)) roots))
            "~A has a fixed directory" (file-namestring file))))))

;;; Values of variables

(load (asdf:system-relative-pathname "cloud-view" "src/value-printer.lisp"))

(defvar *no-value*)
(declaim (type (or null fixnum) *declared*))
(defvar *declared* 42)
(defvar *circular* (let ((list (list 1 2 3))) (setf (cdddr list) list)))
(defvar *long* (make-list 100000 :initial-element 7))
(defvar *long-string* (make-string 100000 :initial-element #\a))
(defclass unprintable () ((size :initform 3) (color)))
(defmethod print-object ((object unprintable) stream) (error "No"))
(defvar *unprintable* (make-instance 'unprintable))

(defun looked-up (name key)
  (getf (uiop:symbol-call :cloud-view-values :look-up "AST-GRAPH/TESTS" name) key))

(test looking-up-values
  (is (eq :unbound (looked-up "*NO-VALUE*" :status)))
  (is (eq :no-symbol (looked-up "*NOT-THERE*" :status)))
  (is (eq :no-package (getf (uiop:symbol-call :cloud-view-values :look-up "NOWHERE" "X") :status)))
  (is (string= "42" (looked-up "*DECLARED*" :text)))
  (is (string= "(or null fixnum)" (looked-up "*DECLARED*" :declared)))
  (is (string= "fixnum" (looked-up "*DECLARED*" :type)))
  (is (null (looked-up "*CIRCULAR*" :declared)))
  (is (string= "circular list" (looked-up "*CIRCULAR*" :summary)))
  (is (string= "#1=(1 2 3 . #1#)" (looked-up "*CIRCULAR*" :text)))
  (is (string= "list, 100,000 elements" (looked-up "*LONG*" :summary)))
  (is (> 1000 (length (looked-up "*LONG*" :text))))
  (is (> 21000 (length (looked-up "*LONG-STRING*" :text))))
  (is (search "size: 3" (looked-up "*UNPRINTABLE*" :text)))
  (is (search "color: <unbound>" (looked-up "*UNPRINTABLE*" :text))))

(test asking-another-lisp-for-a-value
  "The text that is sent to it, evaluated here."
  (uiop:with-temporary-file (:pathname file)
    (is (string= "ok" (eval (read-from-string
                             (ast-graph::remote-call
                              ast-graph::*value-printer* "CLOUD-VIEW-VALUES" "WRITE-VARIABLE"
                              "AST-GRAPH/TESTS" "*DECLARED*" (uiop:native-namestring file))))))
    (is (string= "42" (getf (ast-graph::read-result file) :text)))))

(defstruct spot x y)
(defmethod print-object ((spot spot) stream) (error "The tracer must not call this"))
(declaim (notinline traced-one traced-two))
(defun traced-two (list) (map-into list #'1+ list) (values (first list) :second))
(defun traced-one (spot &optional fail)
  (when fail (error "On purpose"))
  (traced-two (list (spot-x spot) (spot-y spot))))
(defun (setf traced-place) (value) value)
(defmacro traced-macro () nil)

(defun call-with-trace (function name &optional setf)
  "Trace the function NAME of this package in this Lisp. FUNCTION gets a function that
waits for a report that passes a test, and the file whose absence ends the trace."
  (uiop:with-temporary-file (:pathname report)
    (uiop:with-temporary-file (:pathname life)
      (let ((tracing (ast-graph::make-tracing :label "traced" :place 4005 :report report
                                              :life life)))
        (delete-file report)
        (ast-graph::write-life tracing 0)
        (is (string= "ok" (eval (read-from-string
                                 (ast-graph::remote-call
                                  ast-graph::*tracer* "CLOUD-VIEW-TRACER" "START"
                                  "AST-GRAPH/TESTS" name setf
                                  (uiop:native-namestring report)
                                  (uiop:native-namestring life))))))
        (unwind-protect
             (funcall function
                      (lambda (test)
                        (loop repeat 200
                              for report = (ast-graph::read-report tracing)
                              when (and report (funcall test report)) return report
                              do (sleep 0.05)))
                      life)
          (uiop:delete-file-if-exists life)
          (sleep 0.7)))))) ; the last report is written into the files, too

(test tracing-shows-calls-and-is-undone
  (let ((plain (sb-kernel:%coerce-name-to-fun 'traced-one)) (spot (make-spot :x 1 :y 2)))
    (call-with-trace
     (lambda (wait life)
       (is (not (eq plain (sb-kernel:%coerce-name-to-fun 'traced-one))))
       (is (equal '(2 :second) (multiple-value-list (traced-one spot))))
       (signals error (traced-one spot t))
       (let ((calls (getf (funcall wait (lambda (report) (= 2 (getf report :count)))) :calls)))
         (destructuring-bind (failed good) calls
           (is (equal '("#<spot x 1 y 2>") (ast-graph::traced-call-arguments good)))
           (is (equal '("2" ":second") (ast-graph::traced-call-results good)))
           (is (eq :returned (ast-graph::traced-call-state good)))
           (is (eq :left (ast-graph::traced-call-state failed)))
           (is (string= "simple-error" (ast-graph::traced-call-error failed)))))
       ;; Many calls in a short time are counted, but not all are kept.
       (loop repeat 1000 do (traced-one spot))
       (is (> 250 (length (getf (funcall wait (lambda (report) (= 1002 (getf report :count))))
                                :calls))))
       (delete-file life)
       (is-true (funcall wait (lambda (report) (eq :stopped (getf report :ended)))))
       (is (eq plain (sb-kernel:%coerce-name-to-fun 'traced-one))))
     "TRACED-ONE")))

(test tracing-notes-arguments-before-the-call
  (call-with-trace
   (lambda (wait life)
     (declare (ignore life))
     (traced-two (list 1 2))
     (let ((call (first (getf (funcall wait (lambda (report) (getf report :calls))) :calls))))
       (is (equal '("(1 2)") (ast-graph::traced-call-arguments call)))))
   "TRACED-TWO")
  (call-with-trace
   (lambda (wait life)
     (declare (ignore life))
     (funcall #'(setf traced-place) 7)
     (is-true (funcall wait (lambda (report) (= 1 (getf report :count))))))
   "TRACED-PLACE" t))

(test tracing-ends-without-the-viewer
  (let ((plain (sb-kernel:%coerce-name-to-fun 'traced-one)))
    (call-with-trace
     (lambda (wait life)
       (declare (ignore wait))
       ;; The file stays, but nobody changes it any more.
       (setf (symbol-value (find-symbol "*PATIENCE*" "CLOUD-VIEW-TRACER")) 1)
       (loop repeat 100 while (probe-file life) do (sleep 0.05))
       (is (null (probe-file life)))
       (is (eq plain (sb-kernel:%coerce-name-to-fun 'traced-one))))
     "TRACED-ONE")))

(test what-cannot-be-traced
  (flet ((start (package name)
           (eval (read-from-string
                  (ast-graph::remote-call ast-graph::*tracer* "CLOUD-VIEW-TRACER" "START"
                                          package name nil (nowhere "a") (nowhere "b"))))))
    (is (search "not a function" (start "AST-GRAPH/TESTS" "TRACED-MACRO")))
    (is (search "part of Lisp itself" (start "COMMON-LISP" "CAR")))
    (is (search "part of Lisp itself" (start "AST-GRAPH/TESTS" "CAR")))
    (is (search "not loaded" (start "NO-SUCH-PACKAGE" "CAR")))
    (is (search "not defined" (start "AST-GRAPH/TESTS" "NO-SUCH-NAME")))))

(test tracing-in-the-window
  (let* ((app (app-at (outer))) (graph (ast-graph::visit-graph (first (app-visits app))))
         (tracing (ast-graph::make-tracing :label "run" :place 4005
                                           :report (pathname (nowhere "a"))
                                           :life (pathname (nowhere "b"))))
         (calls (loop for number from 40 downto 1
                      collect (list number 0 "main" :returned '("1" "(a b)") '("2") 0.002 nil))))
    (press app "t")
    (is (search "Select a function" (app-message app)))
    (ast-graph::select app (node graph "*count*"))
    (press app "t")
    (is (search "not a function" (app-message app)))
    (ast-graph::select app (node graph "run"))
    (press app "t")
    (is (search "Trace in" (ast-graph::minibuffer-prompt (app-minibuffer app))))
    (press app "C-g")
    (setf (ast-graph::app-tracing app) tracing (ast-graph::app-attached app) 4005)
    (ast-graph::show-calls app tracing (list :count 60 :calls calls))
    (is (string= "run 1 (a b)  => 2" (ast-graph::call-line tracing (first calls))))
    ;; New calls push down what someone has scrolled to.
    (ast-graph::scroll-calls tracing 5)
    (ast-graph::show-calls app tracing
                           (list :count 61 :calls (cons (cons 41 (rest (first calls))) calls)))
    (is (= 6 (ast-graph::tracing-first tracing)))
    (ast-graph::open-call app tracing (first calls) 10 10)
    (is (equal '("1: 1" "2: (a b)" "=> 2") (ast-graph::popup-lines (ast-graph::app-popup app))))
    ;; Another Lisp, or none, ends it.
    (ast-graph::attach app 4005)
    (is (eq tracing (ast-graph::app-tracing app)))
    (ast-graph::attach app :emacs)
    (is (null (ast-graph::app-tracing app)))
    (is-true (ast-graph::tracing-stop tracing))
    (is (not (ast-graph::valid-call-p '(1 0 "main" :returned (1) () 0.1 nil))))
    (is (not (ast-graph::valid-call-p '(1 0 "main" :returned ("1" . "2") () 0.1 nil))))))

(test what-an-expression-reaches
  (call-with-source
   (lambda (project)
     (let* ((result (ast-graph::run-job project '(:coverage "(outer -1)") :new #'identity))
            (coverage (ast-graph::match-coverage project (getf result :coverage) "It"))
            (graph (build-graph project '()))
            (reach (ast-graph::reach-of-nodes coverage graph)))
       (is (null (getf result :failure)))
       (flet ((reach (label) (gethash (node graph label) reach)))
         (is (< 0 (reach "outer") 1) "Only one branch ran")
         (is (eql 1 (reach "wrapped")))
         (is (eql 0 (reach "never")))
         (is (eql 1 (reach "size")))
         (is (eql 1 (reach "size symbol")))
         (is (eql 0 (reach "size string")))
         ;; It ran, but only when the file was loaded.
         (is (eq :unknown (reach "*value*"))))
       (let* ((app (app-at project)) (visit (first (app-visits app)))
              (marks (ast-graph::coverage-marks coverage visit)))
         (ast-graph::show-marks app visit marks)
         (is (search "It reached 4 of 6 functions" (ast-graph::marks-title marks)))
         (press app "C-n")
         (is (string= "never" (node-label (selected app))))
         (is (search "never reached" (app-message app)))
         (press app "C-n")
         (is (string= "size string" (node-label (selected app))))
         (press app "r")
         (is (null (ast-graph::visit-marks visit))))))
   "(progn (defun never () (list 1)))
(macrolet ((one () 1)) (defun wrapped () (list (one))))
(defgeneric size (x))
(defmethod size ((x symbol)) (list x))
(defmethod size ((x string)) (list x))
(defvar *value* (list 1))
(defun outer (x) (if (minusp x) (list (wrapped) (size 'a)) (never)))"))

(test what-a-test-suite-reaches
  ;; ALEXANDRIA has been compiled as usual, too. That one must not run instead.
  (let* ((project (load-project "alexandria"))
         (result (ast-graph::run-job project '(:coverage nil) :new #'identity))
         (coverage (ast-graph::match-coverage project (getf result :coverage) "Tests")))
    (is (null (getf result :failure)))
    (is (eql 1 (ast-graph::reached coverage (definition project "median"))))))

(test coverage-in-the-window
  (let* ((app (app-at (outer))))
    (press app "r")
    (is (search "is reached in" (ast-graph::minibuffer-prompt (app-minibuffer app))))
    (press app "C-g")
    (is (not (ast-graph::valid-coverage-p '(("a.lisp" ((1 . 2) 3 1))))))
    (is (not (ast-graph::valid-coverage-p '(("a.lisp" ((1) 1 3))))))
    (is (ast-graph::valid-coverage-p '(("a.lisp" ((1 2) 3 1)))))))

(test tests-that-never-start
  ;; Compiled for coverage, but the tests didn't compile. That is not a result.
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (files '(("a.lisp" ((0) 3 0) ((1) 2 1)))) (then nil)
         (run-apart #'ast-graph::run-apart))
    (is-true (ast-graph::never-ran-p (list :uncompiled t :coverage files)))
    (is-false (ast-graph::never-ran-p (list :coverage files)))
    (is-true (ast-graph::never-ran-p '(:coverage (("a.lisp" ((0) 3 0))))))
    (unwind-protect
         (progn
           (setf (fdefinition 'ast-graph::run-apart)
                 (lambda (app project work function)
                   (declare (ignore app project work))
                   (setf then function)))
           (ast-graph::find-reached app visit nil)
           (funcall then (list :failure "COMPILE-FILE-ERROR" :details "HELPER is there twice."
                               :uncompiled t :coverage files))
           (is (null (ast-graph::visit-marks visit)))
           (is (string= "The tests did not run: HELPER is there twice." (app-message app)))
           (is (search "The tests did not run" (ast-graph::popup-title (ast-graph::app-popup app))))
           (is (equal '("HELPER is there twice.")
                      (ast-graph::popup-lines (ast-graph::app-popup app))))
           (setf (ast-graph::app-popup app) nil)
           (ast-graph::find-reached app visit "(run)")
           (funcall then '(:failure "No such function" :coverage (("a.lisp" ((0) 3 0)))))
           (is (null (ast-graph::app-popup app)))
           (is (string= "It did not run: No such function" (app-message app))))
      (setf (fdefinition 'ast-graph::run-apart) run-apart))
    (is (search "before the error"
                (ast-graph::marks-title
                 (ast-graph::coverage-marks
                  (ast-graph::match-coverage (ast-graph::visit-project visit) '() "Tests" t)
                  visit))))))

(test what-the-lines-mean
  (let* ((app (app-at (outer))) (visit (first (app-visits app))))
    (flet ((labels-shown () (mapcar #'second (reduce #'append (ast-graph::line-legend app))))
           (at (label) (node (ast-graph::current-graph app) label)))
      (is (equal '("belongs to its file" "uses a dependency" "one uses the other")
                 (remove "the way you came" (labels-shown) :test #'string=)))
      ;; Each kind of line has a color of its own.
      (let ((colors (list ast-graph::*part-color* ast-graph::*boundary-color*
                          ast-graph::*uses-color* ast-graph::*used-by-color*
                          (ast-graph::kind-color :trail))))
        (is (loop for (a . more) on colors
                  always (every (lambda (b) (< 0.25 (reduce #'+ (mapcar (lambda (x y) (abs (- x y)))
                                                                        a b))))
                                more))))
      ;; At a definition, which way it goes
      (ast-graph::select app (at "run"))
      (is (member "what it uses" (labels-shown) :test #'string=))
      (is (not (member "one uses the other" (labels-shown) :test #'string=)))
      (ast-graph::select app (at "helper"))
      (is (member "what uses it" (labels-shown) :test #'string=))
      ;; Pieces of a definition are part of it.
      (ast-graph::select app (at "run"))
      (press app "+")
      (is (member "belongs to its file or form" (labels-shown) :test #'string=))
      ;; No line, nothing to say
      (setf (graph-edges (ast-graph::visit-graph visit))
            (remove :boundary (graph-edges (ast-graph::visit-graph visit))
                    :key #'ast-graph::edge-kind))
      (is (not (member "uses a dependency" (labels-shown) :test #'string=))))))

(test the-version-that-runs
  (let ((ast-graph::*version* nil))
    (is (string= "Cloud View" (ast-graph::window-title)))
    (uiop:with-temporary-file (:pathname place)
      (let ((directory (uiop:ensure-directory-pathname
                        (concatenate 'string (uiop:native-namestring place) "-repository"))))
        (flet ((git (&rest arguments)
                 (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                                          "-c" "user.name=T" "-c" "user.email=t@example.com"
                                          arguments)))
               (put (name text)
                 (with-open-file (out (merge-pathnames name directory)
                                      :direction :output :if-exists :supersede)
                   (write-string text out)))
               (version () (ast-graph::note-version "1.2.0" directory)))
          (unwind-protect
               (progn
                 (ensure-directories-exist (merge-pathnames "inner/" directory))
                 (is (string= "1.2.0" (version)) "No repository")
                 (git "init" "-q")
                 (is (string= "1.2.0" (version)) "No commit")
                 (put "a.lisp" "1")
                 (git "add" "a.lisp")
                 (git "commit" "-q" "-m" "First")
                 (is-true (cl-ppcre:scan "^1\\.2\\.0 [0-9a-f]{7,}$" (version)))
                 (is (string= (format nil "Cloud View ~A" ast-graph::*version*)
                              (ast-graph::window-title)))
                 (put "b.lisp" "a new file")
                 (is-false (find #\+ (version)))
                 (put "a.lisp" "22")
                 (is-true (cl-ppcre:scan "[0-9a-f]\\+$" (version)))
                 (is (string= "1.2.0" (ast-graph::note-version
                                       "1.2.0" (merge-pathnames "inner/" directory)))
                     "Someone else's repository"))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))))

(test the-tests-define-nothing-twice
  ;; SBCL warns about that, and ASDF then doesn't run the tests. Quicklisp doesn't mind.
  (let* ((text (ast-graph::file-text
                (asdf:system-relative-pathname "cloud-view" "tests/tests.lisp")))
         (names (loop for form in (ast-graph::read-forms text)
                     for (operator name) = (mapcar (lambda (child)
                                                     (subseq text (ast-graph::cst-start child)
                                                             (ast-graph::cst-end child)))
                                                   (ast-graph::cst-children form))
                     when (member operator '("defun" "defmacro" "test") :test #'equal)
                       collect name)))
    (is (< 100 (length names)))
    (is (null (loop for (name . more) on names
                    when (member name more :test #'equal) collect name)))))

(test saving-an-image
  (let ((app (app-at (outer))))
    (uiop:with-temporary-file (:pathname taken :type "png")
      (let ((free (concatenate 'string (uiop:native-namestring taken) "-2")))
        (press app "i")
        (is (string= "Save image as: " (ast-graph::minibuffer-prompt (app-minibuffer app))))
        (is (search "outer" (ast-graph::minibuffer-text (app-minibuffer app))))
        (press app "C-g")
        (signals error (ast-graph::image-file ""))
        (signals error (ast-graph::image-file (uiop:native-namestring taken)))
        (signals error (ast-graph::image-file (nowhere "a.png")))
        (let ((file (ast-graph::image-file free)))
          (is (string= "png" (pathname-type file)))
          (is (equalp #(4 5 6 1 2 3) (ast-graph::upside-down #(1 2 3 4 5 6) 1 2)))
          (unwind-protect
               (progn
                 (ast-graph::write-image file (make-array 18 :initial-element 7) 3 2)
                 (with-open-file (in file :element-type '(unsigned-byte 8))
                   (is (equal '(137 80 78 71) (loop repeat 4 collect (read-byte in)))))
                 (signals error (ast-graph::write-image file (make-array 18 :initial-element 7)
                                                        3 2)))
            (uiop:delete-file-if-exists file)))))))

(test popup-of-a-value
  (let* ((app (app-at (outer)))
         (graph (ast-graph::visit-graph (first (app-visits app))))
         (popup (ast-graph::make-popup :title "*count*" :x 10 :y 10 :box '(10 10 100 100))))
    ;; Only variables have one, and it needs a Lisp to look in.
    (ast-graph::show-variable app (node graph "run") 0 0)
    (is (search "not a variable" (app-message app)))
    (ast-graph::show-variable app (node graph "*count*") 0 0)
    (is (search "Read variables in" (ast-graph::minibuffer-prompt (app-minibuffer app))))
    (press app "C-g")
    (ast-graph::fill-popup popup '(:status :bound :declared "fixnum" :type "fixnum" :text "42")
                           (definition (outer) "*count*") 4005)
    (is (equal '("42") (ast-graph::popup-lines popup)))
    (is (equal '("Declared type: fixnum" "Type of value: fixnum" "Value in the Lisp on port 4005:")
               (ast-graph::popup-header popup)))
    (flet ((click (x y)
             (ast-graph::handle-button-down app 1 x y)
             (ast-graph::handle-button-up app 1 x y)))
      (setf (ast-graph::app-popup app) popup)
      (push (list 10 10 100 100 #'identity) (ast-graph::app-regions app))
      (click 50 50)
      (is (eq popup (ast-graph::app-popup app)))
      (click 500 500)
      (is (null (ast-graph::app-popup app))))
    (setf (ast-graph::app-popup app) popup)
    (press app "C-g")
    (is (null (ast-graph::app-popup app)))))

(test wrapping-long-lines
  (is (equal '("abc" "d" "" "ef") (ast-graph::wrap-lines (format nil "abcd~%~%ef~%") 3)))
  (is (equal '("abc") (ast-graph::wrap-lines "abc" 3))))

;;; Nothing that is read may run

(defvar cl-user::*sprung* nil "Set by the code in tests/fixtures/trap when it is run.")

(defun call-noting-evaluation (function)
  "Call FUNCTION. Returns the names of functions for running code that it called."
  (let ((called '())
        (names '(eval load compile-file asdf:load-asd asdf:find-system asdf:operate)))
    (unwind-protect
         (progn
           (dolist (name names)
             (let ((name name))
               (sb-int:encapsulate name 'cloud-view-test
                                   (lambda (original &rest arguments)
                                     (pushnew name called)
                                     (apply original arguments)))))
           (funcall function))
      (dolist (name names) (sb-int:unencapsulate name 'cloud-view-test)))
    called))

(test opening-a-project-runs-nothing
  (setf cl-user::*sprung* nil)
  (let* ((project nil) (features *features*)
         (extension (fixture "trap/trap-extension.asd")) ; asks ASDF, so do it before
         (directory (uiop:native-namestring (fixture "trap/")))
         (called (call-noting-evaluation
                  (lambda ()
                    (ast-graph::open-asd extension)
                    (setf project (load-project directory))
                    (let ((app (app-at project)))
                      (ast-graph::expand-node (ast-graph::current-graph app)
                                              (node (ast-graph::current-graph app) "user"))
                      (press app "C-s" "u" "s" "e" "r" "RET"))))))
    (is (null cl-user::*sprung*))
    (is (null called))
    (is (eq features *features*))
    (is (null (find-package :trap-system)))
    ;; What it could make out without running it.
    (is (string= "trap" (project-name project)))
    (dolist (name '("user" "computed" "featured" "more"))
      (is (definition project name)))
    (is (equal '("trap-extension")
               (mapcar #'dependency-name (project-dependencies project))))))

(test data-files-run-nothing
  (setf cl-user::*sprung* nil)
  (uiop:with-temporary-file (:pathname file :type "timings")
    (dolist (text '("(:cloud-view-timings 1 :work #.(setf cl-user::*sprung* :file))"
                    "#S(ast-graph::popup)" "(1 . #1=(2))" "(:profile-user"))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string text out))
      (signals error (ast-graph::read-result file))
      (signals error (ast-graph::read-saved-profile file))))
  (is (null cl-user::*sprung*)))

;;; Settings of a project

(defun call-with-project-copy (function)
  "Call FUNCTION with the directory of a small project that may be changed."
  (let ((directory (uiop:ensure-directory-pathname
                    (format nil "~Acloud-view-test-~36R" (uiop:native-namestring
                                                          (uiop:temporary-directory))
                            (random (expt 36 8) (make-random-state t))))))
    (unwind-protect
         (progn
           (ensure-directories-exist (uiop:subpathname directory ".git/"))
           (with-open-file (out (uiop:subpathname directory "small.lisp") :direction :output)
             (print '(defun small ()) out))
           (funcall function directory))
      (uiop:delete-directory-tree directory :validate t))))

(test account-of-a-project
  (call-with-project-copy
   (lambda (directory)
     (let ((project (load-project (uiop:native-namestring directory)))
           (settings (uiop:subpathname directory "CAST.sexp"))
           (ignored (uiop:subpathname directory ".gitignore")))
       (flet ((write-setting (text)
                (with-open-file (out settings :direction :output :if-exists :supersede)
                  (write-string text out)))
              (lines () (uiop:read-file-lines ignored)))
         (is (null (ast-graph::profile-user project)))
         (ast-graph::set-profile-user project nil) ; nothing to say, so no file
         (is (not (probe-file settings)))
         (with-open-file (out ignored :direction :output) (write-string "*.fasl" out))
         (ast-graph::set-profile-user project "nobody")
         (ast-graph::set-profile-user project "nobody")
         (is (string= "nobody" (ast-graph::profile-user project)))
         (is (equal '("*.fasl" "CAST.sexp") (lines)))
         (is (search "sudo -n -H -u nobody --"
                     (format nil "~{~A~^ ~}"
                             (ast-graph::new-lisp-command #p"r.lisp" #p"j.lisp" "nobody"))))
         (is (not (member "sudo" (ast-graph::new-lisp-command #p"r.lisp" #p"j.lisp" nil)
                          :test #'string=)))
         ;; Never the user's own account when the file is odd.
         (dolist (text '("(:profile-user \"root\")" "(:profile-user \"-u root\")"
                         "(:profile-user \"no-such-account-here\")" "(:profile-user \"#0\")"
                         "(:profile-user 0)" "(:profile-user (\"nobody\"))" "(:profile-user)"
                         "nobody" "(" "(:profile-user #.(setf cl-user::*sprung* :setting))"))
           (write-setting text)
           (signals error (ast-graph::profile-user project))
           (signals error (ast-graph::run-job project "1" :new #'identity)))
         (is (null cl-user::*sprung*)))))))

;;; Asking before code runs with the user's permissions

(defmacro noting-runs ((runs) &body body)
  "Run BODY with nothing started for real. RUNS has what would have been."
  `(let ((,runs '()) (functions '(ast-graph::profile-visit ast-graph::run-apart)) (originals '()))
     (unwind-protect
          (progn (setf originals (mapcar #'fdefinition functions))
                 (dolist (function functions)
                   (let ((function function))
                     (setf (fdefinition function)
                           (lambda (&rest arguments) (declare (ignore arguments))
                             (push function ,runs)))))
                 ,@body)
       (mapc (lambda (function original) (setf (fdefinition function) original))
             functions originals))))

(defun popup-text (app)
  (let ((popup (ast-graph::app-popup app)))
    (format nil "~A~%~{~A ~}" (ast-graph::popup-title popup)
            (append (ast-graph::popup-header popup) (ast-graph::popup-lines popup)))))

(defun prompt (app)
  (let ((mini (app-minibuffer app))) (and mini (ast-graph::minibuffer-prompt mini))))

(test asked-before-code-runs-as-the-user
  (with-data-home (home)
    (noting-runs (runs)
      (let* ((app (app-at (load-project (uiop:native-namestring (fixture "inner/inner.asd")))))
             (project (shown app)))
        ;; Each way to run code in a new Lisp asks, and RET doesn't run it.
        (dolist (keys '(("C-c" "p" "RET" "RET") ("r" "RET") ("C-c" "e")))
          (apply #'press app keys)
          (is (search "Run the code of inner" (prompt app)))
          (is (search "WITH YOUR PERMISSIONS" (popup-text app)))
          (is (search "depends on" (popup-text app)))
          (press app "C-g")
          (is (null (ast-graph::app-popup app)))
          (apply #'press app keys)
          (type-text app "don't")
          (press app "RET")
          (is (search "Nothing was run" (app-message app)))
          (apply #'press app keys)
          (type-text app "what?")
          (press app "RET")
          (is (null runs)))
        ;; Once is once.
        (press app "C-c" "p" "RET" "RET")
        (allow app)
        (is (equal '(ast-graph::profile-visit) runs))
        (press app "C-c" "p" "RET" "RET")
        (is (search "Run the code" (prompt app)))
        (is (= 1 (length runs)))
        (type-text app "I trust")
        (press app "RET")
        (is (= 2 (length runs)))
        (is (ast-graph::trusted-p project))
        (press app "C-c" "e")
        (is (= 3 (length runs)) "It doesn't ask any more")
        (press app "C-c" "u")
        (is (search "without a question" (popup-text app)))
        (type-text app "ask each")
        (press app "RET")
        (is (not (ast-graph::trusted-p project)))
        (press app "C-c" "e")
        (is (= 3 (length runs)))))))

(test asked-before-code-runs-in-a-running-lisp
  (with-data-home (home)
    (call-with-project-copy
     (lambda (directory)
       (noting-runs (runs)
         (let* ((app (app-at (load-project (uiop:native-namestring directory))))
                (visit (ast-graph::current-visit app)))
           (flet ((ask ()
                    (ast-graph::call-with-permission app visit 4005 :profile
                                                     (lambda () (push :there runs)))))
             (ask)
             (is (search "RUNNING ALREADY" (popup-text app)))
             (is (search "whoever started it" (popup-text app)))
             (press app "RET")
             (is (null runs) "The first choice is not to run it")
             ;; The account of the project has no say there, so its user must know.
             (ast-graph::set-profile-user (shown app) "nobody")
             (ask)
             (is (search "nobody, which is set for" (popup-text app)))
             (is (notany (lambda (match) (search "from now on" match))
                         (ast-graph::minibuffer-matches (app-minibuffer app))))
             (type-text app "this once")
             (press app "RET")
             (is (equal '(:there) runs))
             ;; In a new Lisp, that account runs it without a question.
             (ast-graph::call-with-permission app visit :new :profile
                                              (lambda () (push :new runs)))
             (is (equal '(:new :there) runs)))))))))

(test a-project-can-not-trust-itself
  (with-data-home (home)
    (call-with-project-copy
     (lambda (directory)
       (let ((project (load-project (uiop:native-namestring directory))))
         (with-open-file (out (uiop:subpathname directory "CAST.sexp") :direction :output)
           (format out "(:trusted (~S) :account (\"root\"))" (uiop:native-namestring directory)))
         (is (not (ast-graph::trusted-p project)))
         (is (string= "cloudview" (ast-graph::known-account)))
         ;; What can't be read is no permission.
         (ast-graph::set-trusted project t)
         (is (ast-graph::trusted-p project))
         (dolist (text '("(" "(:trusted t)" "(:trusted #.(error \"evaluated\"))" "5"))
           (with-open-file (out (ast-graph::permissions-file) :direction :output
                                                              :if-exists :supersede)
             (write-string text out))
           (is (not (ast-graph::trusted-p project)))))))))

(defun shell-accepts-p (commands)
  "Whether the shell can read COMMANDS, which are not run, and what is in the text they give
to another shell."
  (let* ((lines (uiop:split-string commands :separator '(#\Newline)))
         (script (format nil "~{~A~%~}" (rest (remove "CLOUD_VIEW" lines :test #'string=)))))
    (flet ((accepts-p (text)
             (with-input-from-string (in text)
               (zerop (nth-value 2 (uiop:run-program '("sh" "-n") :input in
                                                                  :ignore-error-status t))))))
      (and (string= "CLOUD_VIEW" (first (last (remove "" lines :test #'string=))))
           (accepts-p commands) (accepts-p script)))))

(test commands-for-another-account
  (call-with-project-copy
   (lambda (directory)
     (let* ((odd (uiop:ensure-directory-pathname
                  (sb-ext:parse-native-namestring
                   (format nil "~Ait's $(touch sprung) `x`; #" (uiop:native-namestring directory)))))
            (file (merge-pathnames "small.lisp" odd)))
       (ensure-directories-exist file)
       (with-open-file (out file :direction :output) (print '(defun small ()) out))
       (sb-posix:chmod (uiop:native-namestring file) #o644)
       (sb-posix:chmod (uiop:native-namestring odd) #o700)
       (let* ((project (load-project (uiop:native-namestring odd)))
              (setup (ast-graph::setup-commands project "cloudview"))
              (undo (ast-graph::undo-commands project "cloudview")))
         (is (shell-accepts-p setup))
         (is (shell-accepts-p undo))
         (is (search (format nil "ALL=(cloudview) NOPASSWD: ~A'" (ast-graph::lisp-program)) setup))
         ;; Names from the project are only names.
         (is (search "it'\\''s $(touch sprung) `x`; #/'" setup))
         ;; Only what is closed gets each file opened.
         (is (null (search "setfacl -R" setup)))
         (sb-posix:chmod (uiop:native-namestring file) #o600)
         (is (search "setfacl -R" (ast-graph::setup-commands project "cloudview")))))))
  (is (string= "/a/b-c.d/" (ast-graph::shell-quote "/a/b-c.d/")))
  (is (string= "'a b'" (ast-graph::shell-quote "a b")))
  (dolist (code '(10 13 27 0 #x9b #x202e))
    (signals error (ast-graph::shell-quote (format nil "a~Ab" (code-char code)))))
  (dolist (name '("root" "-x" "a b" "Cloud" "a.b" "" "a;b"))
    (signals error (ast-graph::check-new-account name)))
  (signals error (ast-graph::check-new-account (ast-graph::user-name)))
  (is (string= "no-such-account" (ast-graph::check-new-account "no-such-account")))
  (is (search "no account called" (ast-graph::account-problem (outer) "no-such-account")))
  (is (equal '("/" "/a/" "/a/b/") (ast-graph::parents "/a/b/c")))
  (is (equal '("/" "/a/") (ast-graph::parents "/a/b/"))))

(test checking-another-account
  ;; Here the check runs without sudo, as whoever runs the tests.
  (let ((project (outer)) (command #'ast-graph::account-command)
        (files #'ast-graph::needed-files))
    (is (equal '("sudo" "-n" "-H" "-u" "nobody" "--")
               (subseq (funcall command "nobody" "1") 0 6)))
    (unwind-protect
         (progn
           (setf (fdefinition 'ast-graph::account-command)
                 (lambda (account text) (nthcdr 6 (funcall command account text))))
           (is (null (ast-graph::account-problem project "nobody")))
           (setf (fdefinition 'ast-graph::needed-files)
                 (lambda (project)
                   (append (funcall files project)
                           (loop for number below 9
                                 collect (nowhere (format nil "a rather long name ~D" number))))))
           (let ((problem (ast-graph::account-problem project "nobody")))
             (is (search "nobody can't read" problem))
             (is (search "long name 0, and 8 more files" problem)))
           (setf (fdefinition 'ast-graph::account-command)
                 (lambda (account text) (declare (ignore account text))
                   (list "sh" "-c" "echo sudo: a password is required >&2; exit 1")))
           (is (search "sudo doesn't let you" (ast-graph::account-problem project "nobody"))))
      (setf (fdefinition 'ast-graph::account-command) command
            (fdefinition 'ast-graph::needed-files) files))))

(test the-home-directory-is-not-opened
  (call-with-project-copy
   (lambda (directory)
     (let ((project (load-project (uiop:native-namestring directory)))
           (original #'ast-graph::home-path))
       (unwind-protect
            (progn
              (setf (fdefinition 'ast-graph::home-path)
                    (lambda () (ast-graph::real-path directory)))
              (signals error (ast-graph::needed-places project)))
         (setf (fdefinition 'ast-graph::home-path) original))))))

(test setting-up-an-account-in-the-window
  (with-data-home (home)
    (noting-runs (runs)
      (let ((app (app-at (load-project (uiop:native-namestring (fixture "inner/inner.asd")))))
            (copied nil) (original #'ast-graph::copy-text))
        (unwind-protect
             (progn
               (setf (fdefinition 'ast-graph::copy-text) (lambda (text) (setf copied text)))
               (press app "C-c" "u")
               (type-text app "another")
               (press app "RET")
               (is (search "Name for the other account" (prompt app)))
               (press app "C-a" "C-k")
               (type-text app "no-such-account")
               (press app "RET")
               (is (search "HOW TO SET UP THE ACCOUNT NO-SUCH-ACCOUNT" (popup-text app)))
               (press app "RET")
               (is (search "account=no-such-account" copied))
               (is (search "COPIED" (popup-text app)))
               (press app "RET")        ; checks it now
               (is (wait-until app (lambda () (app-minibuffer app))))
               (is (search "NOT READY" (popup-text app)))
               (is (search "There is no account called no-such-account" (popup-text app)))
               (type-text app "undo")
               (press app "RET")
               (is (search "userdel" copied))
               (is (null (ast-graph::profile-user (shown app))))
               (is (null runs)))
          (setf (fdefinition 'ast-graph::copy-text) original))))))

;;; Opening projects

(defun wait-until (app test)
  "Run what other threads hand to the viewer until TEST is true, for some seconds."
  (loop repeat 200
        do (ast-graph::run-results app)
        until (funcall test)
        do (sleep 0.05)
        finally (return (funcall test))))

(test opened-projects-are-kept
  (call-with-project-copy
   (lambda (directory)
     (let* ((path (uiop:native-namestring directory)) (file (uiop:subpathname directory "small.lisp"))
            ;; From a part of it, or that would be closed
            (app (app-at (load-project (uiop:native-namestring file)))) (reads 0))
       (flet ((date (seconds) ; before now, or it might count as changed
                (let ((time (- (+ (get-universal-time) seconds)
                               (encode-universal-time 0 0 0 1 1 1970 0))))
                  (sb-posix:utimes (uiop:native-namestring file) time time)))
              (open-it ()
                (ast-graph::visit-designator app path)
                (is (wait-until app (lambda () (null (ast-graph::app-loading app)))))
                (visit-project (first (app-visits app)))))
         (sb-int:encapsulate 'ast-graph::scan-file 'cloud-view-test
                             (lambda (original &rest arguments)
                               (incf reads)
                               (apply original arguments)))
         (unwind-protect
              (let ((project (progn (date -60) (open-it))) (places '()))
                (is (= 1 reads))
                (setf places (map 'list #'node-x (graph-nodes (ast-graph::current-graph app))))
                (press app "M-,")
                (is (eq project (open-it)))
                (is (= 1 reads))
                (is (equal places (map 'list #'node-x
                                       (graph-nodes (ast-graph::current-graph app)))))
                (is (= 2 (length (app-visits app))))
                ;; A changed file is read again, and so is any with g.
                (press app "M-,")
                (date 5)
                (is (not (eq project (open-it))))
                (is (= 2 reads))
                (press app "g")
                (is (wait-until app (lambda () (null (ast-graph::app-loading app)))))
                (is (= 3 reads)))
           (sb-int:unencapsulate 'ast-graph::scan-file 'cloud-view-test)))))))

(test progress-of-loading
  (let ((seen '()))
    (let ((ast-graph::*report-progress* (lambda (done stage) (push (cons done stage) seen))))
      (ast-graph::settle (build-graph (outer) '())))
    (let ((numbers (mapcar #'car (reverse seen))))
      (is (zerop (first numbers)))
      (is (< 0.9 (car (last numbers)) 1.01))
      (is (apply #'<= numbers)))
    (is (= 4 (length (remove-duplicates (cons "Finding what uses what" (mapcar #'cdr seen))
                                        :test #'string=)))))
  ;; C-g makes the thread stop at the next report.
  (let ((app (make-app)) (steps 0))
    (ast-graph::load-in-background
     app "endless"
     (lambda () (loop (incf steps) (ast-graph::note-progress :read 1 2) (sleep 0.01)))
     #'identity)
    (is (wait-until app (lambda () (plusp steps))))
    (is (< 0.2 (ast-graph::loading-done (ast-graph::app-loading app)) 0.4))
    (press app "C-g")
    (is (null (ast-graph::app-loading app)))
    (sleep 0.2)
    (let ((before steps))
      (sleep 0.1)
      (is (= before steps)))))

(test nodes-that-look-alike-keep-their-places
  (call-with-project-copy
   (lambda (directory)
     (with-open-file (out (uiop:subpathname directory "two.lisp") :direction :output)
       (write-string "(in-package :a) (defun f ()) (in-package :b) (defun f ())" out))
     (let* ((project (load-project (uiop:native-namestring directory)))
            (from (build-graph project '())) (to (build-graph project '())))
       (is (= 2 (count "two.lisp" (graph-nodes from) :key #'node-label :test #'string=)))
       (ast-graph::copy-layout from to)
       (is (equal (map 'list #'node-x (graph-nodes from))
                  (map 'list #'node-x (graph-nodes to))))))))

;;; What ASDF says in another Lisp

(defun shown (app) (visit-project (first (app-visits app))))

(test doubts-about-a-system
  (flet ((doubts (path) (ast-graph::project-doubts
                         (load-project (uiop:native-namestring (fixture path))))))
    (setf (gethash "trap" ast-graph::*facts*) nil)
    (let ((doubts (doubts "trap/")))
      (dolist (part '("it runs (setf ...)" "trap computes its components"
                      "trap loads an extension of ASDF"))
        (is (member part doubts :test #'string=))))
    (is (null (doubts "inner/")))
    (is (null (doubts "outer/")))))

(defun allow (app)
  "Answer the question before a run with yes, for this once."
  (is (search "Run the code of" (ast-graph::minibuffer-prompt (app-minibuffer app))))
  (type-text app "this once")
  (press app "RET"))

(test checking-in-a-separate-lisp
  (setf cl-user::*sprung* nil)
  (remhash "trap" ast-graph::*facts*)
  (ast-graph::open-asd (fixture "trap/trap-extension.asd"))
  (let ((app (app-at (load-project (uiop:native-namestring (fixture "trap/"))))))
    (is (definition (shown app) "featured"))
    (is (ast-graph::doubt-text app))
    (press app "C-c" "e")
    (is (null (ast-graph::app-checking app)) "It asks first")
    (allow app)
    (is (ast-graph::app-checking app))
    (is (loop repeat 60
              thereis (wait-until app (lambda () (or (ast-graph::project-checked (shown app))
                                                     (null (ast-graph::app-checking app)))))))
    (is (wait-until app (lambda () (ast-graph::project-checked (shown app)))))
    (is (null (ast-graph::doubt-text app)))
    (is (search "checked in a separate Lisp" (app-message app)))
    ;; The file that is there only on Tuesdays, so to speak, is gone, and the viewer
    ;; itself has still run nothing.
    (is (null (definition (shown app) "surprise")))
    (is (definition (shown app) "computed"))
    (is (search "left out (surprise.lisp" (ast-graph::project-changes (shown app))))
    (is (null cl-user::*sprung*))))

(test answers-of-another-lisp-are-only-data
  (let* ((asd (uiop:native-namestring (fixture "inner/inner.asd")))
         (project (load-project asd))
         (files (mapcar #'uiop:native-namestring (ast-graph::project-files project))))
    (unwind-protect
         (progn
           (dolist (answer (list nil 7 "x" '(:systems 5) '(:features (1) :systems ())
                                 '(:features () :systems ((:name "inner")))
                                 `(:features () :systems ((:name "inner" :asd ,(nowhere "a.asd")
                                                           :files () :dependencies ())))
                                 `(:features () :systems ((:name "inner" :asd ,asd :files (1)
                                                           :dependencies ())))
                                 `(:features () :systems ((:name "inner" :asd ,asd . 5)))))
             (ast-graph::note-facts answer "a test")
             (is (null (ast-graph::system-facts (ast-graph::find-system "inner")))))
           (ast-graph::note-facts
            `(:features ("SBCL") :systems ((:name "inner" :asd ,asd :files ,files
                                            :dependencies ("extra"))))
            "a test")
           (let ((project (load-project asd)))
             (is (string= "a test" (ast-graph::project-checked project)))
             (is (search "needs extra" (ast-graph::project-changes project)))))
      (remhash "inner" ast-graph::*facts*))))

(test timings-stay-when-the-view-is-corrected
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (graph (ast-graph::visit-graph visit))
         (package (ast-graph::definition-package (definition (shown app) "run"))))
    (setf (ast-graph::visit-profile visit) (ast-graph::make-profile))
    (ast-graph::add-samples (ast-graph::visit-profile visit) 1.0
                            (list (list 10 (list package "HELPER") (list package "RUN"))))
    (ast-graph::update-counts app visit)
    (setf (ast-graph::app-popup app) (ast-graph::make-popup))
    (flet ((share (name)
             (gethash (node (ast-graph::visit-graph visit) name)
                      (ast-graph::profile-nodes (ast-graph::visit-profile visit)) 0)))
      (is (= 1 (share "helper")))
      (let ((new (outer)))
        (ast-graph::replace-content app visit new (build-graph new '())))
      (is (not (eq graph (ast-graph::visit-graph visit))))
      (is (ast-graph::app-popup app)) ; the value that the user asked for
      (is (= 1 (share "helper"))))))

;;; Showing only a part

(test a-circle-around-a-definition
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (graph (ast-graph::visit-graph visit)) (count (length (graph-nodes graph)))
         (helper (node graph "helper")))
    (dotimes (i 20) (step-physics graph))
    (let ((places (map 'list #'ast-graph::node-position (graph-nodes graph))))
      (press app "f")
      (is (search "Select a definition" (app-message app)))
      (ast-graph::select app helper)
      (press app "f")
      (is (equal '("*count*" "helper" "run") (shown-labels app)))
      ;; What else run uses is not on the way from or to helper.
      (press app "w")
      (is (search "Nothing else" (app-message app)))
      (is (equal '("*count*" "helper" "run") (shown-labels app)))
      (press app "n")
      (is (search "smallest" (app-message app)))
      (dotimes (i 20) (step-physics (ast-graph::current-graph app)))
      (press app "+")
      (is (> (length (shown-labels app)) 3))
      ;; Another selection moves the circle.
      (ast-graph::select app (node graph "run"))
      (press app "f")
      (is (equal '("helper" "inner" "run") (shown-labels app)))
      (press app "w")
      (is (equal '("*count*" "helper" "inner" "run") (shown-labels app)))
      (press app "f")
      (is (null (ast-graph::visit-circle visit)))
      (is (= count (length (graph-nodes graph))))
      (is (equal places (map 'list #'ast-graph::node-position (graph-nodes graph)))))))

(test a-circle-survives-reading-again
  (let* ((app (app-at (outer))) (visit (first (app-visits app))))
    (ast-graph::select app (node (ast-graph::visit-graph visit) "run"))
    (press app "f")
    (press app "g")
    (is (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
    (is (equal '("helper" "inner" "run") (shown-labels app)))
    (is (eq (selected app) (node (ast-graph::current-graph app) "run")))
    (press app "f")
    (is (> (length (shown-labels app)) 3))))

;;; Source in a popup

(defun parts (source)
  "What DEFINITION-PARTS says about the first definition in SOURCE."
  (uiop:with-temporary-file (:pathname file :stream out :type "lisp")
    (write-string source out)
    (finish-output out)
    (let ((project (load-project (uiop:native-namestring file))))
      (ast-graph::definition-parts (first (project-definitions project))
                                   (ast-graph::file-text file)))))

(test parts-of-a-definition
  (flet ((is-parts (expected source) (is (equal expected (parts source)))))
    (is-parts '(:arguments "(a &optional (b 1))" :documentation "Doc.")
              (format nil "(defun f (a ; first~%  &optional (b 1))~%  \"Doc.\" (list a b))"))
    (is-parts '(:arguments "()") "(defun f () \"only a value\")")
    (is-parts '(:arguments "((x t) y)" :documentation "D") "(defmethod m :before ((x t) y) \"D\" x)")
    (is-parts '(:arguments "(x)" :documentation "G") "(defgeneric g (x) (:documentation \"G\"))")
    (is-parts '(:parents "(a b)" :documentation "C")
              "(defclass c (a b) ((s :documentation \"slot\")) (:documentation \"C\"))")
    (is-parts '() "(defclass c () ())")
    (is-parts '(:documentation "S") "(defstruct (s (:include r)) \"S\" a b)")
    (is-parts '(:value "(list 1)" :documentation "V") "(defvar *v* (list 1) \"V\")")
    (is-parts '(:value "nil") "(defvar *v* nil)")))

(test preview
  (let ((app (app-at (outer))))
    (press app "v")
    (is (search "Select a definition" (app-message app)))
    (ast-graph::select app (node (ast-graph::current-graph app) "helper"))
    (press app "v")
    (let ((popup (ast-graph::app-popup app)))
      (is (equal '("defun in outer, main.lisp:5" "Arguments: (x)") (ast-graph::popup-header popup)))
      (is (equal '("(defun helper (x)" "  (incf *count* x))") (ast-graph::popup-lines popup))))
    (press app "C-n")
    (is (equal "run" (ast-graph::popup-title (ast-graph::app-popup app))))
    (press app "C-f") ; a cube has no source
    (is (null (ast-graph::app-popup app)))
    (press app "C-p" "v" "v")
    (is (null (ast-graph::app-popup app)))))

(test preview-of-a-changed-file
  (uiop:with-temporary-file (:pathname file :type "lisp")
    (flet ((fill-file (text)
             (with-open-file (out file :direction :output :if-exists :supersede)
               (write-string text out))))
      (fill-file "(defun one () 1)")
      (let* ((app (app-at (load-project (uiop:native-namestring file)))))
        (fill-file (format nil ";; new~%(defun one () 1)"))
        (press app "C-n" "v")
        (is (search "has changed" (second (ast-graph::popup-header (ast-graph::app-popup app)))))
        (is (null (ast-graph::popup-lines (ast-graph::app-popup app))))))))

(test path-between-definitions
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (graph (ast-graph::visit-graph visit)))
    (flet ((marked () (let ((marks (ast-graph::visit-marks visit)))
                        (and marks (mapcar #'node-label (ast-graph::marks-order marks))))))
      (press app "p")
      (is (search "Select the definition" (app-message app)))
      (ast-graph::select app (node graph "run"))
      (press app "p" "c" "o" "u" "n" "t" "RET")
      (is (equal '("run" "helper" "*count*") (marked)))
      (is (search "run -> helper -> *count*" (app-message app)))
      (press app "C-n")
      (is (string= "helper" (node-label (selected app))))
      (press app "C-p" "p")
      (is (null (marked)))
      ;; Clicking the other end, and a path that only goes the other way.
      (ast-graph::select app (node graph "*count*"))
      (press app "p")
      (ast-graph::pick-node app (node graph "run"))
      (is (equal '("run" "helper" "*count*") (marked)))
      (is (search "Only the other way" (app-message app)))
      ;; To a cube, out of a circle that doesn't have it.
      (press app "p")
      (ast-graph::select app (node graph "helper"))
      (press app "f" "p")
      (ast-graph::pick-node app (node graph "inner"))
      (is (null (marked)))
      (is (search "Neither" (app-message app)))
      (ast-graph::select app (node graph "run"))
      (press app "p")
      (ast-graph::pick-node app (node graph "inner"))
      (is (equal '("run" "inner") (marked)))
      (is (null (ast-graph::visit-circle visit)))
      ;; The path is still there after reading again.
      (press app "g")
      (is (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
      (setf visit (first (app-visits app)))
      (is (equal '("run" "inner") (marked)))
      (is (eq (node (ast-graph::visit-graph visit) "run")
              (first (ast-graph::marks-order (ast-graph::visit-marks visit))))))))

(defun call-with-source (function &rest forms)
  "Call FUNCTION with the project in a file with the source FORMS, which are strings."
  (uiop:with-temporary-file (:pathname file :stream out :type "lisp")
    (format out "~{~A~%~}" forms)
    (finish-output out)
    (funcall function (load-project (uiop:native-namestring file)))))

(defun project-of (&rest forms)
  (apply #'call-with-source #'identity forms))

(defun edges-of (graph kind)
  "The edges of KIND in GRAPH as pairs of labels."
  (loop for edge across (graph-edges graph)
        when (eq kind (edge-kind edge))
          collect (list (node-label (edge-from edge)) (node-label (edge-to edge)))))

(test methods-hang-from-their-generic-function
  (call-with-source
   (lambda (project)
     (let ((graph (build-graph project '())))
       (is (equal '(("area" "area square") ("area" "area box")
                    ("print-object" "print-object square t")
                    ("print-object" "print-object box t"))
                  (edges-of graph :method)))
       ;; Only a method that calls the function again uses it.
       (is (equal '("area box" "print-object square t" "total")
                  (sort (mapcar #'first (edges-of graph :semantic)) #'string<)))
       (is (not (member "describe-object" (map 'list #'node-label (graph-nodes graph))
                        :test #'string=)))
       (is (equal '("total" "area" "area box")
                  (mapcar #'node-label
                          (ast-graph::marks-order
                           (ast-graph::path-marks (make-visit :project project :graph graph)
                                                  (node graph "total")
                                                  (node graph "area box"))))))))
   "(defmethod area ((s square)) (side s))"
   "(defgeneric area (shape))"
   "(defmethod area ((s box)) (* 6 (area (face s))))"
   "(defmethod print-object ((s square) stream) (area s))"
   "(defmethod print-object ((s box) stream) s)"
   "(defmethod describe-object ((s box) stream) s)"
   "(defun total (shapes) (reduce #'+ shapes :key #'area))"))

(test local-names-are-not-uses
  (let ((project (project-of
                  "(defun start ())" "(defclass box () ())" "(defvar *x*)"
                  "(defun a (start) start)" "(defun b (&key (start 0) end) (list start end))"
                  "(defun c () (let ((start 1)) start))" "(defun d () (loop for start in x collect start))"
                  "(defun e () (flet ((start () 1)) (start)))"
                  "(defmethod f ((start box)) start)" "(defun g (box) box)"
                  "(defun h () (let ((*x* 1)) (start)))" "(defun i (start) (list start #'start))"
                  "(defun j (box) (make-instance 'box :in box))" "(defun k () (mapcar 'start x))"
                  "(defun l (&optional (y (start))) y)" "(defun m (x) (loop for y in (start) collect y))"
                  "(defun n () (dolist (start x) (print start)))" "(defun o () (my-macro start))"
                  "(defmacro p (x) `(let ,(start) (let ((,(start) 1)) ,x)))")))
    (is (equal '(("f" "box") ("h" "*x*" "start") ("i" "start") ("j" "box") ("k" "start")
                 ("l" "start") ("m" "start") ("o" "start") ("p" "start"))
               (loop for definition in (project-definitions project)
                     when (definition-local-uses definition)
                       collect (cons (subseq (definition-label definition) 0 1)
                                     (sort (mapcar #'definition-label (definition-local-uses definition))
                                           #'string<)))))))

;;; Requests from Emacs

(test requests-are-data
  (flet ((request (line) (handler-case (multiple-value-list (ast-graph::parse-request line))
                           (error () :refused))))
    (is (equal (list 12 "run" (nowhere "c.lisp"))
               (request (format nil "12~Arun~A~A" #\Tab #\Tab (nowhere "c.lisp")))))
    (is (equal '(1 nil "/c") (request (format nil "1~A~A/c" #\Tab #\Tab))))
    (dolist (line (list "" "(quit)" (format nil "x~Aa~A/c" #\Tab #\Tab)
                        (format nil "1~Aa~Ac.lisp" #\Tab #\Tab)
                        (format nil "1~Aa~A/c~Ad" #\Tab #\Tab #\Tab)
                        (format nil "1~Aa~A/c~A" #\Tab #\Tab (code-char 0))
                        (format nil "1234567890~Aa~A/c" #\Tab #\Tab)))
      (is (eq :refused (request line))))))

(defun ask-viewer (app path text)
  "Send TEXT to the viewer APP, run its event loop until it answers, and return that."
  (let* ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)) (answer nil))
    (sb-bsd-sockets:socket-connect socket path)
    (unwind-protect
         (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t :timeout 5
                                                                 :external-format :utf-8)))
           (write-string text stream)
           (finish-output stream)
           (bt:make-thread (lambda () (setf answer (read-line stream nil ""))))
           (wait-until app (lambda () answer))
           answer)
      (sb-bsd-sockets:socket-close socket))))

(test emacs-shows-a-definition
  (uiop:with-temporary-file (:pathname temporary)
    (let* ((directory (uiop:ensure-directory-pathname
                       (format nil "~A-viewer" (uiop:native-namestring temporary))))
           (app (app-at (load-project "inner")))
           (listener (ast-graph::start-listener app directory))
           (path (ast-graph::listener-path listener))
           (main (uiop:native-namestring (fixture "outer/main.lisp"))))
      (flet ((ask (line name &optional (file main))
               (ask-viewer app path (format nil "~A~A~A~A~A~%" line #\Tab name #\Tab file))))
        (unwind-protect
             (progn
               (is (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path)))))
               (is (= #o700 (logand #o777 (sb-posix:stat-mode (sb-posix:stat directory)))))
               ;; The project of the file opens, from its .asd file if there is one.
               (ask 6 "helper")
               (is (wait-until app (lambda () (selected app))))
               (is (string= "helper" (node-label (selected app))))
               (is (= 2 (length (app-visits app))))
               ;; The name counts more than the line, which edits may have moved.
               (is (string= "Cloud View shows run" (ask 6 "run")))
               (is (string= "Cloud View shows run" (ask 10 "")))
               ;; Back to a project on the trail, and out of a circle.
               (press app "f")
               (is (string= "Cloud View shows broken-syntax" (ask 1 "BROKEN-syntax")))
               (is (null (ast-graph::visit-circle (first (app-visits app)))))
               (is (search "no file" (ask 1 "x" (nowhere "a.lisp"))))
               (is (string= "That is not a request" (ask-viewer app path (format nil "(quit)~%"))))
               (is (search "too long" (ask 1 (make-string 9000 :initial-element #\a)))))
          (ast-graph::stop-listener listener)
          (is (null (probe-file path)))
          (uiop:delete-directory-tree directory :validate t))))))

;;; Other programs that drive the viewer

(defun call-with-control (app function)
  "Call FUNCTION with a function that sends a request to APP and returns the lines of the answer."
  (uiop:with-temporary-file (:pathname temporary)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A-control" (uiop:native-namestring temporary)))))
      (ast-graph::start-control app directory)
      (let ((path (ast-graph::listener-path (ast-graph::app-control app))))
        (unwind-protect
             (funcall function
                      (lambda (command &optional (argument ""))
                        (ask-control app path (format nil "~A~C~A~%" command #\Tab argument)))
                      path)
          (ast-graph::stop-control app)
          (uiop:delete-directory-tree directory :validate t))))))

(defun ask-control (app path text)
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)) (answer nil))
    (sb-bsd-sockets:socket-connect socket path)
    (unwind-protect
         (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t)))
           (write-string text stream)
           (finish-output stream)
           (bt:make-thread (lambda ()
                             (setf answer (loop for line = (read-line stream nil)
                                                while line collect line))))
           (wait-until app (lambda () answer))
           answer)
      (sb-bsd-sockets:socket-close socket))))

(defun says-p (text answer) (some (lambda (line) (search text line)) answer))

(test other-programs-see-the-viewer
  (let ((app (app-at (outer))))
    (is (null (ast-graph::app-control app)) "It is off unless the user turns it on")
    (call-with-control
     app
     (lambda (ask path)
       (is (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat path)))))
       (is (equal '("ok" "Project: outer") (subseq (funcall ask "status") 0 2)))
       (is (says-p "function  helper  main.lisp:5" (funcall ask "list" "help")))
       (is (= 2 (length (funcall ask "list" "help"))))
       (is (string= "error" (first (funcall ask "source"))))
       (is (says-p "Selected: function  helper" (funcall ask "select" "helper")))
       (is (string= "helper" (node-label (selected app))))
       (is (equal '("(defun helper (x)" "  (incf *count* x))") (cddr (funcall ask "source"))))
       (is (says-p "(defun run" (funcall ask "source" "run")))
       (is (says-p "(in-package" (funcall ask "source" "file main")))
       (is (says-p "*count*" (funcall ask "lines")))
       (is (string= "error" (first (funcall ask "source" "inner"))))))
    (is (null (ast-graph::app-control app)))))

(test other-programs-drive-the-viewer
  (let ((app (app-at (outer))))
    (call-with-control
     app
     (lambda (ask path)
       (declare (ignore path))
       (flet ((ok (&rest request) (is (string= "ok" (first (apply ask request))) "~A" request))
              (refused (&rest request)
                (is (string= "error" (first (apply ask request))) "~A" request)))
         (ok "level" "files")
         (is (= 2 (ast-graph::visit-level (first (app-visits app)))))
         (ok "level" "definitions")
         (ok "zoom-on" "broken syntax")
         (is (string= "broken-syntax" (node-label (ast-graph::app-focus app))))
         (ok "focus" "function run")
         (is (string= "run" (node-label (ast-graph::app-focus app))))
         (ok "focus")
         (refused "focus" "nowhere-to-be-found")
         (ok "pan" "right")
         (is (null (ast-graph::app-focus app)))
         (ast-graph::finish-gliding app)
         (is (near (* -0.25 (ast-graph::app-width app)) (first (ast-graph::app-pan app))))
         (ok "pan" "up 10%")
         (ok "pan" "right 3 times")
         (ok "pan" "left 5% 2 times")
         (ast-graph::finish-gliding app)
         (is (near (* 0.1 (ast-graph::app-height app)) (second (ast-graph::app-pan app))))
         (is (near (* -0.9 (ast-graph::app-width app)) (first (ast-graph::app-pan app))))
         (ok "rotate" "clockwise 90 degrees")
         (ok "rotate" "counterclockwise 30")
         (ast-graph::finish-gliding app)
         (is (= 60 (ast-graph::app-roll app)))
         (loop for (command words across tilt)
                 in '(("rotate" "90" 90 0) ("rotate" "" 15 0) ("rotate" "-90 degrees" -90 0)
                      ("rotate" "minus 90" -90 0) ("rotate" "negative 90" -90 0) ("rotate" "−90" -90 0)
                      ("rotate" "–90" -90 0) ("rotate" "left -90" 90 0) ("rotate" "left 30" -30 0)
                      ("rotate" "20 degrees 3 times" 60 0) ("rotate" "3 times" 45 0)
                      ("rotate" "polar 90" 0 -90) ("rotate" "polar down 90" 0 90)
                      ("rotate" "polar" 0 -15) ("rotate" "polar -90" 0 90) ("rotate" "polar 2 times" 0 -30)
                      ("turn" "up 30" 0 -30) ("turn" "right" 15 0) ("turn" "down 10 2x" 0 20))
               do (setf (ast-graph::app-rot-y app) 0.0 (ast-graph::app-rot-x app) 20.0)
                  (ok command words)
                  (ast-graph::finish-gliding app)
                  (is (= across (ast-graph::app-rot-y app)) "~A ~A" command words)
                  (is (= (+ 20 tilt) (ast-graph::app-rot-x app)) "~A ~A" command words))
         (dolist (words '("0" "361" "-361" "- 90" "--90" "1.5" "sideways" "polar left 90" "right 90 0 times"
                          "right -3 times" "90 2.5 times"))
           (refused "rotate" words)
           (is (null (ast-graph::app-turning app)) "~A" words))
         (dolist (words '("" "3 times" "right -20" "right 0 times" "right 2.5 times" "right -3 times"))
           (refused "pan" words)
           (is (null (ast-graph::app-panning app)) "~A" words))
         (ok "magnify")
         (is (plusp (ast-graph::app-zoom-left app)))
         (ok "magnify" "3 times")
         (refused "magnify" "-1")
         (ok "magnify-on" "helper")
         (is (string= "helper" (node-label (ast-graph::app-focus app))))
         (ok "zoom-in")
         (is (plusp (ast-graph::app-zoom-left app)))
         (ok "zoom-in" "3")
         (ok "zoom-out" "2 times")
         (ok "zoom" "3 times")
         (ok "zoom" "150")
         (dolist (times '("0" "-1" "1.5" "three" "50%" "0 times"))
           (refused "zoom-in" times)
           (refused "zoom-out" times))
         (refused "zoom" "0 times")
         (refused "zoom" "1.5 times")
         (ok "enter" "file main")
         (is (says-p "inside" (funcall ask "status")))
         (ok "out")
         (ok "open" "inner")
         (is (= 2 (length (app-visits app))))
         (ok "back")
         (refused "pan" "sideways")
         (refused "rotate" "clockwise #.(quit)")
         (refused "zoom" "1e9")
         (refused "select" "nowhere-to-be-found")
         (refused "edit" "inner")
         ;; Nothing else can be asked for: no keys, no commands by name, no Lisp.
         (dolist (name '("quit" "quit-viewer" "execute-command" "HELP" "(quit)" "" "key" "eval"))
           (refused name "x"))
         (refused "status" "x"))))))

(test other-programs-cannot-answer-the-viewer
  (let ((app (app-at (outer))) (asked '()))
    (call-with-control
     app
     (lambda (ask path)
       (declare (ignore path))
       (dolist (request '("profile" "test" "coverage" "check"))
         (is (says-p "WAITING FOR THE USER" (funcall ask request)) "~A" request)
         (is (app-minibuffer app))
         ;; Whatever drives the viewer can look, but not answer.
         (is (string= "ok" (first (funcall ask "status"))))
         (is (says-p "waits for an answer" (funcall ask "select" "run")))
         (is (says-p "waits for an answer" (funcall ask request)))
         (is (app-minibuffer app))
         (is (null (ast-graph::app-job app)))
         (is (null (ast-graph::app-checking app)))
         (push (ast-graph::popup-lines (ast-graph::app-popup app)) asked)
         (press app "C-g"))
       (is (every (lambda (lines) (says-p "Another program asks" lines)) asked))))
    ;; That the user trusts the project doesn't count for what other programs start.
    (with-data-home (home)
      (let ((called 0) (visit (first (app-visits app))))
          (ast-graph::set-trusted (ast-graph::visit-project visit) t)
          (flet ((start () (ast-graph::call-with-permission app visit :new :profile
                                                          (lambda () (incf called)))))
            (start)
            (is (= 1 called))
            (let ((ast-graph::*driven* t)) (start))
            (is (= 1 called))
            (is (app-minibuffer app))
            (is (null (find "trust" (ast-graph::minibuffer-matches (app-minibuffer app))
                            :test (lambda (word choice) (search word choice))))))))))

(test names-as-they-are-said
  (let* ((visit (first (app-visits (app-at (outer))))))
    (flet ((named (text &optional (kind (constantly t)))
             (mapcar #'node-label (ast-graph::nodes-named visit text kind))))
      (is (equal '("broken-syntax") (named "broken syntax")))
      (is (equal '("*count*") (named "count")))
      (is (equal '("main.lisp") (named "main")))
      (is (equal '("main.lisp") (named "main dot lisp")))
      (is (equal '("helper") (named "main.lisp:5")))
      (is (null (named "no such thing"))))
    (let ((app (app-at (outer))))
      (flet ((find-it (text) (ast-graph::node-kind (ast-graph::find-named app text))))
        (is (eq :package (find-it "package outer")))
        (is (eq :function (find-it "function run")))
        (is (eq :variable (find-it "parameter count")))
        (signals error (find-it "outer"))))))

(test phrases-that-are-spoken
  (flet ((means (text command &optional (argument ""))
           (is (equal (list command argument) (multiple-value-list (ast-graph::understand text)))
               "~A" text)))
    (means "Pan right." "pan" "right")
    (means "Please pan up by 20 percent" "pan" "up 20")
    (means " Rotate clockwise 30 degrees." "rotate" "clockwise 30")
    (means "Rotate counterclockwise forty-five degrees" "rotate" "counterclockwise 45")
    (means "rotate counter-clockwise a hundred and twenty degrees" "rotate" "counterclockwise 120")
    (means "Rotate 15° clockwise" "rotate" "clockwise 15")
    ;; Without a side it goes to the right, or up with polar.
    (loop for (text argument)
            in '(("Rotate 90 degrees." "right 90") ("rotate" "right") ("Rotate it." "right")
                 ("Rotate ninety degrees to the left" "left 90") ("Rotate left 90 degrees" "left 90")
                 ("Rotate to the right by 30" "right 30") ("Rotate 90-degree" "right 90")
                 ("turn left" "left") ("Turn 90 degrees" "right 90") ("Spin it up 30 degrees" "up 30")
                 ("Rotate polar 90 degrees." "up 90") ("Polar rotate ninety degrees." "up 90")
                 ("Rotate polar down 30 degrees" "down 30") ("Rotate polar 30 degrees up" "up 30")
                 ("rotate polar" "up") ("Rotate 30 degrees polar" "up 30")
                 ;; Below zero, however that is written
                 ("Rotate minus 90 degrees." "right -90") ("Rotate negative ninety degrees." "right -90")
                 ("Rotate -90 degrees" "right -90") ("Rotate −90 degrees" "right -90")
                 ("Rotate − 90 degrees" "right -90") ("Rotate –90 degrees" "right -90")
                 ("Rotate -90°" "right -90") ("Rotate minus forty-five degrees" "right -45")
                 ("Rotate left minus 90 degrees" "left -90") ("Rotate polar minus 90 degrees" "up -90")
                 ("Rotate clockwise minus 30 degrees" "clockwise -30")
                 ;; A dash with a space after it, or a long one, is a pause.
                 ("Rotate - 90 degrees" "right 90") ("Rotate – 90 degrees" "right 90")
                 ("Rotate — 90 degrees" "right 90") ("Rotate—90 degrees" "right 90")
                 ("Rotate left - 90 degrees" "left 90")
                 ("Rotate three times" "right 3 times") ("Rotate polar twice" "up 2 times")
                 ("Rotate 90 degrees 3 times." "right 90 3 times")
                 ("Rotate left 90 degrees twice" "left 90 2 times")
                 ;; Refused later, with the reason
                 ("Rotate -3 times" "right -3 times") ("Rotate minus three times" "right minus three times"))
          do (means text "rotate" argument))
    (loop for (text argument)
            in '(("Pan right three times" "right 3 times") ("Pan right 3 times." "right 3 times")
                 ("Pan left twice" "left 2 times") ("Pan up once" "up 1 times")
                 ;; As Parakeet writes them
                 ("Pan left ones." "left 1 times") ("Pair up three times." "up 3 times") ("Pan right 3x" "right 3 times")
                 ("Pan right to times" "right 2 times") ("Pan right for times" "right 4 times")
                 ("Pan to the right three more times" "right 3 times") ("Pan right 20" "right 20")
                 ("Pan right 20%" "right 20") ("Move the view to the left" "left")
                 ("Pan right minus 20" "right -20") ("Pan right 2.5 times" "right 2.5 times")
                 ("Pan right -2 times" "right -2 times") ("Pan right a few times" "right a few times"))
          do (means text "pan" argument))
    (loop for (text command argument)
            in '(("Magnify." "zoom-in" "") ("Magnify 3 times" "zoom-in" "3 times")
                 ("magnify twice" "zoom-in" "2 times") ("Magnify ones." "zoom-in" "1 times")
                 ("Magnify on ones" "zoom-on" "ones") ("Magnify a bit more" "zoom-in" "")
                 ("Magnify zero times" "zoom-in" "0 times") ("Magnify this" "zoom-on" "")
                 ("Magnify records dot lisp" "zoom-on" "records dot lisp")
                 ("Magnify on records dot lisp" "zoom-on" "records dot lisp")
                 ("Magnify in on path reset" "zoom-on" "path reset") ("Magnify in place" "zoom-on" "in place")
                 ;; As Parakeet writes it
                 ("MagnifyRecords.list." "zoom-on" "records.list")
                 ("Magnify on magnify rows" "zoom-on" "magnify rows"))
          do (means text command argument))
    (means "Zoom." "zoom")
    (means "Zoom in" "zoom-in")
    (means "Zoom out, please." "zoom-out")
    (means "Zoom in on path reset." "zoom-on" "path reset")
    (means "Zoom on the function path-reset" "zoom-on" "function path-reset")
    ;; The small word before a name can be missing.
    (means "zoom in records dot lisp" "zoom-on" "records dot lisp")
    (means "Zoom in records.lisp." "zoom-on" "records.lisp")
    (means "Zoom records.list" "zoom-on" "records.list")
    (loop for (text name) in '(("Focus records dot lisp" "records dot lisp") ("Focus records" "records")
                               ("Focus on path reset." "path reset") ("Focus in on run" "run")
                               ("Focus in run" "run") ("Focus the function run" "function run")
                               ("Center helper" "helper") ("Center on the file main" "file main")
                               ("Focus index" "index") ("Focus on in place" "in place")
                               ("Center on window" "window") ("Focus on view" "view"))
          do (means text "focus" name))
    (dolist (text '("Focus." "focus on this" "focus it" "focus the selection" "focus on that"
                    "center this" "center on it" "focus in on this"))
      (means text "focus"))
    (dolist (text '("center" "center the view" "center it" "recenter" "center window"))
      (means text "fit"))
    (means "Zoom in the function run" "zoom-on" "function run")
    (means "Zoom outer" "zoom-on" "outer")
    (means "Zoom index" "zoom-on" "index")
    (means "Zoom in on on click" "zoom-on" "on click")
    (means "Zoom on in place" "zoom-on" "in place")
    (means "Zoom on more" "zoom-on" "more")
    (means "Zoom in more rows" "zoom-on" "more rows")
    (dolist (text '("zoom in on this" "zoom on it" "zoom this"))
      (means text "zoom-on"))
    (dolist (text '("zoom in more" "zoom in a bit" "zoom in closer" "zoom in a little more"
                    "zoom in some more" "zoom in again" "zoom back in" "closer"))
      (means text "zoom-in"))
    (dolist (text '("zoom out more" "zoom out a little" "zoom back out" "zoom out further"
                    "zoom back" "zoom back out a bit" "smaller"))
      (means text "zoom-out"))
    (means "zoom a bit" "zoom")
    (loop for (text times) in '(("three times" 3) ("3 times." 3) ("one time" 1) ("once" 1) ("twice" 2)
                                ("3x" 3) ("3 x" 3) ("three x" 3) ("twenty-five times" 25)
                                ("a hundred times" 100) ("1,000 times" 1000) ("a thousand times" 1000)
                                ("123456789 times" 123456789) ("three more times" 3)
                                ("one more time" 1) ("once more" 1) ("by 3 times" 3) ("for 3 times" 3)
                                ;; Two and four, as they may be written
                                ("to times" 2) ("too times" 2) ("for times" 4)
                                ;; Refused later, with the reason
                                ("zero times" 0) ("2.5 times" "2.5") ("minus two times" "minus two")
                                ("-3 times" "-3") ("two and a half times" "two and a half")
                                ("a few times" "a few"))
          do (loop for (words command) in '(("Zoom in" "zoom-in") ("Zoom out" "zoom-out")
                                            ("Zoom" "zoom") ("Zoom back in" "zoom-in")
                                            ("Zoom back" "zoom-out"))
                   do (means (format nil "~A ~A" words text) command (format nil "~A times" times))))
    (means "Zoom into times." "zoom-in" "2 times")
    ;; These are names.
    (means "Zoom in on three times" "zoom-on" "three times")
    (means "Zoom in on times" "zoom-on" "times")
    (means "Zoom in compile times" "zoom-on" "compile times")
    (means "Zoom in times" "zoom-on" "times")
    (means "Zoom in a time" "zoom-on" "time")
    (means "Zoom in to x" "zoom-on" "x")
    (means "Zoom index" "zoom-on" "index")
    (means "Zoom in once only" "zoom-on" "once only")
    (means "Open records dot lisp" "edit" "records dot lisp")
    (means "Open up main.list" "edit" "main.list")
    (means "Profile file main" "profile" "file main")
    (means "Where's path reset?" "select" "path reset")
    (means "Go in to records" "enter" "records")
    (means "Go in records" "enter" "records")
    (means "Look in the file records" "enter" "file records")
    (means "Go in" "enter")
    (means "Go to the top level" "top")
    (means "Edit file 'main.lisp'." "edit" "file main.lisp")
    (means "Open the file main" "edit" "file main")
    (means "Open project outer" "open" "outer")
    (means "Open the project school tracker." "open" "school tracker")
    (dolist (text '("Open project." "open a project" "open another project" "open up my project"))
      (means text "open"))
    (means "Get me a memory and CPU profile on file main." "profile" "file main")
    (means "Get me a CPU profile" "profile")
    (means "Run test packages" "test")
    (means "Run the tests" "test")
    (means "Test suite" "test"))
  (dolist (text '("" "So what do you want for lunch?" "[BLANK_AUDIO]" "(wind blowing)" "Thank you for the coffee." "close the door"
                  "pan right a lot" "run it as me, this once" "yes" "quit"
                  ;; The name is missing.
                  "zoom in on" "zoom in on the" "zoom to" "focus on" "focus in" "focus in on the" "center on" "profile on" "go in to"
                  "zoom out records" "zoom by 20 percent" "zoom in 20 percent"
                  "magnify on" "magnify on the" "magnify out" "magnify 20 percent" "magnifying glass"
                  ;; Everyday talk
                  "turn it" "spin" "turn right here" "turn up the volume" "turn off the light" "polar bear" "pair up"
                  "pan" "pan three times" "rotate the picture" "rotate polar left 30 degrees"
                  ;; This hyphen could be a minus or not.
                  "rotate-90 degrees"
                  ;; This is what one says to try a microphone.
                  "test" "tests" "the test"
                  ;; Only all that is said counts.
                  "I would zoom in on helper" "let's go back"
                  ;; This could be a project or a file.
                  "open records"))
    (is (null (ast-graph::understand text)) "~A" text))
  (is (eql 25 (ast-graph::spoken-number "twenty five")))
  (is (null (ast-graph::spoken-number "five twenty")))
  (is (eql 3 (ast-graph::understand-choice "Number three." 5)))
  (is (eql 2 (ast-graph::understand-choice "Two" 2)))
  (is (null (ast-graph::understand-choice "Number three." 2)))
  (is (eq :none (ast-graph::understand-choice "Cancel." 2))))

(defun sound (seconds level)
  (let ((state (sb-ext:seed-random-state 1)))
    (loop repeat (round (* 16000 seconds) 480)
          collect (let ((frame (make-array 480 :element-type '(signed-byte 16))))
                    (map-into frame (lambda () (- (random (* 2 level) state) level)))))))

(test where-someone-speaks
  (let ((ear (ast-graph::make-ear)) (found '()))
    (dolist (frame (append (sound 2 60) (sound 0.8 5000) (sound 0.3 60) (sound 0.5 5000) (sound 2 60)
                           ;; A click, a long noise, and speech once more
                           (sound 0.07 9000) (sound 2 60) (sound 15 4000) (sound 5 60)
                           (sound 0.6 6000) (sound 2 60)))
      (let ((samples (ast-graph::hear ear frame)))
        (when samples (push (/ (length samples) 16000.0) found))))
    (is (= 2 (length found)))
    ;; A short pause inside is no end, and a bit of what was around it is kept.
    (is (< 2.0 (second found) 2.8))
    (is (< 1.0 (first found) 1.8))))

(test spoken-commands
  (let* ((app (app-at (outer))) (visit (first (app-visits app)))
         (voice (ast-graph::make-voice :mode :commands)))
    (flet ((hears (text) (ast-graph::obey app voice text))
           (selection () (and (selected app) (node-label (selected app)))))
      (hears "Zoom in on broken syntax.")
      (is (string= "broken-syntax" (selection)))
      (hears "What shall we have for lunch?")
      ;; This was hardly meant as a command.
      (is (equal "Heard: What shall we have for lunch?"
                 (ast-graph::voice-notice app voice)))
      (hears "Zoom out of the helper.")
      (is (equal "Not a command: Zoom out of the helper."
                 (ast-graph::voice-notice app voice)))
      (hears "Zoom in on something quite different.")
      (is (search "There is nothing called something quite different"
                  (ast-graph::voice-notice app voice)))
      (hears "Zoom broken syntax.")
      (is (equal "Heard: Zoom broken syntax." (ast-graph::voice-notice app voice)))
      ;; The project and its package have the same name.
      (hears "Zoom in on outer.")
      (is (app-minibuffer app))
      (is (string= "broken-syntax" (selection)))
      (hears "Zoom in.")
      (is (app-minibuffer app))
      (hears "Two.")
      (is (null (app-minibuffer app)))
      (is (string= "outer" (selection)))
      ;; Not quite the name, so it asks.
      (hears "Zoom in on halper.")
      (is (app-minibuffer app))
      (hears "One")
      (is (string= "helper" (selection)))
      ;; What the viewer asks itself can't be answered by voice, whatever is said.
      (hears "Run the tests.")
      (let ((mini (app-minibuffer app)))
        (is (says-p "by voice" (ast-graph::popup-lines (ast-graph::app-popup app))))
        (dolist (text '("Two" "Run it as me, this once" "Cancel" "Yes" "One"))
          (hears text)
          (is (eq mini (app-minibuffer app)) "~A" text)))
      (is (null (ast-graph::app-checking app)))
      (press app "C-g")
      (is (eq visit (first (app-visits app)))))))

;;; Projects to open by name

(defmacro with-replaced ((name function) &body body)
  "Run BODY while NAME does what FUNCTION does."
  (let ((before (gensym)))
    `(let ((,before (fdefinition ',name)))
       (unwind-protect
            (progn (setf (fdefinition ',name) ,function) ,@body)
         (setf (fdefinition ',name) ,before)))))

(defvar *evaluated* nil "What the reading of an .asd file or of ASDF's configuration evaluated.")

(defun write-project (directory path)
  "Write PATH.asd below DIRECTORY, with a source file, and with what would tell if it were evaluated."
  (let* ((file (uiop:subpathname directory (concatenate 'string path ".asd")))
         (name (pathname-name file)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output)
      (format out "(setf ast-graph/tests::*evaluated* t)~%#.(setf ast-graph/tests::*evaluated* t)~%~
                   (asdf:defsystem ~S :components ((:file ~S)))~%" name name))
    (with-open-file (out (make-pathname :type "lisp" :defaults file) :direction :output)
      (format out "(defun main-of-~A ())~%" name))
    file))

(defun call-with-registries (function)
  "Call FUNCTION with a directory that Quicklisp takes for its local projects. ASDF finds others in
a tree and in its central registry, and there is one downloaded library."
  (call-with-project-copy
   (lambda (directory)
     (let* ((places (ast-graph::quicklisp-function :ql :*local-project-directories*))
            (directories (symbol-value places)) (central asdf:*central-registry*)
            (local (uiop:subpathname directory "local/"))
            (library (write-project directory "software/down-lib-1.0/down-lib")))
       (dolist (path '("local/school-tracker/school-tracker" "local/school-tracker/school-tracker-tests"
                       "local/Odd Place/src/other-name" "tree/deep/in/reg-lib" "central/old-way"
                       "tree/copy/school-tracker"))
         (write-project directory path))
       (setf *evaluated* nil)
       (unwind-protect
            (with-replaced (ast-graph::downloaded-systems (lambda () `(("down-lib" ,library))))
              (setf (symbol-value places) (list local)
                    asdf:*central-registry* (list (uiop:subpathname directory "central/")
                                                  '(progn (setf *evaluated* t) nil))
                    ast-graph::*projects* :unknown)
              (asdf:initialize-source-registry
               `(:source-registry (:tree ,(uiop:subpathname directory "tree/"))
                                  :ignore-inherited-configuration))
              (funcall function local))
         (setf (symbol-value places) directories asdf:*central-registry* central)
         (asdf:clear-source-registry)
         (asdf:initialize-source-registry nil)
         ;; One that still looks sees what is usual then.
         (bt:with-lock-held (ast-graph::*projects-lock*)
           (setf ast-graph::*projects* :unknown)
           (clrhash ast-graph::*known-asds*)))))))

(defun project-names ()
  "What was found, without what tests opened from paths, and what every SBCL has."
  (loop for project in (ast-graph::known-projects)
        for name = (ast-graph::found-name project)
        unless (or (equal "opened from a path" (ast-graph::found-origin project))
                   (uiop:string-prefix-p "sb-" name) (string= "sbcl" name))
          collect name))

(test projects-that-can-be-opened
  (call-with-registries
   (lambda (local)
     (is (equal '() (project-names)) "Nobody has looked yet")
     (ast-graph::scan-projects)
     (is (equal '("other-name" "school-tracker" "school-tracker-tests" "down-lib" "old-way" "reg-lib")
                (project-names)))
     (is (null (uiop:directory-files local)) "Nothing is written there")
     (is (equal '("local project" "downloaded library" "found by ASDF")
                (mapcar (lambda (name) (cdr (assoc name (ast-graph::project-choices) :test #'equal)))
                        '("school-tracker" "down-lib" "reg-lib"))))
     (dolist (name (project-names))
       (is (= 1 (length (ast-graph::system-files (ast-graph::find-system name)))) "~A" name))
     (is (null *evaluated*))
     (let ((before ast-graph::*projects*))
       (ast-graph::scan-projects)
       (is (eq before ast-graph::*projects*)))
     (flet ((called (text) (mapcar #'ast-graph::found-name (ast-graph::projects-called text))))
       (is (equal '("school-tracker") (called "school tracker")))
       (is (equal '("school-tracker") (called "School-Tracker dot asd")))
       (is (equal '("school-tracker-tests") (called "school tracker tests")))
       (is (equal '("other-name") (called "odd place")) "The directory")
       (is (null (called "school"))))
     (is (equal '("school-tracker" "school-tracker-tests") (ast-graph::project-candidates "school t")))
     (is (equal '("other-name") (ast-graph::project-candidates "odd")))
     ;; The user's own ones are the first that Parakeet knows, also if there is no room for more.
     (let* ((ast-graph::*most-names* 5) (count (length ast-graph::*command-words*))
            (words (nthcdr count (ast-graph::words-for-speech
                                  (first (app-visits (app-at (outer))))))))
       (is (equal '("other name" "odd place" "school tracker") (subseq words 0 3)))
       (is (= 5 (length words)))))))

(test projects-opened-by-voice
  (call-with-registries
   (lambda (local)
     (let* ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
       (flet ((hears (text) (ast-graph::take-text app voice text))
              (opened-p (name) (wait-until app (lambda () (string= name (current-name app)))))
              (trouble () (wait-until app (lambda () (ast-graph::voice-trouble voice)))))
         ;; To find the fixtures, ASDF itself has evaluated its central registry.
         (setf *evaluated* nil)
         ;; It looks first if it has not yet.
         (hears "Open project school tracker.")
         (is-true (opened-p "school-tracker"))
         (is (= 1 (length (app-visits app))) "The other has nothing to do with it")
         (is (search "Closed outer" (app-message app)))
         (is (null (ast-graph::voice-trouble voice)))
         (flet ((complete (text) (ast-graph::complete-p app voice text)))
           (is-true (complete "Open project reg lib."))
           (dolist (text '("Open project." "Open project school tracker." "Open project odd place."
                           "Open project school."))
             (is (not (complete text)) "~A" text)))
         ;; Not quite the name
         (hears "Open project rec lib.")
         (is-true (wait-until app (lambda () (app-minibuffer app))))
         (is (string= "school-tracker" (current-name app)))
         (hears "One.")
         (is-true (opened-p "reg-lib"))
         (is (= 1 (length (app-visits app))))
         (hears "Open project odd place.")
         (is-true (opened-p "other-name"))
         ;; What isn't there is said in red. As soon as it is there, it can be opened.
         (hears "Open project brand new thing.")
         (is (search "There is no project called brand new thing" (trouble)))
         (is (null (app-minibuffer app)))
         (write-project local "school-tracker/inside/brand-new-thing")
         (hears "Open project brand new thing.")
         (is-true (opened-p "brand-new-thing"))
         ;; Something that was opened from a path has a name, too.
         (hears "Open project outer.")
         (is-true (opened-p "outer"))
         ;; Without a name, the keyboard says which.
         (hears "Open project.")
         (is (string= "Open project: " (ast-graph::minibuffer-prompt (app-minibuffer app))))
         (is (null (set-difference '("other-name" "school-tracker")
                                   (subseq (ast-graph::minibuffer-matches (app-minibuffer app)) 0 5)
                                   :test #'string=)))
         (write-project local "later/later-one")
         (press app "C-g" "C-x" "C-f" "l" "a" "t" "e" "r" "SPC" "o")
         (is (wait-until app (lambda ()
                               (equal '("later-one")
                                      (ast-graph::minibuffer-matches (app-minibuffer app))))))
         (press app "RET")
         (is-true (opened-p "later-one"))
         (is (null *evaluated*)))))))

(test projects-opened-by-other-programs
  (call-with-registries
   (lambda (local)
     (let ((app (app-at (outer))))
       (call-with-control
        app
        (lambda (ask path)
          (declare (ignore path))
          (setf *evaluated* nil)
          (is (says-p "Project: school-tracker" (funcall ask "open" "school tracker")))
          (is (says-p "Project: other-name" (funcall ask "open" "odd place")))
          (is (says-p "No project, package or file called brand new thing"
                      (funcall ask "open" "brand new thing")))
          (write-project local "brand-new-thing/brand-new-thing")
          (is (says-p "Project: brand-new-thing" (funcall ask "open" "brand new thing")))
          (write-project local "odd place/one-more")
          (ast-graph::scan-projects)
          (is (says-p "2 projects are called ODD place" (funcall ask "open" "ODD place")))
          (is (null *evaluated*))))))))

;;; Closing what an opened project has nothing to do with

(defun call-with-relatives (function)
  "Call FUNCTION with a directory of systems: cv-top needs cv-mid, that needs a part of cv-low, which
cv-side needs too, and cv-alone needs nothing."
  (call-with-empty-data
   (lambda ()
     (call-with-systems
      function
      '("cv-top.asd" "(defsystem \"cv-top\" :depends-on (\"cv-mid\") :components ((:file \"top\")))")
      '("cv-mid.asd" "(defsystem \"cv-mid\" :depends-on (\"cv-low/part\") :components ((:file \"mid\")))")
      '("cv-low.asd" "(defsystem \"cv-low\" :components ((:file \"low\")))"
        "(defsystem \"cv-low/part\" :components ((:file \"part\")))")
      '("cv-side.asd" "(defsystem \"cv-side\" :depends-on (\"cv-low\") :components ((:file \"side\")))")
      '("side.lisp" "(defun side-one () 1)")
      '("cv-alone.asd" "(defsystem \"cv-alone\" :components ((:file \"alone\")))")
      '("top.lisp" "(defun top-one () 1)") '("mid.lisp" "(defun mid-one () 1)")
      '("low.lisp" "(defun low-one () 1)") '("part.lisp" "(defun part-one () 1)")
      '("alone.lisp" "(defun alone-one () 1)")))))

(defun open-and-wait (app name)
  (ast-graph::visit-designator app name)
  (is-true (wait-until app (lambda () (null (ast-graph::app-loading app))))))

(defun trail (app)
  (mapcar (lambda (visit) (project-name (visit-project visit))) (app-visits app)))

(defun layout-of (name) (probe-file (ast-graph::layout-file name)))

(test related-projects-keep-the-trail
  (call-with-relatives
   (lambda (directory)
     (let ((app (app-at (load-project "cv-top"))))
       (open-and-wait app "cv-low")     ; through others
       (is (equal '("cv-low" "cv-top") (trail app)))
       (open-and-wait app "cv-mid")     ; which needs the one on screen
       (is (equal '("cv-mid" "cv-low" "cv-top") (trail app)))
       (open-and-wait app "cv-top")
       (is (equal '("cv-top") (trail app)))
       (is (= 2 (length (ast-graph::app-forward app))) "Those ahead stay too")
       ;; A file of a project
       (open-and-wait app (uiop:native-namestring (merge-pathnames "top.lisp" directory)))
       (is (= 2 (length (app-visits app))))
       (is (null (layout-of "cv-top")) "Nothing was closed")
       (is (null (ast-graph::app-closed app)))))))

(defun open-cube-and-wait (app name)
  "Click the cube of the dependency NAME."
  (ast-graph::open-cube app (find name (graph-nodes (ast-graph::current-graph app))
                                  :key (lambda (node)
                                         (and (eq :dependency (node-kind node)) (node-label node)))
                                  :test #'equal))
  (is-true (wait-until app (lambda () (equal name (current-name app))))))

(test a-shared-library-keeps-nothing-open
  (call-with-relatives
   (lambda (directory)
     (declare (ignore directory))
     (flet ((after (expected &rest steps)
              ;; Each step is a project to open by name, or (NAME) for its cube.
              (let ((app (app-at (load-project (first steps)))))
                (dolist (step (rest steps))
                  (if (consp step)
                      (open-cube-and-wait app (first step))
                      (open-and-wait app step)))
                (is (equal expected (trail app)) "~S" steps)
                app)))
       ;; Cubes always keep the trail, also from one dependency to the next, and so does going back.
       (let ((app (after '("cv-low/part" "cv-mid" "cv-top") "cv-top" '("cv-mid") '("cv-low/part"))))
         (press app "M-," "M-,")
         (is (equal '("cv-top") (trail app)))
         (press app "C-x" "<right>")
         (is (equal '("cv-mid" "cv-top") (trail app))))
       ;; Both use the library, however it was opened.
       (let ((app (after '("cv-side") "cv-top" '("cv-mid") '("cv-low/part") "cv-side")))
         (is (search "Closed cv-low/part, cv-mid, cv-top" (app-message app))))
       (after '("cv-side") "cv-top" "cv-low" "cv-side")
       (after '("cv-side") "cv-low" "cv-top" "cv-side")
       ;; Without another project the library is what the user looks at.
       (after '("cv-side" "cv-low") "cv-low" "cv-side")
       ;; What one of them needs, or what needs one of them
       (after '("cv-low" "cv-mid" "cv-top") "cv-top" "cv-mid" "cv-low")
       (after '("cv-top" "cv-low" "cv-low/part" "cv-mid") "cv-mid" '("cv-low/part") "cv-low" "cv-top"))
     ;; It asks here too.
     (let ((app (app-at (load-project "cv-top"))))
       (setf (ast-graph::visit-coverage (first (app-visits app))) (ast-graph::make-coverage))
       (open-and-wait app "cv-low")
       (ast-graph::visit-designator app "cv-side")
       (is-true (wait-until app (lambda () (app-minibuffer app))))
       (is (equal '("cv-low" "cv-top") (trail app)))
       ;; Reading it again doesn't change what the user has opened by name.
       (press app "C-g" "g")
       (is-true (wait-until app (lambda () (null (ast-graph::app-loading app)))))
       (is-true (ast-graph::visit-named (first (app-visits app))))))))

(test the-source-of-sbcl-goes-with-everything
  (call-with-relatives
   (lambda (directory)
     (declare (ignore directory))
     (flet ((goes-p (name &rest trail)
              (ast-graph::goes-with-trail-p
               (project name) (mapcar (lambda (name) (make-visit :project (project name))) trail))))
       (is-true (goes-p "sbcl" "cv-top"))
       (is-true (goes-p "cv-top" "sbcl"))
       (is-true (goes-p "cv-low" "sbcl" "cv-top"))
       (is-true (goes-p "cv-alone"))
       (is (not (goes-p "cv-alone" "cv-top")))
       (is (not (goes-p "cv-alone" "sbcl" "cv-top")) "It doesn't keep others together")))))

(defun project (name)
  "The project NAME, or something that stands for the source of SBCL."
  (if (string= name "sbcl")
      (ast-graph::make-project :name "sbcl" :designator "sbcl" :live-p t)
      (load-project name)))

(test an-unrelated-project-closes-the-first
  (call-with-relatives
   (lambda (directory)
     (declare (ignore directory))
     (let ((app (app-at (load-project "cv-low"))))
       (open-and-wait app "cv-mid")
       (open-and-wait app "cv-top")
       (press app "M-,")
       (setf (ast-graph::app-attached app) 4005
             (gethash "cv-top" (ast-graph::app-use-index app)) :names
             (gethash "cv-top" (ast-graph::app-search-index app)) :entries
             (gethash "alexandria" (ast-graph::app-search-index app)) :entries)
       (open-and-wait app "cv-alone")
       (is (equal '("cv-alone") (trail app)))
       (is (search "Closed cv-mid, cv-low" (app-message app)))
       (is (null (app-minibuffer app)) "There was nothing to ask")
       (is (null (ast-graph::app-forward app)))
       (is (null (find :trail (graph-nodes (ast-graph::current-graph app)) :key #'node-kind)))
       (press app "M-,")
       (is (equal '("cv-alone") (trail app)))
       (press app "C-x" "<right>")
       (is (equal '("cv-alone") (trail app)))
       ;; What was read of them is gone, but their layouts are kept.
       (is (equal '("cv-alone")
                  (loop for name being the hash-keys of (ast-graph::app-opened app) collect name)))
       (is (= 0 (hash-table-count (ast-graph::app-use-index app))))
       (is (equal '("alexandria")
                  (loop for name being the hash-keys of (ast-graph::app-search-index app)
                        collect name))
           "That is on the list to search")
       (is (null (ast-graph::app-attached app)))
       (dolist (name '("cv-low" "cv-mid" "cv-top")) (is-true (layout-of name) "~A" name))
       ;; They can still be searched, and named by voice.
       (is (null (set-exclusive-or '("cv-alone" "cv-low" "cv-mid" "cv-top")
                                   (ast-graph::projects-to-search app) :test #'string=)))
       (is-true (ast-graph::projects-heard app "cv top"))
       ;; The same project again is no other one.
       (let ((visit (first (app-visits app))))
         (open-and-wait app "cv-alone")
         (is (eq visit (first (app-visits app)))))
       (open-and-wait app "cv-top")
       (is (equal '("cv-top") (trail app)))))))

(test a-project-that-does-not-open-closes-nothing
  (call-with-relatives
   (lambda (directory)
     (declare (ignore directory))
     (let* ((app (app-at (load-project "cv-top"))) (visit (first (app-visits app))))
       (setf (ast-graph::app-attached app) 4005)
       (open-and-wait app "cv-not-there")
       (is (search "cv-not-there" (app-message app)))
       (is (eq visit (first (app-visits app))))
       (is (eql 4005 (ast-graph::app-attached app)))
       (ast-graph::visit-designator app "cv-alone")
       (press app "C-g")
       (is (null (wait-until-later app (lambda () (not (eq visit (first (app-visits app)))))))
           "Nor does one that was cancelled")))))

(defun wait-until-later (app test)
  "Like WAIT-UNTIL, for what should not happen."
  (loop repeat 20
        do (ast-graph::run-results app)
        when (funcall test) return t
        do (sleep 0.05)))

(test every-way-to-open-closes-what-is-unrelated
  (call-with-relatives
   (lambda (directory)
     (let ((alone (uiop:native-namestring (merge-pathnames "alone.lisp" directory))))
       (flet ((closes (what function)
                (let ((app (app-at (load-project "cv-top"))))
                  (funcall function app)
                  (is-true (wait-until app (lambda () (equal '("cv-alone") (trail app)))) "~A" what))))
         (closes "The list" (lambda (app)
                              (press app "C-x" "C-f")
                              (type-text app "cv-alone")
                              (press app "RET")))
         (closes "The voice" (lambda (app)
                               (ast-graph::take-text app (ast-graph::make-voice :mode :commands)
                                                     "Open project cv alone.")))
         (closes "Another program" (lambda (app)
                                     (ast-graph::drive app (ast-graph::parse-control
                                                            (format nil "open~Ccv-alone" #\Tab))
                                                       "cv-alone")))
         (closes "Emacs" (lambda (app) (ast-graph::show-place app alone 1 "alone-one" #'identity)))
         (closes "A bookmark" (lambda (app)
                                (ast-graph::jump-to-bookmark
                                 app (ast-graph::make-bookmark
                                      :designator "cv-alone" :project "cv-alone" :kind :function
                                      :label "alone-one" :package "COMMON-LISP-USER" :file alone
                                      :line 1 :note "" :date ""))))
         (closes "A definition that was found"
                 (lambda (app)
                   (ast-graph::open-entry
                    app (first (ast-graph::find-entries
                                (list (ast-graph::searched-entries
                                       (ast-graph::search-project (ast-graph::app-search-index app)
                                                                  "cv-alone")))
                                "alone-one"))))))))))

(test asking-before-something-is-lost
  (call-with-relatives
   (lambda (directory)
     (declare (ignore directory))
     (labels ((prompt (app)
                (let ((mini (app-minibuffer app))) (and mini (ast-graph::minibuffer-prompt mini))))
              (asked-app (prepare)
                (let ((app (app-at (load-project "cv-top"))))
                  (funcall prepare app (first (app-visits app)))
                  (ast-graph::visit-designator app "cv-alone")
                  (is-true (wait-until app (lambda () (prompt app))))
                  (is (equal '("cv-top") (trail app)) "It waits for the answer")
                  app))
              (answer (app text)
                (type-text app text)
                (press app "RET"))
              (choices (app) (length (ast-graph::minibuffer-matches (app-minibuffer app))))
              (timings (&optional saved)
                (lambda (app visit)
                  (declare (ignore app))
                  (setf (ast-graph::visit-profile visit)
                        (ast-graph::make-profile :all-traces '((3 ("COMMON-LISP-USER" "TOP-ONE")))
                                                 :all-seconds 2.0 :saved saved)))))
       ;; Return alone changes nothing, and neither does C-g.
       (let* ((app (asked-app (timings))) (visit (first (app-visits app))))
         (is (search "the timings of cv-top aren't saved" (prompt app)))
         (is (= 3 (choices app)))
         (press app "RET")
         (is (eq visit (first (app-visits app))))
         (is-true (ast-graph::visit-profile visit))
         (is (search "not opened" (app-message app)))
         (is (null (gethash "cv-alone" (ast-graph::app-opened app)))))
       (let ((app (asked-app (timings))))
         (press app "C-g")
         (is (null (wait-until-later app (lambda () (not (equal '("cv-top") (trail app))))))))
       (is (null (ast-graph::saved-profile-names)))
       (let ((app (asked-app (timings))))
         (answer app "save")
         (is (equal '("cv-alone") (trail app)))
         (is (= 1 (length (ast-graph::saved-profile-names))))
         ;; Those that come from a file need no question.
         (ast-graph::open-timings app (first (ast-graph::saved-profile-names)))
         (is-true (wait-until app (lambda () (equal '("cv-top") (trail app)))))
         (is-true (ast-graph::visit-profile (first (app-visits app))))
         (open-and-wait app "cv-alone")
         (is (equal '("cv-alone") (trail app))))
       (let ((app (app-at (load-project "cv-top"))))
         (funcall (timings 2.0) app (first (app-visits app)))
         (open-and-wait app "cv-alone")
         (is (equal '("cv-alone") (trail app)) "They were saved before"))
       ;; Timings that q has hidden count too.
       (let ((app (asked-app (lambda (app visit)
                               (funcall (timings) app visit)
                               (ast-graph::hide-timings app visit)))))
         (answer app "close")
         (is (equal '("cv-alone") (trail app)))
         (is (= 1 (length (ast-graph::saved-profile-names))) "Those from before"))
       ;; A run is stopped only then.
       (let* ((stopped nil)
              (job (ast-graph::make-job :stop (lambda () (setf stopped t))))
              (app (asked-app (lambda (app visit)
                                (setf (ast-graph::job-visit job) visit (ast-graph::app-job app) job)))))
         (is (search "cv-top is being profiled" (prompt app)))
         (is (= 2 (choices app)) "There are no timings to save")
         (is (null stopped))
         (press app "<down>" "RET")
         (is (equal '("cv-alone") (trail app)))
         (is-true (wait-until app (lambda () stopped)))
         (is (null (ast-graph::app-job app))))
       (let* ((stopped nil)
              (app (asked-app (lambda (app visit)
                                (declare (ignore visit))
                                (setf (ast-graph::app-checking app) (lambda () (setf stopped t)))))))
         (press app "<down>" "RET")
         (is-true (wait-until app (lambda () stopped))))
       (let* ((tracing (ast-graph::make-tracing :label "top-one" :place 4005))
              (app (asked-app (lambda (app visit)
                                (declare (ignore visit))
                                (setf (ast-graph::app-attached app) 4005
                                      (ast-graph::app-tracing app) tracing)))))
         (is (search "top-one is being traced" (prompt app)))
         (is (null (ast-graph::tracing-stop tracing)))
         (press app "<down>" "RET")
         (is-true (ast-graph::tracing-stop tracing) "The function is put back as it was")
         (is (null (ast-graph::app-tracing app)))
         (is (null (ast-graph::app-attached app))))
       (let ((app (asked-app (lambda (app visit)
                               (declare (ignore app))
                               (setf (ast-graph::visit-coverage visit)
                                     (ast-graph::make-coverage))))))
         (is (search "what a run of cv-top reached" (prompt app))))))))

(test names-of-systems-that-moved
  "A file that is gone doesn't hide the new one."
  (call-with-registries
   (lambda (local)
     (let ((old (write-project local "first/moved-system")))
       (ast-graph::open-asd old)
       (is-true (ast-graph::find-system "moved-system"))
       (uiop:delete-directory-tree (uiop:pathname-directory-pathname old) :validate t)
       (is (null (ast-graph::find-system "moved-system")))
       (let ((new (write-project local "second/inside/moved-system")))
         (is (equal (truename new)
                    (ast-graph::system-asd (ast-graph::find-known-system "moved system")))))))))

(test package-forms-with-a-dot
  "As in (:import-from #.(name) . #.symbols), which can't be known."
  (dolist (form '((:defpackage "A" (:export "X" . "Y") . "Z")
                  (:defpackage "A" (:local-nicknames ("L" "LONG") . "Y") (:use . "B") (:export "X"))))
    (let ((package (ast-graph::parse-package-form form "a" nil 0)))
      (is (string= "A" (ast-graph::pkg-name package)))
      (is-true (gethash "X" (ast-graph::pkg-exports package))))))

(test words-for-new-projects
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice)) (before ast-graph::*projects*))
    (unwind-protect
         (progn
           (ast-graph::note-words app voice)
           (setf ast-graph::*projects*
                 (list (ast-graph::make-found "new-one" nil "local project" '())))
           (ast-graph::note-words app voice)
           (is (member "new one" (ast-graph::voice-words voice) :test #'equal)))
      (setf ast-graph::*projects* before))))

;;; Claude

(load (asdf:system-relative-pathname "cloud-view" "src/json.lisp"))

(defun call-with-voice-file (function)
  (uiop:with-temporary-file (:pathname file)
    (delete-file file)
    (with-replaced (ast-graph::voice-settings-file (lambda () file)) (funcall function file))))

(test the-microphone-is-chosen
  (call-with-voice-file
   (lambda (file)
     (let ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
       (with-replaced (ast-graph::microphone-names (lambda () (list "Webcam" "Headset")))
         (flet ((saved (key) (getf (ast-graph::voice-settings) key))
                (panel () (ast-graph::app-popup app)))
           ;; Without a file, and with the microphone off
           (is (equal '(:on nil 100) (mapcar #'saved '(:listen :microphone :volume))))
           (press app "C-c" "i")
           (is (equal '(nil "Webcam" "Headset") (ast-graph::microphone-panel-names (panel))))
           (press app "<down>" "C-n" "n")
           (is (equal "Headset" (saved :microphone)))
           (press app "<up>" "+" "+" "-")
           (is (equal '("Webcam" 125) (mapcar #'saved '(:microphone :volume))))
           (press app "RET")
           (is (null (panel)))
           ;; With it on, it changes at once.
           (setf (ast-graph::app-voice app) voice
                 (ast-graph::voice-microphone voice) "Old one"
                 (ast-graph::voice-volume voice) 100)
           (press app "C-c" "i")
           (is (equal '(nil "Webcam" "Headset" "Old one")
                      (ast-graph::microphone-panel-names (panel))))
           (press app "<up>")
           (is (equal "Headset" (ast-graph::voice-microphone voice)))
           (loop repeat 30 do (press app "-"))
           (is (= 10 (ast-graph::voice-volume voice) (saved :volume)))
           (loop repeat 30 do (press app "+"))
           (is (= 800 (ast-graph::voice-volume voice) (saved :volume)))
           ;; What is said meanwhile is only shown.
           (ast-graph::take-text app voice "Zoom in on helper.")
           (is (null (selected app)))
           (is (equal "Zoom in on helper." (ast-graph::voice-heard voice)))
           (press app "C-g")
           (ast-graph::take-text app voice "Zoom in on helper.")
           (is (string= "helper" (node-label (selected app))))
           ;; Turning it off and on keeps the choice.
           (ast-graph::save-voice-settings :listen :off)
           (is (equal '(:off "Headset" 800) (mapcar #'saved '(:listen :microphone :volume))))
           ;; The file can't bring anything odd.
           (with-open-file (out file :direction :output :if-exists :supersede)
             (write-string "(:listen 7 :microphone 12 :volume -5)" out))
           (is (equal '(:on nil 100) (mapcar #'saved '(:listen :microphone :volume))))))))))

(test how-loud-it-is
  (flet ((frame (value) (make-array 480 :element-type '(signed-byte 16) :initial-element value)))
    (let ((voice (ast-graph::make-voice)) (ear (ast-graph::make-ear)))
      (flet ((after (value volume)
               (setf (ast-graph::voice-volume voice) volume)
               (let ((frame (frame value)))
                 (ast-graph::measure-sound voice ear frame)
                 (aref frame 0)))
             (advice () (multiple-value-list (ast-graph::describe-sound voice))))
        (is (search "Waiting" (first (advice))))
        (is (= 1000 (after 1000 100)))
        (is (= 2500 (after 1000 250)))
        (is (= -100 (after -1000 10)))
        (is (search "Speak now" (first (advice))))
        (setf (ast-graph::voice-state voice) :hearing)
        (is (search "Good" (first (advice))))
        (is (= 32767 (after 10000 800)))
        (is (search "with -" (first (advice))))
        (is (= 32767 (after 32767 100)))
        (is (search "system's" (first (advice))))
        (is-true (second (advice)))
        (setf (ast-graph::voice-cut-off voice) 0 (ast-graph::voice-cut-off-here voice) 0)
        (decf (ast-graph::voice-last-sound voice) 60)
        (after 0 100)
        (is (search "muted" (first (advice))))))
    (is (= 0.0 (ast-graph::meter-place 0) (ast-graph::meter-place 5)))
    (is (< 0.3 (ast-graph::meter-place 250) (ast-graph::meter-place 3000) 0.99))
    (is (= 1.0 (ast-graph::meter-place 40000)))))

(test a-microphone-that-is-gone
  (let ((app (app-at (outer))) (opened '()))
    (with-replaced (ast-graph::open-microphone (lambda (&optional name)
                                                 (push name opened)
                                                 (if name (error "No such device") 7)))
      (is (= 7 (ast-graph::open-chosen-microphone app "Headset")))
      (is (equal '(nil "Headset") opened))
      (ast-graph::run-results app)
      (is (search "Headset is not there" (ast-graph::app-message app))))))

(test who-is-spoken-to
  (flet ((to (text who rest)
           (is (equal (list who rest) (ast-graph::split-address text)) "~A" text)))
    (to " Claude, what does this do?" :claude "what does this do?")
    (to "Hey Claude." :claude "")
    (to "Cloud, zoom in on it." :claude "zoom in on it.")
    (to "Claud what is this" :claude "what is this")
    (to "View command. Pan left." :commands "Pan left.")
    (to " view commands" :commands "")
    (to "View command zoom in on path reset." :commands "zoom in on path reset.")
    (to "Cloud storage is expensive." nil "Cloud storage is expensive.")
    (to "I asked Claude about it." nil "I asked Claude about it.")
    (to "Claudette is here" nil "Claudette is here")
    (to "Pan left." nil "Pan left.")))

(test switching-by-voice
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice)) (asked '()) (controls '()))
    (is (eq :commands (ast-graph::voice-mode voice)))
    (with-replaced (ast-graph::ask-claude (lambda (app claude request then)
                                            (declare (ignore app claude then))
                                            (push request asked)))
      (with-replaced (ast-graph::claude-program (lambda () "claude"))
        (with-replaced (ast-graph::start-control (lambda (app &optional directory)
                                                   (declare (ignore app directory))
                                                   (push :on controls)))
          (with-replaced (ast-graph::stop-control (lambda (app)
                                                    (declare (ignore app))
                                                    (push :off controls)))
            (flet ((hears (text) (ast-graph::hear-text app voice text))
                   (selection () (and (selected app) (node-label (selected app)))))
              ;; A phrase counts at once, and other talk does nothing.
              (hears "Zoom in on helper.")
              (is (string= "helper" (selection)))
              (dolist (text '("We should zoom in on run." "Go to bed." "Where is my count?" "Stop."
                              "Test, test." "Test." "I asked Claude about it."))
                (hears text)
                (is (null (app-minibuffer app)) "~A" text)
                (is (string= "helper" (selection)) "~A" text))
              ;; Claude can ask for the message, so it doesn't have what was said to others.
              (is (not (search "bed" (app-message app))))
              ;; What goes before it changes nothing.
              (hears "View command. Zoom in on run.")
              (is (string= "run" (selection)))
              (is (null asked))
              (hears "Claude, what does this function do?")
              (is (equal '("what does this function do?") asked))
              (is (equal '(:on) controls))
              ;; It goes on with Claude, and phrases are no commands then.
              (hears "Zoom in on helper.")
              (is (equal "Zoom in on helper." (first asked)))
              (is (string= "run" (selection)))
              ;; Back and forth in the same run, and Claude can't drive in between.
              (hears "View command.")
              (is (equal '(:off :on) controls))
              (hears "Zoom in on helper.")
              (is (string= "helper" (selection)))
              (is (= 2 (length asked)))
              (hears "Claude.")
              (hears "Are you there?")
              (is (= 3 (length asked)))
              (is (eq :claude (ast-graph::voice-mode voice)))
              ;; After a while without a word, what is said goes nowhere.
              (ast-graph::leave-claude-in-time app voice)
              (is (eq :claude (ast-graph::voice-mode voice)))
              (decf (ast-graph::voice-last-word voice) 60)
              (ast-graph::leave-claude-in-time app voice)
              (is (eq :commands (ast-graph::voice-mode voice)))
              (is (equal '(:off :on :off :on) controls))
              (hears "Zoom in on run.")
              (is (string= "run" (selection)))
              (hears "This is private.")
              (is (= 3 (length asked))))))))))

(test running-code-is-not-for-the-voice
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice)))
    (dolist (request '("Run the tests." "Profile." "Coverage."))
      (ast-graph::take-text app voice request)
      (let ((mini (app-minibuffer app)))
        (is-true mini "~A" request)
        (dolist (text '("Yes." "One." "Two." "Run it as me, this once." "Trust it." "Cancel." "Over."
                        "View command. One." "View command, yes." "Zoom in on helper." "Stop."))
          (is (not (ast-graph::complete-p app voice text)) "~A" text)
          (ast-graph::take-text app voice text)
          (is (eq mini (app-minibuffer app)) "~A" text))
        (is (null (ast-graph::app-job app)))
        (is (null (ast-graph::app-checking app)))
        (press app "C-g")))))

(test a-lone-stop
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice)) (stopped 0))
    (with-replaced (ast-graph::stop-job (lambda (app) (declare (ignore app)) (incf stopped)))
      (ast-graph::take-text app voice "Stop.")
      (is (null (ast-graph::voice-trouble voice)))
      (ignore-errors (ast-graph::take-text app voice "Stop the profile."))
      (is (search "Nothing is being profiled" (ast-graph::voice-trouble voice)))
      (setf (ast-graph::app-job app) t)
      (ast-graph::take-text app voice "Stop.")
      (is (= 1 stopped))
      ;; Reading the source again ends a run, so that takes more than a word.
      (let ((read 0))
        (with-replaced (ast-graph::refresh (lambda (app) (declare (ignore app)) (incf read)))
          (ast-graph::take-text app voice "Refresh.")
          (is (= 0 read))
          (is (search "refresh the project" (ast-graph::voice-trouble voice)))
          (ast-graph::take-text app voice "Refresh the project.")
          (is (= 1 read))
          (setf (ast-graph::app-job app) nil)
          (ast-graph::take-text app voice "Refresh.")
          (is (= 2 read)))))))

(test commands-that-cannot-go-on
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice)))
    (flet ((complete (text) (ast-graph::complete-p app voice text)))
      (dolist (text '("Zoom in on helper." "Zoom in main dot lisp." "View command, zoom in on helper."
                      "Edit file main.list" "Pan left twenty percent." "Rotate clockwise 30 degrees."
                      "Rotate 30 degrees clockwise" "Show the code." "Run the tests." "More detail."
                      "Go out." "Read it again." "Zoom in three times." "Zoom out twice."
                      "Zoom 3 times." "Zoom in once." "Zoom in to times."
                      "Magnify helper." "Magnify three times." "Magnify main dot lisp."
                      "Pan right 3 times." "Pan left twice." "Rotate three times." "Rotate 90 degrees twice."
                      "Rotate left 90 degrees." "Rotate 90 degrees to the left." "Rotate left minus 90 degrees."
                      "Rotate polar up 90 degrees." "Rotate polar 3 times."
                      "Focus helper." "Focus on main dot lisp." "Center helper."))
        (is-true (complete text) "~A" text))
      (dolist (text '("Zoom in." "Zoom." "Zoom out." "Pan left." "Pan left twenty." "Rotate clockwise."
                      "Magnify." "Magnify this." "Magnify help." "Rotate." "Rotate 90 degrees."
                      "Rotate minus 90 degrees." "Rotate polar." "Rotate polar 90 degrees." "Rotate left."
                      "Rotate clockwise thirty." "Profile." "Get me a CPU profile" "Edit." "Edit this."
                      "Go back." "Zoom in on this." "Zoom in on file." "Show files." "Out." "Stop."
                      ;; Not quite the name, more than one thing, nothing, and no command
                      "Zoom in on halper." "Zoom in on help." "Zoom in on outer."
                      "Zoom in on nothing." "Focus." "Center." "Focus on help." "Claude, show the code." "What is this?" "View command."))
        (is (not (complete text)) "~A" text))
      (setf (ast-graph::voice-mode voice) :claude)
      (is (not (complete "Show the code.")))
      (is-true (complete "View command. Show the code."))))
  ;; A name that begins a longer one
  (call-with-project-copy
   (lambda (directory)
     (let ((file (uiop:subpathname directory "small.lisp")) (voice (ast-graph::make-voice)))
       (with-open-file (out file :direction :output :if-exists :supersede)
         (format out "~{(defun ~A ())~%~}" '("path" "path-reset" "small-one")))
       (let ((app (app-at (load-project (uiop:native-namestring file)))))
         (is (not (ast-graph::complete-p app voice "Zoom in on path.")))
         (is-true (ast-graph::complete-p app voice "Zoom in on path reset."))
         (is (not (ast-graph::complete-p app voice "Zoom in on file small.")))
         (is-true (ast-graph::complete-p app voice "Zoom in on small.lisp.")))))))

(test claude-gets-only-the-viewer
  (let ((command (ast-graph::claude-command "claude" "id" t)))
    (flet ((after (flag) (second (member flag command :test #'equal))))
      (is (equal "" (after "--tools")))
      (is (equal "mcp__cloud-view__viewer" (after "--allowedTools")))
      (is (equal "dontAsk" (after "--permission-mode")))
      (is-true (member "--restricted" command :test #'equal))
      (is-true (member "--strict-mcp-config" command :test #'equal))
      (is (equal "id" (after "--session-id")))
      (is (equal "--mcp" (aref (json-value (json-value (json-value (parse-json
                                                                    (after "--mcp-config"))
                                                                   "mcpServers")
                                                       "cloud-view")
                                           "args")
                               0)))))
  (is (ppcre:scan "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$"
                  (ast-graph::new-session-id))))

(test claude-runs-and-remembers
  ;; A stand-in that says what it was asked, and how
  (call-with-project-copy
   (lambda (directory)
     (let ((program (uiop:native-namestring (uiop:subpathname directory "stand-in")))
           (claude (ast-graph::make-claude)))
       (with-open-file (out program :direction :output)
         (format out "#!/bin/sh~%cat~%for last; do :; done; test \"$last\" != bad || exit 1~@
                      case \"$*\" in *--resume*) echo again;; *) echo new;; esac~%"))
       (sb-posix:chmod program #o700)
       (with-replaced (ast-graph::claude-program (lambda () program))
         (is (string= "$(id) \"new" (ast-graph::run-claude claude "$(id) \"")))
         (is (string= "and again" (ast-graph::run-claude claude "and ")))
         (is (null (ast-graph::claude-process claude)))
         (setf (ast-graph::claude-session claude) "bad")
         (signals error (ast-graph::run-claude claude "x")))))))

(test claude-without-a-sign-in
  (call-with-project-copy
   (lambda (directory)
     (let ((program (uiop:native-namestring (uiop:subpathname directory "stand in")))
           (app (app-at (outer))))
       (with-open-file (out program :direction :output)
         (format out "#!/bin/sh~%cat >/dev/null~%echo 'Not logged in · Please run /login'~%exit 1~%"))
       (sb-posix:chmod program #o700)
       (with-replaced (ast-graph::claude-program (lambda () program))
         (signals ast-graph::not-signed-in (ast-graph::run-claude (ast-graph::make-claude) "x"))
         (ast-graph::show-claude-setup app)
         (is (search "NOT SIGNED IN" (ast-graph::popup-title (ast-graph::app-popup app))))
         (is (string= (format nil "'~A' auth login~%" program)
                      (ast-graph::claude-setup-commands program))))
       (with-replaced (ast-graph::claude-program (lambda () nil))
         (ast-graph::show-claude-setup app)
         (is (search "NOT INSTALLED" (ast-graph::popup-title (ast-graph::app-popup app)))))))))

(test json
  (let ((value (parse-json " {\"a\": [1, -2, \"x\\n\\u0041\\ud83d\\ude00\"], \"b\": {}, \"c\": null}")))
    (is (equalp (vector 1 -2 (format nil "x~%A~A" (code-char #x1f600))) (json-value value "a")))
    (is (eq :null (json-value value "c")))
    (is (equalp value (parse-json (with-output-to-string (out) (write-json value out))))))
  (dolist (bad '("" "{" "[1," "{\"a\" 1}" "nul" "[1] 2" "\"abc" "#.(quit)"))
    (signals error (parse-json bad)))
  (signals error (parse-json (make-string 1000 :initial-element #\[))))

(test mcp-without-a-viewer
  (let* ((home (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "cloud-view-none-~36R" (random (expt 36 8)))
                                 (uiop:temporary-directory))))
         (lines (uiop:run-program
                 (list "env" (format nil "XDG_CACHE_HOME=~A" (uiop:native-namestring home))
                       (ast-graph::lisp-program) "--script"
                       (uiop:native-namestring (asdf:system-relative-pathname
                                                "cloud-view" "src/control-client.lisp"))
                       "--mcp")
                 :output :lines
                 :input (make-string-input-stream
                         (format nil "~{~A~%~}"
                                 '("{\"id\":1,\"method\":\"initialize\",\"params\":{}}"
                                   "{\"method\":\"notifications/initialized\"}"
                                   "{\"id\":2,\"method\":\"tools/list\"}"
                                   "{\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"viewer\",\"arguments\":{\"command\":\"status\"}}}"
                                   "nonsense")))))
         (answers (mapcar #'parse-json lines)))
    (is (= 4 (length answers)))
    (is (equal "viewer" (json-value (aref (json-value (json-value (second answers) "result") "tools")
                                          0)
                                    "name")))
    (is (eq :true (json-value (json-value (third answers) "result") "isError")))
    (is-true (json-value (fourth answers) "error"))))

(defun call-with-stand-in (script function)
  "Call FUNCTION while SCRIPT is what runs in place of Whisper."
  (call-with-project-copy
   (lambda (directory)
     (let ((program (uiop:native-namestring (uiop:subpathname directory "stand-in"))))
       (with-open-file (out program :direction :output) (format out "#!/bin/sh~%~A~%" script))
       (sb-posix:chmod program #o700)
       (with-replaced (ast-graph::speech-program (lambda () program)) (funcall function))))))

(test speech-is-written-down
  (let ((samples (make-array 1000 :element-type '(signed-byte 16) :initial-element -5)))
    (flet ((written (hint)
             (ast-graph::write-down (ast-graph::start-scribe #p"model" hint) samples)))
      ;; A stand-in for Whisper that says what it was given
      (call-with-stand-in
       "wc -c; echo \"$8\"; shift 10; echo \"$*\""
       (lambda ()
         (is (string= "2044 $HOME `id`; id -ac 768 -of out -f -" (written "$HOME `id`; id")))))
      (call-with-stand-in "cat >/dev/null; echo broken >&2; exit 3"
                          (lambda () (signals error (written ""))))
      (call-with-stand-in "echo no model >&2; exit 3"
                          (lambda () (signals error (written ""))))))
  (is-false (member "-ac" (ast-graph::speech-command "p" #p"model" "" nil) :test #'string=))
  (is (typep (ast-graph::processor-cores) '(or null (integer 1))))
  (loop for (text words) in '(("(waves crashing)" "") ("[Sound of engine] Pan left." "Pan left.")
                              (" you" "") ("Thanks for watching!" "") ("Who are you?" "Who are you?"))
        do (is (string= words (ast-graph::without-noises text))))
  (let ((bytes (ast-graph::sound-file #(1 -2))))
    (is (= 48 (length bytes)))
    (is (equalp #(1 0 254 255) (subseq bytes 44)))))

;;; Parakeet

(test words-that-parakeet-should-know
  (loop for (name said) in '(("*path-reset*" "path reset") ("main.lisp" "main") ("+most+" "most")
                             ("(setf size)" "setf size") ("a/b-c%" "a b c") ("small.asd" "small"))
        do (is (string= said (ast-graph::said-name name))))
  (loop for word in '("zoomed" "zooming" "zooms" "panned" "profiles" "rows" "red")
        for stem in '("zoom" "zoom" "zoom" "pan" "profil" "row" "red")
        do (is (string= stem (ast-graph::word-stem word))))
  (call-with-project-copy
   (lambda (directory)
     (let ((file (uiop:subpathname directory "small.lisp")))
       (with-open-file (out file :direction :output :if-exists :supersede)
         (format out "~{(defun ~A ())~%~}" '("zoomed-in" "selected" "*path-reset*" "zoomed-rows"
                                             "path-reset")))
       (let* ((app (app-at (load-project (uiop:native-namestring file))))
              (visit (first (app-visits app)))
              (words (ast-graph::words-for-speech visit)))
         ;; A command wins over a name that is the same but for its ending.
         (is (eql 0 (search ast-graph::*command-words* words :test #'equal)))
         (is (= 1 (count "path reset" words :test #'equal)))
         (is (member "zoomed rows" words :test #'equal))
         (is (member "small" words :test #'equal))
         (dolist (name '("zoomed in" "selected")) (is (not (member name words :test #'equal))))
         (let ((ast-graph::*most-names* 2))
           (is (= 2 (- (length (ast-graph::words-for-speech visit))
                       (length ast-graph::*command-words*)))))
         ;; Once for each project that is opened, and not each second
         (let ((voice (ast-graph::make-voice)))
           (ast-graph::note-words app voice)
           (let ((words (ast-graph::voice-words voice)))
             (is (member "path reset" words :test #'equal))
             (ast-graph::note-words app voice)
             (is (eq words (ast-graph::voice-words voice)))
             (push (first (app-visits (app-at (outer)))) (app-visits app))
             (ast-graph::note-words app voice)
             (is (member "broken syntax" (ast-graph::voice-words voice) :test #'equal)))))))))

(test command-words-and-phrases-agree
  (flet ((stems (texts expression)
           (remove-duplicates
            (loop for text in texts
                  append (mapcar #'ast-graph::word-stem
                                 (ppcre:all-matches-as-strings expression (string-downcase text))))
            :test #'string=)))
    (let ((phrases (stems (mapcar #'first ast-graph::*phrases*) "[a-z]{2,}"))
          (words (stems ast-graph::*command-words* "[a-z]+")))
      (is (null (set-difference phrases
                                (append (stems '("by at an my of for counter dot list cloud clod rotation pair ones") "[a-z]+") words)
                                :test #'string=)))
      ;; Those that don't come from there
      (is (null (set-difference words
                                (append (stems '("view command" "claude" "over" "cancel" "a" "lisp"
                                                 "stop listening" "counterclockwise" "three" "four"
                                                 ;; See SPOKEN-MOVEMENT and WITH-OLDER-WORDS.
                                                 "left right up down clockwise anti degrees percent"
                                                 "ninety minus negative magnify")
                                               "[a-z]+")
                                        phrases)
                                :test #'string=))))))

(test names-without-a-word-before-them
  (call-with-project-copy
   (lambda (directory)
     (dolist (name '("records" "small"))
       (with-open-file (out (uiop:subpathname directory (format nil "~A.lisp" name))
                            :direction :output :if-exists :supersede)
         (format out "(defun on-~A ())~%(defun in-~:*~A ())~%" (reverse name))))
     (let* ((file (uiop:subpathname directory "records.lisp"))
            (app (app-at (load-project (uiop:native-namestring file))))
            (voice (ast-graph::make-voice :mode :commands)))
       (loop for (text label) in '(("zoom in records dot lisp" "records.lisp")
                                   ("Zoom records.list." "records.lisp")
                                   ("focus records dot list" "records.lisp")
                                   ("Go to records.lisp" "records.lisp")
                                   ("zoom on on sdrocer" "on-sdrocer")
                                   ("zoom on in sdrocer" "in-sdrocer"))
             do (setf (ast-graph::visit-selected (first (app-visits app))) nil)
                (ast-graph::obey app voice text)
                (is (equal label (and (selected app) (node-label (selected app)))) "~A" text))))))

(test files-heard-as-lists
  (let* ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
    (dolist (name '("main.list" "main dot list" "main list" "file main.list"))
      (setf (ast-graph::visit-selected (first (app-visits app))) nil)
      (ast-graph::obey app voice (format nil "Zoom in on ~A." name))
      (is (equal "main.lisp" (and (selected app) (node-label (selected app)))) "~A" name)))
  (call-with-project-copy
   (lambda (directory)
     (let ((file (uiop:subpathname directory "small.lisp")))
       (with-open-file (out file :direction :output :if-exists :supersede)
         (format out "(defun small-list ())"))
       (let ((app (app-at (load-project (uiop:native-namestring file)))))
         ;; What was heard comes first if there is such a thing.
         (is (equal '("small-list")
                    (mapcar #'node-label (ast-graph::things-heard app "small list")))))))))

(defun call-with-parakeet (write-down function)
  "Call FUNCTION with a Parakeet that is the real helper, except that the form WRITE-DOWN takes the
place of the library. It sees SOUND, the bytes, and WORDS, how many it should know."
  (call-with-project-copy
   (lambda (directory)
     (let ((file (uiop:subpathname directory "helper.lisp")))
       (with-open-file (out file :direction :output)
         (with-standard-io-syntax
           (format out "(load ~S)~%(in-package :cloud-view-parakeet)~%~{~A~%~}"
                   (uiop:native-namestring (asdf:system-relative-pathname
                                            "cloud-view" "src/parakeet-helper.lisp"))
                   (list "(defvar *count* 0)"
                         "(defun open-library (file) (declare (ignore file)))"
                         "(defun open-model (file threads) (declare (ignore file threads)))"
                         "(defun take-words (bytes) (setf *count* (count 10 bytes)) \"\")"
                         (format nil "(defun write-down (sound) (let ((words *count*)) (declare (ignorable words sound)) ~A))"
                                 write-down)
                         "(main \"\" \"\" \"1\")"))))
       (with-replaced (ast-graph::parakeet-command
                       (lambda ()
                         (list (ast-graph::lisp-program) "--script" (uiop:native-namestring file))))
         (let ((parakeet (ast-graph::start-parakeet)))
           (unwind-protect (funcall function parakeet)
             (ast-graph::end-parakeet parakeet)
             (bt:join-thread (ast-graph::parakeet-thread parakeet))
             (is (not (uiop:process-alive-p (ast-graph::parakeet-process parakeet)))))))))))

(defun finished (scribe)
  (loop repeat 1000 until (ast-graph::scribe-done scribe) do (sleep 0.01))
  (is-true (ast-graph::scribe-done scribe))
  scribe)

(defun samples (count &optional (value 1))
  (make-array count :element-type '(signed-byte 16) :initial-element value))

(test parakeet-writes-down-speech
  (call-with-parakeet
   "(progn (when (= 2000 (length sound)) (sleep 0.5))
           (when (= 6 (length sound)) (error \"Odd ~A\" (code-char 252)))
           (format nil \"~D words ~D bytes ~D ~D\" words (length sound) (aref sound 0) (aref sound 1)))"
   (lambda (parakeet)
     (flet ((ask (samples) (ast-graph::ask-parakeet parakeet samples)))
       (is (string= "0 words 200 bytes 254 255"
                    (ast-graph::scribe-text (finished (ask (samples 100 -2))))))
       (ast-graph::tell-parakeet parakeet '("path reset" "zoom"))
       (is (string= "2 words 200 bytes 1 0"
                    (ast-graph::scribe-text (finished (ask (samples 100))))))
       ;; What isn't wanted any more doesn't get mixed up with what comes later. The second one
       ;; is never sent.
       (let ((first (ask (samples 1000))))
         (sleep 0.1)
         (ast-graph::dismiss first)
         (let ((second (ask (samples 200))) (third (ask (samples 300))))
           (is (string= "2 words 600 bytes 1 0" (ast-graph::scribe-text (finished third))))
           (is (null (ast-graph::scribe-done second)))))
       (let ((dropped (ask (samples 1000))))
         (sleep 0.1)
         (let ((other (ask (samples 200))))
           (ast-graph::dismiss other)
           (finished dropped)
           (sleep 0.1)
           (is (null (ast-graph::scribe-done other)))))
       (is (null (ast-graph::parakeet-trouble parakeet)))
       (is (search (format nil "Odd ~A" (code-char 252))
                   (ast-graph::scribe-problem (finished (ask (samples 3))))))
       (is-true (ast-graph::parakeet-trouble parakeet))
       (is-true (ast-graph::scribe-problem (finished (ask (samples 100)))))))))

(test whisper-goes-on-when-parakeet-fails
  (flet ((after (write-down there)
           "What is taken for a sound, and what the viewer says or the error."
           (let ((app (app-at (outer))) (taken nil))
             (call-with-parakeet
              write-down
              (lambda (parakeet)
                (call-with-stand-in
                 "cat >/dev/null; echo Pan left."
                 (lambda ()
                   (with-replaced (ast-graph::speech-model (lambda () (and there #p"model")))
                     (with-replaced (ast-graph::take-text (lambda (app voice text)
                                                            (declare (ignore app voice))
                                                            (setf taken text)))
                       (let ((voice (ast-graph::make-voice :parakeet parakeet)))
                         (handler-case
                             (progn (ast-graph::begin-trial voice #p"model" (samples 100))
                                    (ast-graph::finish-trial app voice)
                                    (ast-graph::run-results app)
                                    (list taken (app-message app)
                                          (null (ast-graph::voice-parakeet voice))))
                           (error (condition) (princ-to-string condition)))))))))))))
    (is (equal '("Zoom." nil) (destructuring-bind (text message whisper) (after "\"Zoom.\"" t)
                                (declare (ignore message))
                                (list text whisper))))
    ;; It ends in the middle, says nonsense, or takes too long.
    (dolist (form '("(sb-ext:exit :code 1 :abort t)" "(error \"broken\")" "(sleep 60)"))
      (let ((ast-graph::*parakeet-patience* 3))
        (destructuring-bind (text message whisper) (after form t)
          (is (string= "Pan left." text))
          (is (search "Whisper listens from now on" message))
          (is-true whisper))))
    (is (search "Parakeet has ended" (after "(sb-ext:exit :code 1 :abort t)" nil)))))

(test parakeet-is-chosen-if-it-is-there
  (call-with-project-copy
   (lambda (directory)
     (with-replaced (ast-graph::speech-directory (lambda () directory))
       (flet ((touch (name)
                (let ((file (uiop:subpathname directory name)))
                  (ensure-directories-exist file)
                  (with-open-file (out file :direction :output) (write-line "" out)))))
         (is (null (ast-graph::parakeet-there-p)))
         (touch "some-version/libtranscribe.so")
         (is (null (ast-graph::parakeet-there-p)))
         (touch "parakeet-small.gguf")
         (is-true (ast-graph::parakeet-there-p))
         (is-true (ast-graph::voice-ready-p))
         (is (null (ast-graph::speech-model)) "That is no model for Whisper")
         (is (search "Parakeet" (ast-graph::describe-writer nil)))
         (is (search "Whisper" (ast-graph::describe-writer (ast-graph::make-voice))))))))
  ;; The real helper says what is wrong, and doesn't crash.
  (with-replaced (ast-graph::parakeet-command
                  (lambda ()
                    (list (ast-graph::lisp-program) "--script"
                          (uiop:native-namestring (asdf:system-relative-pathname
                                                   "cloud-view" "src/parakeet-helper.lisp"))
                          (nowhere "libtranscribe.so") (nowhere "model") "1")))
    (let ((parakeet (ast-graph::start-parakeet)))
      (is (search "could not be loaded"
                  (ast-graph::scribe-problem
                   (finished (ast-graph::ask-parakeet parakeet (samples 100)))))))))

(test how-to-get-parakeet
  (let ((ast-graph::*data-directory* (uiop:ensure-directory-pathname (nowhere "it's; here"))))
    (let ((commands (ast-graph::parakeet-setup-commands)))
      (is (search "it'\\''s; here/speech/'" commands))
      (is (= 2 (length (ppcre:all-matches-as-strings "[0-9a-f]{64}  \\w+\\.part' \\| sha256sum -c &&"
                                                     commands))))
      ;; The shell can read them. This doesn't run them.
      (is (zerop (nth-value 2 (uiop:run-program (list "sh" "-n" "-c" commands)
                                                :ignore-error-status t))))))
  (let ((app (app-at (outer))) (copied nil))
    (with-replaced (ast-graph::copy-text (lambda (text) (setf copied text)))
      (with-replaced (ast-graph::parakeet-runs-here-p (constantly t))
        (ast-graph::show-voice-setup app)
        (is (null copied))
        (press app "RET")
        (is (search "parakeet-tdt" copied))
        (is (search "COPIED FOR PARAKEET" (ast-graph::popup-title (ast-graph::app-popup app))))
        (press app "RET")
        (is (search "Nothing was run" (app-message app))))
      (with-replaced (ast-graph::parakeet-runs-here-p (constantly nil))
        (ast-graph::show-voice-setup app)
        (is (not (says-p "PARAKEET" (ast-graph::popup-lines (ast-graph::app-popup app)))))
        (press app "C-g")))))

(test zoom-like-the-wheel
  (dolist (x '(-1000 300))
    (flet ((after (function)
             (let ((app (app-at (outer))))
               (setf (ast-graph::app-mouse-x app) x (ast-graph::app-mouse-y app) 200)
               (funcall function app)
               (list (ast-graph::app-zoom-left app) (ast-graph::app-zoom-place app)))))
      (let ((spoken (after (lambda (app)
                             (ast-graph::obey app (ast-graph::make-voice :mode :commands)
                                              "Zoom.")))))
        (is (plusp (first spoken)))
        (is (equalp spoken (after (lambda (app) (ast-graph::handle-wheel app 1)))))))))

(test zooming-several-times
  (labels ((settle (app) (loop repeat 300 do (ast-graph::follow-camera app)))
           (size-after (&rest phrases)
             (let ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
               (settle app)
               (dolist (text phrases) (ast-graph::obey app voice text) (settle app))
               (ast-graph::app-magnification app)))
           (same (a b) (is (< 0.999 (/ a b) 1.001) "~A and ~A" a b)))
    (dolist (words '("Zoom in" "Zoom out" "Zoom"))
      (same (size-after (format nil "~A three times." words)) (size-after words words words)))
    (same (size-after "Zoom in 4 times." "Zoom out 4 times.") (size-after))
    ;; It goes as far as it can, and comes back from there at once.
    (same (size-after "Zoom in 123456789 times.") ast-graph::*largest-picture*)
    (same (size-after "Zoom 5000 times.") ast-graph::*largest-picture*)
    (same (size-after "Zoom out 5000 times.") ast-graph::*smallest-picture*)
    (same (size-after "Zoom in 5000 times." "Zoom out.") (/ ast-graph::*largest-picture* 1.5)))
  ;; One movement, over several frames
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
    (ast-graph::take-text app voice "Zoom in 5000 times.")
    (ast-graph::follow-camera app)
    (is (< 1 (ast-graph::app-magnification app) 20))
    (dolist (text '("Zoom in zero times." "Zoom out 2.5 times." "Zoom minus three times."))
      (let ((left (ast-graph::app-zoom-left app)))
        (ignore-errors (ast-graph::take-text app voice text))
        (is (search "whole number of times, 1 or more" (ast-graph::voice-trouble voice)))
        (is (= left (ast-graph::app-zoom-left app)))))))

(defun after-saying (app &rest phrases)
  "Say PHRASES to APP, each when it stands still, and return where its nodes are in the window."
  (let ((voice (ast-graph::make-voice :mode :commands)))
    (dolist (text phrases)
      (ast-graph::take-text app voice text)
      (frames app 60)
      (is (null (ast-graph::voice-trouble voice)) "~A" text)))
  (map 'list (lambda (node) (on-screen app node)) (graph-nodes (ast-graph::current-graph app))))

(defun same-places-p (a b)
  (every (lambda (a b) (every (lambda (a b) (< (abs (- a b)) 0.2)) a b)) a b))

(defun still-app (&rest phrases)
  (let ((app (app-at (outer))))
    (dotimes (i 100) (step-physics (ast-graph::current-graph app)))
    (frames app 300)
    (apply #'after-saying app phrases)
    app))

(test turning-comes-back
  ;; Seen as a whole, and enlarged and off the middle, where it turns around what is in the window
  (dolist (before '(() ("Magnify twice." "Pan right." "Pan up 10%." "Rotate clockwise 20 degrees.")))
    (loop for turns in '(("Rotate 90 degrees." "Rotate 90 degrees." "Rotate 90 degrees." "Rotate 90 degrees.")
                         ("Rotate polar 90 degrees." "Rotate polar 90 degrees."
                          "Rotate polar 90 degrees." "Rotate polar 90 degrees.")
                         ("Rotate 90 degrees." "Rotate minus 90 degrees.")
                         ("Rotate polar 90 degrees." "Rotate polar negative 90 degrees.")
                         ("Rotate left 40 degrees." "Rotate left -40 degrees.")
                         ("Rotate clockwise 30 degrees." "Rotate clockwise minus 30 degrees.")
                         ("Rotate 90 degrees 4 times.") ("Rotate polar 45 degrees 8 times.")
                         ("Rotate polar 90 degrees." "Rotate 70 degrees." "Rotate -70 degrees."
                          "Rotate polar -90 degrees.")
                         ("Pan right 3 times." "Pan left." "Pan left twice."))
          do (let* ((app (apply #'still-app before)) (places (after-saying app)))
               ;; A single phrase here is once around.
               (when (rest turns)
                 (is (not (same-places-p places (after-saying app (first turns)))) "~A" (first turns)))
               ;; Another one, whose nodes are elsewhere
               (let* ((app (apply #'still-app before)) (places (after-saying app)))
                 (is (same-places-p places (apply #'after-saying app turns)) "~A ~A" before turns)))))
  ;; What is said while it still turns is added.
  (let ((app (still-app)) (voice (ast-graph::make-voice :mode :commands)))
    (ast-graph::take-text app voice "Rotate 90 degrees.")
    (frames app 5)
    (ast-graph::take-text app voice "Rotate 90 degrees.")
    (frames app 60)
    (is (= 180 (ast-graph::app-rot-y app))))
  ;; Around at most once, but it ends at the right place.
  (let ((app (still-app "Rotate 100 degrees 11 times.")))
    (is (= 20 (ast-graph::app-rot-y app)))))

(test turning-and-panning-take-some-frames
  (flet ((steps (text value)
           (let ((app (still-app)) (voice (ast-graph::make-voice :mode :commands)))
             (ast-graph::take-text app voice text)
             (cons (funcall value app) (loop repeat 40 do (frames app 1) collect (funcall value app))))))
    (loop for (text value goal)
            in (list (list "Rotate 90 degrees." #'ast-graph::app-rot-y 90)
                     (list "Rotate polar down 90 degrees." #'ast-graph::app-rot-x 110)
                     (list "Pan left 3 times." (lambda (app) (first (ast-graph::app-pan app))) 900))
          do (let* ((values (steps text value)) (way (- goal (first values))))
               (is (apply #'<= values) "Never back: ~A" text)
               (is (near goal (first (last values))) "~A" text)
               (is (loop for (a b) on values while b always (< (- b a) (* 0.1 way))) "No jump: ~A" text))))
  ;; The mouse, and what brings something else to the middle, end what is left.
  (let ((app (still-app)) (voice (ast-graph::make-voice :mode :commands)))
    (ast-graph::take-text app voice "Rotate 90 degrees.")
    (frames app 5)
    (ast-graph::turn-with-mouse app 2 0)
    (let ((turned (ast-graph::app-rot-y app)))
      (frames app 60)
      (is (= turned (ast-graph::app-rot-y app))))
    (ast-graph::take-text app voice "Pan right 3 times.")
    (frames app 5)
    (ast-graph::take-text app voice "Focus helper.")
    (frames app 300)
    (is (in-the-middle-p app (selected app)))
    (ast-graph::take-text app voice "Pan right 3 times.")
    (frames app 5)
    (press app "C-l")
    (frames app 60)
    (is (equal '(0.0 0.0) (ast-graph::app-pan app)))
    ;; Going to another view keeps the angle that was asked for.
    (setf (ast-graph::app-rot-y app) 0.0)
    (ast-graph::take-text app voice "Rotate 90 degrees.")
    (frames app 5)
    (ast-graph::reset-view app)
    (is (= 90 (ast-graph::app-rot-y app)))))

(test what-a-movement-refuses
  (let ((app (still-app)) (voice (ast-graph::make-voice :mode :commands)))
    (loop for (text reason) in '(("Pan right zero times." "whole number of times, 1 or more")
                                 ("Pan right minus three times." "whole number of times, 1 or more")
                                 ("Rotate -3 times." "whole number of times, 1 or more")
                                 ("Rotate polar 2.5 times." "whole number of times, 1 or more")
                                 ("Magnify minus two times." "whole number of times, 1 or more")
                                 ("Rotate 400 degrees." "from 1 to 360") ("Rotate minus 400 degrees." "from 1 to 360")
                                 ("Pan right minus 20." "from 1 to 200") ("Rotate-90 degrees." "Not a command"))
          do (ignore-errors (ast-graph::take-text app voice text))
             (is (search reason (ast-graph::voice-trouble voice)) "~A" text)
             (is (not (ast-graph::camera-moves-p app)) "~A" text))
    ;; The question which one is meant has the word that was said.
    (ignore-errors (ast-graph::take-text app voice "Magnify halper."))
    (is (search "magnify halper" (ast-graph::minibuffer-prompt (app-minibuffer app))))))

(test zooming-from-one-thing-to-the-next
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
    (labels ((size () (/ (ast-graph::app-magnification app) (ast-graph::app-distance app)))
             (settle () (loop repeat 300 do (ast-graph::follow-camera app) minimize (size)))
             (say-it (text) (ast-graph::obey app voice text))
             (goes-to (name before)
               (say-it (format nil "Zoom in on ~A." name))
               (is (string= name (node-label (selected app))))
               (is (< (* 0.98 before) (settle)) "It never becomes smaller on the way to ~A" name)
               (is (< 0.98 (/ (size) before) 1.02))))
      (settle)
      (let ((start (size)))
        ;; The first time it enlarges what is there.
        (say-it "Zoom in on helper.")
        (settle)
        (is (< 4.5 (/ (size) start) 5.5)))
      (goes-to "run" (size))
      ;; Sizes that the user has made, larger and smaller
      (dolist (words '("Zoom in." "Zoom in." "Zoom." "Zoom out." "Zoom out."))
        (say-it words)
        (settle))
      (goes-to "helper" (size))
      (say-it "Zoom in.")
      (settle)
      (goes-to "main.lisp" (size))
      (goes-to "run" (size))
      ;; Back at the whole, it enlarges again.
      (say-it "Fit.")
      (settle)
      (let ((start (size)))
        (say-it "Zoom in on helper.")
        (settle)
        (is (< 4.5 (/ (size) start) 5.5))))))

;;; The line at the bottom

(defun quoted-parts (tip)
  (loop for (nil said) on (uiop:split-string tip :separator "\"") by #'cddr
        when said collect said))

(test tips-are-understood
  (let ((app (app-at (load-project "inner") (outer))) (voice (ast-graph::make-voice)) (seen 0))
    (flet ((check (what)
             (dolist (tip (ast-graph::voice-tips app voice))
               (is (<= (length tip) 90) "~A" tip)
               (dolist (said (quoted-parts tip))
                 (incf seen)
                 (is-true (or (ast-graph::understand said)
                              (first (ast-graph::split-address said))
                              (member said '("over" "stop listening") :test #'string-equal))
                          "~A: ~A" what said)))))
      (check "usual")
      (is (equal '("go back") (list (string-downcase (first (quoted-parts (first (ast-graph::voice-tips app voice)))))))
          "What fits the moment comes first")
      (let ((run (node (ast-graph::current-graph app) "run")))
        (ast-graph::select app run)
        (check "selected")
        (ast-graph::go-in app run))
      (is (search "Go out" (first (ast-graph::voice-tips app voice))))
      (check "inside")
      ;; The names are those of things that are there.
      (ast-graph::show-whole app)
      (let ((tip (find "\"magnify " (ast-graph::voice-tips app voice) :test #'search)))
        (multiple-value-bind (command name) (ast-graph::understand (first (quoted-parts tip)))
          (is (string= "zoom-on" command))
          (is-true (nth-value 1 (ast-graph::things-heard app name)))))
      (let ((tip (find "Focus" (ast-graph::voice-tips app voice) :test #'search :from-end t)))
        (is-true (nth-value 1 (ast-graph::things-heard
                               app (nth-value 1 (ast-graph::understand (first (quoted-parts tip))))))))
      (setf (ast-graph::voice-mode voice) :claude)
      (check "Claude")
      (setf (ast-graph::claude-process (ast-graph::voice-claude voice)) :at-work)
      (check "Claude at work")
      (setf (ast-graph::voice-mode voice) :commands)
      (check "commands while Claude is at work"))
    (multiple-value-bind (app) (profiled-app (ast-graph::make-job))
      (is (search "Stop the profile" (first (ast-graph::voice-tips app (ast-graph::make-voice)))))
      (setf (ast-graph::profile-all-memory (ast-graph::visit-profile (first (app-visits app)))) '((1)))
      (dolist (tip (ast-graph::voice-tips app (ast-graph::make-voice)))
        (dolist (said (remove "over" (quoted-parts tip) :test #'string=))
          (is-true (or (ast-graph::understand said) (first (ast-graph::split-address said))
                       (string= "stop listening" said))
                   "~A" said))))
    (is (every #'stringp (ast-graph::voice-tips (make-app) voice)) "With no project")
    (is (< 30 seen))))

;; What the manual says can be said, with a name in place of three dots
(test phrases-in-the-manual
  (let ((commands '()) (rows 0) (text (uiop:read-file-string (fixture "../../docs/manual.md"))))
    (dolist (line (rest (member "| Say | |" (uiop:split-string text :separator '(#\Newline))
                                :test #'string=)))
      (unless (uiop:string-prefix-p "|" line) (return))
      (incf rows)
      (dolist (said (quoted-parts line))
        (let ((said (ppcre:regex-replace "\\.\\.\\.$" said "path reset")))
          (multiple-value-bind (command) (ast-graph::understand said)
            (when command (pushnew command commands :test #'string=))
            (is-true (or command
                         (first (ast-graph::split-address said))
                         (member said '("over" "stop listening") :test #'string-equal))
                     "~A" said)))))
    (is (< 25 rows))
    ;; And it leaves none out.
    (loop for (nil command) in ast-graph::*phrases*
          unless (string= "" command)
            do (is-true (member command commands :test #'string=) "~A is not in the manual" command))))

(test tips-that-move
  (let ((ticker (ast-graph::make-ticker)) (tips '("one" "two" "three")) (asked 0))
    (labels ((tape () (ast-graph::ticker-tape ticker))
             (move (seconds &key still (left 100) (right 300))
               ;; As if so much time had gone by
               (when (ast-graph::ticker-time ticker)
                 (setf (ast-graph::ticker-time ticker)
                       (- (get-internal-real-time) (round (* seconds internal-time-units-per-second)))))
               (ast-graph::move-ticker ticker (lambda () (incf asked) tips) left right 10 still))
             (labels-now () (mapcar #'car (tape))))
      (move 0)
      (is (equal '("one" "two" "three") (labels-now)) "It begins at the left")
      (is (= 100 (cdr (first (tape)))))
      (is (= 190 (cdr (second (tape)))) "With room between them")
      (let ((place (cdr (second (tape)))))
        (move 0.1)
        (is (< 7.5 (- place (cdr (second (tape)))) 9) "By time: 8 letters in a second")
        (move 0.05) (move 0.05)
        (is (< 15.5 (- place (cdr (second (tape)))) 18) "However many frames that are"))
      (let ((before (copy-tree (tape))))
        (move 0.2 :still t)
        (is (equal before (tape)))
        (move 5)
        (is (< (- (cdr (second before)) (cdr (second (tape)))) 21) "It doesn't jump after a pause"))
      ;; New tips only come in at the right, and what is there stays.
      (setf tips '("now" "one" "two" "three"))
      (let ((before (tape)))
        (loop repeat 200 until (member "now" (labels-now) :test #'string=)
              do (setf before (copy-tree (tape))) (move 0.05))
        (is (string= "now" (car (first (last (tape))))))
        (is (<= 290 (cdr (first (last (tape)))) 310))
        (is (< 0 (- (cdr (first (last before))) (cdr (find (car (first (last before))) (tape) :key #'car :test #'string=))) 6)))
      ;; What has gone out at the left is forgotten, and all come again.
      (loop repeat 2000 do (move 0.1))
      (is (<= (length (tape)) 5))
      (is (every (lambda (item) (> (+ (cdr item) (* 10 (length (car item)))) 100)) (tape)))
      (setf tips '())
      (loop repeat 100 do (move 0.25))
      (is (null (tape))))))

(test what-was-heard-is-shown-for-a-while
  (let* ((app (app-at (outer))) (voice (ast-graph::make-voice :mode :commands)))
    (flet ((notice () (multiple-value-list (ast-graph::voice-notice app voice)))
           (later (seconds)
             (decf (ast-graph::ticker-since (ast-graph::app-ticker app))
                   (* seconds internal-time-units-per-second))))
      (is (null (first (notice))))
      (ast-graph::take-text app voice "Zoom in.")
      (is (equal '("Heard: Zoom in." nil) (notice)))
      (later 5)
      (is (null (first (notice))) "Then the tips go on")
      (ast-graph::take-text app voice (copy-seq "Zoom in."))
      (is (search "Heard" (first (notice))) "The same once more is new")
      (ast-graph::take-text app voice "Zoom sideways and back.")
      (is (second (notice)))
      (later 5)
      (is-true (first (notice)) "Trouble stays longer")
      (later 5)
      (is (null (first (notice)))))))

;;; Thanks

(test thanks-close-an-explanation
  (let ((app (app-at (load-project "inner") (outer))) (voice (ast-graph::make-voice)) (asked '()))
    (with-replaced (ast-graph::ask-claude (lambda (app claude request then)
                                            (declare (ignore app claude then))
                                            (push request asked)))
      (with-replaced (ast-graph::claude-program (lambda () "claude"))
        (with-replaced (ast-graph::start-control (lambda (app &optional directory)
                                                   (declare (ignore app directory))))
          (with-replaced (ast-graph::stop-control (lambda (app) (declare (ignore app))))
            (flet ((hears (text) (ast-graph::take-text app voice text))
                   (code () (ast-graph::show-source app (node (ast-graph::current-graph app) "run")))
                   (early (text) (ast-graph::complete-p app voice text))
                   (drive-close ()
                     (ast-graph::drive app (find "close" ast-graph::*remote-commands* :test #'string=
                                                 :key #'ast-graph::remote-command-name)
                                       ""))
                   (quiet-p () (and (null (ast-graph::voice-heard voice))
                                    (null (ast-graph::voice-trouble voice)))))
              (dolist (text '("Thanks." "Thank you." "Thank you very much." "Thanks, Claude." "Okay, thanks."
                              "Thank you, Claude!" "Claude, thanks." "View command. Thanks." "Thanks. Over."
                              "Close it." "Close." "Close the box."))
                (code)
                (hears text)
                (is (null (ast-graph::app-popup app)) "~A" text)
                (is (eq :commands (ast-graph::voice-mode voice)) "~A" text)
                ;; With nothing to close, it does nothing.
                (setf (ast-graph::voice-heard voice) nil)
                (hears text)
                (is (quiet-p) "~A" text))
              ;; An answer, a value and a call too
              (ast-graph::show-answer app "What is it?" "A test.")
              (is (search "thanks" (first (ast-graph::voice-tips app voice))))
              (is (early "Thanks."))
              (is (early "Thank you, Claude."))
              (is (not (early "Close.")))
              (is (not (early "Thanks for the")))
              (hears "Thanks.")
              (is (null (ast-graph::app-popup app)))
              (is (not (early "Thanks.")))
              (is (not (search "thanks" (first (ast-graph::voice-tips app voice)))))
              ;; Politeness after a command, which isn't slower for it
              (code)
              (hears "Zoom in on helper, thanks.")
              (is (string= "helper" (node-label (selected app))))
              (is-true (ast-graph::app-popup app))
              (is (not (ast-graph::may-go-on-p "hide unused code")))
              ;; Claude never gets the thanks, but all else.
              (hears "Claude, what is this?")
              (is (equal '("what is this?") asked))
              (ast-graph::show-answer app "What is this?" "A test.")
              (is (early "Thanks."))
              (hears "Thanks.")
              (is (null (ast-graph::app-popup app)))
              (hears "Thank you.")
              (is (= 1 (length asked)))
              (is (eq :claude (ast-graph::voice-mode voice)))
              (hears "Close it.")
              (is (equal "Close it." (first asked)) "There is nothing to close, so Claude gets it")
              (hears "Thanks. What calls it?")
              (is (equal "Thanks. What calls it?" (first asked)))
              ;; While it works, thanks close nothing and stop nothing.
              (ast-graph::show-answer app "What is this?" "A test.")
              (setf (ast-graph::claude-process (ast-graph::voice-claude voice)) :at-work)
              (is (not (early "Thanks.")))
              (hears "Thanks.")
              (is-true (ast-graph::app-popup app))
              (is (quiet-p))
              (is (eq :at-work (ast-graph::claude-process (ast-graph::voice-claude voice))))
              (is (not (ast-graph::claude-stopped (ast-graph::voice-claude voice))))
              (setf (ast-graph::claude-process (ast-graph::voice-claude voice)) nil
                    (ast-graph::voice-mode voice) :commands)
              ;; Questions, and what isn't an explanation, stay.
              (dolist (text '("Thanks." "Close it."))
                (ast-graph::choose app "Run it? " (list (cons "Yes" #'identity) (cons "No" #'identity)))
                (hears text)
                (is-true (app-minibuffer app))
                (is-true (ast-graph::app-popup app) "The box under a question")
                (is (quiet-p))
                (setf (app-minibuffer app) nil)
                (hears "Zoom in on helpr.")
                (is-true (app-minibuffer app) "Which one?")
                (hears text)
                (is-true (app-minibuffer app))
                (is (quiet-p))
                (setf (app-minibuffer app) nil)
                (setf (ast-graph::app-popup app) (ast-graph::make-popup :title "The tests passed"))
                (hears text)
                (is-true (ast-graph::app-popup app))
                (setf (ast-graph::app-popup app) (ast-graph::make-microphone-panel))
                (hears text)
                (is-true (ast-graph::app-popup app))
                (setf (ast-graph::app-popup app) nil)
                (code))
              ;; For another program
              (setf (ast-graph::voice-heard voice) nil)
              (drive-close)
              (is (null (ast-graph::app-popup app)))
              (signals error (drive-close)))))))))

(test a-noise-takes-no-notice-away
  (let ((app (app-at (outer))) (voice (ast-graph::make-voice)))
    (ast-graph::take-text app voice "Zoom sideways and back.")
    (let ((trouble (ast-graph::voice-trouble voice)))
      (is-true trouble)
      (ast-graph::take-text app voice "")
      (is (eq trouble (ast-graph::voice-trouble voice))))))

;;; Listening only while the window has the keyboard

(defun call-with-listener (function &key (text "Pan left.") (ours (constantly t)))
  "Run a listening thread with a microphone and a recognizer that are stand-ins. Calls FUNCTION
with the app, its voice, and a function that says which microphones were opened and closed, latest
first. While SPEAK is true, which the fourth argument sets, someone speaks. The fifth sets whether the
recognizer has finished."
  (let* ((app (app-at (outer))) (voice (ast-graph::make-voice)) (log '()) (speak nil) (done t)
         (ast-graph::*trial-frames* 2))
    (setf (ast-graph::app-voice app) voice)
    (with-replaced (ast-graph::open-chosen-microphone (lambda (app name)
                                                        (declare (ignore app name))
                                                        (push :open log) 1))
      (with-replaced (ast-graph::close-microphone (lambda (device)
                                                    (declare (ignore device))
                                                    (push :closed log)))
        (with-replaced (ast-graph::drop-sound #'identity)
          (with-replaced (ast-graph::take-microphone (constantly nil))
            (with-replaced (ast-graph::microphone-ours-p ours)
              (with-replaced (ast-graph::keep-ready (constantly nil))
                (with-replaced (ast-graph::dismiss #'identity)
                  (with-replaced (ast-graph::read-frame
                                  (lambda (device buffer)
                                    (declare (ignore device buffer))
                                    (sleep 0.002)
                                    (first (sound 0.03 (if speak 5000 60)))))
                    (with-replaced (ast-graph::begin-trial
                                    (lambda (voice model samples)
                                      (declare (ignore model samples))
                                      (let ((scribe (ast-graph::make-scribe :given t)))
                                        (setf (ast-graph::voice-trial voice) scribe)
                                        (bt:make-thread
                                         (lambda ()
                                           (loop until done do (sleep 0.005))
                                           (setf (ast-graph::scribe-text scribe) text
                                                 (ast-graph::scribe-done scribe) t))))))
                      (let ((thread (bt:make-thread
                                     (lambda ()
                                       (ast-graph::listen-until-stopped app voice #p"model")))))
                        (unwind-protect
                             (funcall function app voice (lambda () log)
                                      (lambda (value) (setf speak value))
                                      (lambda (value) (setf done value)))
                          (setf done t (ast-graph::voice-stop voice) t)
                          (bt:join-thread thread))
                        log))))))))))))

(defun window-event (app name)
  (ast-graph::handle-window-event
   app (ecase name
         (:gained sdl2-ffi:+sdl-windowevent-focus-gained+)
         (:lost sdl2-ffi:+sdl-windowevent-focus-lost+)
         (:minimized sdl2-ffi:+sdl-windowevent-minimized+)
         (:resized sdl2-ffi:+sdl-windowevent-size-changed+))
   800 600))

(test listening-only-with-the-keyboard
  (let ((log (call-with-listener
              (lambda (app voice log speak done)
                (declare (ignore speak done))
                (flet ((state-p (state) (wait-until app (lambda () (eq state (ast-graph::voice-state voice))))))
                  (is-true (wait-until app (lambda () (equal '(:open) (funcall log)))))
                  (window-event app :resized)
                  (is (null (ast-graph::voice-paused-p voice)))
                  (dolist (event '(:lost :minimized))
                    (window-event app event)
                    (is-true (ast-graph::voice-paused-p voice) "At once")
                    (is (string= "PAUSED" (ast-graph::describe-voice voice)))
                    (is (search "Paused" (ast-graph::describe-sound voice)))
                    (is-true (wait-until app (lambda () (eq :closed (first (funcall log))))))
                    (is-true (state-p :paused))
                    (is (eq voice (ast-graph::app-voice app)) "It is still turned on")
                    (window-event app :gained)
                    (is-true (wait-until app (lambda () (eq :open (first (funcall log))))))
                    (is-true (state-p :listening))
                    (is (string= "LISTENING" (ast-graph::describe-voice voice))))
                  ;; A flicker doesn't close it.
                  (window-event app :lost)
                  (sleep 0.05)
                  (window-event app :gained)
                  (is (null (wait-until-later app (lambda () (eq :closed (first (funcall log))))))))))))
    (is (equal '(:closed :open :closed :open :closed :open) log) "Closed at the end")))

(test what-is-said-when-the-keyboard-goes
  (let ((taken '()))
    (flet ((left () (count "Pan left." taken :test #'string=)))
      (with-replaced (ast-graph::take-text (lambda (app voice text)
                                             (declare (ignore app voice))
                                             (push text taken)))
        (call-with-listener
         (lambda (app voice log speak done)
           (declare (ignore log))
           (flet ((say-it ()
                    (funcall speak t) (sleep 0.1) (funcall speak nil))
                  (hearing-p ()
                    (wait-until app (lambda () (eq :hearing (ast-graph::voice-state voice))))))
             (say-it)
             (is-true (wait-until app (lambda () (= 1 (left)))))
             ;; In the middle of a word, even if the window has it back at once
             (funcall speak t)
             (is-true (hearing-p))
             (window-event app :lost)
             (funcall speak nil)
             (sleep 0.05)
             (window-event app :gained)
             (is (null (wait-until-later app (lambda () (< 1 (left))))))
             ;; While it is being written down
             (funcall done nil)
             (say-it)
             (is-true (wait-until app (lambda () (eq :thinking (ast-graph::voice-state voice)))))
             (window-event app :lost)
             (funcall done t)
             (is (null (wait-until-later app (lambda () (< 1 (left))))))
             (say-it)                   ; to another window
             (window-event app :gained)
             (is (null (wait-until-later app (lambda () (< 1 (left))))))
             ;; When it is written down already, but not done yet
             (say-it)
             (loop repeat 100
                   until (ast-graph::app-results app) do (sleep 0.01))
             (sleep 0.3)
             (window-event app :lost)
             (window-event app :gained)
             (is (null (wait-until-later app (lambda () (< 1 (left))))))
             ;; And then it hears again.
             (say-it)
             (is-true (wait-until app (lambda () (= 2 (left))))))))))))

(test two-viewers-that-listen
  (let ((ours t))
    (call-with-listener
     (lambda (app voice log speak done)
       (declare (ignore speak done))
       (is-true (wait-until app (lambda () (funcall log))))
       (setf ours nil)
       (is-true (wait-until app (lambda () (eq :closed (first (funcall log))))))
       (is (search "Another viewer listens" (app-message app)))
       (is (eq voice (ast-graph::app-voice app)))
       (setf ours t)
       (window-event app :gained)
       (is-true (wait-until app (lambda () (eq :open (first (funcall log)))))))
     :ours (lambda () ours))))

(test claude-goes-on-without-the-keyboard
  (let ((controls '()) (stopped 0))
    (with-replaced (ast-graph::start-control (lambda (app &optional directory)
                                               (declare (ignore app directory))
                                               (push :on controls)))
      (with-replaced (ast-graph::stop-control (lambda (app) (declare (ignore app)) (push :off controls)))
        (with-replaced (ast-graph::stop-claude (lambda (claude)
                                                 (setf (ast-graph::claude-process claude) nil)
                                                 (incf stopped)))
          (with-replaced (ast-graph::claude-program (lambda () "claude"))
            (let* ((app (app-at (outer))) (voice (ast-graph::make-voice)) (claude (ast-graph::voice-claude voice)))
              (setf (ast-graph::app-voice app) voice)
              ;; Without a request, that ends as with "view command".
              (ast-graph::speak-to app voice :claude)
              (window-event app :lost)
              (is (eq :commands (ast-graph::voice-mode voice)))
              (is (equal '(:off :on) controls))
              (window-event app :gained)
              (ast-graph::speak-to app voice :claude)
              (setf (ast-graph::claude-process claude) :at-work stopped 0)
              (window-event app :lost)
              (is (eq :commands (ast-graph::voice-mode voice)) "What is said later is for commands")
              (ast-graph::leave-claude-in-time app voice)
              (is (= 0 stopped))
              (is (eq :on (first controls)) "It can still drive")
              (window-event app :gained)
              (is (search "Claude is still at work" (first (ast-graph::voice-tips app voice))))
              ;; Once it has answered, it can't any more.
              (setf (ast-graph::claude-process claude) nil)
              (ast-graph::leave-claude-in-time app voice)
              (is (eq :off (first controls)))
              ;; Turning the microphone off ends it as well.
              (ast-graph::speak-to app voice :claude)
              (setf (ast-graph::claude-process claude) :at-work)
              (window-event app :lost)
              (ast-graph::stop-voice app)
              (is (eq :off (first controls)))
              (is (null (ast-graph::claude-process claude)))
              ;; Nothing turns it on again.
              (window-event app :gained)
              (is (null (ast-graph::app-voice app))))))))))

(test the-closing-word
  (flet ((closed (text rest ends)
           (is (equal (list rest ends)
                      (multiple-value-list (ast-graph::without-closing-word text)))
               "~A" text)))
    (closed "Pan left, over." "Pan left" t)
    (closed "Zoom in on path reset. Over!" "Zoom in on path reset" t)
    (closed "over" "" t)
    (closed "Zoom in on handover." "Zoom in on handover." nil)
    (closed "Hand over the list." "Hand over the list." nil)))

(defun hear-aloud (app voice sounds &key (texts '()) (frames 20))
  "Have the listener hear SOUNDS, lists of seconds and loudness, in real time with a stand-in
that writes down TEXTS one after the other. Returns when each was taken, in frames."
  (let ((ear (ast-graph::make-ear)) (taken '()) (count 0) (begun 0))
    (with-replaced (ast-graph::take-text (lambda (app voice text)
                                           (declare (ignore app voice))
                                           (push (list text count) taken)))
      (with-replaced (ast-graph::begin-trial
                      (lambda (voice model samples)
                        (declare (ignore model samples))
                        (incf begun)
                        (setf (ast-graph::voice-trial voice)
                              (ast-graph::make-scribe :given t))))
        (with-replaced (ast-graph::dismiss #'identity)
          (loop for (seconds level) in sounds
                do (dolist (frame (sound seconds level))
                     (incf count)
                     (let ((trial (ast-graph::voice-trial voice)))
                       ;; It takes 20 frames, 0.6 s, or as many as FRAMES.
                       (when trial
                         (setf (ast-graph::scribe-seconds trial)
                               (1+ (or (ast-graph::scribe-seconds trial) 0)))
                         (when (= frames (ast-graph::scribe-seconds trial))
                           (setf (ast-graph::scribe-text trial) (pop texts)
                                 (ast-graph::scribe-done trial) t))))
                     (let ((trial (ast-graph::voice-trial voice)))
                       (when (and trial (not (ast-graph::scribe-done trial))
                                  (>= (ast-graph::ear-quiet ear)
                                      (1- (ast-graph::ear-pause ear))))
                         (setf (ast-graph::scribe-text trial) (pop texts)
                               (ast-graph::scribe-done trial) t)))
                     (ast-graph::take-frame app voice #p"model" ear frame)
                     (ast-graph::run-results app)))
          (values (reverse taken) begun))))))

(test where-a-command-ends
  (let ((app (app-at (outer))))
    (flet ((hear (mode texts &rest sounds)
             (multiple-value-list
              (hear-aloud app (ast-graph::make-voice :mode mode) sounds :texts texts))))
      ;; 1 s is 33 frames. A command ends with a pause of 22 of them.
      (destructuring-bind (((text when)) begun)
          (hear :commands '("Pan left.") '(1 60) '(1 5000) '(4 60))
        (is (string= "Pan left." text))
        (is (= 1 begun))
        ;; The stand-in is slower than the pause, and until its text is there, this could be the
        ;; beginning of something for Claude.
        (is (<= 90 when 98)))
      ;; What goes on after a short pause is written down once more, as a whole.
      (destructuring-bind (((text when)) begun)
          (hear :commands '("Zoom in on helper.") '(1 60) '(0.6 5000) '(0.4 60) '(0.6 5000) '(4 60))
        (declare (ignore when))
        (is (string= "Zoom in on helper." text))
        (is (= 2 begun)))
      ;; Claude waits longer, but not after the closing word.
      (destructuring-bind (((text when)) begun)
          (hear :claude '("What is this?") '(1 60) '(1 5000) '(4 60))
        (declare (ignore text begun))
        (is (<= 147 when 153)))
      (destructuring-bind (((text when)) begun)
          (hear :claude '("What is this, over.") '(1 60) '(1 5000) '(4 60))
        (declare (ignore begun))
        (is (string= "What is this, over." text))
        (is (<= 90 when 98)))
      ;; Someone who begins with Claude has as long, and "view command" ends that sooner.
      (is (<= 147 (second (first (first (hear :commands '("Claude, what") '(1 60) '(1 5000)
                                              '(4 60)))))
              153))
      (is (<= 86 (second (first (first (hear :claude '("View command.") '(1 60) '(1 5000) '(4 60)))))
              98))
      ;; "Claude" and a second of thinking are one request with what follows.
      (destructuring-bind (((text when)) begun)
          (hear :commands '("Claude," "Claude, what is this?") '(1 60) '(0.6 5000) '(1.2 60)
                '(0.6 5000) '(4 60))
        (declare (ignore when))
        (is (= 2 begun))
        (is (string= "Claude, what is this?" text))))))

(test complete-commands-need-no-pause
  ;; The stand-in takes 5 frames here, about as long as Parakeet.
  (let ((app (app-at (outer))))
    (flet ((hear (texts &rest sounds)
             (hear-aloud app (ast-graph::make-voice) sounds :texts texts :frames 5)))
      ;; The sound ends at frame 67.
      (destructuring-bind ((text when)) (hear '("Zoom in on helper.") '(1 60) '(1 5000) '(4 60))
        (is (string= "Zoom in on helper." text))
        (is (<= 78 when 84)))
      (dolist (text '("Zoom in." "Zoom in on help." "Pan left."))
        (is (<= 86 (second (first (hear (list text) '(1 60) '(1 5000) '(4 60)))) 92) "~A" text))
      ;; What follows is something new, and the command is done once.
      (is (equal '("Zoom in on helper." "or what do you think")
                 (mapcar #'first (hear '("Zoom in on helper." "or what do you think")
                                       '(1 60) '(1 5000) '(0.6 60) '(1 5000) '(4 60)))))
      ;; If speech goes on before it is written down, the command isn't done by itself.
      (is (equal '("Zoom in on helper functions")
                 (mapcar #'first (hear '("Zoom in on helper functions")
                                       '(1 60) '(1 5000) '(0.33 60) '(1 5000) '(4 60))))))))

(test running-only-the-tests
  (call-with-project-copy
   (lambda (directory)
     (with-open-file (out (uiop:subpathname directory "small.asd") :direction :output
                                                                   :if-exists :supersede)
       (format out "(defsystem \"small\" :components ((:file \"small\"))~@
                    :perform (test-op (o c) (format t \"Pass: 3 Fail: 2~~%\")))"))
     (let ((result (ast-graph::run-job
                    (load-project (uiop:native-namestring (uiop:subpathname directory "small.asd")))
                    :test :new #'identity)))
       (is (null (getf result :failure)))
       (is (search "Fail: 2" (getf result :said)))
       (is (zerop (getf result :samples)))))))

(test what-test-suites-say
  (flet ((failures (text) (ast-graph::failures-in text)))
    (is (null (failures "done")))
    (is (= 0 (failures "Did 3 checks. Pass: 3 (100%) Fail: 0 ( 0%)")))
    (is (= 2 (failures "Pass: 1 (33%)~% Fail: 2 (67%)")))
    (is (= 4 (failures "12 passed, 4 tests failed")))
    (is (= 0 (failures "All tests passed.")))))

(test class-view
  (call-with-source
   (lambda (project)
     (let* ((app (app-at project)) (visit (first (app-visits app)))
            (graph (ast-graph::visit-graph visit))
            (places (map 'list #'ast-graph::node-position (graph-nodes graph))))
       (flet ((x (label) (node-x (node (ast-graph::current-graph app) label))))
         (press app "c")
         (is (equal '("a" "b" "c" "d" "error" "loop1" "loop2" "s" "s2" "trouble")
                    (shown-labels app)))
         (is (equal '(("b" "a") ("c" "b") ("d" "c") ("d" "a") ("s2" "s") ("trouble" "error"))
                    (remove-if (lambda (pair) (search "loop" (first pair)))
                               (sort (edges-of (ast-graph::current-graph app) :inherits)
                                     #'string< :key #'first))))
         (is (< (x "a") (x "b") (x "c") (x "d")))
         (press app "w")
         (is (search "press f first" (app-message app)))
         (press app "g")
         (is (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
         (is (= 10 (length (shown-labels app))))
         (press app "C-n" "f")
         (is (member "d" (shown-labels app) :test #'string=))
         (press app "f" "c" "c")
         (is (equal places (map 'list #'ast-graph::node-position
                                (graph-nodes (ast-graph::current-graph app))))))))
   "(defclass a () ())" "(defclass b (a) ())" "(defclass c (b) ())" "(defclass d (c a) ())"
   "(define-condition trouble (error) ())" "(defstruct s x)" "(defstruct (s2 (:include s)) y)"
   "(deftype small () '(integer 0 5))" "(defun make () (make-instance 'a))"
   "(defclass loop1 (loop2) ())" "(defclass loop2 (loop1) ())")
  (let ((app (app-at (outer))))
    (press app "c")
    (is (search "defines no classes" (app-message app)))
    (is (null (ast-graph::visit-circle (first (app-visits app)))))))

(defun marked (app)
  "The labels of what is marked, in order."
  (let ((marks (ast-graph::visit-marks (first (app-visits app)))))
    (and marks (mapcar #'node-label (ast-graph::marks-order marks)))))

(test unused-definitions
  (call-with-source
   (lambda (project)
     (let ((app (app-at project)))
       (press app "u")
       (is (equal '("recursive" "*unused*" "dead" "by-name" "skipped") (marked app)))
       (press app "C-n" "C-n")
       (is (string= "*unused*" (node-label (selected app))))
       (press app "u")
       (is (null (marked app)))))
   "(defpackage :p (:use :cl) (:export #:main #:api))" "(in-package :p)"
   "(defun main () (helper) (setf (place 1) 2) (funcall (find-symbol \"BY-NAME\")))"
   "(defmacro api ())" "(defun helper ())" "(defun (setf place) (new x) (list new x))"
   "(defun place (x) x)" "(defun recursive () (recursive))" "(defvar *unused*)"
   "(defclass dead () ((a :accessor dead-a)))" "(defun by-name ())"
   "(defmethod print-object ((d t) s) s)" "(def-something odd ())" "(helper)"
   "(defun in-macrolet ())"
   "(macrolet ((make (name) `(defun ,name () (in-macrolet)))) (make one) (defun main2 ()))"
   "(defun skipped ())" "#+no-such-feature (skipped)" "(defun car (x) (main2))"))

(defun call-with-repository (function)
  "Call FUNCTION with a new git repository, and a function that runs git there."
  (uiop:with-temporary-file (:pathname temporary)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A-git" (uiop:native-namestring temporary)))))
      (ensure-directories-exist directory)
      (unwind-protect
           (flet ((git (&rest arguments)
                    (uiop:run-program (list* "git" "-C" (uiop:native-namestring directory)
                                             "-c" "user.name=t" "-c" "user.email=t@example.org"
                                             "-c" "commit.gpgsign=false" arguments))))
             (git "init" "-q")
             (funcall function directory #'git))
        (uiop:delete-directory-tree directory :validate t)))))

(test changes-since-a-commit
  (call-with-repository
   (lambda (directory git)
     (flet ((put (name &rest lines)
              (with-open-file (out (merge-pathnames name directory)
                                   :direction :output :if-exists :supersede)
                (format out "~{~A~%~}" lines)))
            (commit (message)
              (funcall git "add" "-A") (funcall git "commit" "-q" "-m" message)))
       (put "p.asd" "(defsystem \"p\" :serial t :components ((:file \"a\") (:file \"b\")))")
       (put "a.lisp" "(defun same (x) x)" "(defun edited () 1)" "(defun moves () 2)"
            "(defun gone ())")
       (put "b.lisp" "(defun user () (edited))")
       (commit "first")
       (let ((app nil))
         (flet ((compare (text)
                  (press app "d")
                  (is-true (app-minibuffer app))
                  (loop for char across text do (press app (string char)))
                  (press app "RET")
                  (wait-until app (lambda () (not (search "Comparing" (app-message app))))))
                (open-project ()
                  (setf app (app-at (load-project (uiop:native-namestring directory))))))
           (open-project)
           (compare "")
           (is (null (marked app)))
           (is (search "Nothing in this project" (app-message app)))
           ;; A repository can name programs for git to run. None of them may run.
           (let ((trap (uiop:native-namestring (merge-pathnames "ran" directory))))
             (put ".gitattributes" "*.lisp filter=trap diff=trap")
             (dolist (key '("filter.trap.clean" "diff.trap.command" "diff.trap.textconv"
                            "core.fsmonitor" "gpg.program"))
               (funcall git "config" key (format nil "touch ~A; cat" trap)))
             (funcall git "config" "log.showSignature" "true"))
           (put "a.lisp" "(defun  same (x)" "  x)" "(defun new () 0)" "(defun edited () 10)")
           (put "b.lisp" "(defun user () (edited))" "(defun moves () 2)")
           (open-project)
           (compare "")
           (is (equal '("new" "edited") (marked app)))
           (is (search "Removed: gone" (app-message app)))
           (is (not (uiop:file-exists-p (merge-pathnames "ran" directory))))
           (dolist (key '("filter.trap.clean" "core.fsmonitor")) (funcall git "config" "--unset" key))
           (let ((marks (ast-graph::visit-marks (first (app-visits app)))))
             (is (gethash (node (ast-graph::current-graph app) "user")
                          (ast-graph::marks-nodes marks)))
             (is (= 3 (hash-table-count (ast-graph::marks-nodes marks)))))
           (commit "second")
           (press app "d")
           (is (null (marked app)))
           (compare "")
           (is (null (marked app)))
           (compare "HEAD~1")
           (is (equal '("new" "edited") (marked app)))
           (press app "g")
           (is (wait-until app (lambda () (null (ast-graph::app-loading app)))))
           (is (equal '("new" "edited") (marked app)))
           (press app "d")
           (compare "--output=x")
           (is (search "There is no commit" (app-message app))))))))
  (call-with-source
   (lambda (project)
     (let ((app (app-at project)))
       (press app "d")
       (is (search "not in a git repository" (app-message app)))))
   "(defun a ())"))

(test comparing-timings
  (uiop:with-temporary-file (:pathname before :type "timings")
    (uiop:with-temporary-file (:pathname later :type "timings")
      (mapc #'delete-file (list before later))
      (labels ((name (file) (uiop:native-namestring file))
               (save (file helper runs &optional (work "test suite"))
                 (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
                   (receive app (ast-graph::app-job app)
                            `((,helper ("OUTER" "HELPER") ("OUTER" "RUN"))
                              (400 ("INNER" "MEASURE") ("OUTER" "RUN")))
                            #'ast-graph::show-progress 2.0)
                   (setf (ast-graph::profile-runs (ast-graph::visit-profile visit)) runs
                         (ast-graph::profile-work (ast-graph::visit-profile visit)) work)
                   (when (probe-file file) (delete-file file))
                   (ast-graph::save-timings app visit (name file))))
               (compare ()
                 (let ((app (app-at (outer))))
                   (ast-graph::open-timings
                    app (name later)
                    :then (lambda (visit) (ast-graph::compare-timings app visit (name before))))
                   (values app (first (app-visits app)))))
               (change (visit from to)
                 (gethash (find-if (lambda (edge)
                                     (and (string= from (node-label (edge-from edge)))
                                          (string= to (node-label (edge-to edge)))))
                                   (graph-edges (ast-graph::visit-graph visit)))
                          (ast-graph::comparison-edges
                           (ast-graph::profile-comparison (ast-graph::visit-profile visit))))))
        ;; HELPER takes a quarter of the time it took. The work ran twice the second time.
        (save before 400 1) (save later 200 2)
        (multiple-value-bind (app visit) (compare)
          (let ((helper (change visit "run" "helper")) (inner (change visit "run" "inner")))
            (is (near 0.5 (ast-graph::change-before helper)))
            (is (near 0.125 (ast-graph::change-now helper)))
            (is (equal ast-graph::*faster-color* (ast-graph::change-color helper)))
            (is (near 0.25 (ast-graph::change-now inner))))
          (is (search "A whole run is 2.7x faster" (app-message app)))
          (is (null (ast-graph::saved-profile-names)))
          (press app "C-c" "c")
          (is (null (ast-graph::profile-comparison (ast-graph::visit-profile visit))))
          (press app "C-c" "c")
          (is (search "no saved timings yet" (app-message app))))
        ;; Without knowing how much work it was, only shares can be compared.
        (save later 200 nil)
        (multiple-value-bind (app visit) (compare)
          (is (near 0.333 (ast-graph::change-now (change visit "run" "helper"))))
          (is (equal ast-graph::*slower-color*
                     (ast-graph::change-color (change visit "run" "inner"))))
          (is (search "compare parts" (app-message app))))
        ;; Small differences are no news.
        (save later 390 1)
        (multiple-value-bind (app visit) (compare)
          (is (not (ast-graph::change-clear (change visit "run" "helper"))))
          (is (search "No clear change" (app-message app)))
          (is (search "No definition" (app-message app))))
        ;; What takes no time any more still has its line.
        (save later 0 1)
        (multiple-value-bind (app visit) (compare)
          (is (zerop (ast-graph::change-now (change visit "run" "helper"))))
          (ast-graph::select app (node (ast-graph::visit-graph visit) "helper"))
          (is (search "nothing any more" (app-message app))))))))

(test memory-in-a-new-lisp
  ;; Both allocate as much, in arrays that are smaller and larger than a sample.
  (call-with-source
   (lambda (project)
     (let* ((result (ast-graph::run-job project "(run)" :new #'identity))
            (graph (build-graph project '()))
            (profile (ast-graph::apply-samples graph project (getf result :memory))))
       (is (null (getf result :failure)))
       (is (< 20 (getf result :memory-samples)))
       (is-true profile)
       (flet ((share (label) (gethash (node graph label) (ast-graph::profile-nodes profile) 0)))
         (is (< 0.35 (share "small") 0.65))
         (is (< 0.35 (share "big") 0.65))
         (is (< 0.95 (share "run"))))))
   "(defvar *kept* nil)
(defun bytes (n) (make-array n :element-type '(unsigned-byte 8)))
(defun small () (loop repeat 4000 do (setf *kept* (bytes 1000))) t)
(defun big () (setf *kept* (bytes 4000000)) t)
(defun run () (list (small) (big)))"))

(test switching-to-memory
  (uiop:with-temporary-file (:pathname before :type "timings")
    (uiop:with-temporary-file (:pathname later :type "timings")
      (mapc #'delete-file (list before later))
      (labels ((name (file) (uiop:native-namestring file))
               (run-profile (helper)
                 (multiple-value-bind (app visit) (profiled-app (ast-graph::make-job))
                   (when helper
                     (ast-graph::show-progress
                      app (ast-graph::app-job app)
                      (list :seconds 1.0 :traces *traces* :memory-samples 400
                            :memory `((,(* helper 1000000) ("OUTER" "HELPER") ("OUTER" "RUN"))
                                      (100000000 ("INNER" "MEASURE") ("OUTER" "RUN"))))))
                   (setf (ast-graph::profile-runs (ast-graph::visit-profile visit)) 1
                         (ast-graph::profile-work (ast-graph::visit-profile visit)) "(run)")
                   (values app visit)))
               (save (file helper)
                 (when (probe-file file) (delete-file file))
                 (multiple-value-bind (app visit) (run-profile helper)
                   (ast-graph::save-timings app visit (name file))))
               (compare ()
                 (let ((app (app-at (outer))))
                   (ast-graph::open-timings
                    app (name later)
                    :then (lambda (visit) (ast-graph::compare-timings app visit (name before))))
                   (values app (ast-graph::visit-profile (first (app-visits app)))))))
        (multiple-value-bind (app visit) (run-profile 300)
          (let ((graph (ast-graph::visit-graph visit)) (profile (ast-graph::visit-profile visit)))
            (is (near 0.3 (edge-share graph profile "run" "helper")))
            (press app "C-c" "m")
            (is (near 0.75 (edge-share graph profile "run" "helper")))
            (ast-graph::activate app (node graph "helper"))
            (is (search "of the memory" (app-message app)))
            (press app "C-g" "C-c" "m")
            (is (near 0.3 (edge-share graph profile "run" "helper")))))
        ;; Only CPU time, as when attached or saved by an earlier version.
        (multiple-value-bind (app visit) (run-profile nil)
          (press app "C-c" "m")
          (is (search "only in a new Lisp" (app-message app)))
          (is (eq :time (ast-graph::profile-measure (ast-graph::visit-profile visit)))))
        (save before 300) (save later 100)
        (multiple-value-bind (app profile) (compare)
          (is (search "No clear change in the time" (app-message app)))
          (press app "C-c" "m")
          (is (search "allocates 2.0x less" (app-message app)))
          (is (= 500000 (ast-graph::comparison-unit (ast-graph::profile-comparison profile)))
              "Bytes for each sample")
          (press app "C-c" "m")
          (is (search "No clear change in the time" (app-message app))))
        (save before nil)
        (multiple-value-bind (app profile) (compare)
          (press app "C-c" "m")
          (is (search "can't be compared" (app-message app)))
          (is (eq :time (ast-graph::profile-measure profile))))))))

(defun call-with-empty-data (function)
  "Call FUNCTION with a new directory for what is saved, away from the user's own."
  (uiop:with-temporary-file (:pathname temporary)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A-data" (uiop:native-namestring temporary)))))
      (ensure-directories-exist directory)
      (unwind-protect (let ((ast-graph::*data-directory* directory)) (funcall function))
        (uiop:delete-directory-tree directory :validate t)))))

(defun call-with-systems (function &rest files)
  "Call FUNCTION in a directory with FILES, a list of names and their lines. Their .asd
files are known."
  (uiop:with-temporary-file (:pathname temporary)
    (let ((directory (uiop:ensure-directory-pathname
                      (concatenate 'string (uiop:native-namestring temporary) "-systems"))))
      (ensure-directories-exist directory)
      (unwind-protect
           (progn
             (loop for (name . lines) in files
                   do (with-open-file (out (merge-pathnames name directory) :direction :output)
                        (format out "~{~A~%~}" lines)))
             (dolist (asd (directory (merge-pathnames "*.asd" directory)))
               (ast-graph::open-asd asd))
             (funcall function directory))
        (uiop:delete-directory-tree directory :validate t)))))

(test why-a-project-does-not-compile
  (call-with-systems
   (lambda (directory)
     (declare (ignore directory))
     (let* ((project (load-project "cv-broken"))
            (result (ast-graph::run-job project "(f)" :new #'identity))
            (app (app-at project)))
       (is (search "broken" (getf result :failure)))
       (is (search "unknown block" (getf result :details)))
       (is (not (search "caught" (getf result :details))))
       (ast-graph::say-failure app result)
       (is (search "It did not compile: " (app-message app)))
       (is-true (ast-graph::popup-lines (ast-graph::app-popup app)))
       (press app "C-g")
       (is (null (ast-graph::app-popup app)))
       (ast-graph::say-failure app '(:failure "It stopped" :details nil))
       (is (string= "It stopped" (app-message app)))
       (is (null (ast-graph::app-popup app)))))
   '("cv-broken.asd" "(defsystem \"cv-broken\" :depends-on (\"uiop\")"
     "  :components ((:file \"fine\") (:file \"broken\")))")
   '("fine.lisp" "(defpackage :cv-broken (:use :cl))" "(in-package :cv-broken)" "(defun g () 1)")
   '("broken.lisp" "(in-package :cv-broken)" "(defun f () (return-from \"g\" 1))")))

;; This is in a function, because the runner's package doesn't exist before that is loaded.
(defun call-with-runner (function)
  (unless (find-package :cloud-view-runner) (load ast-graph::*profile-runner*))
  (funcall function))

(test only-the-project-is-compiled-elsewhere
  ;; A library may have changed how ASDF names the usual cache. What is loaded stays valid.
  (call-with-runner
   (lambda ()
     (asdf:ensure-output-translations)
     (let* ((job (find-symbol "*JOB*" :cloud-view-runner))
            (usual (asdf:apply-output-translations (fixture "inner/a.fasl")))
            (cache (uiop:ensure-directory-pathname (nowhere "cache")))
            (odd (list (list (list (merge-pathnames "**/*.*" (fixture ""))
                                   (merge-pathnames "**/*.*" (pathname (nowhere "odd/")))))))
            (asdf/output-translations:*output-translations* odd))
       (is (not (equal usual (asdf:apply-output-translations (fixture "inner/a.fasl")))))
       (progv (list job) (list (list :cache (uiop:native-namestring cache)))
         (uiop:symbol-call
          :cloud-view-runner :call-with-own-cache "cloud-view"
          (lambda ()
            (is (uiop:subpathp (asdf:apply-output-translations
                                (asdf:system-relative-pathname "cloud-view" "src/a.fasl"))
                               cache)))))
       ;; It is put back, and was not made anew.
       (is (eq odd asdf/output-translations:*output-translations*))))))

(defun current-marks (app) (ast-graph::visit-marks (first (app-visits app))))

(defun shown-node (app label) (node (ast-graph::current-graph app) label))

(defun done-looking (app)
  (wait-until app (lambda ()
                    (let ((circle (ast-graph::visit-circle (first (app-visits app)))))
                      (and circle (ast-graph::impact-done (ast-graph::circle-about circle)))))))

(test impact-of-a-change
  (call-with-empty-data
   (lambda ()
     (call-with-systems
      (lambda (directory)
        (declare (ignore directory))
        (let* ((app (app-at (load-project "impact-base"))) (visit (first (app-visits app)))
               (graph (ast-graph::visit-graph visit))
               (places (map 'list #'ast-graph::node-position (graph-nodes graph))))
          ;; IMPACT-MID is only found because IMPACT-TOP needs it.
          (ast-graph::write-search-list '("impact-top" "alexandria" "no-such-system"))
          (press app "a")
          (is (search "Select the definition" (app-message app)))
          (ast-graph::select app (node graph "core"))
          (press app "a")
          (is (equal '("core" "near" "place" "far" "test in-here") (marked app)))
          (is-true (done-looking app))
          (is (search "affect 2 direct, 1 indirect, 2 other projects, 3 tests"
                      (ast-graph::marks-title (current-marks app))))
          (is (null (shown-node app "unrelated")))
          (is (equal '("core" "near" "place" "test direct" "far" "test in-here" "test deep")
                     (marked app)))
          ;; Nearer is closer to the middle, and larger.
          (flet ((distance (label)
                   (reduce #'+ (ast-graph::node-position (shown-node app label))
                           :key (lambda (place) (* place place))))
                 (size (label) (ast-graph::mark-size visit (shown-node app label))))
            (is (< (distance "core") (distance "near") (distance "far")
                   (distance "impact-mid: 3 uses")))
            (is (> (size "near") (size "far"))))
          (is (equal ast-graph::*test-color*
                     (first (ast-graph::marked-p visit (shown-node app "test deep")))))
          (press app "C-n")
          (is (search "directly" (app-message app)))
          ;; Without a run of the tests there is no telling what they miss.
          (is (zerop (hash-table-count (ast-graph::marks-warnings (current-marks app)))))
          (is (find "r finds what is never tested" (ast-graph::marks-legend (current-marks app))
                    :key #'second :test #'string=))
          (let ((coverage (ast-graph::make-coverage)))
            (loop for (label ran) in '(("core" 1) ("near" 1) ("far" 0))
                  do (setf (gethash (ast-graph::definition-key
                                     (definition (visit-project visit) label))
                                    (ast-graph::coverage-counts coverage))
                           (list 1 ran)))
            (setf (ast-graph::visit-coverage visit) coverage))
          (press app "g")
          (is (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
          (is (equal '("far")
                     (loop for node being the hash-keys of (ast-graph::marks-warnings
                                                            (current-marks app))
                           collect (node-label node))))
          (is-true (shown-node app "impact-mid: 3 uses") "What was found stays")
          ;; The same key goes back to how it was.
          (ast-graph::select app nil)
          (press app "a")
          (is (null (current-marks app)))
          (is (null (ast-graph::visit-circle (first (app-visits app)))))
          (is (equal places (map 'list #'ast-graph::node-position
                                 (graph-nodes (ast-graph::current-graph app)))))
          ;; A cube opens its project with what was found there marked.
          (ast-graph::select app (shown-node app "core"))
          (press app "a")
          (is-true (done-looking app))
          (ast-graph::activate app (shown-node app "impact-mid: 3 uses"))
          (is-true (wait-until app (lambda () (equal "impact-mid" (current-name app)))))
          (is (equal '("m1" "m2" "m-internal") (marked app)))
          (press app "a")
          (is (null (current-marks app)))))
      '("impact-base.asd"
        "(defsystem \"impact-base\" :components ((:file \"base\")))"
        "(defsystem \"impact-base/tests\" :depends-on (\"impact-base\") :components ((:file \"base-tests\")))")
      '("base.lisp" "(defpackage :impact-base (:use :cl) (:export #:core #:place))"
        "(in-package :impact-base)" "(defun core () 1)" "(defun near () (core))"
        "(defun far () (near))" "(defun unrelated (core) core)"
        "(defclass place () ((at :initform (core) :accessor place-at)))"
        "(test in-here (near))")
      '("base-tests.lisp" "(defpackage :impact-base-tests (:use :cl :impact-base))"
        "(in-package :impact-base-tests)" "(defun helper () (impact-base::far))"
        "(test direct (core))" "(test deep (helper))" "(test other (list 1))")
      '("impact-mid.asd"
        "(defsystem \"impact-mid\" :depends-on (\"impact-base\") :components ((:file \"mid\")))")
      '("mid.lisp" "(defpackage :impact-mid (:use :cl :impact-base) (:export #:m2))"
        "(in-package :impact-mid)" "(defun m1 () (core))" "(defun m2 () (m1))"
        "(defun m-internal () (impact-base::near))" "(defun not-me (core) core)")
      '("impact-top.asd"
        "(defsystem \"impact-top\" :depends-on (\"impact-mid\") :components ((:file \"top\")))")
      '("top.lisp" "(defpackage :impact-top (:use :cl) (:import-from :impact-mid #:m2))"
        "(in-package :impact-top)" "(defun t1 () (m2))" "(defun core () 2)"
        "(defun t2 () (core))")))))

(test package-view
  (call-with-systems
   (lambda (directory)
     (declare (ignore directory))
     (let* ((app (app-at (load-project "ties"))) (visit (first (app-visits app)))
            (graph (ast-graph::visit-graph visit)))
       (flet ((y (label) (ast-graph::node-y (shown-node app label)))
              (said (label) (ast-graph::describe-mark visit (shown-node app label))))
         (ast-graph::select app (node graph "top1"))
         (press app "k")
         (is (equal "ties-top" (node-label (selected app))) "Where the selection was")
         (is (equal '("ties-a" "ties-b" "ties-c") (sort (subseq (marked app) 0 3) #'string<)))
         (is (string= "ties-top" (fourth (marked app))) "Then from the top down")
         (is (search "1 circle with 3 packages" (ast-graph::marks-title (current-marks app))))
         (is (> (y "ties-top") (y "ties-a") (y "ties-low")))
         (is (= 6 (length (graph-edges (ast-graph::current-graph app)))))
         ;; The tie to cut is the one with the fewest uses.
         (is (search "loosest tie in its circle: ties-c uses ties-a 1 time, like a1 in c1"
                     (said "ties-a")))
         (is (search "uses ties-b 2" (said "ties-a")))
         (is (search "used by ties-c 1, ties-top" (said "ties-low")) "Only its package definition says so")
         (is (string= "uses nothing here" (said "ties-alone")))
         (press app "C-n" "k")
         (is (null (ast-graph::visit-circle visit)))
         (is (null (current-marks app))))))
   '("ties.asd" "(defsystem \"ties\" :components ((:file \"ties\")))")
   '("ties.lisp" "(defpackage :ties-low (:use :cl) (:export #:low))"
     "(defpackage :ties-top (:use :cl :ties-low))" "(defpackage :ties-a (:use :cl))"
     "(defpackage :ties-b (:use :cl))" "(defpackage :ties-c (:use :cl))"
     "(defpackage :ties-alone (:use :cl))"
     "(in-package :ties-low)" "(defun low () 1)"
     "(in-package :ties-a)" "(defun a1 () (ties-b::b1))" "(defun a2 () (ties-b::b1))"
     "(in-package :ties-b)" "(defun b1 () (ties-c::c1))" "(defun b2 () (ties-c::c1))"
     "(in-package :ties-c)" "(defun c1 () (ties-a::a1) (ties-low:low))"
     "(in-package :ties-top)" "(defun top1 () (ties-a::a2))"))
  ;; With one package, files are shown.
  (let ((app (app-at (load-project (uiop:native-namestring
                                    (asdf:system-relative-pathname "cloud-view" "cloud-view.asd"))))))
    (press app "k")
    (is (search " files, each above" (ast-graph::marks-title (current-marks app))))
    (is-true (shown-node app "circle.lisp"))
    (press app "g")
    (let ((visit (first (app-visits app))))
      (is-true (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
      (is-true (ast-graph::view-shown-p (first (app-visits app)) "k")))))

(test errors-and-handlers
  (call-with-source
   (lambda (project)
     (let* ((errors (ast-graph::find-errors project))
            (sites (coerce (ast-graph::errors-sites errors) 'list)))
       (flet ((caught (label)
                (sort (remove-duplicates
                       (loop for site in sites
                             when (string= label (definition-label
                                                  (ast-graph::site-definition site)))
                               append (mapcar (lambda (handler)
                                                (definition-label
                                                 (ast-graph::handler-definition handler)))
                                              (ast-graph::site-handlers site)))
                       :test #'string=)
                      #'string<)))
         ;; A handler for a superclass gets it, and one that only looks lets it go on.
         (is (equal '("catch-all" "looks") (caught "deep")))
         ;; One for another class, or that it isn't inside of, doesn't.
         (is (equal '("outer-one") (caught "nobody")))
         (is (equal '() (caught "alone")))
         (is (equal '("catch-all" "looks") (caught "text")))
         (is (equal '("ignores") (caught "checks")))
         ;; Through a macro, a function that takes the code, and a generic function.
         (is (equal '("with-care") (caught "in-macro")))
         (is (equal '("call-safely") (caught "in-lambda")))
         (is (equal '("uses-generic") (caught "shape-size circle")))
         (is (equal '() (caught "not-the-standard-one"))))
       (let* ((app (app-at project)) (visit (first (app-visits app))))
         (press app "e")
         (is-true (current-marks app) "~A" (app-message app))
         (let ((title (ast-graph::marks-title (current-marks app))))
           (is (search "9 places signal a condition" title) "~A" title))
         (is (string= "alone" (first (marked app))) "What nothing catches is first")
         (is (search "nothing here catches odd-trouble"
                     (ast-graph::describe-mark visit (shown-node app "alone"))))
         (is (search "could be caught in" (ast-graph::describe-mark visit (shown-node app "deep"))))
         (flet ((x (label) (node-x (shown-node app label))))
           (is (< (x "deep") (x "trouble") (x "catch-all"))))
         (is (search "nothing signaled here gets there"
                     (ast-graph::describe-mark visit (shown-node app "idle"))))
         (press app "g")
         (is-true (wait-until app (lambda () (not (eq visit (first (app-visits app)))))))
         (is (ast-graph::view-shown-p (first (app-visits app)) "e"))
         (press app "e")
         (is (null (current-marks app))))))
   "(define-condition trouble (error) ())" "(define-condition odd-trouble (trouble) ())"
   "(defun deep () (error 'trouble))" "(defun middle () (deep) (text))"
   "(defun looks () (handler-bind ((error #'print)) (middle)))"
   "(defun catch-all () (handler-case (looks) (error (c) (nobody) c)))"
   "(defun outer-one () (handler-case (catch-all) (trouble () 1)))"
   "(defun nobody () (handler-case (error 'odd-trouble) (type-error () 1)))"
   "(defun alone () (error 'odd-trouble))" "(defun text () (error \"some text\"))"
   "(defun checks (x) (check-type x string))" "(defun ignores () (ignore-errors (checks 1)))"
   "(defmacro with-care (&body body) `(handler-case (progn ,@body) (error () nil)))"
   "(defun in-macro () (with-care (error 'trouble)))"
   "(defun call-safely (function) (handler-case (funcall function) (trouble () 2)))"
   "(defun in-lambda () (call-safely (lambda () (signal 'trouble))))"
   "(defgeneric shape-size (x))" "(defmethod shape-size ((x circle)) (error \"none\"))"
   "(defun uses-generic (x) (ignore-errors (shape-size x)))"
   "(defun not-the-standard-one () (flet ((f () (error (make-it)))) (f)))"
   "(defun idle () (handler-case (print 1) (file-error () 1)))"))

(defun places-of (app)
  (map 'list #'ast-graph::node-position (graph-nodes (ast-graph::current-graph app))))

(test moving-nodes-and-keeping-the-layout
  (call-with-empty-data
   (lambda ()
     (let* ((path (uiop:native-namestring (fixture "outer/"))) (app (progn (outer) (make-app))))
       (flet ((open-it (app)
                (ast-graph::visit-designator app path)
                (is-true (wait-until app (lambda () (app-visits app)))))
              (drag (app label dx dy)
                (let ((node (shown-node app label)))
                  (multiple-value-bind (x y)
                      (funcall (ast-graph::make-projector app) (node-x node)
                               (ast-graph::node-y node) (ast-graph::node-z node))
                    (let ((x (round x)) (y (round y)))
                      (ast-graph::handle-button-down app 1 x y)
                      (ast-graph::handle-motion app (+ x 3) y 3 0)
                      (ast-graph::handle-motion app (+ x dx) (+ y dy) (- dx 3) dy)
                      (ast-graph::handle-button-up app 1 (+ x dx) (+ y dy))
                      (multiple-value-list
                       (funcall (ast-graph::make-projector app) (node-x node)
                                (ast-graph::node-y node) (ast-graph::node-z node)))
                      (list (+ x dx) (+ y dy)
                            (funcall (ast-graph::make-projector app) (node-x node)
                                     (ast-graph::node-y node) (ast-graph::node-z node)))))))
              (close-to (a b) (every (lambda (p q) (every (lambda (m n) (< (abs (- m n)) 0.01)) p q))
                                     a b)))
         (open-it app)
         (ast-graph::select app nil)
         (loop repeat 200 do (ast-graph::follow-camera app))
         (let* ((before (places-of app)) (turned (ast-graph::app-rot-y app))
                (result (drag app "inner" 60 40))
                (after (places-of app)))
           (is (< (abs (- (first result) (third result))) 6) "It is where the mouse went")
           (is (= turned (ast-graph::app-rot-y app)))
           (is (= 1 (count nil (mapcar #'equal before after))) "Nothing else has moved")
           ;; A file takes what is in it along.
           (drag app "main.lisp" 30 0)
           (is (< 1 (count nil (mapcar #'equal after (places-of app)))))
           (setf after (places-of app))
           (loop repeat 20 do (step-physics (ast-graph::current-graph app)))
           (is (equal after (places-of app)) "It stays")
           ;; Another viewer opens it like that.
           (let ((other (make-app)))
             (open-it other)
             (is (close-to after (places-of other)))
             (is-true (ast-graph::graph-arranged (ast-graph::current-graph other)))
             ;; Reading again keeps it, and so does a circle.
             (let ((visit (first (app-visits other))))
               (press other "g")
               (is-true (wait-until other (lambda () (not (eq visit (first (app-visits other))))))))
             (is (close-to after (places-of other)))
             (ast-graph::select other (shown-node other "run"))
             (press other "f")
             (loop repeat 20 do (step-physics (ast-graph::current-graph other)))
             (ast-graph::save-layouts other)
             (setf other (make-app))
             (open-it other)
             (is (close-to after (places-of other)))
             ;; o asks before it forgets this.
             (press other "o" "n" "RET")
             (is (close-to after (places-of other)))
             (press other "o" "y" "RET")
             (is (not (close-to after (places-of other))))
             (is (null (probe-file (ast-graph::layout-file
                                    (ast-graph::project-designator
                                     (visit-project (first (app-visits other)))))))))
           ;; A drag on nothing still turns the cloud.
           (ast-graph::handle-button-down app 1 1 400)
           (ast-graph::handle-motion app 40 400 39 0)
           (ast-graph::handle-button-up app 1 40 400)
           (is (/= turned (ast-graph::app-rot-y app)))
           ;; What isn't understood is neither run nor written over.
           (let ((file (ast-graph::layout-file (ast-graph::project-designator
                                                (visit-project (first (app-visits app)))))))
             (ensure-directories-exist file)
             (with-open-file (out file :direction :output :if-exists :supersede)
               (write-string "(:cloud-view-layout 1 :nodes (#.(error \"evaluated\")))" out))
             (drag app "inner" 20 20)
             (is (search "no layout that this version can read" (app-message app)))
             (is (search "evaluated" (uiop:read-file-string file))))))))))

(defun busy (app)
  "The definitions that take any time now."
  (let ((profile (ast-graph::visit-profile (first (app-visits app)))))
    (sort (loop for node being the hash-keys of (ast-graph::profile-nodes profile)
                when (node-kind node) collect (node-label node))
          #'string<)))

(test playing-back
  (call-with-empty-data
   (lambda ()
     (let* ((app (app-at (outer))) (visit (first (app-visits app)))
            (helper '(("OUTER" "HELPER") ("OUTER" "RUN"))) (count '(("OUTER" "BROKEN-SYNTAX")))
            (profile (ast-graph::make-profile :work "(work)")))
       (press app "m")
       (is (search "no timings here" (app-message app)))
       (press app ">")
       (is (string/= "" (app-message app)))
       (setf (ast-graph::visit-profile visit) profile)
       ;; A second of one, then half a second of nothing, then the other.
       (ast-graph::add-samples profile 1.0 (list (list* 100 helper)) '() 0
                               (loop for step below 50 collect (list step '(0 . 2))))
       (ast-graph::add-samples profile 3.0 (list (list* 100 helper) (list* 150 count)) '() 0
                               (loop for step from 75 below 150 collect (list step '(1 . 2))))
       (ast-graph::update-counts app visit)
       (is (equal '("broken-syntax" "helper" "run") (busy app)))
       (press app "m")
       (multiple-value-bind (playback) (ast-graph::current-playback app)
         (is (= 1/8 (ast-graph::playback-speed playback)) "Not over in a moment")
         (is (< 0.9 (aref (ast-graph::playback-columns playback) 10)))
         (is (= 0 (aref (ast-graph::playback-columns playback) 60)))
         (flet ((at (time) (ast-graph::go-to-time app playback time) (busy app)))
           (is (equal '("helper" "run") (at 0.5)))
           (is (string= "helper 100%" (ast-graph::busiest-now app)))
           (is (equal '() (at 1.4)))
           (is (string= "Nothing here is running" (ast-graph::busiest-now app)))
           (is (equal '("broken-syntax") (at 2.0)))
           ;; It goes on by itself until it is paused, and stops at the end.
           (at 0.5)
           (sleep 0.1)
           (ast-graph::advance-playback app)
           (is (< 0.51 (ast-graph::playback-at playback) 0.6))
           (press app "SPC")
           (let ((time (ast-graph::playback-at playback)))
             (sleep 0.05)
             (ast-graph::advance-playback app)
             (is (= time (ast-graph::playback-at playback)))
             (is (not (ast-graph::app-paused app))))
           (press app "SPC")
           (at 2.999)
           (sleep 0.05)
           (ast-graph::advance-playback app)
           (is (= 3.0 (ast-graph::playback-at playback)))
           (is (not (ast-graph::playback-running playback)))
           (press app ">")
           (is (= 1/4 (ast-graph::playback-speed playback)))
           (press app "<" "<")
           (is (= 1/16 (ast-graph::playback-speed playback)))
           (press app "C-c m")
           (is (search "Only CPU time" (app-message app)))))
       (press app "m")
       (is (equal '("broken-syntax" "helper" "run") (busy app)))
       ;; It is saved, from the last reset on.
       (ast-graph::save-timings app visit "whole")
       (setf (ast-graph::profile-start profile)
             (ast-graph::make-counts 1.5 (vector 100) (vector)))
       (ast-graph::save-timings app visit "later")
       (loop for (name first) in '(("whole" "helper") ("later" "broken-syntax"))
             do (ast-graph::open-timings app name)
                (press app "m")
                (ast-graph::go-to-time app (ast-graph::current-playback app) 0.1)
                (is (member first (busy app) :test #'string=))
                (press app "m"))
       ;; Older files don't have it.
       (let ((file (ast-graph::saved-profile-file "whole")))
         (let ((saved (ast-graph::read-result file)))
           (remf saved :timeline)
           (ast-graph::write-data-file (ast-graph::saved-profile-file "old") saved)))
       (ast-graph::open-timings app "old")
       (is (equal '("broken-syntax" "helper" "run") (busy app)))
       (press app "m")
       (is (search "without the order in time" (app-message app)))
       (is (null (ast-graph::current-playback app)))))))

(test the-order-in-time-of-a-run
  (call-with-source
   (lambda (project)
     (let* ((parts '())
            (result (ast-graph::run-job project "(phases)" :new #'identity
                                        (lambda (result) (push (getf result :timeline) parts))))
            (timeline (getf result :timeline)) (traces (getf result :traces)))
       (is (null (getf result :failure)))
       (is-true (ast-graph::valid-timeline-p timeline))
       (is (= (getf result :samples) (loop for (nil . entries) in timeline
                                           sum (reduce #'+ entries :key #'cdr))))
       ;; What was sent while it ran adds up to the same.
       (let ((profile (ast-graph::make-profile)) (last (ast-graph::make-profile)))
         (dolist (part (reverse parts)) (ast-graph::add-timeline profile part))
         (ast-graph::add-timeline last timeline)
         (is (< 1 (count-if #'identity parts)))
         (is (every #'identity
                    (loop for step being the hash-keys of (ast-graph::profile-timeline profile)
                            using (hash-value entries)
                          collect (or (equal entries
                                             (gethash step (ast-graph::profile-timeline last)))
                                      ;; The next part added to this one.
                                      (<= (reduce #'+ entries :key #'cdr)
                                          (reduce #'+ (gethash step (ast-graph::profile-timeline
                                                                     last))
                                                  :key #'cdr)))))))
       ;; Each phase has its own stretch of time.
       (flet ((steps (name)
                (loop for (step . entries) in timeline
                      when (loop for (index) in entries
                                   thereis (find name (rest (nth index traces))
                                                 :key #'second :test #'string=))
                        collect step)))
         (let ((first (steps "PHASE-ONE")) (second (steps "PHASE-TWO")))
           (is (< 30 (length first)))
           (is (< 30 (length second)))
           (is (<= (reduce #'max first) (+ 4 (reduce #'min second))))))))
   "(defvar *kept* 0)"
   "(defun spin (seconds) (loop with end = (+ (get-internal-run-time) (* seconds internal-time-units-per-second)) while (< (get-internal-run-time) end) do (setf *kept* (loop for i below 20000 sum (mod i 7)))))"
   "(defun phase-one () (spin 3/2) 1)" "(defun phase-two () (spin 8/5) 2)"
   "(defun phases () (list (phase-one) (phase-two)))"))

(defun run-suite ()
  "Run all tests. What the user has saved makes no difference to them."
  (call-with-empty-data (lambda () (run! :cloud-view))))

(test bookmarks
  (call-with-empty-data
   (lambda ()
     (let* ((file (ast-graph::bookmarks-file)) (app (app-at (outer))) (graph (ast-graph::current-graph app)))
       (flet ((note-on (app label)
                (let ((bookmark (ast-graph::bookmark-of
                                 app (node (ast-graph::current-graph app) label))))
                  (and bookmark (ast-graph::bookmark-note bookmark)))))
         (press app "j")
         (is (search "no bookmarks yet" (app-message app)))
         (press app "b")
         (is (search "Select a definition" (app-message app)))
         (ast-graph::select app (node graph "helper"))
         (press app "b" "#" "." "(" "\"" "\\" "RET")
         (ast-graph::select app (node graph "run"))
         (press app "b" "RET")
         (is (string= "#.(\"\\" (note-on app "helper")))
         (is (string= "" (note-on app "run")))
         (ast-graph::select app (node graph "helper"))
         (press app "b" "!" "RET")
         (is (= 2 (length (ast-graph::read-bookmarks))) "Changing a note adds no other one")
         ;; Another viewer, started later, in another project
         (let ((other (app-at (load-project "inner"))))
           (press other "j")
           (is (= 2 (length (ast-graph::minibuffer-matches (app-minibuffer other)))))
           (press other "h" "e" "l" "p" "RET")
           (is-true (wait-until other (lambda () (equal "outer" (current-name other)))))
           (is (string= "helper" (node-label (selected other))))
           (is (search "#.(\"\\!" (app-message other)))
           (press other "x")
           (is (null (note-on other "helper")))
           (is (string= "" (note-on other "run")))))
       ;; It stays with a definition that moves, and one that is gone can be removed.
       (let ((bookmark (first (ast-graph::read-bookmarks))))
         (setf (ast-graph::bookmark-line bookmark) 900)
         (is (eq (node graph "run") (ast-graph::find-bookmarked graph bookmark)))
         (setf (ast-graph::bookmark-label bookmark) "gone")
         (ast-graph::write-bookmarks (list bookmark))
         (press app "j" "RET")
         (is (search "Remove its bookmark" (ast-graph::minibuffer-prompt (app-minibuffer app))))
         (press app "y" "e" "s" "RET")
         (is (null (ast-graph::read-bookmarks))))
       ;; A file that isn't understood is neither run nor written over.
       (with-open-file (out file :direction :output :if-exists :supersede)
         (write-string "(:cloud-view-bookmarks 1 :bookmarks #.(error \"evaluated\"))" out))
       (press app "b" "RET")
       (is (search "this version can read" (app-message app)))
       (is (search "evaluated" (uiop:read-file-string file)))))))

(defun type-text (app text)
  (loop for char across text
        do (press app (if (char= char #\Space) "SPC" (string char)))))

(defun rows (app)
  (ast-graph::minibuffer-matches (app-minibuffer app)))

(test choosing-projects-to-search
  (call-with-empty-data
   (lambda ()
     (let ((app (app-at (outer))) (inner (uiop:native-namestring (fixture "inner/inner.asd"))))
       (flet ((listed () (ast-graph::read-search-list)))
         (press app "l")
         (is (member "alexandria" (rows app) :test #'string=))
         (is (notany (lambda (name) (find #\/ name)) (rows app)))
         (type-text app (format nil "Alexandria, eclector no-such-system ~A" inner))
         (press app "RET")
         (is (equal (list "alexandria" "eclector" inner) (listed)))
         (is (search "Added 3 projects. Not found: no-such-system" (app-message app)))
         (is-true (app-minibuffer app) "It stays open for more")
         (type-text app "eclector")
         (is (equal "eclector" (first (rows app))))
         (press app "RET")
         (is (equal (list "alexandria" inner) (listed)))
         (type-text app "cl-ppcre")
         (let ((names (rows app)))
           (press app "M-a")
           (is (subsetp names (listed) :test #'string=))
           (press app "M-d")
           (is (equal (list "alexandria" inner) (listed)))
           (press app "C-a" "C-k"))
         (press app "RET")
         (is (null (app-minibuffer app)) "RET without anything ends it")
         (press app "l")
         (is (equal (list "alexandria" inner) (subseq (rows app) 0 2)) "Chosen ones are on top")
         (press app "RET")
         (is (equal (list "alexandria" inner) (listed)))
         ;; What isn't understood is neither run nor written over.
         (with-open-file (out (ast-graph::search-list-file) :direction :output
                                                            :if-exists :supersede)
           (write-string "(:cloud-view-search-list (#.(error \"evaluated\")))" out))
         (press app "l")
         (is (null (app-minibuffer app)))
         (is (search "this version can read" (app-message app))))))))

(test searching-many-projects
  (call-with-empty-data
   (lambda ()
     (let ((app (make-app)))
       (press app "s")
       (is (search "choose some to search" (app-message app)))
       (setf app (app-at (outer)))
       (ast-graph::keep-opened app "outer" (first (app-visits app)) 0)
       (ast-graph::write-search-list (list "alexandria" "no-such-system"
                                           (uiop:native-namestring (fixture "inner/inner.asd"))))
       (flet ((finished ()
                (wait-until app (lambda ()
                                  (search "can't read" (ast-graph::minibuffer-prompt
                                                        (app-minibuffer app)))))))
         (press app "s")
         (type-text app "me")
         (is-true (finished))
         (is (null (rest (app-visits app))) "Nothing was opened to search it")
         (is (uiop:string-prefix-p "mean  function in alexandria" (first (rows app))))
         (is (some (lambda (row) (uiop:string-prefix-p "measure  function in inner" row))
                   (rows app)))
         (type-text app "dian")
         (is (= 1 (length (rows app))))
         (press app "RET")
         (is-true (wait-until app (lambda () (equal "alexandria" (current-name app)))))
         (is (string= "median" (node-label (selected app))))
         ;; Nothing is read twice.
         (let ((before (gethash "alexandria" (ast-graph::app-search-index app))))
           (is-true before)
           (press app "s")
           (is-true (finished))
           (is (eq before (gethash "alexandria" (ast-graph::app-search-index app)))))
         (type-text app "helper")
         (is (= 1 (count-if (lambda (row) (search " in outer " row)) (rows app)))
             "In a project that was opened, once")
         (type-text app "zzz")
         (press app "RET")
         (is (search "No definition has helperzzz" (app-message app))))))))
