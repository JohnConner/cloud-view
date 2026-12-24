(in-package :ast-graph)

;;; Letting another program of the user, like Claude Code, see what the viewer shows and drive
;;; it. This is off until the user turns it on, with C-c d or by saying "Claude".
;;;
;;; A request is a line with the name of a command and perhaps an argument after a tab. The
;;; names are looked up in *REMOTE-COMMANDS*. Nothing in a request is ever evaluated, and there
;;; is no command that takes an expression to run, a key or an answer to a question of the
;;; viewer. The socket is in the same private directory as the one for Emacs.

(defparameter *reply-limit* 200000 "Longest reply in characters.")
(defparameter *list-limit* 200 "Most lines that LIST gives at once.")

(defstruct remote-command name argument documentation function changes-p)

(defvar *remote-commands* '())

(defmacro define-remote (name (app &optional (argument nil argument-p) argument-name) documentation
                         (&key changes) &body body)
  "Define what another program can ask for as NAME. Its value is text, or NIL. With CHANGES it
drives the viewer, which isn't possible while that waits for an answer from the user, and the
reply has the new status."
  (let ((ignored (gensym)))
    `(setf *remote-commands*
           (append (remove ,name *remote-commands* :key #'remote-command-name :test #'string=)
                   (list (make-remote-command
                          :name ,name :argument ,argument-name :documentation ,documentation
                          :changes-p ,changes
                          :function (lambda (,app ,(or argument ignored))
                                      (declare (ignorable ,app
                                                          ,@(unless argument-p (list ignored))))
                                      ,@body)))))))

(defun visit-on-screen (app)
  (or (current-visit app) (error "No project is open")))

(defun clean-text (text)
  "TEXT without characters that could do something in a terminal."
  (substitute-if #\? (lambda (char)
                       (let ((code (char-code char)))
                         (and (or (< code 32) (<= 127 code 159))
                              (not (find char '(#\Newline #\Tab))))))
                 text))

;;; What is on screen

(defun describe-view (visit)
  (let ((inside (current-inside visit)) (circle (visit-circle visit)) (marks (visit-marks visit)))
    (format nil "~@[~A~]~@[, marked: ~A~]"
            (cond (inside (format nil "inside ~A" (circle-title circle)))
                  ((and circle (circle-title circle)))
                  ((and circle (circle-center circle))
                   (format nil "around ~A, ~D step~:P" (node-label (circle-center circle))
                           (circle-steps circle)))
                  (circle "a view of a part")
                  (t (format nil "all of the project at the level ~A"
                             (string-downcase (detail-name (if marks 3 (visit-level visit)))))))
            (and marks (marks-title marks)))))

(defun describe-share-of (app node)
  (let ((profile (visit-profile (current-visit app))) (share (node-share app node)))
    (and profile (/= 0 share)
         (if (profile-comparison profile)
             (format nil "~:[~;+~]~,1F%" (plusp share) (* 100 share))
             (format nil "~,1F%, own ~,1F%" (* 100 share)
                     (* 100 (gethash node (profile-own profile) 0.0)))))))

(defun describe-one (app node)
  "NODE on a line: its kind, name, place and time."
  (format nil "~(~A~)  ~A~@[  ~A~]~@[  ~A~]" (node-kind node) (inside-label (current-visit app) node)
          (and (node-file node) (node-place node)) (describe-share-of app node)))

(defun describe-status (app)
  "Lines about what is on screen and what goes on."
  (let* ((visit (current-visit app)) (profile (and visit (visit-profile visit)))
         (mini (app-minibuffer app)) (loading (app-loading app)) (node (selected app)))
    (format nil "~{~A~%~}"
            (remove
             nil
             (list
              (if visit
                  (format nil "Project: ~A" (project-name (visit-project visit)))
                  "Project: none is open")
              (and (rest (app-visits app))
                   (format nil "Came from: ~{~A~^, ~}"
                           (mapcar (lambda (visit) (project-name (visit-project visit)))
                                   (rest (app-visits app)))))
              (and visit (format nil "View: ~A" (describe-view visit)))
              (and visit
                   (format nil "On screen: ~D things, ~D lines"
                           (length (graph-nodes (shown-graph visit)))
                           (length (graph-edges (shown-graph visit)))))
              (and node (format nil "Selected: ~A" (describe-one app node)))
              (and profile
                   (format nil "Timings: ~A of ~A, ~,1F s, ~D samples~@[, still running~]"
                           (measure-name profile) (profile-work profile)
                           (profile-seconds profile) (profile-samples profile)
                           (profile-live profile)))
              (and visit
                   (let ((lines (describe-hidden visit))) (and lines (format nil "~{~A~^. ~}" lines))))
              (and visit (doubt-text app)
                   (format nil "The view may differ from what ASDF loads: ~A"
                           (first (doubt-text app))))
              (and loading (format nil "Loading ~A: ~D%" (loading-name loading)
                                   (round (* 100 (loading-done loading)))))
              (and (app-job app) "A profiler run is going on")
              (and (app-checking app) "A separate Lisp is at work")
              (and mini (format nil "WAITING FOR THE USER, who has to answer in the window: ~A"
                                (minibuffer-prompt mini)))
              (and (string/= "" (app-message app))
                   (format nil "Message: ~A" (app-message app)))
              (and (app-popup app) "A popup is open: popup shows its text"))))))

(defun things-on-screen (app text)
  "What is on screen and has TEXT in its name, if that is not empty, the busiest first."
  (let* ((visit (visit-on-screen app)) (project (make-projector app))
         (nodes (remove-if-not (lambda (node)
                                 (or (string= "" text)
                                     (search text (inside-label visit node) :test #'char-equal)))
                               (coerce (graph-nodes (shown-graph visit)) 'list)))
         (sorted (stable-sort nodes #'> :key (lambda (node) (abs (node-share app node)))))
         (count (length sorted)))
    (format nil "~:[Nothing here is called that~;~:*~{~A~%~}~]~@[and ~D more. Give a part of ~
                 the name to see fewer~]"
            (loop for node in sorted
                  repeat *list-limit*
                  collect (multiple-value-bind (x y)
                              (funcall project (node-x node) (node-y node) (node-z node))
                            (format nil "~A  ~:[outside the window~;at ~D,~D~]"
                                    (describe-one app node)
                                    (and x (<= 0 x (app-width app)) (<= 0 y (app-height app)))
                                    (and x (round x)) (and y (round y)))))
            (and (> count *list-limit*) (- count *list-limit*)))))

(defun lines-at (app node)
  "What the lines on screen connect NODE with."
  (let ((out '()) (in '()) (belongs '()))
    (loop for edge across (graph-edges (current-graph app))
          for from = (edge-from edge)
          for to = (edge-to edge)
          do (cond ((member (edge-kind edge) '(:syntax :method))
                    (when (eq to node) (push from belongs)))
                   ((eq from node) (pushnew to out))
                   ((eq to node) (pushnew from in))))
    (flet ((names (nodes)
             (and nodes (mapcar (lambda (node) (describe-one app node)) (reverse nodes)))))
      (format nil "~A~%~@[Belongs to:~%~{  ~A~%~}~]~@[Leads to:~%~{  ~A~%~}~]~@[Led to by:~%~
                   ~{  ~A~%~}~]"
              (describe-one app node) (names belongs) (names out) (names in)))))

;;; Finding what a name means

(defun squeeze (text) (string-trim " " (ppcre:regex-replace-all "\\s+" text " ")))

(defun spoken-form (text)
  "TEXT as one may say it: only letters and digits, and without .lisp."
  (string-downcase
   (remove-if-not #'alphanumericp
                  (ppcre:regex-replace "(?i)(?:\\.| dot )lisp$" (squeeze text) ""))))

(defun head-of (node)
  (let ((definition (node-definition node)))
    (and definition (head-name (definition-cst definition)))))

(defparameter *kinds-of-things*
  (flet ((kind (kind) (lambda (node) (eq kind (node-kind node))))
         (head (&rest names) (lambda (node) (member (head-of node) names :test #'equalp))))
    `(("package" . ,(kind :package)) ("file" . ,(kind :file))
      ("function" . ,(head "defun" "defgeneric")) ("defun" . ,(head "defun"))
      ("macro" . ,(head "defmacro")) ("method" . ,(head "defmethod"))
      ("generic" . ,(head "defgeneric"))
      ("class" . ,(head "defclass" "defstruct" "define-condition"))
      ("structure" . ,(head "defstruct")) ("condition" . ,(head "define-condition"))
      ("parameter" . variable-node-p) ("variable" . variable-node-p)
      ("constant" . variable-node-p) ("dependency" . cube-p) ("cube" . cube-p)))
  "Words before a name that say what kind of thing is meant.")

(defun split-kind (text)
  "The test for the kind that TEXT starts with, or NIL, and the name after that."
  (let* ((space (position #\Space text))
         (kind (and space (assoc (subseq text 0 space) *kinds-of-things* :test #'string-equal))))
    (if kind (values (cdr kind) (subseq text (1+ space))) (values nil text))))

(defun nodes-named (visit text &optional (kind (constantly t)))
  "The nodes that TEXT, a name or a place like main.lisp:12 or both, may mean. An exact name comes
before one that only sounds the same, and that before a part of a name. What is on screen comes
before the rest of the project."
  (let ((spoken (spoken-form text)))
    (labels ((place (node) (and (node-file node) (node-place node)))
             (whole-p (node)
               (or (string-equal text (node-label node))
                   (string-equal text (inside-label visit node))
                   (and (place node)
                        (or (string-equal text (place node))
                            (string-equal text (squeeze (format nil "~A ~A" (node-label node)
                                                                (place node))))))))
             (sounds-p (node)
               (and (string/= "" spoken) (string= spoken (spoken-form (node-label node)))))
             (part-p (node) (search text (node-label node) :test #'char-equal))
             (sounding-part-p (node)
               (and (> (length spoken) 2) (search spoken (spoken-form (node-label node))))))
      (dolist (test (list #'whole-p #'sounds-p #'part-p #'sounding-part-p))
        (dolist (graph (list (shown-graph visit) (visit-graph visit)))
          (let ((found (loop for node across (graph-nodes graph)
                             when (and (null (node-owner node)) (funcall kind node)
                                       (funcall test node))
                               collect node)))
            (when found (return-from nodes-named found))))))))

(defun things-named (app text)
  "The nodes that TEXT may mean. It can start with a kind, like in: function path-reset."
  (let ((visit (visit-on-screen app)) (text (squeeze text)))
    (when (string= "" text) (error "Give a name"))
    (multiple-value-bind (kind name) (split-kind text)
      (or (and kind (nodes-named visit name kind))
          (nodes-named visit text)
          (error "There is nothing called ~A here" text)))))

(defun find-named (app text)
  "The only thing that TEXT may mean. What is spoken comes as a node already."
  (when (node-p text) (return-from find-named text))
  (let ((found (things-named app text)))
    (when (rest found)
      (error "~D things are called that. Give the kind or the place too:~%~{  ~A~%~}~@[  ~A~]"
             (length found)
             (loop for node in found
                   repeat 20
                   collect (format nil "~A~@[ ~A~]  (~(~A~))" (node-label node)
                                   (and (node-file node) (node-place node))
                                   (or (head-of node) (node-kind node))))
             (and (> (length found) 20) "...")))
    (first found)))

(defun chosen-node (app text)
  "What TEXT names, or without one the selection, or what the user went into."
  (let* ((visit (visit-on-screen app)) (inside (current-inside visit)))
    (cond ((not (equal "" text)) (find-named app text))
          ((selected app) (definition-of (selected app)))
          (inside (inside-center inside))
          (t (error "Nothing is selected. Give a name")))))

(defun source-of (node)
  "The code of the definition NODE, or all of the file NODE."
  (let ((definition (node-definition node)))
    (cond (definition
           (let ((text (file-text (definition-file definition)))
                 (cst (definition-cst definition)))
             (unless (same-source-p definition text)
               (error "~A has changed since it was read. refresh reads it again"
                      (file-namestring (definition-file definition))))
             (format nil "~A:~D~%~A" (uiop:native-namestring (definition-file definition))
                     (node-line node) (subseq text (cst-start cst) (cst-end cst)))))
          ((eq :file (node-kind node))
           (format nil "~A~%~A" (uiop:native-namestring (node-file node))
                   (file-text (node-file node))))
          (t (error "~A is not a definition or a file, so it has no source of its own"
                    (node-label node))))))

;;; Commands that only look

(define-remote "help" (app)
    "What can be asked for" ()
  (format nil "~{~{~24A ~A~}~%~}"
          (mapcar (lambda (command)
                    (list (format nil "~A~@[ ~A~]" (remote-command-name command)
                                  (remote-command-argument command))
                          (remote-command-documentation command)))
                  *remote-commands*)))

(define-remote "status" (app)
    "The project, view, selection and timings, and what goes on" ()
  (describe-status app))

(define-remote "list" (app text "[TEXT]")
    "What is on screen, with TEXT in its name: kind, name, place, time, and where in the window" ()
  (things-on-screen app text))

(define-remote "source" (app name "[NAME]")
    "The code of the selected or named definition or file" ()
  (source-of (chosen-node app name)))

(define-remote "lines" (app name "[NAME]")
    "What the lines on screen connect the selection, or NAME, with" ()
  (let ((node (chosen-node app name)))
    (unless (find node (graph-nodes (current-graph app)))
      (error "~A is not on screen" (node-label node)))
    (lines-at app node)))

(define-remote "popup" (app)
    "The text of the popup in the window, like what the tests said" ()
  (let ((popup (or (app-popup app) (error "No popup is open"))))
    (format nil "~A~%~{~A~%~}~{~A~%~}" (popup-title popup) (popup-header popup)
            (popup-lines popup))))

;; CARRY-OUT does the work of these two, because they take longer than a frame.
(define-remote "picture" (app file "[FILE.png]")
    "Save a picture of the window, and say where. FILE must not exist yet" ())

(define-remote "wait" (app seconds "[SECONDS]")
    "Wait until loading, runs and questions are over, 60 seconds at most if nothing is given" ())

;;; Commands that drive

(define-remote "open" (app project "PROJECT")
    "Open a project: a system, a package, a directory, or an .asd or .lisp file" (:changes t)
  (when (string= "" project) (error "Give a project"))
  (visit-designator app project)
  nil)

(defmacro define-remote-keys (&rest entries)
  "Define commands that do the same as a command of the viewer: (NAME DOCUMENTATION FUNCTION)."
  `(progn ,@(loop for (name documentation function) in entries
                  collect `(define-remote ,name (app) ,documentation (:changes t)
                             (visit-on-screen app)
                             (,function app)
                             nil))))

(define-remote-keys
  ("back" "Go back to the project before" previous-package)
  ("forward" "Go forward again" next-package)
  ("refresh" "Read the source again" refresh-package))

(define-remote "close" (app)
    "Close the popup with an answer, code or a value" (:changes t)
  (unless (explanation-open-p app) (error "No popup with an answer, code or a value is open"))
  (setf (app-popup app) nil))

(define-remote "select" (app name "NAME")
    "Select what NAME means: a name, perhaps after its kind, or a place like main.lisp:12"
    (:changes t)
  (go-to-node app (visit-on-screen app) (find-named app name))
  nil)

(define-remote "level" (app level "LEVEL")
    "packages, files, definitions, forms, less or more" (:changes t)
  (visit-on-screen app)
  (let ((number (position level '("packages" "files" "definitions" "forms") :test #'string-equal)))
    (cond (number (show-level app (1+ number)))
          ((string-equal level "less") (less-detail app))
          ((string-equal level "more") (more-detail app))
          (t (error "The levels are packages, files, definitions and forms"))))
  nil)

(define-remote "enter" (app name "[NAME]")
    "Go into the selected or named file or definition, or open the project of a cube" (:changes t)
  (let ((node (chosen-node app name)))
    (go-to-node app (visit-on-screen app) node)
    (if (cube-p node) (open-cube app node) (go-in app node)))
  nil)

(define-remote-keys
  ("out" "Go back out, one level" go-out)
  ("top" "Go to the top level of the project" show-project))

(define-remote "around" (app name "[NAME]")
    "Only what the selection or NAME uses and is used by" (:changes t)
  (let ((node (chosen-node app name)))
    (unless (or (node-definition node) (cube-p node))
      (error "~A is not a definition or a cube" (node-label node)))
    (show-circle app node 1))
  nil)

(define-remote-keys
  ("wider" "After around: one step more" widen-circle)
  ("narrower" "After around: one step less" narrow-circle))

(define-remote "path" (app name "NAME")
    "How the selected definition leads to NAME" (:changes t)
  (let* ((visit (visit-on-screen app)) (from (and (selected app) (definition-of (selected app)))))
    (when (string= "" name) (error "Give the name where the path should end"))
    (when (or (null from) (hub-p from) (not (find from (graph-nodes (visit-graph visit)))))
      (error "Select the definition where the path starts first"))
    (show-path app visit from (find-named app name)))
  nil)

(defparameter *remote-views*
  '(("packages" "k" show-packages) ("classes" "c" show-classes) ("conditions" "e" show-errors)
    ("impact" "a" show-impact) ("unused" "u" show-unused)))

(define-remote "show" (app view "VIEW")
    "packages, classes, conditions, impact (of the selection), unused, or everything" (:changes t)
  (let ((visit (visit-on-screen app)) (entry (assoc view *remote-views* :test #'string-equal))
        (node (selected app)))
    (unless (or entry (string-equal view "everything"))
      (error "The views are ~{~A, ~}and everything" (mapcar #'first *remote-views*)))
    ;; The commands of the viewer hide what is there already.
    (when (or (null entry) (view-shown-p visit (second entry)) (marks-shown-p visit (second entry)))
      (setf (visit-marks visit) nil)
      (show-whole app)
      (when (and node (find node (graph-nodes (visit-graph visit)))) (select app node)))
    (when entry (funcall (third entry) app)))
  nil)

(define-remote-keys
  ("code" "Show the code of the selection in a popup, or hide that" preview-definition)
  ("hide-unused" "With timings: show or hide what took no time" show-others)
  ("fit" "Fit what is shown in the window" recenter))

(defun parse-numbers (text count low high)
  "COUNT whole numbers from LOW to HIGH in TEXT."
  (let ((numbers (mapcar (lambda (part) (ignore-errors (parse-integer part)))
                         (remove "" (uiop:split-string text) :test #'string=))))
    (unless (and (= count (length numbers))
                 (every (lambda (number) (and number (<= low number high))) numbers))
      (error "Give ~R whole number~:*~P from ~D to ~D" count low high))
    numbers))

(defun numbers-in (text)
  (mapcar #'parse-integer (ppcre:all-matches-as-strings "-?\\d+" text)))

(defun parse-number (text low high &optional default)
  "The only number in TEXT, a whole one from LOW to HIGH, or DEFAULT if there is no text."
  (let ((numbers (and (ppcre:scan "^-?\\d{1,6}( ?%| degrees?| percent| seconds?)?$" text)
                      (numbers-in text))))
    (cond ((and default (string= "" text)) default)
          ((and numbers (<= low (first numbers) high)) (first numbers))
          (t (error "Give a whole number from ~D to ~D" low high)))))

(defun parse-times (text)
  "How often TEXT says to do something: 3, 3 times or 3x, and once if there is no text."
  (let ((times (if (string= "" text)
                   1
                   (ppcre:register-groups-bind (digits) ("^(\\d+)(?: ?x| times?)?$" text)
                     (parse-integer digits)))))
    (unless (and times (plusp times)) (error "Give a whole number of times, 1 or more"))
    times))

(defun zoom-by (app factor times)
  (visit-on-screen app)
  (zoom-often app factor times)
  nil)

(define-remote "zoom" (app amount "[PERCENT | N times]")
    "Enlarge the picture like one step of the mouse wheel, or N steps, or by PERCENT, less than 100 for smaller"
    (:changes t)
  (cond ((or (string= "" amount) (ppcre:scan "(?:x| times?)$" amount))
         (let ((times (parse-times amount)))
           (visit-on-screen app)
           (zoom-steps app times)
           nil))
        (t (zoom-by app (/ (parse-number amount 1 1000) 100.0) 1))))

(define-remote "magnify" (app times "[TIMES]") "Enlarge the picture by half, once or so many times"
    (:changes t)
  (zoom-by app 1.5 (parse-times times)))

(define-remote "zoom-in" (app times "[TIMES]") "The same as magnify" (:changes t)
  (zoom-by app 1.5 (parse-times times)))

(define-remote "zoom-out" (app times "[TIMES]") "Undo one magnify, or so many" (:changes t)
  (zoom-by app (/ 1.5) (parse-times times)))

(defparameter *zoomed-in* 2.0 "From this size on, ZOOM-ON keeps what the user has.")

(defun size-to-come (app)
  "How much the picture is enlarged once it has stopped moving."
  (if (and (app-focus app) (app-auto-fit app))
      (app-focus-size app)
      (* (app-magnification app) (exp (app-zoom-left app)))))

(defun zoom-on (app node)
  "Bring NODE to the middle, and enlarge it. If the picture is large already, it keeps its size
on the way there."
  (let* ((visit (visit-on-screen app)) (size (size-to-come app)) (graph (shown-graph visit))
         (settled (not (app-auto-fit app)))
         (usual (if (hub-p node) 3.0 5.0)))
    ;; Something inside a file fills the window without this.
    (when (current-inside visit) (show-whole app))
    (go-to-node app visit node usual)
    (when (>= size *zoomed-in*)
      (cond ((eq graph (shown-graph visit))
             ;; The camera goes to its usual distance meanwhile, and that must not show.
             (setf (app-focus-size app)
                   (if settled
                       (* size (/ (* 1.9 (max 3.0 (nth-value 1 (cloud-bounds graph))))
                                  (app-distance app)))
                       size)))
            (t (setf (app-focus-size app) (max size usual)
                     (app-magnification app) (max size usual)))))
    (setf (app-auto-fit app) t
          (app-zoom-left app) 0.0)))

(define-remote "magnify-on" (app name "[NAME]")
    "Bring the selection or NAME to the middle, large, or as large as the picture is already: a package, file, function, variable..."
    (:changes t)
  (zoom-on app (chosen-node app name))
  nil)

(define-remote "zoom-on" (app name "[NAME]") "The same as magnify-on" (:changes t)
  (zoom-on app (chosen-node app name))
  nil)

(defun focus-on (app node)
  "Select NODE and bring it to the middle, turned and enlarged as the picture is now."
  (let ((visit (visit-on-screen app)))
    ;; From a view of a part that doesn't have it, back to the whole.
    (when (and (visit-circle visit) (not (find node (graph-nodes (shown-graph visit)))))
      (show-whole app))
    (let ((size (and (app-focus app) (app-focus-size app))))
      (select app node)
      ;; It may be at another level of detail, or not have taken time. Later that would fit the window.
      (refresh-busy visit)
      (setf (app-focus app) node
            (app-focus-size app)
            (or size
                ;; The camera goes to another distance than for fitting, and that must not show.
                (let ((graph (shown-graph visit)))
                  (multiple-value-bind (middle radius) (cloud-bounds graph)
                    (/ (focus-distance radius)
                       (nth-value 1 (fitting-view app graph middle radius))))))))))

(define-remote "focus" (app name "[NAME]")
    "Select NAME, or take the selection, and bring it to the middle. The zoom and the rotation stay"
    (:changes t)
  (visit-on-screen app)
  (focus-on app (if (equal "" name)
                    (or (selected app)
                        (error "Nothing is selected. Select something or give a name"))
                    (find-named app name)))
  nil)

;;; Panning and turning: to which side, how far, and how often

(defun plain-minus (text)
  "TEXT with - before each number below zero, however that is written. A dash with a space after it
is none, and a long one never is."
  (ppcre:regex-replace-all "(^|\\s)(?:(?:minus|negative) -?|− ?|–)(?=\\d)" text "\\1-"))

(defun split-movement (text sides default)
  "The side, the number and how often in TEXT, like: left 20 3 times. Each may be missing: the side is
then DEFAULT, the number is empty, and the times are 1."
  (let* ((text (plain-minus (squeeze text))) (space (position #\Space text))
         (side (find (subseq text 0 space) sides :test #'string-equal))
         (rest (cond ((null side) text) (space (subseq text (1+ space))) (t ""))))
    (destructuring-bind (number times)
        (cond ((not (ppcre:scan "(?:\\dx| x| times?)$" rest)) (list rest ""))
              ((ppcre:register-groups-bind (number times)
                   ("^(-?\\d+(?: ?%| percent| degrees?)?) (\\S.* ?(?:times?|x))$" rest)
                 (list number times)))
              (t (list "" rest)))
      (values (or side default) number (parse-times times)))))

(defparameter *most-times* 1000 "More often than this makes no difference.")

(defparameter *pan-step* 25 "How far to pan, in percent of the window.")

(define-remote "pan" (app words "left|right|up|down [PERCENT] [N times]")
    "Look further to that side, by a quarter of the window or PERCENT of it, once or so many times"
    (:changes t)
  (visit-on-screen app)
  (multiple-value-bind (side percent times) (split-movement words '("left" "right" "up" "down") nil)
    (unless side (error "Pan left, right, up or down"))
    (let ((part (/ (* (min times *most-times*) (parse-number percent 1 200 *pan-step*)) 100.0)))
      ;; The picture goes the other way.
      (destructuring-bind (x y)
          (cdr (assoc side '(("left" 1 0) ("right" -1 0) ("up" 0 1) ("down" 0 -1)) :test #'string=))
        (pan-smoothly app (* x part (app-width app)) (* y part (app-height app)))
        (setf (app-auto-fit app) nil))))
  nil)

(defparameter *turn-step* 15 "How far to turn, in degrees.")

(defparameter *turns*
  '(("right" 1 0 0) ("left" -1 0 0) ("up" 0 -1 0) ("down" 0 1 0)
    ("clockwise" 0 0 1) ("counterclockwise" 0 0 -1))
  "Where each word turns: across, around the axis that goes up through the graph, the tilt, and the
picture itself.")

(defun turn-by-words (app words)
  "Turn as WORDS say, like: left 90 degrees 3 times. A number below zero goes the other way."
  (visit-on-screen app)
  (let* ((words (squeeze words)) (polar (ppcre:scan "(?i)^polar(?= |$)" words)))
    (multiple-value-bind (side degrees times)
        (split-movement (if polar (string-left-trim " " (subseq words 5)) words)
                        (if polar '("up" "down") (mapcar #'first *turns*))
                        (if polar "up" "right"))
      (when (ppcre:scan "^[^-\\d]" degrees)
        (error "Rotate right, left, up, down, clockwise or counterclockwise, or polar up or down"))
      (let* ((back (ppcre:scan "^-\\d" degrees))
             (angle (* times (parse-number (if back (subseq degrees 1) degrees) 1 360 *turn-step*)))
             ;; Once around at most
             (angle (if (> angle 360) (1+ (mod (1- angle) 360)) angle))
             (angle (if back (- angle) angle)))
        (apply #'turn-smoothly app
               (mapcar (lambda (way) (float (* way angle) 1.0))
                       (rest (assoc side *turns* :test #'string=)))))))
  nil)

(define-remote "rotate" (app words "[polar] [right|left|up|down|clockwise|counterclockwise] [DEGREES] [N times]")
    "Turn the graph to the right, or with polar up, or as said, by 15 degrees or DEGREES. Below 0 goes the other way. Clockwise turns the picture"
    (:changes t)
  (turn-by-words app words))

(define-remote "turn" (app words "[WAY] [DEGREES] [N times]") "The same as rotate" (:changes t)
  (turn-by-words app words))

(define-remote "edit" (app name "[NAME]")
    "Open the file or definition in Emacs for the user" (:changes t)
  (let ((node (chosen-node app name)))
    (unless (or (node-definition node) (eq :file (node-kind node)))
      (error "~A is not a file or a definition" (node-label node)))
    (edit-node app node))
  nil)

;;; Commands that run code of the project. The user is asked in the window each time, unless the
;;; project has an account of its own, also if they trust the project: that was said about what
;;; they start themselves.

(defun check-runnable (visit)
  (when (project-live-p (visit-project visit)) (error "SBCL itself is not run")))

(defun part-shares (visit node)
  "What part of all CPU time or memory was spent in NODE, and in its own code or NIL."
  (let ((profile (visit-profile visit)))
    (if (member (node-kind node) '(:file :package))
        (multiple-value-bind (all busiest own)
            (time-where profile
                        (if (eq :file (node-kind node))
                            (lambda (other) (equal (node-file node) (node-file other)))
                            (let ((part (part-finder visit 1)))
                              (lambda (other) (eq node (funcall part other))))))
          (declare (ignore busiest))
          (values all own))
        (time-at profile node))))

(defun describe-costs (app visit node)
  "The CPU time and the memory of NODE on a line."
  (let ((profile (visit-profile visit)))
    (flet ((now ()
             (multiple-value-bind (all own) (part-shares visit node)
               (format nil "~,1F% of the ~A~@[ (~,1F% in its own code)~]" (* 100 all)
                       (measure-name profile) (and own (* 100 own))))))
      (let ((time (now)))
        (format nil "~A: ~A~@[ and ~A~]" (node-label node) time
                (when (profile-all-memory profile)
                  (toggle-memory app)
                  (unwind-protect (now) (toggle-memory app))))))))

(defun show-costs (app visit node)
  "Say what NODE cost in the run that has just ended, and show it."
  (when (eq visit (current-visit app))
    (select app nil)
    (let* ((node (current-node visit node))
           (text (if node (describe-costs app visit node) "That is not in the project any more")))
      (when node
        (if (and (can-go-in-p node) (plusp (part-shares visit node)))
            (go-in app node)
            (zoom-on app node)))
      (say app "~A. C-c m shows the memory" text))))

(define-remote "profile" (app name "[NAME]")
    "Measure CPU time and memory of the test suite, and show NAME or all. The user is asked"
    (:changes t)
  (let* ((visit (visit-on-screen app)) (node (and (not (equal "" name)) (find-named app name))))
    (check-runnable visit)
    (call-with-permission app visit :new :profile
                          (lambda ()
                            (profile-visit app visit (parse-work "") :new
                                           (and node (lambda () (show-costs app visit node)))))))
  nil)

(define-remote "test" (app)
    "Run the test suite in a new Lisp and show what it says. The user is asked" (:changes t)
  (run-test-suite app (visit-on-screen app))
  nil)

(define-remote "coverage" (app)
    "Run the test suite in a new Lisp and dim what it never reaches. The user is asked"
    (:changes t)
  (let ((visit (visit-on-screen app)))
    (check-runnable visit)
    (call-with-permission app visit :new :coverage (lambda () (find-reached app visit nil))))
  nil)

(define-remote-keys
  ("check" "Compare the view with what ASDF would load. The user is asked" check-project)
  ("memory" "With timings: switch between CPU time and memory" switch-to-memory))

(define-remote "stop" (app)
    "Stop a profiler run. Its timings stay" (:changes t)
  (if (app-job app) (stop-job app) (error "Nothing is being profiled"))
  nil)

;;; Pictures of the window

(defun save-window (app)
  "Write the frame that was just drawn, with all that is on it, to the file that another
program has asked for."
  (destructuring-bind (file . done) (shiftf (app-picture app) nil)
    (handler-case
        (let ((width (app-width app)) (height (app-height app)))
          (gl:pixel-store :pack-alignment 1)
          (let ((pixels (gl:read-pixels 0 0 width height :rgb :unsigned-byte)))
            (bt:make-thread
             (lambda ()
               (funcall done (handler-case (progn (write-image file pixels width height) nil)
                               (error (condition) (princ-to-string condition)))))
             :name "cloud-view picture")))
      (error (condition) (funcall done (princ-to-string condition))))))

(defun picture-file (text)
  "Where to save a picture: TEXT, or the viewer's own file for them, which is replaced."
  (if (string= "" text)
      (let ((file (uiop:parse-native-namestring
                   (format nil "~A/view.png" (private-directory (socket-directory))))))
        (when (probe-file file) (delete-file file))
        file)
      (progn (unless (uiop:string-prefix-p "/" text) (error "Give the whole path"))
             (image-file text))))

(defun take-picture (app text)
  "Have the event loop save a picture, and wait for it. Returns the path."
  (let ((file (picture-file text)) (problem :late) (ready (bt:make-semaphore)))
    (run-in-viewer app (lambda ()
                         (setf (app-picture app)
                               (cons file (lambda (result)
                                            (setf problem result)
                                            (bt:signal-semaphore ready))))))
    (bt:wait-on-semaphore ready :timeout 10)
    (when problem
      (error "No picture: ~A" (if (eq :late problem) "the window did not draw in time" problem)))
    (uiop:native-namestring file)))

;;; Answering

(defun ask-event-loop (app function &optional (seconds 10))
  "The value of FUNCTION, called in the event loop. Its errors are signaled here."
  (let ((value nil) (problem nil) (late nil) (ready (bt:make-semaphore)))
    (run-in-viewer app (lambda ()
                         ;; What comes too late should not happen any more.
                         (unless late
                           (handler-case (setf value (funcall function))
                             (error (condition) (setf problem (princ-to-string condition))))
                           (bt:signal-semaphore ready))))
    (unless (bt:wait-on-semaphore ready :timeout seconds)
      (setf late t)
      (error "The viewer did not answer in time"))
    (when problem (error "~A" problem))
    value))

(defun wait-while (test seconds)
  (loop with end = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        while (and (funcall test) (< (get-internal-real-time) end)) do (sleep 0.05)))

(defun parse-control (line)
  "The command and argument in LINE, which came from outside."
  (let* ((tab (position #\Tab line)) (name (subseq line 0 tab))
         (argument (if tab (string-trim " " (subseq line (1+ tab))) "")))
    (when (find-if (lambda (char) (or (< (char-code char) 32) (= 127 (char-code char))))
                   argument)
      (error "That is not a request"))
    (let ((command (find name *remote-commands* :key #'remote-command-name :test #'string=)))
      (unless command (error "There is no such command. help lists them"))
      (when (and (string/= "" argument) (null (remote-command-argument command)))
        (error "~A takes no argument" name))
      (values command argument))))

(defun drive (app command argument)
  "Carry out COMMAND, which changes something, in the event loop."
  (when (app-minibuffer app)
    (error "The viewer waits for an answer from the user: ~A"
           (minibuffer-prompt (app-minibuffer app))))
  (setf (app-help-p app) nil
        (app-message app) ""
        (app-control-last app) (string-trim " " (format nil "~A ~A" (remote-command-name command)
                                                        argument)))
  (let ((*driven* t)) (funcall (remote-command-function command) app argument)))

(defun carry-out (app line)
  "The text to answer the request LINE with."
  (multiple-value-bind (command argument) (parse-control line)
    (let ((name (remote-command-name command)))
      (flet ((status () (ask-event-loop app (lambda () (describe-status app)))))
        (cond ((string= name "picture")
               ;; Not of the way to where the last command goes
               (wait-while (lambda () (camera-moves-p app)) 2)
               (take-picture app argument))
              ((string= name "wait")
               (wait-while (lambda () (or (app-loading app) (app-job app) (app-checking app)
                                          (app-minibuffer app)))
                           (if (string= "" argument)
                               60
                               (parse-number argument 1 600)))
               (status))
              ((remote-command-changes-p command)
               (ask-event-loop app (lambda () (drive app command argument)))
               (wait-while (lambda () (app-loading app)) 30)
               ;; Some of what follows from it happens in the next frame.
               (sleep 0.1)
               (status))
              (t (ask-event-loop app (lambda ()
                                       (funcall (remote-command-function command)
                                                app argument)))))))))

(defun answer-control (app stream)
  "Read a request from STREAM and answer it: a line with ok or error, and then text."
  (multiple-value-bind (word text)
      (handler-case (values "ok" (carry-out app (read-request stream)))
        (end-of-file () (values "error" "That is not a request"))
        (error (condition) (values "error" (princ-to-string condition))))
    (let ((text (clean-text (or text ""))))
      (format stream "~A~%~A~@[~%... cut off here, ~D characters are missing~]~%" word
              (string-right-trim '(#\Newline)
                                 (subseq text 0 (min *reply-limit* (length text))))
              (and (> (length text) *reply-limit*) (- (length text) *reply-limit*))))
    (finish-output stream)))

;;; Turning it on and off

(defun start-control (app &optional (directory (socket-directory)))
  (setf (app-control-last app) nil
        (app-control app) (start-listener app directory :name "control" :answer #'answer-control)))

(defun stop-control (app)
  (let ((listener (shiftf (app-control app) nil)))
    (when listener (stop-listener listener))))

(setf *command-group* "The view and everything else")

(defcommand toggle-control ("C-c d") (app)
  "Let other programs of yours, like Claude Code, see and drive this viewer, or stop that"
  (cond ((app-control app)
         (stop-control app)
         (say app "Other programs can't see or drive this viewer any more"))
        (t (start-control app)
           (say app "Programs that run as you can see and drive this viewer now, with ~
                     cloud-view --tell. C-c d stops that"))))
