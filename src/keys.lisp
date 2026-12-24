(in-package :ast-graph)

;;; Emacs-style keys: commands, chords, and the minibuffer.

(defstruct command name keys documentation function group)

(defvar *commands* '() "Every COMMAND, in the order they are defined.")
(defvar *keymap* (make-hash-table :test 'equal)
  "Key sequences such as \"C-x C-f\" -> COMMAND.")

(defvar *command-group* nil "The heading for the commands that are defined next.")

(defmacro defcommand (name keys (app) documentation &body body)
  "Define a command that takes the APP, run by any of KEYS or by M-x."
  `(progn
     (defun ,name (,app) ,documentation (declare (ignorable ,app)) ,@body)
     (register-command ',name ',keys ,documentation)))

(defun register-command (name keys documentation)
  (let ((command (make-command :name (string-downcase name) :keys keys
                               :documentation documentation :function name
                               :group *command-group*)))
    (setf *commands* (append (remove (command-name command) *commands*
                                     :key #'command-name :test #'string=)
                             (list command)))
    (dolist (key keys)
      (setf (gethash key *keymap*) command))))

(defun prefix-key-p (sequence)
  (let ((prefix (concatenate 'string sequence " ")))
    (loop for key being the hash-keys of *keymap*
            thereis (uiop:string-prefix-p prefix key))))

(defun run-command (app command)
  (handler-case (funcall (command-function command) app)
    (error (condition)
      (say app "~A" (clip (substitute #\Space #\Newline (princ-to-string condition)) 140)))))

;;; The minibuffer

(defstruct minibuffer
  prompt
  (text "") (point 0)
  candidates        ; function from the text to a list of strings, or NIL
  (matches '())
  (index nil)       ; the highlighted match
  (preselect t)     ; whether RET takes the first match when none was chosen
  accept            ; called with the final text
  change            ; called with the text after every edit, or NIL
  cancel            ; called on C-g, or NIL
  panel             ; draws the matches in a way of its own, called with the app, or NIL
  pick              ; called with a node that the user clicks instead, or NIL
  keys)             ; extra keys: alist of key -> function

(defun update-matches (app)
  (let ((mini (app-minibuffer app)))
    (when (minibuffer-candidates mini)
      (setf (minibuffer-matches mini)
            (funcall (minibuffer-candidates mini) (minibuffer-text mini))
            (minibuffer-index mini)
            (and (minibuffer-matches mini)
                 (minibuffer-preselect mini)
                 (not (path-designator-p (minibuffer-text mini)))
                 0)))
    (when (minibuffer-change mini)
      (funcall (minibuffer-change mini) (minibuffer-text mini)))))

(defun refresh-matches (app mini)
  "Look for the matches again if MINI still asks. What is highlighted stays so."
  (when (eq mini (app-minibuffer app))
    (let* ((index (minibuffer-index mini)) (chosen (and index (nth index (minibuffer-matches mini)))))
      (update-matches app)
      (let ((place (and chosen (position chosen (minibuffer-matches mini) :test #'equal))))
        (when place (setf (minibuffer-index mini) place))))))

(defun read-from-minibuffer (app prompt accept &rest options)
  (setf (app-minibuffer app) (apply #'make-minibuffer :prompt prompt :accept accept options)
        (app-help-p app) nil
        (app-message app) "")
  (update-matches app))

(defun matching (names)
  "A candidate function: exact match first, then prefixes, then substrings."
  (lambda (text)
    (let ((text (string-downcase (string-trim " " text))))
      (flet ((rank (name)
               (let ((place (search text name)))
                 (cond ((string= text name) 0)
                       ((eql place 0) 1)
                       (place 2)))))
        (stable-sort (remove-if-not #'rank names) #'< :key #'rank)))))

(defun matching-names (names)
  "Like MATCHING, for names with capitals. Leaves paths alone."
  (lambda (text)
    (unless (path-designator-p text)
      (remove-if-not (lambda (name) (search text name :test #'char-equal)) names))))

(defun path-candidates (text)
  "Directories, .asd files and .lisp files that complete the path TEXT."
  (ignore-errors
   (let* ((slash (position #\/ text :from-end t))
          (typed (if slash (subseq text 0 (1+ slash)) ""))
          (partial (if slash (subseq text (1+ slash)) text))
          (directory (uiop:parse-native-namestring
                      (expand-path (if slash typed "./")) :ensure-directory t))
          (names
            (append (mapcar (lambda (path)
                              (concatenate 'string (car (last (pathname-directory path))) "/"))
                            (uiop:subdirectories directory))
                    (mapcar #'file-namestring
                            (remove-if-not (lambda (path)
                                             (member (pathname-type path) '("asd" "lisp")
                                                     :test #'equal))
                                           (uiop:directory-files directory))))))
     (loop for name in names
           when (and (uiop:string-prefix-p partial name)
                     (or (plusp (length partial)) (char/= #\. (char name 0))))
             collect (concatenate 'string typed name)))))

(defun replace-text (app text)
  (let ((mini (app-minibuffer app)))
    (setf (minibuffer-text mini) text (minibuffer-point mini) (length text))
    (update-matches app)))

(defun complete-text (app)
  "TAB: extend the text as far as all matches agree, or take the highlighted one."
  (let* ((mini (app-minibuffer app))
         (text (minibuffer-text mini))
         (matches (remove-if-not (lambda (match) (uiop:string-prefix-p text match))
                                 (minibuffer-matches mini)))
         (common (and matches
                      (reduce (lambda (a b) (subseq a 0 (or (mismatch a b) (length a))))
                              matches))))
    (cond ((and common (> (length common) (length text))) (replace-text app common))
          ((minibuffer-matches mini)
           (replace-text app (nth (or (minibuffer-index mini) 0) (minibuffer-matches mini)))))))

(defun accept-minibuffer (app)
  (let* ((mini (app-minibuffer app))
         (text (string-trim " " (minibuffer-text mini)))
         (index (minibuffer-index mini)))
    (setf (app-minibuffer app) nil)
    (handler-case (funcall (minibuffer-accept mini)
                           (or (and index (nth index (minibuffer-matches mini))) text))
      (error (condition) (say app "~A" condition)))))

(defun pick-node (app node)
  "The user clicked NODE while a prompt asks for one."
  (let ((mini (shiftf (app-minibuffer app) nil)))
    (handler-case (funcall (minibuffer-pick mini) node)
      (error (condition) (say app "~A" condition)))))

(defun accept-match (app index)
  "The user clicked a match."
  (setf (minibuffer-index (app-minibuffer app)) index)
  (accept-minibuffer app))

(defun move-match (app step)
  (let* ((mini (app-minibuffer app)) (count (length (minibuffer-matches mini))))
    (when (plusp count)
      (setf (minibuffer-index mini)
            (cond ((minibuffer-index mini)
                   (max 0 (min (1- count) (+ step (minibuffer-index mini)))))
                  ((plusp step) 0)
                  (t (1- count)))))))

(defun edit-minibuffer (app start end replacement)
  "Replace the text from START to END and leave point after REPLACEMENT."
  (let* ((mini (app-minibuffer app)) (text (minibuffer-text mini)))
    (setf (minibuffer-text mini)
          (concatenate 'string (subseq text 0 start) replacement (subseq text end))
          (minibuffer-point mini) (+ start (length replacement)))
    (update-matches app)))

(defun minibuffer-insert (app string)
  (let ((point (minibuffer-point (app-minibuffer app))))
    (edit-minibuffer app point point string)))

(defun word-start (text point)
  (let ((end (position-if #'alphanumericp text :end point :from-end t)))
    (if end
        (1+ (or (position-if-not #'alphanumericp text :end end :from-end t) -1))
        0)))

(defun scroll-under-menu (app lines)
  "Scroll the popup that a short list of choices is about. Returns NIL if there is none."
  (let ((popup (app-popup app)))
    (when (and popup (> (length (popup-lines popup)) (popup-shown popup))
               (< (length (minibuffer-matches (app-minibuffer app))) 10))
      (scroll-popup popup lines)
      t)))

(defun minibuffer-key (app key)
  (let* ((mini (app-minibuffer app))
         (text (minibuffer-text mini))
         (point (minibuffer-point mini))
         (extra (cdr (assoc key (minibuffer-keys mini) :test #'string=))))
    (flet ((key-p (&rest keys) (member key keys :test #'string=)))
      (cond
        (extra (funcall extra))
        ((key-p "C-g" "ESC")
         (setf (app-minibuffer app) nil)
         (when (minibuffer-cancel mini) (funcall (minibuffer-cancel mini)))
         (say app "Quit"))
        ((key-p "RET" "C-j" "C-m") (accept-minibuffer app))
        ((key-p "TAB" "C-i") (complete-text app))
        ((key-p "C-n" "<down>") (move-match app 1))
        ((key-p "C-p" "<up>") (move-match app -1))
        ((key-p "C-v" "<next>") (or (scroll-under-menu app 10) (move-match app 10)))
        ((key-p "M-v" "<prior>") (or (scroll-under-menu app -10) (move-match app -10)))
        ((key-p "DEL" "C-h") (when (plusp point) (edit-minibuffer app (1- point) point "")))
        ((key-p "C-d" "<delete>")
         (when (< point (length text))
           (edit-minibuffer app point (1+ point) "")))
        ((key-p "C-k") (edit-minibuffer app point (length text) ""))
        ((key-p "C-u") (edit-minibuffer app 0 point ""))
        ((key-p "M-DEL" "C-w") (edit-minibuffer app (word-start text point) point ""))
        ((key-p "C-y")
         (minibuffer-insert app (string-trim '(#\Newline #\Space #\Return)
                                             (or (ignore-errors (sdl2-ffi.functions:sdl-get-clipboard-text))
                                                 ""))))
        ((key-p "C-a" "<home>") (setf (minibuffer-point mini) 0))
        ((key-p "C-e" "<end>") (setf (minibuffer-point mini) (length text)))
        ((key-p "C-f" "<right>") (setf (minibuffer-point mini) (min (length text) (1+ point))))
        ((key-p "C-b" "<left>") (setf (minibuffer-point mini) (max 0 (1- point))))
        ((key-p "SPC") (minibuffer-insert app " "))
        ((= 1 (length key)) (minibuffer-insert app key))))))

;;; Dispatch

(defun handle-key (app key)
  "KEY is one key in Emacs notation: \"C-x\", \"RET\", \"b\"."
  (cond
    ((app-minibuffer app) (minibuffer-key app key))
    ((and (null (app-prefix app)) (microphone-panel-p (app-popup app))
          (microphone-panel-key app (app-popup app) key)))
    ;; ESC followed by a key is Meta.
    ((and (equal "ESC" (first (app-prefix app))) (string/= key "ESC") (string/= key "C-g")
          (not (uiop:string-prefix-p "M-" key)))
     (pop (app-prefix app))
     (handle-key app (concatenate 'string "M-" key)))
    (t
     (let* ((keys (cons key (app-prefix app)))
            (sequence (format nil "~{~A~^ ~}" (reverse keys)))
            (command (gethash sequence *keymap*)))
       (setf (app-prefix app) (if (string= key "C-g") (app-prefix app) '()))
       (cond ((string= key "C-g") (keyboard-quit app))
             (command (setf (app-message app) "")
                      (run-command app command))
             ((or (prefix-key-p sequence) (string= key "ESC"))
              (setf (app-prefix app) keys)
              (say app "~A-" sequence))
             (t (say app "~A is undefined" sequence)))))))

;;; Commands: moving between packages

(setf *command-group* "Moving between projects")

(defcommand find-project ("C-x C-f") (app)
  "Open a project by system name, package name or path"
  (read-from-minibuffer app "Open project: "
                        (lambda (text)
                          (unless (string= text "") (visit-designator app text)))
                        :candidates (lambda (text)
                                      (if (path-designator-p text)
                                          (path-candidates text)
                                          (project-candidates text))))
  ;; There may be new ones.
  (let ((mini (app-minibuffer app)))
    (look-for-projects app (lambda () (refresh-matches app mini)))))

(defcommand switch-to-package ("C-x b") (app)
  "Switch to a project already on the trail"
  (let* ((visits (append (rest (app-visits app)) (app-forward app)
                         (and (app-visits app) (list (current-visit app)))))
         (names (mapcar (lambda (visit) (project-name (visit-project visit))) visits)))
    (if (rest names)
        (read-from-minibuffer app (format nil "Switch to project (default ~A): " (first names))
                              (lambda (name)
                                (let ((ahead (find name (app-forward app) :test #'string=
                                                   :key (lambda (visit)
                                                          (project-name (visit-project visit))))))
                                  (if ahead
                                      (loop do (next-package app)
                                            until (eq ahead (current-visit app)))
                                      (visit-designator app name))))
                              :candidates (matching names))
        (say app "No other project has been visited"))))

(defcommand previous-package ("M-,") (app)
  "Go back to the previously viewed project"
  (if (rest (app-visits app))
      (return-to app (second (app-visits app)))
      (say app "Nothing further back")))

(defcommand next-package ("C-x <right>") (app)
  "Go forward again after going back"
  (cond ((app-forward app)
         (push (pop (app-forward app)) (app-visits app))
         (arrive app))
        (t (say app "Nothing further forward"))))

(defcommand kill-package ("C-x k") (app)
  "Close this project and return to the previous one"
  (cond ((rest (app-visits app))
         (pop (app-visits app))
         (arrive app))
        (t (say app "This is the only project open"))))

(defcommand refresh-package ("g") (app)
  "Read the source again, for example after editing it"
  (refresh app))

;;; Commands: moving within a package

(setf *command-group* "Moving within a project")

(defun step-selection (app step test)
  "Select the next node after the current one that passes TEST, going around.
While some definitions are marked, that is the next one of those."
  (let ((graph (current-graph app)))
    (when graph
      (let* ((marks (visit-marks (current-visit app)))
             (nodes (if (and marks (not (eq test #'cube-p)))
                        (coerce (remove-if #'cube-p (marks-order marks)) 'vector)
                        (remove-if-not (if (and (current-inside (current-visit app))
                                                (not (eq test #'cube-p)))
                                           ;; Other files are part of the way there.
                                           (lambda (node)
                                             (not (or (cube-p node) (node-owner node))))
                                           (if (and (< (visit-level (current-visit app)) 3)
                                                    (eq test #'definition-node-p)
                                                    (visit-busy (current-visit app)))
                                               #'hub-p
                                               test))
                                       (graph-nodes graph))))
             (count (length nodes))
             (place (position (selected app) nodes)))
        (if (zerop count)
            (say app "There are none here")
            (select app
                    (aref nodes (cond (place (mod (+ place step) count))
                                      ((plusp step) 0)
                                      (t (1- count))))
                    :focus t))))))

(defun definition-node-p (node)
  (and (node-definition node) (null (node-owner node))))

(defcommand next-definition ("C-n" "<down>") (app)
  "Select the next definition"
  (step-selection app 1 #'definition-node-p))

(defcommand previous-definition ("C-p" "<up>") (app)
  "Select the previous definition"
  (step-selection app -1 #'definition-node-p))

(defcommand next-dependency ("C-f" "<right>") (app)
  "Select the next cube"
  (step-selection app 1 #'cube-p))

(defcommand previous-dependency ("C-b" "<left>") (app)
  "Select the previous cube"
  (step-selection app -1 #'cube-p))

(defcommand first-definition ("M-<") (app)
  "Select the first definition"
  (select app nil)
  (step-selection app 1 #'definition-node-p))

(defcommand last-definition ("M->") (app)
  "Select the last definition"
  (select app nil)
  (step-selection app -1 #'definition-node-p))

(defcommand find-definition ("RET" "M-.") (app)
  "Open the selection: a cube or a file here, a definition in Emacs"
  (let ((node (selected app)))
    (cond ((null node) (say app "Nothing is selected"))
          ((or (cube-p node) (end-node-p node) (eq :file (node-kind node))) (activate app node))
          ((node-file node) (edit-node app node))
          (t (say app "~A has no source of its own" (node-label node))))))

(defun searched-graph (app)
  "The graph to search: what is on screen, or at the top level all of the project. What is
found there shows, even if it took no time."
  (let ((visit (current-visit app)))
    (and visit (if (visit-busy visit) (visit-graph visit) (shown-graph visit)))))

(defun search-forward (app text start step)
  "Select the first node from START whose label contains TEXT."
  (let* ((nodes (graph-nodes (searched-graph app)))
         (count (length nodes)))
    (loop repeat count
          for index = (mod start count) then (mod (+ index step) count)
          when (search text (node-label (aref nodes index)) :test #'char-equal)
            do (select app (aref nodes index) :focus t)
               (return index))))

(defun start-search (app direction)
  (let ((graph (searched-graph app)))
    (if (null graph)
        (say app "Open a project first")
        (let ((before (selected app)) (level (visit-level (current-visit app)))
              (place (or (position (selected app) (graph-nodes graph)) 0)))
          (labels ((mini-text () (minibuffer-text (app-minibuffer app)))
                   (look (start step)
                     (unless (string= "" (mini-text))
                       (let ((found (search-forward app (mini-text) start step)))
                         (setf (minibuffer-prompt (app-minibuffer app))
                               (if found "I-search: " "Failing I-search: "))
                         (when found (setf place found))))))
            (read-from-minibuffer
             app "I-search: " (constantly nil)
             :change (lambda (text) (declare (ignore text)) (look place direction))
             :cancel (lambda ()
                       ;; Definitions that were found may have changed that.
                       (setf (visit-level (current-visit app)) level)
                       (select app before)
                       (setf (app-focus app) nil))
             :keys (list (cons "C-s" (lambda () (look (1+ place) 1)))
                         (cons "C-r" (lambda () (look (1- place) -1))))))))))

(defcommand isearch-forward ("C-s") (app)
  "Search for a name in this project"
  (start-search app 1))

(defcommand isearch-backward ("C-r") (app)
  "Search backward for a name in this project"
  (start-search app -1))

(defcommand expand-definition ("+") (app)
  "Show the syntax tree of the selected definition"
  (let* ((selected (selected app))
         (node (and selected (or (node-owner selected) selected))))
    (cond ((not (and node (node-definition node))) (say app "Select a definition first"))
          ((and (expanded-p (current-graph app) node) (<= (visit-level (current-visit app)) 3))
           (say app "Already expanded"))
          (t (contract-node (current-graph app) node) ; which may show some of its forms
             (expand-node (current-graph app) node)
             (setf (app-focus app) node)))))

(defcommand contract-definition ("-") (app)
  "Hide the syntax tree of the selected definition"
  (let* ((selected (selected app))
         (node (and selected (or (node-owner selected) selected))))
    (when (and node (node-definition node))
      (contract-node (current-graph app) node)
      (setf (app-hover app) nil)
      (select app node))))

;;; Commands: showing only a part

(defun show-circle (app center steps)
  (let ((visit (current-visit app)))
    (draw-circle-around visit center steps)
    (reset-view app)
    (select app center)
    (say app "~A, with what it uses and what uses it, ~D step~:P away. ~
              w widens it, n narrows it, f shows everything"
         (node-label center) steps)))

(defun show-whole (app)
  (leave-circle (current-visit app))
  (refresh-busy (current-visit app))
  (reset-view app)
  (say app "~:[Showing the whole project~;The top level: only what took time. h shows everything~]"
       (let ((visit (current-visit app))) (and (visit-busy visit) (only-measured-p visit)))))

(defcommand focus-definition ("f") (app)
  "Show only what the selection uses and is used by, or all"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (circle (and (not (flat-view visit)) (visit-circle visit)))
         (node (and (selected app) (definition-of (selected app)))))
    (cond ((and circle (or (null node) (eq node (circle-center circle)))) (show-whole app))
          ((null node) (error "Select a definition first, for example with a right click"))
          ((or (node-definition node) (cube-p node)) (show-circle app node 1))
          (t (error "~A is not a definition or a cube" (node-label node))))))

(defun current-circle (app)
  (or (and (current-visit app) (not (flat-view (current-visit app)))
           (visit-circle (current-visit app)))
      (error "Select a definition and press f first")))

(defcommand widen-circle ("w") (app)
  "After f: show one step more of uses and users"
  (let* ((circle (current-circle app)) (count (length (circle-nodes circle))))
    (show-circle app (circle-center circle) (1+ (circle-steps circle)))
    (when (= count (length (circle-nodes (current-circle app))))
      (show-circle app (circle-center circle) (circle-steps circle))
      (say app "Nothing else is connected to ~A this way" (node-label (circle-center circle))))))

(defcommand narrow-circle ("n") (app)
  "After f: show one step less"
  (let ((circle (current-circle app)))
    (if (= 1 (circle-steps circle))
        (say app "This is the smallest circle. f shows everything")
        (show-circle app (circle-center circle) (1- (circle-steps circle))))))

;;; Commands: profiling

(setf *command-group* "Profiling")

(defcommand profile-package ("C-c p") (app)
  "Profile: run this project and show CPU time on the lines"
  (let ((visit (current-visit app)) (user nil))
    (when (and visit (project-live-p (visit-project visit)))
      (error "SBCL can't be loaded again to profile it. Profile a project that uses it"))
    (when visit (setf user (profile-user (visit-project visit))))
    (if (null visit)
        (say app "Open a project first")
        (read-from-minibuffer
         app "Profile in (or type a Swank port): "
         (lambda (place-name)
           (let ((place (parse-place place-name)))
             (setf (app-profile-place app) place-name)
             (ask-for-work app visit place)))
         :candidates (lambda (text)
                       (let* ((new (format nil "new Lisp~@[ as the user ~A~]" user))
                              (places (list new "Lisp in Emacs (SLIME or Sly)"))
                              (last (if (eq :new (parse-place (app-profile-place app)))
                                        new
                                        (app-profile-place app))))
                         (remove-if-not (lambda (place)
                                          (search text place :test #'char-equal))
                                        (cons last (remove last places :test #'string=)))))))))

(defun ask-for-work (app visit place)
  (let* ((name (project-name (visit-project visit)))
         (before (or (cdr (assoc name (app-profile-work app) :test #'string=)) "")))
    (read-from-minibuffer
     app (format nil "Run in ~(~A~) (empty: test suite~:[~;, 20: watch 20 s, watch: until C-g~]): "
                 (main-package-name (visit-project visit)) (not (eq place :new)))
     (lambda (text)
       (push (cons name text) (app-profile-work app))
       (call-with-permission app visit place :profile
                             (lambda () (profile-visit app visit (parse-work text) place))))
     :text before :point (length before))))

(defcommand quit-profile ("q") (app)
  "Stop profiling, or hide the timings, or show them again"
  (let ((visit (current-visit app)) (ended (just-ended-p app)))
    (cond ((app-job app) (stop-job app))
          ((null visit))
          ((and ended (visit-profile visit))
           (say app "The run had just ended by itself. q hides the timings"))
          (t (hide-timings app visit)))))

(defcommand recent-timings ("C-c r") (app)
  "Show the CPU time of the last few seconds, or all of it"
  (toggle-recent app))

(defcommand switch-to-memory ("C-c m") (app)
  "Switch between CPU time and allocated memory"
  (toggle-memory app))

(defcommand reset-counters ("C-c z") (app)
  "Count CPU time from zero again, without stopping the program"
  (reset-timings app))

(defcommand save-counters ("C-x C-s") (app)
  "Save the timings"
  (let* ((visit (measured-visit app))
         (name (substitute-if #\- (lambda (char) (find char "/: "))
                              (format nil "~A ~A" (project-name (visit-project visit))
                                      (date-text)))))
    (read-from-minibuffer app "Save timings as: "
                          (lambda (text)
                            (when (string= text "") (error "No name given"))
                            (save-timings app visit text))
                          :text name :point (length name))))

(defcommand open-counters ("C-c o") (app)
  "Open saved timings, with their project"
  (read-from-minibuffer app "Open timings: "
                        (lambda (text)
                          (when (string= text "") (error "There are no saved timings yet"))
                          (open-timings app text))
                        :candidates (matching-names (saved-profile-names))))

(defcommand compare-counters ("C-c c") (app)
  "Compare with earlier timings: what got faster or slower"
  (let ((visit (ignore-errors (measured-visit app))) (names (saved-profile-names)))
    (flet ((ask (prompt function)
             (unless names (error "There are no saved timings yet. C-x C-s saves them"))
             (read-from-minibuffer app prompt
                                   (lambda (text)
                                     (when (string= text "") (error "No timings given"))
                                     (funcall function text))
                                   :candidates (matching-names names))))
      (cond ((and visit (profile-comparison (visit-profile visit))) (stop-comparing app visit))
            (visit (ask "Compare with the earlier timings: "
                        (lambda (before) (compare-timings app visit before))))
            (t (ask "Earlier timings: "
                    (lambda (before)
                      (ask "Compare with the later timings: "
                           (lambda (later)
                             (open-timings app later
                                           :then (lambda (visit)
                                                   (compare-timings app visit before))))))))))))

;;; Commands: the view

(setf *command-group* "The view and everything else")

(defparameter *zoom-step* 1.11 "How much one step of the wheel enlarges the picture.")

(defun zoom (app factor &optional (x (/ (app-width app) 2.0)) (y (/ (app-height app) 2.0)))
  "Enlarge the picture by FACTOR over the next frames. What is at X, Y in the window stays."
  (setf (app-auto-fit app) nil
        (app-zoom-place app) (list x y))
  (incf (app-zoom-left app) (log factor)))

(defparameter *smallest-picture* 0.05 "The least that the picture can be enlarged.")
(defparameter *largest-picture* 400.0 "The most that the picture can be enlarged.")

(defun zoom-often (app factor times &rest place)
  "ZOOM by FACTOR so many TIMES in one movement, but only as far as the picture can go. The powers
of FACTOR would soon be too large for a number."
  (let* ((now (+ (log (app-magnification app)) (app-zoom-left app)))
         (goal (+ now (* (max -1000 (min 1000 times)) (log factor))))
         (goal (max (log *smallest-picture*) (min (log *largest-picture*) goal))))
    (apply #'zoom app (exp (- goal now)) place)))

(defun scroll-page (app direction)
  "Scroll the popup, if there is one, by a page. Returns true if so."
  (let ((popup (app-popup app)))
    (when popup
      (scroll-popup popup (* direction (max 1 (- (popup-shown popup) 2))))
      t)))

(defcommand zoom-in ("C-v" "<next>") (app)
  "Zoom in, or scroll down in a popup"
  (or (scroll-page app 1) (zoom app 1.25)))

(defcommand zoom-out ("M-v" "<prior>") (app)
  "Zoom out, or scroll up in a popup"
  (or (scroll-page app -1) (zoom app 0.8)))

(defcommand recenter ("C-l") (app)
  "Fit what is shown in the window"
  (reset-camera app))

(defcommand toggle-pause ("SPC") (app)
  "Freeze or resume the layout, or a playback"
  (let ((playback (current-playback app)))
    (cond (playback (pause-playback app playback))
          (t (setf (app-paused app) (not (app-paused app)))
             (say app (if (app-paused app) "Layout paused" "Layout running"))))))

(defcommand describe-bindings ("?") (app)
  "Show or hide the list of keys in the window"
  (setf (app-help-p app) (not (app-help-p app))))

(defcommand execute-command ("M-x") (app)
  "Run a command by name"
  (read-from-minibuffer app "M-x "
                        (lambda (name)
                          (let ((command (find name *commands* :key #'command-name
                                                               :test #'string=)))
                            (if command
                                (run-command app command)
                                (say app "No command called ~A" name))))
                        :candidates (matching (sort (mapcar #'command-name *commands*)
                                                    #'string<))))

(defcommand keyboard-quit ("C-g") (app)
  "Cancel a prompt, a load or the selection, or stop profiling"
  (let ((busy (or (app-prefix app) (app-minibuffer app) (app-help-p app) (app-loading app)
                  (app-popup app)
                  (selected app))))
    (setf (app-prefix app) '()
          (app-minibuffer app) nil
          (app-help-p app) nil
          (app-popup app) nil
          (app-focus app) nil)
    (when (app-loading app) (cancel-loading app))
    (stop-check app)
    (when (app-voice app) (stop-claude (voice-claude (app-voice app))))
    (select app nil)
    (cond ((null (app-job app)) (say app "Quit"))
          (busy (say app "Quit. C-g again stops profiling"))
          (t (stop-job app)))))

(defcommand quit-viewer ("C-x C-c") (app)
  "Leave the viewer"
  (setf (app-quit app) t))
