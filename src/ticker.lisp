(in-package :ast-graph)

;;; What the line at the bottom says about the microphone: at its left the state, which stays where
;;; it is, and at its right tips on what to say, which move from right to left. What was heard takes
;;; their place for some seconds. Each tip is chosen when it comes in at the right, so that it fits
;;; what is on screen, and nothing that can be read already changes.

(defparameter *ticker-speed* 8.0 "How many letters go by in a second.")
(defparameter *ticker-gap* 6 "How many letters of room there are between two tips.")
(defparameter *least-ticker* 24 "With less room than this many letters there are no tips.")
(defparameter *heard-stays* 4 "For how many seconds to show what was heard.")
(defparameter *trouble-stays* 9 "The same for why it did nothing.")

(defstruct ticker
  (tape '())   ; list of (TIP . X), the leftmost first. X is where TIP begins in the window
  (shown '())  ; the tips of this round, latest first
  (time nil)   ; when TAPE was last moved, in internal real time
  (noted nil)  ; (HEARD . TROUBLE) as they were last
  (since nil)) ; since when they are so

;;; Tips. What one can say is in quotes, and a test sees that it is understood.

(defun spoken-example (node)
  "The name of NODE as one says it."
  (ppcre:regex-replace-all "[^a-z0-9]+"
                           (ppcre:regex-replace "\\.lisp$" (string-downcase (node-label node)) " dot lisp")
                           " "))

(defun example-nodes (graph)
  "A file and the most used function of GRAPH, or NIL for what it doesn't have."
  (flet ((best (test)
           (let ((found nil))
             (loop for node across (graph-nodes graph)
                   when (and (null (node-owner node)) (funcall test node)
                             (alpha-char-p (char (node-label node) 0))
                             (<= (length (node-label node)) 24)
                             (or (null found) (> (node-degree node) (node-degree found))))
                     do (setf found node))
             found)))
    (values (best (lambda (node) (eq :file (node-kind node))))
            (best (lambda (node) (eq :function (node-kind node)))))))

(defun tips-of-the-moment (app)
  "Tips for just what is on screen."
  (let* ((visit (current-visit app)) (inside (current-inside visit)) (profile (visit-profile visit)))
    (remove nil
            (list
             (when (app-job app) "\"Stop the profile\" ends the run")
             (when inside "\"Go out\" leads out of here")
             (when (and (visit-circle visit) (not inside)) "\"Top level\" shows everything again")
             (when (visit-selected visit) "\"Focus on this\" brings the selection to the middle")
             (when (and (visit-selected visit) (definition-node-p (definition-of (visit-selected visit))))
               "\"Edit this\" opens the selection in Emacs")
             (when (and profile (profile-all-memory profile))
               (if (eq :memory (profile-measure profile))
                   "\"CPU time\" shows where the time went"
                   "\"Memory use\" shows what allocated memory"))
             (when (and profile (describe-hidden visit)) "\"Show unused code\", or hide it")
             (when (rest (app-visits app)) "\"Go back\" leads to the project before")))))

(defun usual-tips (app)
  "Tips for any project, with names from the one on screen."
  (let ((visit (current-visit app)))
    (multiple-value-bind (file function) (example-nodes (visit-graph visit))
      (let ((other (find-if (lambda (project)
                              (and (equal "local project" (found-origin project))
                                   (string/= (found-name project) (project-name (visit-project visit)))))
                            (known-projects))))
        (remove nil
                (list
                 (and function (format nil "Say \"magnify ~A\"" (spoken-example function)))
                 (and file (format nil "\"Focus ~A\" moves it to the middle" (spoken-example file)))
                 "\"Magnify 3 times\", or \"zoom out twice\""
                 "\"Pan left\", or \"pan right 3 times\""
                 "\"Rotate 90 degrees\", or \"rotate minus 90 degrees\" to turn it back"
                 "\"Rotate polar 90 degrees\" turns it up, and \"rotate polar down\" the other way"
                 (if other
                     (format nil "\"Open project ~A\", or \"open project\" for the list"
                             (spoken-form-in-words (found-name other)))
                     "\"Open project\" lists your projects")
                 "\"Claude, what does this do?\" asks Claude"
                 "\"Get me a profile\" shows where the time goes"
                 "\"Run the tests\""
                 "\"File level\", \"package level\" or \"definition level\" for more or less detail"
                 "\"Show classes\", \"show packages\" or \"show conditions\""
                 "\"Fit the window\" shows all of it"
                 "End with \"over\" to be heard at once"
                 "C-c i chooses the microphone"
                 "C-c v or \"stop listening\" turns it off"))))))

(defun spoken-form-in-words (name) (ppcre:regex-replace-all "[^a-z0-9]+" (string-downcase name) " "))

(defun voice-tips (app voice)
  "What to say now, what fits the moment first."
  (let ((working (claude-process (voice-claude voice))))
    (append
     (when (closes-now-p app voice :thanks) '("Say \"thanks\" to close this"))
     (cond ((eq :claude (voice-mode voice))
           (if working
               '("Claude is at work. \"Stop\" ends that" "\"View command\" ends it too, and takes commands")
               '("What you say goes to Claude" "\"View command\" goes back to commands"
                 "End with \"over\" to send it at once" "Half a minute without a word ends this")))
          ((null (current-visit app))
           '("\"Open project\" lists your projects" "C-c i chooses the microphone"
             "C-c v or \"stop listening\" turns it off"))
          (t (append (and working '("Claude is still at work. \"Claude, stop\" ends that"))
                     (tips-of-the-moment app)
                     (usual-tips app)))))))

(defun next-tip (ticker tips)
  "The first of TIPS that this round hasn't had. After the last one a new round begins. A tip that
didn't fit for a while comes again as soon as it does."
  (setf (ticker-shown ticker) (intersection (ticker-shown ticker) tips :test #'string=))
  (flet ((new () (find-if-not (lambda (tip) (member tip (ticker-shown ticker) :test #'string=)) tips)))
    (let ((tip (or (new)
                   (progn (setf (ticker-shown ticker) '()) (new)))))
      (when tip (push tip (ticker-shown ticker)))
      tip)))

;;; Moving

(defun move-ticker (ticker tips left right advance still)
  "Move the tape between LEFT and RIGHT to where it is now, for letters that are ADVANCE wide. TIPS is
a function that gives what may come next. If it should be STILL, only its time goes on."
  (let* ((now (get-internal-real-time))
         ;; After standing still for a while, for whatever reason, it goes on from there.
         (seconds (min 0.25 (/ (- now (or (ticker-time ticker) now)) internal-time-units-per-second)))
         (gap (* advance *ticker-gap*)))
    (flet ((end (item) (+ (cdr item) (* advance (length (car item))))))
      (setf (ticker-time ticker) now)
      (unless still
        (dolist (item (ticker-tape ticker)) (decf (cdr item) (* seconds advance *ticker-speed*))))
      (setf (ticker-tape ticker)
            (remove-if (lambda (item) (<= (end item) left)) (ticker-tape ticker)))
      (loop repeat 50                   ; a wide window, all empty
            for last = (first (last (ticker-tape ticker)))
            for place = (cond ((null last) left) (t (+ (end last) gap)))
            while (< place right)
            do (let ((tip (next-tip ticker (funcall tips))))
                 (unless tip (return))
                 (setf (ticker-tape ticker) (append (ticker-tape ticker) (list (cons tip place)))))))))

;;; What was heard

(defun voice-notice (app voice)
  "What was heard, while that is new, and as the second value whether it did nothing."
  (let ((ticker (app-ticker app)) (heard (voice-heard voice)) (trouble (voice-trouble voice))
        (now (get-internal-real-time)))
    (unless (and (eq heard (car (ticker-noted ticker))) (eq trouble (cdr (ticker-noted ticker))))
      (setf (ticker-noted ticker) (cons heard trouble)
            (ticker-since ticker) now))
    (when (and (or heard trouble)
               (< (- now (ticker-since ticker))
                  (* (if trouble *trouble-stays* *heard-stays*) internal-time-units-per-second)))
      (values (if trouble (format nil "~A~@[: ~A~]" trouble heard) (format nil "Heard: ~A" heard))
              (and trouble t)))))

(defun voice-paused-p (voice)
  "True while the microphone is closed because another window has the keyboard, or not open yet."
  (and (or (voice-away voice) (eq :paused (voice-state voice))) t))

(defun describe-voice (voice)
  "The state in one or two words, and its color."
  (let ((claude (eq :claude (voice-mode voice))))
    (cond ((voice-paused-p voice) (values "PAUSED" '(0.66 0.68 0.74)))
          ((eq :thinking (voice-state voice)) (values "WRITING" '(1.0 0.86 0.45)))
          ((eq :hearing (voice-state voice)) (values "HEARING" '(1.0 1.0 1.0)))
          ((and claude (claude-process (voice-claude voice))) (values "CLAUDE WORKS" '(1.0 0.62 0.45)))
          (claude (values "TO CLAUDE" '(1.0 0.62 0.45)))
          (t (values "LISTENING" '(0.45 0.93 0.72))))))

(defparameter *voice-state-letters* 12 "The room for DESCRIBE-VOICE, so that nothing moves with it.")

;;; Drawing

(defun draw-tip (font tip x y)
  "Draw TIP, with what one can say in a brighter color."
  (loop with said = nil
        for start = 0 then (1+ quote)
        for quote = (position #\" tip :start start)
        ;; Both quotes are as dim as the rest.
        do (let ((part (subseq tip start quote)))
             (draw-text font part x y (if said '(0.86 0.95 0.90) *dim-text*))
             (incf x (text-width font part)))
        while quote
        do (draw-text font "\"" x y *dim-text*)
           (incf x (text-width font "\""))
           (setf said (not said))))

(defmacro with-clipping ((app left right) &body body)
  "Run BODY, which draws nothing in the line at the bottom but between LEFT and RIGHT."
  `(progn
     (gl:enable :scissor-test)
     (gl:scissor (round ,left) 0 (max 0 (round (- ,right ,left))) (min *echo-height* (app-height ,app)))
     (unwind-protect (progn ,@body) (gl:disable :scissor-test))))

(defun draw-voice-state (app voice top)
  "Draw the state at the left. A click turns the microphone off. Returns where it ends."
  (multiple-value-bind (text color) (describe-voice voice)
    (let* ((font (app-font app)) (width (+ 34 (text-width font (make-string *voice-state-letters*)))))
      (when (mouse-in-p app 0 top width *echo-height*)
        (draw-box 0 top width *echo-height* '(0.17 0.19 0.28) 1.0))
      (draw-box 10 (+ top 9) 8 8 color 1.0)
      (draw-text font text 26 (+ top 4) color)
      (draw-box (- width 4) (+ top 5) 1 (- *echo-height* 10) '(0.30 0.32 0.42) 1.0)
      (add-region app 0 top width *echo-height*
                  (lambda (app)
                    (unless (app-minibuffer app) (run-command app (gethash "C-c v" *keymap*)))))
      (+ width 4))))

(defun draw-ticker (app voice start end top)
  "Draw what was heard, or the tips, at the right of what ends at END in the line at the bottom, and
begins at START."
  (let* ((font (app-font app)) (advance (font-advance font)) (ticker (app-ticker app))
         (left (+ end (* 3 advance))) (right (- (app-width app) 8)))
    (multiple-value-bind (notice trouble) (voice-notice app voice)
      (cond (notice
             ;; What the user types stays in sight, but a message can wait.
             (let* ((room (- right (if (app-minibuffer app) left start)))
                    (text (clip-to-width font notice (- room 16)))
                    (width (+ 16 (text-width font text)))
                    (left (min left (- right width))))
               (when (plusp (length text))
                 (draw-box left top (- (app-width app) left) *echo-height* '(0.08 0.09 0.13) 1.0)
                 (when trouble (draw-box left (+ top 2) width (- *echo-height* 4) '(1.0 0.45 0.50) 1.0))
                 (draw-text font text (+ left 8) (+ top 4) (if trouble '(0.10 0.0 0.02) '(0.45 0.93 0.72))))))
            ((and (null (app-minibuffer app)) (>= (- right left) (* *least-ticker* advance)))
             (move-ticker ticker (lambda () (voice-tips app voice)) left right advance
                          (or (voice-paused-p voice)
                              (mouse-in-p app left top (- right left) *echo-height*)))
             (with-clipping (app left right)
               (loop for (tip . x) in (ticker-tape ticker)
                     do (draw-tip font tip x (+ top 4)))))))))
