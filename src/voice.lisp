(in-package :ast-graph)

;;; Commands that are spoken. While this is on, a thread listens to the microphone through SDL.
;;; When someone has said something, Parakeet or else Whisper writes it down, in a program of its
;;; own on this computer, see parakeet.lisp and whisper.lisp. phrases.lisp says what it means. The
;;; commands are those of control.lisp, so what they can't do can't be said either.
;;;
;;; The phrases count from the start. After "Claude" all that is said goes to Claude, see
;;; claude.lisp, until some time after the last word with it, or until "view command".
;;;
;;; What is said ends with a pause. Writing down begins as soon as it gets quiet, before it is
;;; clear that this is the end, and starts anew if it wasn't. A command that can't go on is done
;;; as soon as it is written down, and so is what ends with the closing word.

(defparameter *frame-size* 480 "Samples to look at together: 30 ms.")
(defparameter *speech-factor* 3.0 "How much louder than the background speech is.")
(defparameter *quietest-speech* 250.0 "Speech is louder than this, of 32767.")
(defparameter *pause-frames* 22 "How many quiet frames end what was said.")
(defparameter *long-pause-frames* 83
  "The same for Claude, 2.5 s, so that one can think in between. The closing word is faster.")
(defparameter *trial-frames* 9 "After how many quiet frames to begin writing down.")
(defparameter *lead-frames* 10 "How many frames before the first loud one to keep.")
(defparameter *least-frames* 6 "Shorter noises than this many loud frames are not speech.")
(defparameter *most-frames* 330 "What takes longer than this, 10 s, is not a command.")
(defparameter *most-long-frames* 960 "The same for Claude: 29 s. Whisper takes 30 at once.")
(defparameter *claude-stays* 30 "For how many seconds one can go on talking to Claude.")

(defstruct voice
  thread
  (stop nil)       ; true when it should end
  (state :listening) ; or :HEARING, :THINKING, :PAUSED
  (away nil)       ; since when the window doesn't have the keyboard, in internal real time, or NIL
  (pauses 0)       ; how often that has begun
  (mode :commands) ; or :CLAUDE
  (claude (make-claude))
  (last-word 0)    ; when something was last said to Claude, or by it
  (opened nil)     ; true if saying Claude is what lets it drive the viewer
  (microphone nil) ; the name of the one to use, or NIL for the one of the system
  (volume 100)     ; per cent
  (level nil)      ; how loud it is, of 32767, or NIL if nothing has come yet
  (needed 0)       ; how loud it has to be to count as speech
  (last-sound 0)   ; when anything but silence came
  (cut-off 0)      ; when it was last too loud for the microphone
  (cut-off-here 0) ; when it was last too loud because of VOLUME
  (heard nil)      ; the last thing that was understood or not, as text
  (trouble nil)    ; why that did nothing, or NIL
  (parakeet nil)   ; the PARAKEET that writes down what is said, or NIL if Whisper does it
  (hint *hint-start*) ; words that may come up, for Whisper
  (words *command-words*) ; the same for Parakeet
  (words-of nil)   ; the project, and the list of all projects, that WORDS are for
  (spare nil)      ; the SCRIBE that waits for the next sound
  (trial nil)      ; the SCRIBE that writes down what may be all that was said
  (verdict nil)    ; (TRIAL TRUE-P): whether the text of TRIAL is a command that can't go on
  (choices nil))   ; (MINIBUFFER . FUNCTIONS) while it waits for a number

;;; Finding where someone speaks

(defstruct ear
  "Takes frames of sound, one after the other, and gives whole utterances."
  (background 100.0) ; how loud it is when nobody speaks
  (frames '())       ; the latest first
  (loud 0)           ; how many were loud since the utterance began, or 0 before one
  (quiet 0)          ; how many quiet ones there were since the last loud one
  (pause *pause-frames*) (most *most-frames*)
  (streak 0))        ; how many loud ones came in a row

(defun loudness (frame)
  (sqrt (/ (loop for sample across frame sum (expt (float sample 1.0) 2)) (length frame))))

(defun loudness-needed (ear)
  (max *quietest-speech* (* *speech-factor* (ear-background ear))))

(defun hear (ear frame)
  "Take FRAME, a vector of samples. Returns the samples of an utterance when one has just ended,
and as the second value whether someone speaks."
  (let* ((level (loudness frame))
         (loud-p (> level (loudness-needed ear))))
    (push frame (ear-frames ear))
    (setf (ear-streak ear) (if loud-p (1+ (ear-streak ear)) 0))
    (cond ((zerop (ear-loud ear))
           (cond ((>= (ear-streak ear) 2)
                  (setf (ear-loud ear) (ear-streak ear) (ear-quiet ear) 0))
                 (t
                  (unless loud-p
                    ;; It gets used to more noise slowly, and to less at once.
                    (incf (ear-background ear)
                          (* (if (< level (ear-background ear)) 0.3 0.03)
                             (- level (ear-background ear)))))
                  (when (> (length (ear-frames ear)) *lead-frames*)
                    (setf (ear-frames ear) (subseq (ear-frames ear) 0 *lead-frames*)))))
           (values nil (plusp (ear-loud ear))))
          (t
           (if loud-p
               (setf (ear-loud ear) (1+ (ear-loud ear)) (ear-quiet ear) 0)
               (incf (ear-quiet ear)))
           (let ((frames (ear-frames ear)))
             (cond ((> (length frames) (ear-most ear))
                    ;; Too long for a command, or it has become louder here.
                    (setf (ear-background ear) (max (ear-background ear) (/ level 2)))
                    (forget-frames ear)
                    (values nil nil))
                   ((>= (ear-quiet ear) (ear-pause ear))
                    (let ((samples (and (>= (ear-loud ear) *least-frames*) (samples-so-far ear))))
                      (forget-frames ear)
                      (values samples nil)))
                   (t (values nil t))))))))

(defun samples-so-far (ear)
  (apply #'concatenate '(vector (signed-byte 16)) (reverse (ear-frames ear))))

(defun forget-frames (ear)
  (setf (ear-frames ear) '() (ear-loud ear) 0 (ear-quiet ear) 0 (ear-streak ear) 0))

;;; The microphone

(defvar *sound-lock* (bt:make-lock "sound") "SDL's sound starts and ends in one thread at a time.")

(defun start-sound ()
  (unless (zerop (sdl2-ffi.functions:sdl-init-sub-system sdl2-ffi:+sdl-init-audio+))
    (error "No sound: ~A" (sdl2-ffi.functions:sdl-get-error))))

(defun end-sound () (sdl2-ffi.functions:sdl-quit-sub-system sdl2-ffi:+sdl-init-audio+))

(defmacro with-sound (&body body)
  "Run BODY while SDL's sound is there. SDL counts how many need it."
  `(bt:with-lock-held (*sound-lock*)
     (start-sound)
     (unwind-protect (progn ,@body) (end-sound))))

(defun open-microphone (&optional name)
  "The number of an SDL device that records already: the one called NAME, or the one that the
system has chosen. SDL converts to what we want."
  (bt:with-lock-held (*sound-lock*)
    (start-sound)
    (let ((device nil))
      (unwind-protect (setf device (open-device name))
        (unless device (end-sound))))))

(defun open-device (name)
  (plus-c:c-with ((want sdl2-ffi:sdl-audio-spec) (have sdl2-ffi:sdl-audio-spec))
    ;; No callback, and nothing else that isn't set here
    (dotimes (i (autowrap:sizeof 'sdl2-ffi:sdl-audio-spec))
      (setf (cffi:mem-aref (autowrap:ptr want) :uint8 i) 0))
    (setf (want :freq) *sample-rate*
          (want :format) sdl2-ffi:+audio-s16sys+
          (want :channels) 1
          (want :samples) 1024)
    (let ((device (sdl2-ffi.functions:sdl-open-audio-device (or name (cffi:null-pointer))
                                                            1 want have 0)))
      (when (zerop device)
        (error "No microphone: ~A" (sdl2-ffi.functions:sdl-get-error)))
      (sdl2-ffi.functions:sdl-pause-audio-device device 0)
      device)))

(defun close-microphone (device)
  (bt:with-lock-held (*sound-lock*)
    (sdl2-ffi.functions:sdl-close-audio-device device)
    (end-sound)))

(defun open-chosen-microphone (app name)
  "Open the microphone called NAME, or the one of the system if that isn't there."
  (handler-case (open-microphone name)
    (error (condition)
      (when (null name) (error condition))
      (prog1 (open-microphone)
        (run-in-viewer
         app (lambda ()
               (say app "~A is not there, so this listens to what the system uses" name)))))))

(defun amplify (frame volume)
  "Make FRAME louder or quieter, to VOLUME per cent. Returns true if that cut something off."
  (let ((cut nil))
    (unless (= volume 100)
      (dotimes (i (length frame))
        (let ((sample (round (* (aref frame i) volume) 100)))
          (unless (<= -32768 sample 32767) (setf cut t))
          (setf (aref frame i) (max -32768 (min 32767 sample))))))
    cut))

(defun measure-sound (voice ear frame)
  "Set the volume of FRAME, and keep for the meter how loud it is."
  (let ((time (get-universal-time)))
    (when (some (lambda (sample) (> (abs sample) 1)) frame) (setf (voice-last-sound voice) time))
    ;; One such sample can be a click.
    (when (> (count-if (lambda (sample) (>= (abs sample) 32700)) frame) 2)
      (setf (voice-cut-off voice) time))
    (when (amplify frame (voice-volume voice)) (setf (voice-cut-off-here voice) time))
    ;; It falls slowly, so that one can read it.
    (setf (voice-level voice) (max (loudness frame) (* 0.9 (or (voice-level voice) 0)))
          (voice-needed voice) (loudness-needed ear))))

(defun drop-sound (device) (sdl2-ffi.functions:sdl-clear-queued-audio device))

(defun read-frame (device buffer)
  "The next frame of sound as a vector, or NIL if there is no whole one yet. BUFFER has room for
one."
  (when (>= (sdl2-ffi.functions:sdl-get-queued-audio-size device) (* 2 *frame-size*))
    (sdl2-ffi.functions:sdl-dequeue-audio device buffer (* 2 *frame-size*))
    (let ((frame (make-array *frame-size* :element-type '(signed-byte 16))))
      (dotimes (i *frame-size* frame)
        (setf (aref frame i) (cffi:mem-aref buffer :int16 i))))))

;;; Doing what was said

(defun describe-found (node)
  (format nil "~A  ~(~A~)~@[  ~A~]" (node-label node) (or (head-of node) (node-kind node))
          (and (node-file node) (node-place node))))

(defun carry-out-spoken (app command argument)
  "Do what a phrase means, like DRIVE."
  (let ((*driven* :voice) (command (find command *remote-commands* :key #'remote-command-name
                                                                   :test #'string=)))
    (setf (app-help-p app) nil)
    (funcall (remote-command-function command) app argument)))

(defparameter *commands-with-names* '("zoom-on" "focus" "edit" "profile" "select" "enter")
  "Commands whose argument is something in the project.")

;;; Who is spoken to, and where it ends

(defparameter *closing-word* "over" "Said last, this ends a command or a request at once.")

(defun without-closing-word (text)
  "TEXT up to the closing word, and as the second value whether it ends with that."
  (let ((place (ppcre:scan (format nil "(?i)(?:^|[\\s,.;:!?-]+)~A\\W*$"
                                   (ppcre:quote-meta-chars *closing-word*))
                           text)))
    (if place (values (subseq text 0 place) t) (values text nil))))

(defun split-address (text)
  "Whom TEXT speaks to, :CLAUDE or :COMMANDS or NIL, and the rest of it."
  (or (ppcre:register-groups-bind (rest)
          ;; The name is often written as another word. That one only counts when it stands alone.
          ("(?is)^\\W*(?:(?:hey|okay|ok|hi)\\W+)?(?:claude|claud|(?:cloud|clod|clawed|clode)(?=\\s*(?:[,.!?:]|$)))(?!\\w)\\W*(.*)$"
           text)
        (values (list :claude rest)))
      (ppcre:register-groups-bind (rest)
          ("(?is)^\\W*(?:the )?(?:view|few|you|new)\\W+commands?(?!\\w)\\W*(.*)$" text)
        (values (list :commands rest)))
      (list nil text)))

(defun leave-claude (app voice)
  "Stop what Claude does, and that it can drive the viewer if only speaking to it has allowed that."
  (stop-claude (voice-claude voice))
  (when (shiftf (voice-opened voice) nil) (stop-control app)))

(defun speak-to (app voice who)
  "From now on what is said is for WHO: :CLAUDE or :COMMANDS."
  (unless (eq who (voice-mode voice))
    (when (eq :claude who)
      (unless (claude-program)
        (show-claude-setup app)
        (error "Claude Code is not installed"))
      (unless (app-control app)
        (start-control app)
        (setf (voice-opened voice) t)))
    (when (eq :claude (voice-mode voice)) (leave-claude app voice))
    (setf (voice-mode voice) who))
  (setf (voice-last-word voice) (get-universal-time)))

(defun hear-text (app voice text)
  "Do what the spoken TEXT asks for."
  (destructuring-bind (who rest) (split-address text)
    (cond ((string= "" (plain-words text)))
          ((ppcre:scan "^(?:stop|end) (?:listening|voice)$" (plain-words rest)) (turn-voice app nil))
          (t
           (let* ((closing (closing-words rest)) (closes (closes-now-p app voice closing)))
             ;; To thank Claude is not to begin a talk.
             (when (and who (not (and (eq :claude who) (or closes (eq :thanks closing)))))
               (speak-to app voice who)
               (setf (voice-heard voice) nil))
             (cond ((string= "" (plain-words rest)))
                   (closes (setf (app-popup app) nil
                                 (voice-heard voice) (clip text 60)))
                   ;; One says these to others too, and Whisper writes thank you for a noise.
                   ((eq :thanks closing))
                   ((and closing (eq :commands (voice-mode voice))))
                   (t (ecase (voice-mode voice)
                        (:commands (obey app voice rest))
                        (:claude (tell-claude app voice rest))))))))))

(defun closes-now-p (app voice closing)
  "True if CLOSING, from CLOSING-WORDS, closes the popup that is open. Thanks are for an answer that is
there, so they do nothing while Claude still works on the next one."
  (and closing (explanation-open-p app)
       (not (and (claude-process (voice-claude voice))
                 (or (eq :thanks closing) (eq :claude (voice-mode voice)))))))

(defun tell-claude (app voice text)
  (let ((claude (voice-claude voice)))
    (setf (voice-last-word voice) (get-universal-time)
          (voice-heard voice) (clip text 60))
    (cond ((claude-process claude)
           (if (ppcre:scan "^(?:stop|cancel|never ?mind|stop it|wait stop)$" (plain-words text))
               (stop-claude claude)
               (setf (voice-heard voice) "Claude is at work. Say: stop, or: view command")))
          (t (ask-claude app claude text
                         (lambda () (setf (voice-last-word voice) (get-universal-time))))))))

(defun leave-claude-in-time (app voice)
  "Stop sending what is said to Claude if nobody has spoken with it for a while."
  (when (and (eq :claude (voice-mode voice)) (null (claude-process (voice-claude voice)))
             (> (- (get-universal-time) (voice-last-word voice)) *claude-stays*))
    (speak-to app voice :commands)
    (setf (voice-heard voice) nil))
  ;; What it was still at when the window lost the keyboard has ended.
  (when (and (eq :commands (voice-mode voice)) (voice-opened voice)
             (null (claude-process (voice-claude voice))))
    (leave-claude app voice)))

;;; While another window has the keyboard

(defun pause-voice (app voice)
  "Close the microphone until RESUME-VOICE. The recognizer stays, and so does a request that Claude
has already, but what is said afterwards is for commands."
  (unless (voice-away voice)
    (incf (voice-pauses voice))
    (setf (voice-away voice) (get-internal-real-time))
    (when (eq :claude (voice-mode voice))
      (if (claude-process (voice-claude voice))
          (setf (voice-mode voice) :commands)
          (speak-to app voice :commands)))))

(defun resume-voice (voice) (setf (voice-away voice) nil))

(defun give-way (app voice)
  "Another viewer has opened the microphone."
  (pause-voice app voice)
  (say app "Another viewer listens now. This one goes on when its window gets the keyboard again"))

(defun note-focus (app focused)
  "The window has the keyboard now, or not."
  (setf (app-focused app) focused)
  (let ((voice (app-voice app)))
    (when voice (if focused (resume-voice voice) (pause-voice app voice)))))

(defun obey (app voice text)
  "Do what the spoken TEXT means, or ask which thing it means."
  (let ((mini (app-minibuffer app)) (choices (voice-choices voice)))
    (flet ((note (&optional trouble)
             (setf (voice-heard voice) (clip text 60) (voice-trouble voice) trouble)))
      (note)
      (cond ((and mini choices (eq mini (car choices)))
             (let ((choice (understand-choice text (length (cdr choices)))))
               (cond ((null choice) (note "Say a number, or: cancel"))
                     (t (setf (app-minibuffer app) nil)
                        (if (eq :none choice)
                            (say app "Nothing was chosen")
                            (funcall (nth (1- choice) (cdr choices))))))))
            ;; Whether code may run is not for a microphone to say, nor is anything else that the
            ;; viewer asks.
            (mini (when (or (understand text) (begins-like-command-p text))
                    (note "Answer with the keyboard first")))
            (t
             (multiple-value-bind (command argument) (understand text)
               (cond ((null command) (when (begins-like-command-p text) (note "Not a command")))
                     ;; One says this to others too.
                     ((and (lone-stop-p text) (null (app-job app))))
                     ((and (lone-refresh-p text) (app-job app))
                      (note "That stops the run. Say: refresh the project"))
                     (t (handler-bind ((error (lambda (condition)
                                                (note (clip (squeeze (princ-to-string condition))
                                                            60)))))
                          (obey-command app voice command argument
                                        (everyday-words-p text)))))))))))

(defun projects-to-open (app)
  "What has been opened, by its name, and all other projects."
  (let ((opened (remove-duplicates
                 (loop for (name . designator)
                         in (append (loop for opened being the hash-values of (app-opened app)
                                          for project = (visit-project (opened-visit opened))
                                          collect (cons (project-name project)
                                                        (project-designator project)))
                                    (app-closed app))
                       collect (make-found name nil "opened before" '() designator))
                 :key #'found-name :test #'string-equal :from-end t)))
    (append opened (remove-if (lambda (project)
                                (find (found-name project) opened :key #'found-name
                                                                  :test #'string-equal))
                              (known-projects)))))

(defun projects-heard (app name)
  "The FOUND-PROJECTs that the spoken NAME may mean, and as the second value whether that is sure."
  (let* ((projects (projects-to-open app)) (said (spoken-form name))
         (sure (or (projects-called name projects)
                   ;; The name of a package that was seen in one
                   (loop for package being the hash-keys of *package-index* using (hash-value found)
                         when (and (pkg-system found) (string= said (spoken-form package)))
                           return (projects-called (pkg-system found) projects)))))
    (if sure (values sure t) (values (similar-projects projects name) nil))))

(defun describe-found-project (project)
  (format nil "~A  ~A~@[  ~A~]" (found-name project) (found-origin project)
          (let ((file (found-file project)))
            (and file (uiop:native-namestring (uiop:pathname-directory-pathname file))))))

(defun open-spoken (app voice name &optional looked)
  "Open the project that the spoken NAME means, or ask which. LOOKED is true if the list of the
projects is new. Otherwise that is made first if NAME isn't on it."
  (multiple-value-bind (projects sure) (projects-heard app name)
    (flet ((use (project) (carry-out-spoken app "open" (found-designator project))))
      (cond ((and sure (null (rest projects))) (use (first projects)))
            ((not (or sure looked))
             (say app "Looking for ~A..." name)
             (let ((heard (voice-heard voice)))
               (look-for-projects
                app (lambda ()
                      ;; Unless something else was said or begun since
                      (when (and (eq heard (voice-heard voice)) (not (voice-stop voice))
                                 (null (app-minibuffer app)) (null (app-loading app)))
                        (say app "")
                        (handler-case (open-spoken app voice name t)
                          (error (condition) (say app "~A" condition))))))))
            (projects (ask-which app voice (format nil "open ~A" name) projects #'use
                                 #'describe-found-project))
            (t (setf (voice-trouble voice)
                     (clip (format nil "There is no project called ~A" name) 60)))))))

(defun heard-as-lisp (name)
  "NAME with .lisp at its end if it was heard as list, or NIL."
  (multiple-value-bind (fixed found)
      (ppcre:regex-replace "(?i)(?:\\.| dot | )list$" (squeeze name) ".lisp")
    (and found fixed)))

(defun things-heard (app name)
  "The nodes that the spoken NAME may mean, and as the second value whether that is sure."
  (let ((visit (visit-on-screen app)) (names (remove nil (list name (heard-as-lisp name)))))
    (flet ((try (function)
             (loop for name in names thereis (funcall function name))))
      (let ((sure (try (lambda (name) (handler-case (things-named app name) (error () '()))))))
        (if sure
            (values sure t)
            (values (try (lambda (name) (similar-names visit name))) nil))))))

(defun called-exactly-p (node name)
  "True if the spoken NAME is all of the name of NODE, perhaps after its kind."
  (loop for text in (remove nil (list name (heard-as-lisp name)))
          thereis (loop for part in (list text (nth-value 1 (split-kind text)))
                          thereis (string= (spoken-form part) (spoken-form (node-label node))))))

(defun longer-name-p (app name)
  "True if something in the project has a name that begins with NAME and goes on."
  (let ((visit (visit-on-screen app))
        (said (mapcar #'spoken-form (list name (nth-value 1 (split-kind name))))))
    (loop for graph in (list (shown-graph visit) (visit-graph visit))
            thereis (loop for node across (graph-nodes graph)
                          for label = (spoken-form (node-label node))
                            thereis (and (null (node-owner node))
                                         (some (lambda (said) (and (< (length said) (length label))
                                                                   (uiop:string-prefix-p said label)))
                                               said))))))

(defun complete-p (app voice text)
  "True if TEXT is a command that is clear, and that more words could not change."
  (destructuring-bind (who text) (split-address text)
    (multiple-value-bind (command argument) (understand text)
      (cond ((equal "close" command)
             ;; Close may be the beginning of something to Claude.
             (and (string/= "close" (plain-words text))
                  (closes-now-p app voice (closing-words text))))
            ((or (null command) (not (eq :commands (or who (voice-mode voice))))
                 (app-minibuffer app) (microphone-panel-p (app-popup app)))
             nil)
            ((string= "open" command)
             (multiple-value-bind (projects sure) (projects-heard app argument)
               (let ((said (spoken-form argument)))
                 (and sure (null (rest projects)) (string= said (found-said (first projects)))
                      (loop for project in (projects-to-open app)
                              never (some (lambda (name) (and (< (length said) (length name))
                                                              (uiop:string-prefix-p said name)))
                                          (cons (found-said project)
                                                (found-said-directories project))))))))
            ((or (string= "" argument) (not (member command *commands-with-names* :test #'string=)))
             (not (may-go-on-p text)))
            ;; The kind of thing, without its name
            ((assoc argument *kinds-of-things* :test #'string-equal) nil)
            (t
             (multiple-value-bind (nodes sure) (things-heard app argument)
               (and sure nodes (null (rest nodes)) (called-exactly-p (first nodes) argument)
                    (or (ppcre:scan "(?:\\.| dot )(?:lisp|list)$" argument)
                        (not (longer-name-p app argument))))))))))

(defun obey-command (app voice command argument &optional exactly)
  "Carry COMMAND out, or ask which thing ARGUMENT means. If that has to be called EXACTLY so,
nothing else is worth a question."
  (cond
    ((string= "open" command)
     (if (string= "" argument) (find-project app) (open-spoken app voice argument)))
    ((or (string= "" argument) (not (member command *commands-with-names* :test #'string=)))
     (carry-out-spoken app command argument))
    (t
     (multiple-value-bind (nodes sure) (things-heard app argument)
       (when exactly
         (setf nodes (remove-if-not (lambda (node) (called-exactly-p node argument)) nodes)))
       (flet ((use (node) (carry-out-spoken app command node)))
         ;; Not SAY, because Claude can ask for that, and this may have been said to someone else.
         (cond ((null nodes)
                (setf (voice-trouble voice)
                      (clip (format nil "There is nothing called ~A here" argument) 60)))
               ;; What only sounds alike is worth a question, also if it is the only one.
               ((and sure (null (rest nodes))) (use (first nodes)))
               (t (ask-which app voice
                             (format nil "~A ~A" (if (string= "zoom-on" command) "magnify" command)
                                     argument)
                             nodes #'use))))))))

(defparameter *most-choices* 9)

(defun ask-which (app voice what nodes function &optional (describe #'describe-found))
  "Have the user say or choose which of NODES to call FUNCTION with. DESCRIBE gives the text for one."
  (let* ((nodes (subseq nodes 0 (min *most-choices* (length nodes))))
         (choices (loop for node in nodes
                        for number from 1
                        collect (let ((node node))
                                  (cons (format nil "~D  ~A" number (funcall describe node))
                                        (lambda () (funcall function node)))))))
    (choose app (format nil "Which one? Say its number, or cancel. ~A: " what) choices)
    (setf (voice-choices voice) (cons (app-minibuffer app) (mapcar #'cdr choices)))))

;;; It listens only while its window has the keyboard, so of several viewers only one does. In case
;;; two of them think so, the one that has opened the microphone last goes on.

(defun microphone-file ()
  (uiop:parse-native-namestring
   (format nil "~A/listening" (private-directory (socket-directory)))))

(defun take-microphone ()
  (with-open-file (out (microphone-file) :direction :output :if-exists :supersede)
    (format out "~D" (sb-posix:getpid))))

(defun microphone-ours-p ()
  (equal (format nil "~D" (sb-posix:getpid))
         (ignore-errors (uiop:read-file-string (microphone-file)))))

;;; Turning it on and off

(defun every-second (app voice)
  "What the listening thread wants from the event loop now and then."
  (run-in-viewer app (lambda ()
                       (leave-claude-in-time app voice)
                       (if (voice-parakeet voice)
                           (note-words app voice)
                           (setf (voice-hint voice) (speech-hint app))))))

(defun note-words (app voice)
  "Find the words for Parakeet once for each project that is opened, or read again, and when there
are other projects to open."
  (let* ((visit (current-visit app)) (project (and visit (visit-project visit)))
         (projects (known-projects)))
    (unless (and (eq project (car (voice-words-of voice))) (eq projects (cdr (voice-words-of voice))))
      (setf (voice-words voice) (words-for-speech visit projects)
            (voice-words-of voice) (cons project projects)))))

(defun listen-to-microphone (app voice model)
  "Hear and obey until VOICE is stopped. This runs in a thread of its own."
  (when (parakeet-there-p) (setf (voice-parakeet voice) (start-parakeet)))
  (every-second app voice)
  (unwind-protect (listen-until-stopped app voice model)
    (forget-trial voice)
    (when (voice-spare voice) (dismiss (shiftf (voice-spare voice) nil)))
    (when (voice-parakeet voice) (end-parakeet (voice-parakeet voice)))))

(defparameter *away-delay* 0.3
  "For how many seconds the microphone stays open without the focus, which can flicker. Nothing
that comes from it then is used.")

(defun seconds-since (time)
  (/ (- (get-internal-real-time) time) internal-time-units-per-second))

(defun listen-until-stopped (app voice model)
  "Take what the microphone hears. It is closed while the window doesn't have the keyboard."
  (let ((name nil) (device nil) (ear (make-ear)) (pauses (voice-pauses voice)))
    (flet ((close-it () (when device (close-microphone (shiftf device nil)))))
      (unwind-protect
           (cffi:with-foreign-object (buffer :int16 *frame-size*)
             (loop for turn from 1
                   for away = (voice-away voice)
                   until (voice-stop voice)
                   do ;; What was being said when the keyboard went elsewhere is dropped.
                      (unless (= pauses (voice-pauses voice))
                        (setf pauses (voice-pauses voice)
                              (voice-level voice) nil)
                        (forget-trial voice)
                        (forget-frames ear))
                      ;; About once in a second
                      (when (zerop (mod turn 40)) (every-second app voice))
                      (cond (away
                             (setf (voice-state voice) :paused)
                             (when device
                               (drop-sound device)
                               (when (> (seconds-since away) *away-delay*) (close-it)))
                             (keep-ready app voice model ear)
                             (sleep 0.02))
                            ((null device)
                             (take-microphone)
                             (setf name (voice-microphone voice)
                                   device (open-chosen-microphone app name)
                                   (voice-last-sound voice) (get-universal-time)
                                   (voice-state voice) :listening))
                            ((not (equal name (voice-microphone voice))) ; the user has chosen another
                             (close-it)
                             (setf ear (make-ear)))
                            ((and (zerop (mod turn 40)) (not (microphone-ours-p)))
                             (run-in-viewer app (lambda () (give-way app voice)))
                             ;; Until that has happened
                             (loop until (or (voice-away voice) (voice-stop voice)) do (sleep 0.02)))
                            (t
                             (let ((frame (read-frame device buffer)))
                               (cond (frame
                                      (measure-sound voice ear frame)
                                      (take-frame app voice model ear frame))
                                     (t (keep-ready app voice model ear)
                                        (sleep 0.02))))))))
        (close-it)))))

(defun keep-ready (app voice model ear)
  "See that Parakeet, or a Whisper, can take the next sound."
  (when (voice-parakeet voice) (replace-parakeet app voice model))
  (cond ((null (voice-parakeet voice)) (keep-spare voice model ear))
        ((and (null (voice-trial voice)) (zerop (ear-loud ear)))
         (tell-parakeet (voice-parakeet voice) (voice-words voice)))))

(defun replace-parakeet (app voice model)
  "If Parakeet doesn't work any more, go on with Whisper, or give up if that isn't there. What
Parakeet was at is given to Whisper."
  (let ((problem (parakeet-trouble (voice-parakeet voice))) (trial (voice-trial voice)))
    (when problem
      (end-parakeet (shiftf (voice-parakeet voice) nil))
      (unless (whisper-there-p) (error "~A" problem))
      (run-in-viewer app (lambda () (say app "Whisper listens from now on. ~A" problem)))
      (when (and trial (scribe-parakeet trial) (null (scribe-text trial)))
        (setf (voice-trial voice) nil)
        (begin-trial voice model (scribe-samples trial))))))

(defun keep-spare (voice model ear)
  "Have a Whisper wait for the next sound, with the hint for what is on screen now."
  (let ((spare (voice-spare voice)))
    (when (and spare (not (scribe-ready-p spare)))
      ;; It should wait. Starting it again and again would not help.
      (write-down spare #())
      (error "~A does not wait for a sound" (speech-program)))
    (when (and (null (voice-trial voice)) (zerop (ear-loud ear))
               (or (null spare)
                   (string/= (scribe-hint spare) (voice-hint voice))))
      (when spare (dismiss spare))
      (setf (voice-spare voice) (start-scribe model (voice-hint voice))))))

(defun begin-trial (voice model samples)
  "Have SAMPLES written down, in a thread."
  (when (voice-parakeet voice)
    (return-from begin-trial
      (setf (voice-trial voice) (ask-parakeet (voice-parakeet voice) samples))))
  (let ((spare (shiftf (voice-spare voice) nil)))
    (unless (and spare (scribe-ready-p spare) (scribe-takes-p spare samples))
      (when spare (dismiss spare))
      (setf spare (start-scribe model (voice-hint voice)
                                (<= (length samples) (* *sample-rate* *short-sound*)))))
    (setf (voice-trial voice) spare)
    (give-sound spare samples)))

(defun forget-trial (voice)
  (when (voice-trial voice) (dismiss (shiftf (voice-trial voice) nil))))

(defun spoken-to (voice trial)
  "Who is spoken to: what TRIAL begins with counts, once it is there. The second value is true
if that may still change."
  (let ((who (and trial (scribe-text trial) (first (split-address (scribe-text trial))))))
    (values (or who (voice-mode voice))
            (and trial (null who) (not (scribe-done trial)) (eq :commands (voice-mode voice))))))

(defun ends-here-p (app voice trial)
  "True if the text of TRIAL is a command that can't go on. The event loop finds that out, because
it depends on the project, so the answer comes a little later."
  (let ((verdict (voice-verdict voice)) (text (scribe-text trial)))
    (unless (eq trial (first verdict))
      (setf verdict (list trial nil)
            (voice-verdict voice) verdict)
      (run-in-viewer app (lambda ()
                           (setf (second verdict) (ignore-errors (complete-p app voice text))))))
    (second verdict)))

(defun set-patience (voice ear)
  "Decide how long a pause ends what is said, and how long it may be."
  (multiple-value-bind (who open) (spoken-to voice (voice-trial voice))
    (let ((claude (eq :claude who)))
      (setf (ear-pause ear) (if (or open
                                    (and claude
                                         ;; While it works, there is only "stop" to say.
                                         (null (claude-process (voice-claude voice)))))
                                *long-pause-frames*
                                *pause-frames*)
            (ear-most ear) (if claude *most-long-frames* *most-frames*)))))

(defun take-frame (app voice model ear frame)
  "Hear FRAME, and do what was said if that is its end."
  (set-patience voice ear)
  (multiple-value-bind (samples speaking) (hear ear frame)
    (when speaking (setf (voice-last-word voice) (get-universal-time)))
    (setf (voice-state voice) (if speaking :hearing :listening))
    (let ((trial (voice-trial voice)))
      (cond (samples
             (unless trial (begin-trial voice model samples))
             (finish-trial app voice))
            ((not speaking) (forget-trial voice))
            ((and trial (zerop (ear-quiet ear))) ; it goes on
             (forget-trial voice))
            ((and trial (scribe-done trial) (scribe-text trial)
                  (or (nth-value 1 (without-closing-word (scribe-text trial)))
                      (ends-here-p app voice trial)))
             ;; What is said from here on is something new.
             (forget-frames ear)
             (finish-trial app voice))
            ((and (null trial) (= (ear-quiet ear) *trial-frames*)
                  (>= (ear-loud ear) *least-frames*))
             (begin-trial voice model (samples-so-far ear)))))))

(defun finish-trial (app voice)
  "Wait for the text of what was said, and do it."
  (setf (voice-state voice) :thinking)
  (loop until (or (voice-stop voice) (voice-away voice)
                  (and (scribe-done (voice-trial voice))
                       ;; What has failed with Parakeet is tried once more.
                       (not (and (voice-parakeet voice) (scribe-problem (voice-trial voice))))))
        do (sleep 0.01)
           (when (voice-parakeet voice) (replace-parakeet app voice (speech-model))))
  (let ((trial (voice-trial voice)) (pauses (voice-pauses voice)))
    (unless (or (voice-stop voice) (voice-away voice))
      (let ((text (scribe-text trial)))
        (when (scribe-problem trial) (error "~A" (scribe-problem trial)))
        (setf (voice-trial voice) nil)
        (run-in-viewer app (lambda ()
                             (unless (or (voice-stop voice) (/= pauses (voice-pauses voice)))
                               (handler-case (take-text app voice text)
                                 (error (condition) (say app "~A" condition))))))))))

(defun take-text (app voice text)
  "Do what TEXT asks for. While the user chooses a microphone, only show it."
  (cond ((microphone-panel-p (app-popup app))
         ;; That is what Whisper writes for a noise.
         (unless (ppcre:scan "(?i)^\\W*thank you\\W*$" text)
           (setf (voice-trouble voice) nil
                 (voice-heard voice) (clip text 60))))
        ;; A noise takes nothing away that is still to be read.
        ((string= "" (plain-words text)))
        (t (setf (voice-trouble voice) nil
                 (voice-heard voice) nil)
           (hear-text app voice (without-closing-word text)))))

(defun start-voice (app)
  (let* ((settings (voice-settings)) (model (speech-model))
         (voice (make-voice :microphone (getf settings :microphone)
                            :volume (getf settings :volume)
                            :away (if (app-focused app) nil (get-internal-real-time)))))
    (setf (app-voice app) voice
          (voice-thread voice)
          (bt:make-thread
           (lambda ()
             (handler-case (listen-to-microphone app voice model)
               (error (condition)
                 (run-in-viewer app (lambda ()
                                      (when (eq voice (app-voice app))
                                        (setf (app-voice app) nil)
                                        (say app "Not listening any more. ~A" condition)))))))
           :name "cloud-view voice"))
    voice))

(defun stop-voice (app)
  (let ((voice (shiftf (app-voice app) nil)))
    (when voice
      (leave-claude app voice)
      (setf (voice-mode voice) :commands)
      (setf (voice-stop voice) t)
      (say app "Not listening any more"))))

;;; It listens from the start, unless the user has turned that off.

(defun voice-settings-file () (merge-pathnames "voice.sexp" (saved-profile-directory)))

(defun voice-settings ()
  "What the user has chosen, or else what is usual."
  (let ((saved (ignore-errors (read-result (voice-settings-file)))))
    (flet ((saved (key type usual)
             (let ((value (ignore-errors (getf saved key)))) (if (typep value type) value usual))))
      (list :listen (saved :listen '(member :on :off) :on)
            :microphone (saved :microphone 'string nil)
            :volume (saved :volume '(integer 10 800) 100)))))

(defun save-voice-settings (&rest changes)
  (write-data-file (voice-settings-file) (append changes (voice-settings))))

(defun whisper-there-p () (and (program-found-p (speech-program)) (speech-model) t))

(defun voice-ready-p () (or (parakeet-there-p) (whisper-there-p)))

(defun describe-writer (voice)
  "Which program writes down what is said to VOICE, or would if VOICE is NIL."
  (cond ((if voice (voice-parakeet voice) (parakeet-there-p))
         "Parakeet writes down what you say, on this computer.")
        ((or voice (whisper-there-p)) "Whisper writes down what you say, on this computer.")
        (t "There is no program that writes down what you say. C-c v tells how to get one.")))

(defun listens-from-start-p ()
  (and (voice-ready-p)
       (eq :on (getf (voice-settings) :listen))))

(defun turn-voice (app on)
  "Listen or not, now and in viewers that start later."
  (save-voice-settings :listen (if on :on :off))
  (cond (on (start-voice app)
            (say app "Listening for commands and for \"Claude\""))
        (t (stop-voice app))))

(defun end-voice (app)
  "Stop, and wait until the microphone is closed."
  (let ((voice (app-voice app)))
    (when voice
      (stop-voice app)
      (loop repeat 40
            while (bt:thread-alive-p (voice-thread voice)) do (sleep 0.05)))))

(defparameter *speech-source*
  "https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-base.en.bin")

(defparameter *parakeet-library-source*
  "https://github.com/handy-computer/transcribe.cpp/releases/download/v0.6.0/")
(defparameter *parakeet-library-file* "transcribe-native-0.6.0-linux-x86_64-cpu-vulkan.tar.gz")
(defparameter *parakeet-library-sum*
  "6c5825c73f98f7413c66450fabb31e9c3213434f9491356aa78e09ea8964da6d")

(defparameter *parakeet-model-source*
  "https://huggingface.co/handy-computer/parakeet-tdt-0.6b-v2-gguf/resolve/main/")
(defparameter *parakeet-model-file* "parakeet-tdt-0.6b-v2-Q8_0.gguf")
(defparameter *parakeet-model-sum*
  "f0d0e99cebb6d3b83f1f7069b82b5d3c2e39a54545b0da039cb4bafd9c4e5caa")

(defun parakeet-runs-here-p ()
  "True if there is a library for this computer among those of *PARAKEET-LIBRARY-SOURCE*."
  (and (uiop:os-unix-p) (string= "Linux" (software-type)) (string= "X86-64" (machine-type))))

(defun parakeet-setup-commands ()
  "Commands that get Parakeet. What doesn't have the right checksum gets no name that counts."
  (format nil "mkdir -p ~A~%cd ~:*~A~%~
               curl -L -o library.part ~A~A~%~
               echo '~A  library.part' | sha256sum -c && tar -xzf library.part && rm library.part~%~
               curl -L -o model.part ~A~A~%~
               echo '~A  model.part' | sha256sum -c && mv model.part ~A~%~
               curl -L -o parakeet-LICENSE ~A~A~%curl -L -o parakeet-NOTICE ~A~A~%"
          (shell-quote (uiop:native-namestring (speech-directory)))
          *parakeet-library-source* *parakeet-library-file* *parakeet-library-sum*
          *parakeet-model-source* *parakeet-model-file* *parakeet-model-sum* *parakeet-model-file*
          *parakeet-model-source* "LICENSE" *parakeet-model-source* "NOTICE"))

(defun voice-setup-commands ()
  "Commands that get Whisper, without what is there."
  (let ((directory (shell-quote (uiop:native-namestring (speech-directory)))))
    (format nil "~:[sudo apt install whisper.cpp~%~;~]~:[mkdir -p ~A~%curl -L -o ~:*~A~A ~A~%~;~]"
            (program-found-p (speech-program)) (speech-model) directory "ggml-base.en.bin"
            *speech-source*)))

(defun show-voice-setup (app &optional copied)
  "Show how to get a program that writes down speech. COPIED is what was copied, if anything."
  (let ((parakeet (and (parakeet-runs-here-p) (parakeet-setup-commands)))
        (whisper (voice-setup-commands)))
    (flet ((copy (name commands)
             (cons (format nil "Copy the commands for ~A" name)
                   (lambda ()
                     (copy-text commands)
                     (show-voice-setup app name)))))
      (show-notice
       app (if copied
               (format nil "COPIED FOR ~:@(~A~). Paste them into a terminal, then press C-c v again"
                       copied)
               "WHAT SPOKEN COMMANDS NEED")
       '()
       (append (paragraphs
                "Parakeet or Whisper writes down what you say, on this computer. The sound goes nowhere else."
                "The viewer doesn't run these commands. Paste them into a terminal.")
               (when parakeet
                 (append (list "" "PARAKEET answers faster and knows all names in the project. 750 MB, and 1.2 GB of memory." "")
                         (wrap-lines parakeet *popup-columns*)))
               (list "" "WHISPER is smaller. 142 MB, and the package whisper.cpp, which Ubuntu 26.04 has." "")
               (wrap-lines whisper *popup-columns*))
       *notice-color*)
      (choose app "Set up spoken commands: "
              (append (when parakeet (list (copy "Parakeet" parakeet)))
                      (list (copy "Whisper" whisper)
                            (cons "Close" (lambda () (say app "Nothing was run")))))
              (cond ((null copied) 0) (parakeet 2) (t 1))))))

(setf *command-group* "The view and everything else")

(defcommand toggle-voice ("C-c v") (app)
  "Listen for commands and for \"Claude\", or turn the microphone off"
  (cond ((app-voice app) (turn-voice app nil))
        ((voice-ready-p) (turn-voice app t))
        (t (show-voice-setup app))))
