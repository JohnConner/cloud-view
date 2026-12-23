(in-package :ast-graph)

;;; Commands that are spoken. While this is on, a thread listens to the microphone through SDL.
;;; When someone has said something, Whisper writes it down, in a program of its own on this
;;; computer, and phrases.lisp says what it means. The commands are those of control.lisp, so
;;; what they can't do can't be said either.
;;;
;;; Two words choose who is spoken to, as often as one likes. After "view command" the phrases
;;; count, and after "Claude" all that is said goes to Claude, see claude.lisp. Before either of
;;; them, and some time after the last word with Claude, nothing that is said does anything.

(defparameter *sample-rate* 16000 "What Whisper needs, in samples a second.")
(defparameter *frame-size* 480 "Samples to look at together: 30 ms.")
(defparameter *speech-factor* 3.0 "How much louder than the background speech is.")
(defparameter *quietest-speech* 250.0 "Speech is louder than this, of 32767.")
(defparameter *pause-frames* 22 "How many quiet frames end what was said.")
(defparameter *long-pause-frames* 45 "The same for Claude. Longer sentences have longer pauses.")
(defparameter *lead-frames* 10 "How many frames before the first loud one to keep.")
(defparameter *least-frames* 6 "Shorter noises than this many loud frames are not speech.")
(defparameter *most-frames* 330 "What takes longer than this, 10 s, is not a command.")
(defparameter *most-long-frames* 960 "The same for Claude: 29 s. Whisper takes 30 at once.")
(defparameter *claude-stays* 30 "For how many seconds one can go on talking to Claude.")

(defstruct voice
  thread
  (stop nil)       ; true when it should end
  (state :listening) ; or :HEARING, :THINKING
  (mode :waiting)  ; for one of the two words, or :COMMANDS or :CLAUDE
  (claude (make-claude))
  (last-word 0)    ; when something was last said to Claude, or by it
  (opened nil)     ; true if saying Claude is what lets it drive the viewer
  (heard nil)      ; the last thing that was understood or not, as text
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

(defun hear (ear frame)
  "Take FRAME, a vector of samples. Returns the samples of an utterance when one has just ended,
and as the second value whether someone speaks."
  (let* ((level (loudness frame))
         (loud-p (> level (max *quietest-speech* (* *speech-factor* (ear-background ear))))))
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
                    (let ((enough (>= (ear-loud ear) *least-frames*)))
                      (forget-frames ear)
                      (values (and enough (apply #'concatenate '(vector (signed-byte 16))
                                                 (reverse frames)))
                              nil)))
                   (t (values nil t))))))))

(defun forget-frames (ear)
  (setf (ear-frames ear) '() (ear-loud ear) 0 (ear-quiet ear) 0 (ear-streak ear) 0))

;;; The microphone

(defun open-microphone ()
  "The number of an SDL device that records already. SDL converts to what we want."
  (unless (zerop (sdl2-ffi.functions:sdl-init-sub-system sdl2-ffi:+sdl-init-audio+))
    (error "No sound: ~A" (sdl2-ffi.functions:sdl-get-error)))
  (plus-c:c-with ((want sdl2-ffi:sdl-audio-spec) (have sdl2-ffi:sdl-audio-spec))
    ;; No callback, and nothing else that isn't set here
    (dotimes (i (autowrap:sizeof 'sdl2-ffi:sdl-audio-spec))
      (setf (cffi:mem-aref (autowrap:ptr want) :uint8 i) 0))
    (setf (want :freq) *sample-rate*
          (want :format) sdl2-ffi:+audio-s16sys+
          (want :channels) 1
          (want :samples) 1024)
    (let ((device (sdl2-ffi.functions:sdl-open-audio-device (cffi:null-pointer) 1 want have 0)))
      (when (zerop device)
        (error "No microphone: ~A" (sdl2-ffi.functions:sdl-get-error)))
      (sdl2-ffi.functions:sdl-pause-audio-device device 0)
      device)))

(defun close-microphone (device)
  (sdl2-ffi.functions:sdl-close-audio-device device)
  (sdl2-ffi.functions:sdl-quit-sub-system sdl2-ffi:+sdl-init-audio+))

(defun read-frame (device buffer)
  "The next frame of sound as a vector, or NIL if there is no whole one yet. BUFFER has room for
one."
  (when (>= (sdl2-ffi.functions:sdl-get-queued-audio-size device) (* 2 *frame-size*))
    (sdl2-ffi.functions:sdl-dequeue-audio device buffer (* 2 *frame-size*))
    (let ((frame (make-array *frame-size* :element-type '(signed-byte 16))))
      (dotimes (i *frame-size* frame)
        (setf (aref frame i) (cffi:mem-aref buffer :int16 i))))))

;;; Whisper

(defun speech-program () (or (uiop:getenvp "CLOUD_VIEW_SPEECH") "whisper-cli"))

(defun speech-directory () (uiop:subpathname (saved-profile-directory) "speech/"))

(defun speech-model ()
  "The file with the language that Whisper should know, or NIL. The largest, if there are more."
  (flet ((size (file) (with-open-file (in file :element-type '(unsigned-byte 8)) (file-length in))))
    (first (sort (uiop:directory-files (speech-directory) "ggml-*.bin") #'> :key #'size))))

(defun program-found-p (name)
  (if (find #\/ name)
      (probe-file name)
      (loop for directory in (uiop:getenv-absolute-directories "PATH")
              thereis (and directory (probe-file (uiop:subpathname directory name))))))

(defun write-sound (file samples)
  "Write SAMPLES as a WAV file."
  (with-open-file (out file :direction :output :if-exists :error :element-type '(unsigned-byte 8))
    (flet ((text (string) (write-sequence (map 'vector #'char-code string) out))
           (number (value bytes)
             (dotimes (i bytes) (write-byte (ldb (byte 8 (* 8 i)) value) out))))
      (let ((size (* 2 (length samples))))
        (text "RIFF") (number (+ 36 size) 4) (text "WAVE")
        (text "fmt ") (number 16 4) (number 1 2) (number 1 2)
        (number *sample-rate* 4) (number (* 2 *sample-rate*) 4) (number 2 2) (number 16 2)
        (text "data") (number size 4)
        (loop for sample across samples do (number sample 2))))))

(defun speech-command (program model file hint)
  (list program "-m" (uiop:native-namestring model) "-f" (uiop:native-namestring file)
        "-l" "en" "-nt" "-np" "--prompt" hint))

(defun write-down (samples model hint)
  "What was said in SAMPLES, as text. HINT has words that may come up."
  (let ((file (uiop:parse-native-namestring
               (format nil "~A/said-~36R.wav" (private-directory (socket-directory))
                       (random (expt 36 8) (make-random-state t))))))
    (unwind-protect
         (progn
           (write-sound file samples)
           (multiple-value-bind (text problem code)
               (uiop:run-program (speech-command (speech-program) model file hint)
                                 :input nil :output :string :error-output :string
                                 :external-format :utf-8 :ignore-error-status t)
             (unless (zerop code)
               (error "~A failed: ~A" (speech-program)
                      (clip (substitute #\Space #\Newline problem) 100)))
             (squeeze text)))
      (when (probe-file file) (delete-file file)))))

(defparameter *hint-start*
  "Claude, what does this function do? View command. Zoom in on path-reset. Pan left. Rotate clockwise 30 degrees. Edit file main.lisp. Profile. ")

(defun speech-hint (app)
  "Some phrases and names on screen, so that Whisper rather writes those."
  (let ((visit (current-visit app)))
    (if (null visit)
        *hint-start*
        (let ((names (remove-duplicates
                      (loop for node across (graph-nodes (shown-graph visit))
                            when (or (hub-p node) (cube-p node)
                                     (and (node-definition node) (null (node-owner node))
                                          (definition-name (node-definition node))))
                              collect (node-label node))
                      :test #'string=)))
          ;; Whisper takes about 200 words or parts of words. It keeps the end if there are more.
          (format nil "Names: ~{~A~^, ~}. ~A"
                  (loop for name in names
                        for size = (length name) then (+ size 2 (length name))
                        while (< size 400) collect name)
                  *hint-start*)))))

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

(defparameter *commands-with-names* '("zoom-on" "edit" "profile" "select" "enter")
  "Commands whose argument is something in the project.")

;;; Who is spoken to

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

(defun speak-to (app voice who)
  "From now on what is said is for WHO: :CLAUDE, :COMMANDS or, with :WAITING, nobody."
  (unless (eq who (voice-mode voice))
    (when (eq :claude who)
      (unless (claude-program)
        (show-notice app "CLAUDE CODE IS NOT INSTALLED" '() (claude-setup-lines) *notice-color*)
        (error "Claude Code is not installed"))
      (unless (app-control app)
        (start-control app)
        (setf (voice-opened voice) t)))
    (when (eq :claude (voice-mode voice))
      (stop-claude (voice-claude voice))
      (when (shiftf (voice-opened voice) nil) (stop-control app)))
    (setf (voice-mode voice) who))
  (setf (voice-last-word voice) (get-universal-time)))

(defun hear-text (app voice text)
  "Do what the spoken TEXT asks for."
  (destructuring-bind (who rest) (split-address text)
    (cond ((string= "" (plain-words text)))
          ((ppcre:scan "^(?:stop|end) (?:listening|voice)$" (plain-words rest)) (turn-voice app nil))
          (t
           (when who
             (speak-to app voice who)
             (setf (voice-heard voice) nil))
           (unless (string= "" (plain-words rest))
             (ecase (voice-mode voice)
               (:waiting (setf (voice-heard voice) nil))
               (:commands (obey app voice rest))
               (:claude (tell-claude app voice rest))))))))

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
    (speak-to app voice :waiting)
    (setf (voice-heard voice) nil)))

(defun obey (app voice text)
  "Do what the spoken TEXT means, or ask which thing it means."
  (let ((mini (app-minibuffer app)) (choices (voice-choices voice)))
    (flet ((note (control &rest arguments)
             (setf (voice-heard voice) (clip (format nil "~?" control arguments) 60))))
      (cond ((and mini choices (eq mini (car choices)))
             (let ((choice (understand-choice text (length (cdr choices)))))
               (cond ((null choice)
                      (note "~A  (say a number, or: cancel)" text))
                     (t (note "~A" text)
                        (setf (app-minibuffer app) nil)
                        (if (eq :none choice)
                            (say app "Nothing was chosen")
                            (funcall (nth (1- choice) (cdr choices))))))))
            ;; Whether code may run is not for a microphone to say, nor is anything else that the
            ;; viewer asks.
            (mini (note "~A  (answer with the keyboard first)" text))
            (t
             (multiple-value-bind (command argument) (understand text)
               (cond ((null command) (note "~A  (not a command)" text))
                     (t (note "~A" text)
                        (obey-command app voice command argument)))))))))

(defun spoken-project (app name)
  "The installed project that sounds like NAME, or NAME itself."
  (or (find (spoken-form name) (system-names app) :key #'spoken-form :test #'string=) name))

(defun obey-command (app voice command argument)
  (if (or (string= "" argument) (not (member command *commands-with-names* :test #'string=)))
      (carry-out-spoken app command (if (string= "open" command)
                                        (spoken-project app argument)
                                        argument))
      (let* ((sure (handler-case (things-named app argument) (error () '())))
             (nodes (or sure (similar-names (visit-on-screen app) argument))))
        (flet ((use (node) (carry-out-spoken app command node)))
          (cond ((null nodes) (error "There is nothing called ~A here" argument))
                ;; What only sounds alike is worth a question, also if it is the only one.
                ((and sure (null (rest nodes))) (use (first nodes)))
                (t (ask-which app voice (format nil "~A ~A" command argument) nodes #'use)))))))

(defparameter *most-choices* 9)

(defun ask-which (app voice what nodes function)
  "Have the user say or choose which of NODES to call FUNCTION with."
  (let* ((nodes (subseq nodes 0 (min *most-choices* (length nodes))))
         (choices (loop for node in nodes
                        for number from 1
                        collect (let ((node node))
                                  (cons (format nil "~D  ~A" number (describe-found node))
                                        (lambda () (funcall function node)))))))
    (choose app (format nil "Which one? Say its number, or cancel. ~A: " what) choices)
    (setf (voice-choices voice) (cons (app-minibuffer app) (mapcar #'cdr choices)))))

;;; If several viewers run, only the one where this was turned on last should obey.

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

(defun listen-to-microphone (app voice model)
  "Hear and obey until VOICE is stopped. This runs in a thread of its own."
  (take-microphone)
  (let ((device (open-microphone)) (ear (make-ear)))
    (unwind-protect
         (cffi:with-foreign-object (buffer :int16 *frame-size*)
           (loop for turn from 1
                 until (voice-stop voice)
                 ;; About once in a second
                 do (when (zerop (mod turn 40))
                      (unless (microphone-ours-p) (error "Another viewer listens now"))
                      (run-in-viewer app (lambda () (leave-claude-in-time app voice))))
                    (let ((frame (read-frame device buffer)))
                      (if (null frame)
                          (sleep 0.02)
                          (multiple-value-bind (samples speaking) (hear ear frame)
                            (when speaking (setf (voice-last-word voice) (get-universal-time)))
                            (let ((long (eq :claude (voice-mode voice))))
                              (setf (ear-pause ear) (if long *long-pause-frames* *pause-frames*)
                                    (ear-most ear) (if long *most-long-frames* *most-frames*)))
                            (setf (voice-state voice) (if speaking :hearing :listening))
                            (when samples (answer-speech app voice model samples)))))))
      (close-microphone device))))

(defun answer-speech (app voice model samples)
  (setf (voice-state voice) :thinking)
  (let ((text (write-down samples model (ask-event-loop app (lambda () (speech-hint app))))))
    (run-in-viewer app (lambda ()
                         (unless (voice-stop voice)
                           (handler-case (hear-text app voice text)
                             (error (condition) (say app "~A" condition))))))))

(defun start-voice (app)
  (let ((voice (make-voice)) (model (speech-model)))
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
      (when (eq :claude (voice-mode voice)) (speak-to app voice :waiting))
      (setf (voice-stop voice) t)
      (say app "Not listening any more"))))

;;; It listens from the start, unless the user has turned that off.

(defun voice-settings-file () (merge-pathnames "voice.sexp" (saved-profile-directory)))

(defun voice-ready-p () (and (program-found-p (speech-program)) (speech-model)))

(defun listens-from-start-p ()
  (and (voice-ready-p)
       (not (eq :off (ignore-errors (getf (read-result (voice-settings-file)) :listen))))))

(defun turn-voice (app on)
  "Listen or not, now and in viewers that start later."
  (write-data-file (voice-settings-file) (list :listen (if on :on :off)))
  (cond (on (start-voice app)
            (say app "Listening for \"view command\" and \"Claude\""))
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

(defun voice-setup-commands ()
  (let ((directory (shell-quote (uiop:native-namestring (speech-directory)))))
    (format nil "~:[sudo apt install whisper.cpp~%~;~]~:[mkdir -p ~A~%curl -L -o ~:*~A~A ~A~%~;~]"
            (program-found-p (speech-program)) (speech-model) directory "ggml-base.en.bin"
            *speech-source*)))

(defun show-voice-setup (app &optional copied)
  (let ((commands (voice-setup-commands)))
    (show-notice
     app (if copied
             "COPIED. Paste them into a terminal, then press C-c v again"
             "WHAT SPOKEN COMMANDS NEED")
     '()
     (append (paragraphs
              "Whisper writes down what you say, on this computer. The sound goes nowhere else."
              "Ubuntu 26.04 has the package whisper.cpp. The file is its model for English, 142 MB."
              "The viewer doesn't run these commands. Paste them into a terminal.")
             (list "")
             (wrap-lines commands *popup-columns*))
     *notice-color*)
    (choose app "Set up spoken commands: "
            (list (cons "Copy the commands" (lambda ()
                                              (copy-text commands)
                                              (show-voice-setup app t)))
                  (cons "Close" (lambda () (say app "Nothing was run"))))
            (if copied 1 0))))

(setf *command-group* "The view and everything else")

(defcommand toggle-voice ("C-c v") (app)
  "Listen for \"view command\" and \"Claude\", or turn the microphone off"
  (cond ((app-voice app) (turn-voice app nil))
        ((voice-ready-p) (turn-voice app t))
        (t (show-voice-setup app))))
