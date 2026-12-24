(in-package :ast-graph)

;;; Whisper, which writes down what was said. It is a program of its own on this computer. It
;;; takes about as long to read its model as one takes to say a command, so there is always one
;;; that has done that and waits for a sound on its standard input. It writes one text and ends.
;;; The sound is never in a file. Parakeet does the same if it is there, see parakeet.lisp.

(defparameter *sample-rate* 16000 "What Whisper needs, in samples a second.")

(defparameter *hint-start*
  "Claude, what does this function do? Magnify path-reset. Pan left 3 times. Rotate polar 90 degrees. Edit file main.lisp. Profile. ")

(defstruct scribe
  process hint
  seconds          ; how much sound it can take
  (parakeet nil)   ; the PARAKEET that does it instead of a PROCESS
  (samples nil)    ; the sound that Parakeet got, in case that it fails
  (given nil)      ; true once it has a sound
  (text nil)       ; what was said, once it is DONE
  (problem nil)    ; or why there is no text
  (done nil))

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

(defun sound-file (samples)
  "The bytes of a WAV file with SAMPLES."
  (let* ((size (* 2 (length samples))) (place 0)
         (bytes (make-array (+ 44 size) :element-type '(unsigned-byte 8))))
    (flet ((text (string)
             (loop for char across string
                   do (setf (aref bytes place) (char-code char)) (incf place)))
           (number (value count)
             (dotimes (i count)
               (setf (aref bytes place) (ldb (byte 8 (* 8 i)) value))
               (incf place))))
      (text "RIFF") (number (+ 36 size) 4) (text "WAVE")
      (text "fmt ") (number 16 4) (number 1 2) (number 1 2)
      (number *sample-rate* 4) (number (* 2 *sample-rate*) 4) (number 2 2) (number 16 2)
      (text "data") (number size 4)
      (loop for sample across samples do (number sample 2)))
    bytes))

;; Whisper always works on 30 s of sound, silence included, unless told to look at less. On the
;; computer that this was made on, half of that takes a third of the time and gives the same
;; words. With a third of it, it repeated itself for sounds of 9 s.
(defparameter *short-context* 768 "How much Whisper looks at for most sounds, in units of 20 ms.")
(defparameter *short-sound* 14 "How many seconds of sound go with that.")

(defun processor-cores ()
  "How many cores there are, not counting the second thread of one, or NIL if that isn't known."
  (ignore-errors
   (let ((cores (remove-duplicates
                 (loop with chip = nil
                       for line in (uiop:read-file-lines "/proc/cpuinfo")
                       do (when (uiop:string-prefix-p "physical id" line) (setf chip line))
                       when (uiop:string-prefix-p "core id" line)
                         collect (list chip line))
                 :test #'equal)))
     (and cores (length cores)))))

(defun speech-threads () (format nil "~D" (max 1 (min 8 (or (processor-cores) 4)))))

(defun speech-command (program model hint short)
  "What writes down a sound from the standard input. SHORT is true if it is not long."
  (append (list program "-m" (uiop:native-namestring model) "-l" "en" "-nt" "-np"
                "--prompt" hint "-t" (speech-threads))
          (when short (list "-ac" (format nil "~D" *short-context*)))
          ;; Without a name for a file, which isn't written, it says nothing with -f -.
          (list "-of" "out" "-f" "-")))

(defun start-scribe (model hint &optional (short t))
  "Start a Whisper that will take a sound. SHORT is false if that may be a long one."
  (make-scribe :hint hint :seconds (if short *short-sound* 30)
               :process (uiop:launch-program (speech-command (speech-program) model hint short)
                                             :input :stream :output :stream :error-output :stream
                                             :external-format :utf-8)))

(defun scribe-ready-p (scribe) (uiop:process-alive-p (scribe-process scribe)))

(defun scribe-takes-p (scribe samples)
  (<= (length samples) (* *sample-rate* (scribe-seconds scribe))))

(defun dismiss (scribe)
  "End SCRIBE, whatever it does."
  (when (scribe-parakeet scribe)
    (return-from dismiss (forget-asking (scribe-parakeet scribe) scribe)))
  (let ((process (scribe-process scribe)))
    (ignore-errors (uiop:terminate-process process :urgent t))
    ;; If it has a sound, a thread reads from it and does the rest.
    (unless (scribe-given scribe)
      (ignore-errors (uiop:wait-process process))
      (ignore-errors (uiop:close-streams process)))))

(defun without-noises (text)
  "TEXT without what Whisper writes when it hears no words, like [Music] or (engine revving).
A lone thank you may be one too, but HEAR-TEXT sees to that."
  (let ((text (squeeze (ppcre:regex-replace-all "\\[[^\\]]*\\]|\\([^)]*\\)|\\*[^*]*\\*|♪" text " "))))
    (if (ppcre:scan "(?i)^\\W*(?:you|thanks for watching)?\\W*$" text) "" text)))

(defun write-down (scribe samples)
  "What was said in SAMPLES, as text."
  (let ((process (scribe-process scribe)))
    (unwind-protect
         (progn
           ;; If it has ended already, the reason comes below.
           (ignore-errors
            (with-open-stream (in (uiop:process-info-input process))
              (write-sequence (sound-file samples) in)))
           (let ((text (uiop:slurp-stream-string (uiop:process-info-output process)))
                 (problem (uiop:slurp-stream-string (uiop:process-info-error-output process))))
             (unless (zerop (uiop:wait-process process))
               (error "~A failed: ~A" (speech-program)
                      (clip (substitute #\Space #\Newline problem) 100)))
             (without-noises text)))
      (uiop:close-streams process))))

(defun give-sound (scribe samples)
  "Have SAMPLES written down in a thread. SCRIBE is done at some time then."
  (setf (scribe-given scribe) t)
  (bt:make-thread (lambda ()
                    (handler-case (setf (scribe-text scribe) (write-down scribe samples))
                      (error (condition)
                        (setf (scribe-problem scribe) (princ-to-string condition))))
                    (setf (scribe-done scribe) t))
                  :name "cloud-view Whisper"))

(defun speech-hint (app)
  "Some phrases and names on screen, so that Whisper rather writes those."
  (let ((visit (current-visit app)) (known (make-hash-table :test #'equal)) (names '()) (size 0))
    (when visit
      ;; Whisper takes about 200 words or parts of words. It keeps the end if there are more.
      (loop for node across (graph-nodes (shown-graph visit))
            for name = (node-label node)
            while (< size 400)
            do (when (and (or (hub-p node) (cube-p node)
                              (and (node-definition node) (null (node-owner node))
                                   (definition-name (node-definition node))))
                          (not (gethash name known)))
                 (setf (gethash name known) t)
                 (incf size (+ 2 (length name)))
                 (push name names))))
    (format nil "~@[Names: ~{~A~^, ~}. ~]~A" (reverse names) *hint-start*)))
