(in-package :ast-graph)

;;; Parakeet, which writes down what was said faster than Whisper, see whisper.lisp. It is a
;;; model for the library transcribe.cpp. parakeet-helper.lisp has both, in a Lisp of its own, as
;;; long as the viewer listens. It is given a sound and answers with the text. It also gets words
;;; that it should rather write than others: those of the commands, and all names in the project.
;;; The sound is never in a file.

(defstruct (parakeet (:constructor new-parakeet))
  process thread
  (lock (bt:make-lock "Parakeet"))
  (changed (bt:make-condition-variable))
  (wanted nil)     ; the SCRIBE to write down next. Only the latest one counts
  (words '())      ; what it should know
  (known '())      ; the WORDS that it has got already
  (ended nil)      ; true when nobody needs it any more
  (busy nil)       ; since when it has been at work, in internal real time, or NIL
  (problem nil))   ; why it doesn't work any more, as text

(defparameter *parakeet-patience* 20
  "After how many seconds without an answer to give it up. The first one takes the longest.")

(defparameter *most-names* 3000
  "How many names of a project it is told at most. A second goes for about that many.")

(defun parakeet-library ()
  "The file with transcribe.cpp in the directory for speech, or NIL."
  (loop for directory in (cons (speech-directory) (uiop:subdirectories (speech-directory)))
          thereis (probe-file (uiop:subpathname directory "libtranscribe.so"))))

(defun parakeet-model ()
  (first (uiop:directory-files (speech-directory) "parakeet-*.gguf")))

(defun parakeet-there-p ()
  "True if Parakeet is there, and the user has not said which other program to use."
  (and (not (uiop:getenvp "CLOUD_VIEW_SPEECH")) (parakeet-library) (parakeet-model) t))

(defun parakeet-command ()
  (list (lisp-program) "--script"
        (uiop:native-namestring (asdf:system-relative-pathname "cloud-view"
                                                               "src/parakeet-helper.lisp"))
        (uiop:native-namestring (parakeet-library)) (uiop:native-namestring (parakeet-model))
        (speech-threads)))

(defun start-parakeet ()
  "Start it. It reads its model while the viewer goes on."
  (let ((parakeet (new-parakeet :process (uiop:launch-program (parakeet-command) :input :stream
                                                              :output :stream :error-output nil)
                                :busy (get-internal-real-time))))
    (setf (parakeet-thread parakeet)
          (bt:make-thread (lambda () (attend-parakeet parakeet)) :name "cloud-view Parakeet"))
    parakeet))

;;; Its thread asks one thing at a time. So a sound that isn't wanted any more by then is never
;;; sent, and an answer is always to the last question.

(defun send-to-parakeet (parakeet number kind bytes)
  (let ((out (uiop:process-info-input (parakeet-process parakeet)))
        (head (make-array 12 :element-type '(unsigned-byte 8))))
    (loop for value in (list number kind (length bytes))
          for place from 0 by 4
          do (dotimes (i 4) (setf (aref head (+ place i)) (ldb (byte 8 (* 8 i)) value))))
    (write-sequence head out)
    (write-sequence bytes out)
    (finish-output out)))

(defun hear-from-parakeet (parakeet number)
  "The text that is the answer to the request NUMBER. An error if it is a problem."
  (let ((in (uiop:process-info-output (parakeet-process parakeet))))
    (flet ((take (count)
             (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
               (unless (= count (read-sequence bytes in)) (error "Parakeet has ended"))
               bytes)))
      (destructuring-bind (answered problem length)
          (loop with head = (take 12)
                for place from 0 below 12 by 4
                collect (loop for i below 4 sum (ash (aref head (+ place i)) (* 8 i))))
        (unless (and (= answered number) (<= length 1000000))
          (error "Parakeet gave an answer that was not to the question"))
        (let ((text (sb-ext:octets-to-string (take length) :external-format :utf-8)))
          (if (zerop problem) text (error "Parakeet: ~A" text)))))))

(defun next-for-parakeet (parakeet)
  "Wait for something to do. Returns a SCRIBE, or a list of words, or NIL when it should end."
  (bt:with-lock-held ((parakeet-lock parakeet))
    (setf (parakeet-busy parakeet) nil)
    (loop
      (let ((words (parakeet-words parakeet)))
        (cond ((parakeet-ended parakeet) (return nil))
              ((not (eq words (parakeet-known parakeet)))
               (setf (parakeet-busy parakeet) (get-internal-real-time)
                     (parakeet-known parakeet) words)
               (return words))
              ((parakeet-wanted parakeet)
               (setf (parakeet-busy parakeet) (get-internal-real-time))
               (return (shiftf (parakeet-wanted parakeet) nil)))))
      (bt:condition-wait (parakeet-changed parakeet) (parakeet-lock parakeet)))))

(defun sound-bytes (samples)
  (let ((bytes (make-array (* 2 (length samples)) :element-type '(unsigned-byte 8))))
    (loop for sample across samples
          for place from 0 by 2
          do (setf (aref bytes place) (ldb (byte 8 0) sample)
                   (aref bytes (1+ place)) (ldb (byte 8 8) sample)))
    bytes))

(defun attend-parakeet (parakeet)
  (let ((scribe nil))
    (handler-case
        (progn
          (hear-from-parakeet parakeet 0)
          (loop for number from 1
                for next = (next-for-parakeet parakeet)
                while next
                do (cond ((scribe-p next)
                          (setf scribe next)
                          (send-to-parakeet parakeet number 2 (sound-bytes (scribe-samples next)))
                          (setf (scribe-text next)
                                (without-noises (hear-from-parakeet parakeet number))
                                (scribe-done next) t
                                scribe nil))
                         (t (send-to-parakeet parakeet number 1
                                              (sb-ext:string-to-octets
                                               (format nil "~{~A~%~}" next)
                                               :external-format :utf-8))
                            (hear-from-parakeet parakeet number)))))
      (error (condition)
        (bt:with-lock-held ((parakeet-lock parakeet))
          (setf (parakeet-problem parakeet) (clip (squeeze (princ-to-string condition)) 200)))
        (dolist (left (list scribe (parakeet-wanted parakeet)))
          (when left
            (setf (scribe-problem left) (parakeet-problem parakeet) (scribe-done left) t)))))
    (let ((process (parakeet-process parakeet)))
      (ignore-errors (uiop:terminate-process process :urgent t))
      (ignore-errors (uiop:wait-process process))
      (ignore-errors (uiop:close-streams process)))))

;;; For the listener

(defun tell-parakeet (parakeet words)
  "Have it rather write WORDS from now on. The same list again costs nothing."
  (unless (eq words (parakeet-words parakeet))
    (bt:with-lock-held ((parakeet-lock parakeet))
      (setf (parakeet-words parakeet) words)
      (bt:condition-notify (parakeet-changed parakeet)))))

(defun ask-parakeet (parakeet samples)
  "A SCRIBE that is done when it has written SAMPLES down. It drops an earlier one."
  (let ((scribe (make-scribe :given t :parakeet parakeet :samples samples)))
    (bt:with-lock-held ((parakeet-lock parakeet))
      (let ((problem (parakeet-problem parakeet)))
        (if problem
            (setf (scribe-problem scribe) problem (scribe-done scribe) t)
            (setf (parakeet-wanted parakeet) scribe)))
      (bt:condition-notify (parakeet-changed parakeet)))
    scribe))

(defun forget-asking (parakeet scribe)
  "SCRIBE is not wanted any more. If Parakeet is at it already, nobody looks at the text."
  (bt:with-lock-held ((parakeet-lock parakeet))
    (when (eq scribe (parakeet-wanted parakeet)) (setf (parakeet-wanted parakeet) nil))))

(defun parakeet-trouble (parakeet)
  "Why it can't be used any more, or NIL. One that doesn't answer is ended here."
  (let ((busy (parakeet-busy parakeet)))
    (when (and busy (null (parakeet-problem parakeet))
               (> (- (get-internal-real-time) busy)
                  (* *parakeet-patience* internal-time-units-per-second)))
      (setf (parakeet-problem parakeet) "Parakeet doesn't answer")
      (ignore-errors (uiop:terminate-process (parakeet-process parakeet) :urgent t))))
  (parakeet-problem parakeet))

(defun end-parakeet (parakeet)
  "End it, whatever it does. Its thread does the rest."
  (bt:with-lock-held ((parakeet-lock parakeet))
    (setf (parakeet-ended parakeet) t (parakeet-wanted parakeet) nil)
    (bt:condition-notify (parakeet-changed parakeet)))
  (ignore-errors (uiop:terminate-process (parakeet-process parakeet) :urgent t)))

;;; The words it should know

(defun said-name (name)
  "NAME as one says it, in words: *path-reset* is path reset, and main.lisp is main."
  (string-downcase
   (squeeze (substitute-if-not #\Space #'alphanumericp
                               (ppcre:regex-replace "(?i)\\.(?:lisp|asd)$" name "")))))

(defun word-stem (word)
  "WORD without an ending like in zooms, zoomed and zooming."
  (multiple-value-bind (match groups)
      (ppcre:scan-to-strings "^(.{2,}?)(?:([b-df-hj-np-tv-z])\\2)?(?:ing|ed|er|es|s|e)$" word)
    (cond ((null match) word)
          ((aref groups 1) (concatenate 'string (aref groups 0) (aref groups 1)))
          (t (aref groups 0)))))

(defun stems (words) (mapcar #'word-stem (uiop:split-string words)))

(defun own-project-p (project)
  (member (found-origin project) '("local project" "opened from a path") :test #'string=))

(defun words-for-speech (visit &optional (projects (known-projects)))
  "The words of the commands, and the names of PROJECTS and of what VISIT has, as one says them. A name that is
a command but for an ending, like zoomed-in, is left out, so that the command wins."
  (let ((known (make-hash-table :test #'equal)) (names '()) (count 0))
    (dolist (words *command-words*) (setf (gethash (stems words) known) t))
    (flet ((add (name)
             (let* ((name (said-name name)) (stems (stems name)))
               (when (and (< count *most-names*) (string/= "" name)
                          (not (gethash name known)) (not (gethash stems known)))
                 (setf (gethash name known) t)
                 (incf count)
                 (push name names)))))
      ;; If there are too many, the user's own projects matter most, then the files and packages
      ;; on screen, and the libraries least.
      (dolist (project projects)
        (when (own-project-p project)
          (add (found-name project))
          (when (found-directories project) (add (first (found-directories project))))))
      (when visit
        (let ((nodes (remove-if #'node-owner (graph-nodes (visit-graph visit)))))
          (loop for node across nodes when (or (hub-p node) (cube-p node)) do (add (node-label node)))
          (loop for node across nodes
                unless (or (hub-p node) (cube-p node)) do (add (node-label node)))))
      (dolist (project projects)
        ;; Nobody says the slash of a part like ironclad/digests.
        (unless (find #\/ (found-name project)) (add (found-name project)))))
    (append *command-words* (nreverse names))))
