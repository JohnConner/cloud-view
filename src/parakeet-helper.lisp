;;; Writes down speech with Parakeet, through the library transcribe.cpp. The viewer runs this
;;; alone in a small Lisp, so that a fault in the library can't end the viewer. It reads the model
;;; once, and then answers one request after the other until its input ends. See parakeet.lisp.
;;;
;;; Its arguments are the library, the model and how many threads to use. A request is three
;;; numbers, its own, what it is and how many bytes follow, and then those:
;;;   1  words that may come up, as UTF-8 with a line for each, for all requests after it
;;;   2  sound to write down: samples of 16 bits, 16000 in a second
;;; An answer has the number of its request, 0 for a text or 1 for a problem, the length, and the
;;; text as UTF-8. The first one, with the number 0, comes when the model is there. All numbers
;;; have 32 bits, the lowest byte first. Nothing that comes in is evaluated, or read with READ.

(defpackage :cloud-view-parakeet
  (:use :common-lisp :sb-alien))

(in-package :cloud-view-parakeet)

(defparameter *known-version* "0.6."
  "What the version of the library has to begin with. The structures may differ in others.")

(defparameter *most-bytes* (* 16 1024 1024) "No request is longer.")

;;; The structures of transcribe.h that are needed. The library fills them with what is usual.

(define-alien-type nil
    (struct backend-params
            (struct-size (unsigned 64)) (directory (* char)) (allowed (unsigned 32))))

(define-alien-type nil
    (struct model-params
            (struct-size (unsigned 64)) (backend int) (device (* t))
            (no-mmap (boolean 8)) (metadata-only (boolean 8))))

(define-alien-type nil
    (struct session-params
            (struct-size (unsigned 64)) (threads int) (kv-type int) (context int)))

(define-alien-type nil
    (struct run-params
            (struct-size (unsigned 64))
            (task int) (timestamps int) (punctuation int) (numbers int) (speakers int)
            (language (* char)) (target-language (* char)) (keep-tags (boolean 8))
            (family (* t)) (drafts int)
            (vocabulary (* (* char))) (vocabulary-size int)
            (prompt (* char)) (prefix (* char)) (style int)))

(defmacro call (name type &rest arguments-and-types)
  "Call the function NAME of the library, which returns TYPE. Then come its arguments, each with
its type after it."
  (let ((pairs (loop for (argument type) on arguments-and-types by #'cddr
                     collect (list argument type))))
    `(alien-funcall (extern-alien ,name (function ,type ,@(mapcar #'second pairs)))
                    ,@(mapcar #'first pairs))))

(defun check (status what)
  (unless (zerop status)
    (error "~A: ~A" what (call "transcribe_status_string" c-string status int))))

(defmacro with-parameters ((name struct number init) &body body)
  "Run BODY with NAME as a STRUCT that INIT has filled. NUMBER is what the library calls it when
it is asked for the size."
  `(let ((,name (make-alien (struct ,struct))))
     (let ((ours (alien-size (struct ,struct) :bytes))
           (theirs (call "transcribe_abi_struct_size" (unsigned 64) ,number int)))
       (unless (= ours theirs)
         (error "The library has other ~(~A~) than this was made for: ~D bytes, not ~D"
                ',struct theirs ours)))
     (call ,init void ,name (* (struct ,struct)))
     ,@body))

(defun foreign-text (bytes &optional (start 0) (end (length bytes)))
  "BYTES from START to END in the memory of C, with a zero after them."
  (let* ((length (- end start)) (text (make-alien char (1+ length))))
    (dotimes (i length)
      (setf (deref (cast text (* (unsigned 8))) i) (aref bytes (+ start i))))
    (setf (deref text length) 0)
    text))

(defun text-bytes (text) (sb-ext:string-to-octets text :external-format :utf-8))

;;; The library

(defvar *session*)
(defvar *run* nil "The parameters of each run.")
(defvar *words* '() "What was made for the last list of words, to free it.")

(defun open-library (file)
  (handler-case (sb-alien:load-shared-object file)
    (error (condition) (error "~A could not be loaded: ~A" file condition)))
  (unless (sb-sys:find-foreign-symbol-address "transcribe_version")
    (error "~A is not the library transcribe.cpp" file))
  (let ((version (call "transcribe_version" c-string)))
    (unless (eql (length *known-version*) (mismatch *known-version* version))
      (error "The library has the version ~A. This was made for ~A" version *known-version*)))
  (call "transcribe_log_set" void nil (* t) nil (* t))
  (with-parameters (parameters backend-params 15 "transcribe_backend_init_params_init")
    ;; The processor only: the driver of a graphics card would take long to start.
    (setf (slot parameters 'allowed) 1)
    (check (call "transcribe_init_backends_ex" int parameters (* (struct backend-params)))
           "The library doesn't start")))

(defun open-model (file threads)
  (with-parameters (model model-params 0 "transcribe_model_load_params_init")
    (setf (slot model 'backend) 1)      ; the processor
    (with-parameters (session session-params 1 "transcribe_session_params_init")
      (setf (slot session 'threads) threads)
      (let ((place (make-alien (* t))))
        (check (call "transcribe_open" int
                     (foreign-text (text-bytes file)) (* char)
                     model (* (struct model-params)) session (* (struct session-params))
                     place (* (* t)))
               file)
        (setf *session* (deref place)))))
  (with-parameters (run run-params 2 "transcribe_run_params_init")
    (setf *run* run)))

(defun take-words (bytes)
  "From now on rather write the words in BYTES, one on each line."
  (let ((words (loop with start = 0
                     for end = (position 10 bytes :start start)
                     when (< start (or end (length bytes)))
                       collect (foreign-text bytes start (or end (length bytes)))
                     while end do (setf start (1+ end)))))
    (let ((list (make-alien (* char) (max 1 (length words)))))
      (loop for word in words for i from 0 do (setf (deref list i) word))
      (setf (slot *run* 'vocabulary) list
            (slot *run* 'vocabulary-size) (length words))
      ;; The library takes the list when it runs, which takes a while for a long one. So have it
      ;; do that now, with a bit of silence. It copies what it needs.
      (write-down (make-array 16000 :element-type '(unsigned-byte 8) :initial-element 0))
      (dolist (thing (shiftf *words* (cons list words))) (free-alien thing)))
    ""))

(defun write-down (bytes)
  "The words in the sound BYTES, as UTF-8."
  (let ((count (floor (length bytes) 2)))
    (when (zerop count) (return-from write-down ""))
    (let ((samples (make-alien single-float count)))
      (unwind-protect
           (progn
             (dotimes (i count)
               (let ((value (logior (aref bytes (* 2 i)) (ash (aref bytes (1+ (* 2 i))) 8))))
                 (setf (deref samples i)
                       (/ (float (if (> value 32767) (- value 65536) value) 1.0) 32768.0))))
             (check (call "transcribe_run" int *session* (* t) samples (* single-float)
                          count int *run* (* (struct run-params)))
                    "It could not be written down")
             (let ((text (call "transcribe_full_text" (* (unsigned 8)) *session* (* t))))
               (if (null-alien text)
                   ""
                   (coerce (loop for i from 0
                                 for byte = (deref text i)
                                 until (zerop byte) collect byte)
                           '(vector (unsigned-byte 8))))))
        (free-alien samples)))))

;;; Requests and answers

(defun read-bytes (in count)
  "The next COUNT bytes, or NIL if the input ends before."
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
    (and (= count (read-sequence bytes in)) bytes)))

(defun read-number (in)
  (let ((bytes (read-bytes in 4)))
    (and bytes (loop for i below 4 sum (ash (aref bytes i) (* 8 i))))))

(defun answer (out number problem-p text)
  "Write TEXT, a string or bytes, as the answer to the request NUMBER."
  (let ((bytes (if (stringp text) (text-bytes text) text)))
    (dolist (value (list number (if problem-p 1 0) (length bytes)))
      (dotimes (i 4) (write-byte (ldb (byte 8 (* 8 i)) value) out)))
    (write-sequence bytes out)
    (finish-output out)))

(defun serve (in out)
  (loop for number = (read-number in)
        for kind = (read-number in)
        for length = (read-number in)
        for bytes = (and length (<= length *most-bytes*) (read-bytes in length))
        while bytes
        do (handler-case (answer out number nil (ecase kind
                                                  (1 (take-words bytes))
                                                  (2 (write-down bytes))))
             (error (condition) (answer out number t (princ-to-string condition))))))

(defun main (library model threads)
  ;; What the library itself might print must not come between the answers.
  (let ((in (sb-sys:make-fd-stream 0 :input t :buffering :full :element-type '(unsigned-byte 8)))
        (out (sb-sys:make-fd-stream (alien-funcall (extern-alien "dup" (function int int)) 1)
                                    :output t :buffering :full :element-type '(unsigned-byte 8))))
    (alien-funcall (extern-alien "dup2" (function int int int)) 2 1)
    (handler-case
        ;; C doesn't expect that a calculation with floats signals anything.
        (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
          (handler-case (progn (open-library library)
                               (open-model model (parse-integer threads)))
            (error (condition)
              (answer out 0 t (princ-to-string condition))
              (sb-ext:exit :code 1 :abort t)))
          (answer out 0 nil "")
          (serve in out))
      (stream-error ()))                ; the viewer has gone
    (sb-ext:exit :code 0 :abort t)))

;; SBCL leaves out --script and this file.
(let ((arguments (rest sb-ext:*posix-argv*)))
  (when (= 3 (length arguments)) (apply #'main arguments)))
