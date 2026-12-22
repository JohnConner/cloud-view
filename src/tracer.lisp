;;; The part of tracing that runs in the program that is traced. trace.lisp loads it
;;; there. The program goes on with its work, so nothing here may break it: the wrapper
;;; around the function only notes some short text, runs none of the program's own
;;; printing code, and is taken away again when the viewer says so or is gone.

(defpackage :cloud-view-tracer (:use :cl))
(in-package :cloud-view-tracer)

(defparameter *calls-kept* 200 "How many calls to show, the latest ones.")
(defparameter *calls-per-round* 100 "Between two reports. More are only counted.")
(defparameter *text-limit* 300 "Characters of a value.")
(defparameter *length-limit* 12 "Elements to print of a list, vector or structure.")
(defparameter *depth-limit* 4)
(defparameter *interval* 0.3 "Seconds between two reports.")
(defparameter *patience* 15 "Seconds without a sign of the viewer after which this ends.")

(defvar *noting* nil "True in a thread that is noting a call.")
(defvar *depth* 0 "How many traced calls this one is inside of.")

(defstruct (trace-state (:conc-name trace-))
  name                          ; of the function: a symbol or (SETF symbol)
  (id (make-symbol "CLOUD-VIEW")) ; tells this wrapper from any other
  (lock (sb-thread:make-mutex :name "cloud-view trace"))
  (round 0)                     ; how many reports there have been
  (count 0) (room *calls-per-round*)
  (calls '()))                  ; latest first

(defstruct call
  number depth thread start
  (arguments '())
  (state :running)              ; then :RETURNED or :LEFT
  (results '())
  (seconds nil)
  (error nil))

;;; Printing

(defclass short-stream (sb-gray:fundamental-character-output-stream)
  ((text :initform (make-string-output-stream) :reader stream-text)
   (left :initform *text-limit* :accessor stream-left)))

(defmethod sb-gray:stream-write-char ((stream short-stream) char)
  (when (minusp (decf (stream-left stream))) (throw 'full :full))
  (write-char char (stream-text stream)))

(defmethod sb-gray:stream-line-column ((stream short-stream)) nil)

(defun print-elements (stream depth next)
  "Print what NEXT returns until its second value is false."
  (loop for count from 0
        do (multiple-value-bind (element more) (funcall next)
             (unless more (return))
             (when (plusp count) (write-char #\Space stream))
             (when (>= count *length-limit*) (write-string "..." stream) (return))
             (print-short element stream (1+ depth)))))

(defun print-object-short (object stream depth)
  "Like #<point x 1 y 2>, without calling PRINT-OBJECT."
  (let ((class (class-of object)))
    (format stream "#<~(~A~)" (class-name class))
    (when (and (member (class-name (class-of class)) '(standard-class structure-class))
               (sb-mop:class-finalized-p class))
      (loop for slot in (sb-mop:class-slots class)
            for name = (sb-mop:slot-definition-name slot)
            for count from 0
            while (< count *length-limit*)
            do (format stream " ~(~A~) " name)
               (if (slot-boundp object name)
                   (print-short (slot-value object name) stream (1+ depth))
                   (write-string "unbound" stream))))
    (write-char #\> stream)))

(defun print-short (value stream depth)
  (typecase value
    (integer (if (> (integer-length value) 500)
                 (format stream "#<number of ~D bits>" (integer-length value))
                 (prin1 value stream)))
    (string (prin1 (if (> (length value) *text-limit*) (subseq value 0 *text-limit*) value)
                   stream))
    ((or number character symbol pathname) (prin1 value stream))
    (function (format stream "#<function ~A>"
                      (let ((name (sb-kernel:%fun-name value)))
                        (if (typep name '(or symbol string)) name "..."))))
    (hash-table (format stream "#<hash-table of ~D>" (hash-table-count value)))
    ((or cons vector structure-object standard-object)
     (cond ((>= depth *depth-limit*) (write-string "..." stream))
           ((consp value)
            (write-char #\( stream)
            (let ((rest value))
              (print-elements stream depth
                              (lambda ()
                                (cond ((consp rest) (values (pop rest) t))
                                      (t (values nil nil)))))
              (when (and rest (atom rest))
                (write-string " . " stream)
                (print-short rest stream (1+ depth))))
            (write-char #\) stream))
           ((vectorp value)
            (write-string "#(" stream)
            (let ((index -1))
              (print-elements stream depth
                              (lambda ()
                                (if (< (incf index) (length value))
                                    (values (aref value index) t)
                                    (values nil nil)))))
            (write-char #\) stream))
           (t (print-object-short value stream depth))))
    (t (format stream "#<~(~A~)>" (class-name (class-of value))))))

(defun short-text (value package)
  (let* ((stream (make-instance 'short-stream))
         (end (with-standard-io-syntax
                (let ((*print-readably* nil) (*print-pretty* nil) (*package* package)
                      (*print-case* :downcase))
                  (handler-case (catch 'full (print-short value stream 0) nil)
                    (error () :failed)))))
         (text (substitute #\Space #\Newline
                           (get-output-stream-string (stream-text stream)))))
    (if end (concatenate 'string text "...") text)))

;;; The wrapper

(defun name-package (trace)
  (let ((name (trace-name trace)))
    (or (symbol-package (if (consp name) (second name) name))
        (find-package :cl-user))))

(defun texts (trace values)
  (loop with package = (name-package trace)
        for value in values
        repeat *length-limit*
        collect (short-text value package)))

(defmacro safely (&body body)
  "Do BODY. Whatever goes wrong in it is not the program's problem."
  `(let ((*noting* t))
     (handler-case (progn ,@body)
       (error () nil))))

(defun now () (get-internal-real-time))

(defun precise-now ()
  "In seconds. The internal real time may only change every few milliseconds."
  (multiple-value-bind (seconds nanoseconds)
      (sb-unix::clock-gettime #+darwin 6 #-darwin 1) ; the monotonic clock
    (+ seconds (/ nanoseconds 1d9))))

(defun note-call (trace arguments)
  "A new CALL, or NIL if there are too many at the moment."
  (safely
   (let ((number (sb-thread:with-mutex ((trace-lock trace))
                   (incf (trace-count trace))
                   (when (plusp (trace-room trace))
                     (decf (trace-room trace))
                     (trace-count trace)))))
     (when number
       (let ((call (make-call :number number :depth *depth*
                              :thread (or (sb-thread:thread-name sb-thread:*current-thread*)
                                          "unnamed")
                              :arguments (texts trace arguments) :start 0)))
         (sb-thread:with-mutex ((trace-lock trace))
           (push call (trace-calls trace)))
         (setf (call-start call) (precise-now))
         call)))))

(defun note-end (trace call state &optional results)
  (when call
    (safely
     (setf (call-seconds call) (float (- (precise-now) (call-start call)) 1.0)
           (call-results call) (texts trace results)
           (call-state call) state))))

(defun wrapper (trace)
  (lambda (function &rest arguments)
    (if *noting*
        (apply function arguments)
        (let ((call (note-call trace arguments)) (returned nil))
          (if (null call)
              (apply function arguments)
              (unwind-protect
                   (let ((results
                           (multiple-value-list
                            (handler-bind
                                ((error (lambda (condition)
                                          (setf (call-error call)
                                                (string-downcase
                                                 (princ-to-string (type-of condition)))))))
                              (let ((*depth* (1+ *depth*)))
                                (apply function arguments))))))
                     (setf returned t)
                     (note-end trace call :returned results)
                     (values-list results))
                (unless returned (note-end trace call :left))))))))

;;; Reporting, and ending

(defun describe-call (call)
  (let ((state (call-state call)))
    (list (call-number call) (call-depth call) (call-thread call) state
          (call-arguments call)
          (if (eq state :running) '() (call-results call))
          (if (eq state :running) nil (call-seconds call))
          (if (eq state :left) (call-error call) nil))))

(defun write-report (trace file ended)
  "Write to another file first, so that the viewer never reads half a report."
  (let ((partial (concatenate 'string file ".partial"))
        (calls '()) (count 0))
    (sb-thread:with-mutex ((trace-lock trace))
      (let ((extra (nthcdr (1- *calls-kept*) (trace-calls trace))))
        (when extra (setf (rest extra) '())))
      (setf calls (copy-list (trace-calls trace))
            count (trace-count trace)
            (trace-room trace) *calls-per-round*))
    (with-open-file (out partial :direction :output :if-exists :supersede
                                 :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil))
          (prin1 (list :round (incf (trace-round trace)) :count count :ended ended
                       :calls (mapcar #'describe-call calls))
                 out))))
    (rename-file partial (merge-pathnames file))))

(defun sign-of-life (file)
  "What FILE says, which the viewer changes all the time, or NIL once it is gone."
  (ignore-errors
   (with-open-file (in file :if-does-not-exist nil) (and in (or (read-line in nil) "")))))

(defun take-away (trace)
  "Give the function back as it was. Returns true if that has worked."
  (let ((name (trace-name trace)) (id (trace-id trace)))
    (ignore-errors (sb-int:unencapsulate name id))
    (not (ignore-errors (sb-int:encapsulated-p name id)))))

(defun watch (trace report life)
  "Report until the viewer deletes the file LIFE or stops changing it."
  (let ((ended :failed))
    (unwind-protect
         (loop with last-sign = nil
               with since = (now)
               for sign = (sign-of-life life)
               do (cond ((null sign) (setf ended :stopped) (return))
                        ((not (equal sign last-sign)) (setf last-sign sign since (now)))
                        ((> (- (now) since) (* *patience* internal-time-units-per-second))
                         (setf ended :lost)
                         (return)))
                  ;; The disk may be full for a while.
                  (ignore-errors (write-report trace report nil))
                  (sleep *interval*))
      (let ((clean (take-away trace)))
        (ignore-errors
         (if (eq ended :lost)
             (progn (ignore-errors (delete-file report)) (ignore-errors (delete-file life)))
             (write-report trace report (if clean ended :stuck))))))))

(defun find-function (package-name name setf)
  (let* ((package (or (find-package package-name)
                      (error "The package ~(~A~) is not loaded there" package-name)))
         (symbol (or (find-symbol name package)
                     (error "~(~A~) is not defined there" name)))
         (function (if setf (list 'setf symbol) symbol)))
    (cond ((or (sb-ext:package-locked-p package)
               (and (symbol-package symbol) (sb-ext:package-locked-p (symbol-package symbol))))
           (error "~(~A~) is a part of Lisp itself, which everything uses" name))
          ((or (not (fboundp function))
               (and (symbolp function)
                    (or (macro-function function) (special-operator-p function))))
           (error "~(~A~) is not a function there" name)))
    function))

(defun start (package-name name setf report life)
  "Trace the function until LIFE is gone, and write what it does to REPORT."
  (let* ((trace (make-trace-state :name (find-function package-name name setf)))
         (ready nil))
    ;; The first use of generic functions takes long. Have that over before the program
    ;; comes by.
    (texts trace (list (make-call :number 1) "a" (vector 1) (make-hash-table)))
    (unwind-protect
         (progn
           (sb-int:encapsulate (trace-name trace) (trace-id trace) (wrapper trace))
           (sb-thread:make-thread #'watch :arguments (list trace report life)
                                          :name "cloud-view trace")
           (setf ready t))
      (unless ready (take-away trace)))))
