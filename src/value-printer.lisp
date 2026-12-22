;;; The part of showing a variable's value that runs in the Lisp that has it.
;;; variable.lisp loads it there. The value may be huge, circular, or in use by a
;;; program at work, so this only looks at it, and stops after some text or time.

(defpackage :cloud-view-values (:use :cl))
(in-package :cloud-view-values)

(defparameter *text-limit* 20000 "Characters to show of a value.")
(defparameter *length-limit* 100 "Elements to show of a list, vector or table.")
(defparameter *string-limit* 500 "Characters to show of a string inside a value.")
(defparameter *count-limit* 1000000 "How far to count the elements of a list.")
(defparameter *time-limit* 5 "Seconds that printing may take.")

(defvar *variable-package* (find-package :cl-user) "Symbols are printed as seen from here.")

(defclass limited-stream (sb-gray:fundamental-character-output-stream)
  ((text :initform (make-string-output-stream) :reader stream-text)
   (left :initform *text-limit* :accessor stream-left))
  (:documentation "Collects text, and throws to FULL when there is too much."))

(defmethod sb-gray:stream-write-char ((stream limited-stream) char)
  (when (minusp (decf (stream-left stream))) (throw 'full :full))
  (write-char char (stream-text stream)))

(defmethod sb-gray:stream-line-column ((stream limited-stream)) nil)

(defun print-string (stream string)
  "Pretty printer for strings, which *PRINT-LENGTH* doesn't shorten."
  (let ((*print-pretty* nil) (*print-circle* nil)) ; or it looks like a part of itself
    (cond ((and *print-escape* (> (length string) *string-limit*))
           (prin1 (subseq string 0 *string-limit*) stream)
           (write-string "..." stream))
          (t (write string :stream stream)))))

(defun count-elements (list)
  "The number of conses, and :PROPER, :DOTTED, :CIRCULAR or :LONG."
  (loop with slow = list
        for rest = list then (cdr rest)
        for count from 0
        do (cond ((null rest) (return (values count :proper)))
                 ((atom rest) (return (values count :dotted)))
                 ((>= count *count-limit*) (return (values count :long))))
           (when (and (plusp count) (evenp count))
             (setf slow (cdr slow))
             (when (eq slow rest) (return (values count :circular))))))

(defun summary (value)
  "The size of VALUE, if it has one, in a few words."
  (typecase value
    (null nil)
    (cons (multiple-value-bind (count kind) (count-elements value)
            (ecase kind
              (:proper (format nil "list, ~:D element~:P" count))
              (:dotted (if (= count 1) "cons" (format nil "dotted list, ~:D conses" count)))
              (:circular "circular list")
              (:long (format nil "list, more than ~:D elements" count)))))
    (string (format nil "string, ~:D character~:P" (length value)))
    (vector (format nil "vector, ~:D element~:P" (length value)))
    (array (format nil "array, ~{~D~^ x ~}" (array-dimensions value)))
    (hash-table (format nil "hash table, ~:D entr~:@P, test ~(~A~)" (hash-table-count value)
                        (hash-table-test value)))))

(defun print-part (value stream)
  "Print VALUE. A broken PRINT-OBJECT method spoils only its own part."
  (handler-case (prin1 value stream)
    (error (condition)
      (format stream "<cannot be printed: ~A>" (type-of condition)))))

(defun print-slots (value stream)
  ;; Of a structure this would usually print the slots, which come next anyway.
  (unless (typep value 'structure-object)
    (print-part value stream)
    (terpri stream))
  ;; Other metaclasses may do anything when a slot is read, like asking a database.
  (when (member (class-name (class-of (class-of value))) '(standard-class structure-class))
    (dolist (slot (sb-mop:class-slots (class-of value)))
      (let ((name (sb-mop:slot-definition-name slot)))
        (format stream "~(~A~): " name)
        (if (slot-boundp value name)
            (print-part (slot-value value name) stream)
            (write-string "<unbound>" stream))
        (terpri stream)))))

(defun print-table (table stream)
  (let ((count 0))
    (block entries
      (maphash (lambda (key value)
                 (when (> (incf count) *length-limit*)
                   (write-string "..." stream)
                   (return-from entries))
                 (print-part key stream)
                 (write-string " => " stream)
                 (print-part value stream)
                 (terpri stream))
               table))))

(defun print-value (value stream)
  (typecase value
    (string (write-string value stream))
    (integer (if (> (integer-length value) 20000)
                 (format stream "about ~:D digits" (round (* (integer-length value) (log 2 10))))
                 (prin1 value stream)))
    (hash-table (print-table value stream))
    ((or structure-object standard-object) (print-slots value stream))
    (t (print-part value stream))))

(defun value-text (value)
  (let* ((stream (make-instance 'limited-stream))
         (table (copy-pprint-dispatch))
         (end (with-standard-io-syntax
                (set-pprint-dispatch 'string #'print-string 0 table)
                (let ((*print-readably* nil) (*print-pretty* t) (*print-circle* t)
                      (*print-length* *length-limit*) (*print-level* 5)
                      (*print-right-margin* 90) (*print-pprint-dispatch* table)
                      (*package* *variable-package*))
                  (handler-case
                      (sb-ext:with-timeout *time-limit*
                        (catch 'full (print-value value stream) nil))
                    (sb-ext:timeout () :slow)
                    (error (condition) (type-of condition))))))
         (text (get-output-stream-string (stream-text stream))))
    (case end
      ((nil) text)
      (:full (format nil "~A...~%(only the start is shown)" text))
      (:slow (format nil "~A...~%(printing took more than ~D seconds)" text *time-limit*))
      (t (format nil "~A...~%(printing failed: ~A)" text end)))))

(defun type-text (type)
  "A type specifier as short text. Types of functions and (MEMBER ...) can be long."
  (let* ((*print-pretty* nil) (*print-length* 8) (*print-level* 4)
         (*package* *variable-package*)
         (text (handler-case (let ((*print-case* :downcase)) (prin1-to-string type))
                 (error () "unknown"))))
    (if (> (length text) 200) (concatenate 'string (subseq text 0 200) "...") text)))

(defun value-type (value)
  (type-text (typecase value ; TYPE-OF gives numbers a range that says nothing
               (fixnum 'fixnum)
               (integer 'bignum)
               (t (type-of value)))))

(defun declared-type (symbol)
  "The type that a DECLAIM or DEFGLOBAL gave the variable SYMBOL, or NIL."
  (when (eq :declared (sb-int:info :variable :where-from symbol))
    (type-text (sb-kernel:type-specifier (sb-int:info :variable :type symbol)))))

(defun look-up (package-name name)
  "What to tell about the variable, as a property list."
  (let* ((*variable-package* (or (find-package package-name) *variable-package*))
         (symbol (and (find-package package-name) (find-symbol name package-name))))
    (cond ((null (find-package package-name)) (list :status :no-package))
          ((null symbol) (list :status :no-symbol))
          (t
           ;; The global value: a thread's own binding can't be seen from here.
           (multiple-value-bind (value bound)
               (handler-case (values (sb-ext:symbol-global-value symbol) t)
                 (error () nil))
             (list* :declared (declared-type symbol)
                    (if bound
                        (list :status :bound :type (value-type value)
                              :summary (summary value) :text (value-text value))
                        (list :status :unbound))))))))

(defun write-variable (package-name name file)
  (let ((answer (look-up package-name name)))
    (with-open-file (out file :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil)) (prin1 answer out))))))
