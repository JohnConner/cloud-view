(in-package :ast-graph)

;;; Reading source without loading it.
;;;
;;; Projects are read as text, so a project can be viewed even when it isn't
;;; loaded or doesn't compile. Symbols are never interned: each becomes a REF
;;; holding the names as written, and project.lisp works out what it refers to.

(defstruct (ref (:constructor make-ref (package name)))
  package   ; the prefix as written, NIL when there is none, :UNINTERNED for #:foo
  name)

(defstruct cst
  form      ; the object that was read
  children  ; CSTs of the subforms, in order
  start end); character offsets in the file

(defclass source-client (eclector.parse-result:parse-result-client) ())

(defun dot-token-p (form)
  "Eclector reports the dot of a dotted pair as an uninterned symbol."
  (and (symbolp form) (null (symbol-package form)) (string= form ".")))

(defmethod eclector.parse-result:make-expression-result
    ((client source-client) (result t) (children t) (source t))
  (let ((children (remove-if (lambda (child)
                               (or (not (cst-p child)) (dot-token-p (cst-form child))))
                             children)))
    ;; "#+sbcl (defun ...)" reads as the DEFUN itself, so use its CST directly.
    (or (and children (find result children :key #'cst-form :test #'eq))
        (make-cst :form result :children children
                  :start (car source) :end (cdr source)))))

(defmethod eclector.reader:interpret-symbol
    ((client source-client) input-stream package-indicator symbol-name internp)
  (declare (ignore input-stream internp))
  (case package-indicator
    (:keyword (intern symbol-name :keyword))
    (:current (if (string= symbol-name "NIL") nil (make-ref nil symbol-name)))
    ((nil) (make-ref :uninterned symbol-name))
    (t (make-ref package-indicator symbol-name))))

(defun ref-to-keyword (expression)
  (typecase expression
    (ref (intern (ref-name expression) :keyword))
    (cons (cons (ref-to-keyword (car expression)) (ref-to-keyword (cdr expression))))
    (t expression)))

(defmethod eclector.reader:check-feature-expression ((client source-client) expression)
  (declare (ignore expression))
  t)

(defvar *source-features* '()
  "Features that hold in the source being read, besides those of this Lisp.")

(defvar *asked-features* nil
  "NIL, or a table to note the features in that the source asks for: name -> T or NIL.")

(defun note-features (expression)
  (when *asked-features*
    (cond ((consp expression)
           (loop for rest = (rest expression) then (rest rest)
                 while (consp rest) do (note-features (first rest))))
          ((keywordp expression)
           (setf (gethash (symbol-name expression) *asked-features*)
                 (and (member expression *features*) t))))))

(defmethod eclector.reader:evaluate-feature-expression ((client source-client) expression)
  (let ((*features* (append *source-features* *features*))
        (expression (ref-to-keyword expression)))
    (note-features expression)
    (uiop:featurep expression)))

;;; Viewing code must not run it.
(defmethod eclector.reader:evaluate-expression ((client source-client) expression)
  (list :read-time-value expression))

(defmethod eclector.reader:make-structure-instance ((client source-client) name initargs)
  (list* :structure name initargs))

(defun file-text (path)
  (uiop:read-file-string path :external-format '(:utf-8 :replacement #\?)))

(defun next-toplevel-paren (text start)
  "Offset of the next open paren in column 0 after START, or NIL."
  (let ((newline (search (format nil "~%(") text :start2 (min start (length text)))))
    (and newline (1+ newline))))

(defun read-toplevel-form (text start)
  "Read one form from TEXT at START.
Returns its CST and the offset after it, or NIL when there is nothing left."
  (with-input-from-string (stream text)
    (file-position stream start)
    (let ((form (handler-bind
                    ((eclector.base:end-of-file #'identity)
                     (error (lambda (condition)
                              ;; Unknown reader macros and the like: carry on
                              ;; with whatever the reader can salvage.
                              (unless (typep condition 'end-of-file)
                                (let ((restart (find-restart 'eclector.reader:recover condition)))
                                  (when restart (invoke-restart restart)))))))
                  (eclector.parse-result:read (make-instance 'source-client)
                                              stream nil nil))))
      (values (and (cst-p form) form) (file-position stream)))))

(defun read-forms (text &optional (note #'identity))
  "All toplevel CSTs in TEXT. Unreadable forms are skipped.
The second value is the number skipped. Calls NOTE with each one before reading the next."
  (let ((position 0) (forms '()) (skipped 0))
    (loop
      (multiple-value-bind (form next)
          (handler-case (read-toplevel-form text position)
            (error ()
              (incf skipped)
              (let ((next (next-toplevel-paren text (1+ position))))
                (if next (values :skip next) (values nil nil)))))
        (cond ((eq form :skip) (setf position next))
              ((null form) (return))
              (t (funcall note form)
                 (push form forms)
                 (setf position (max next (1+ position)))))))
    (values (nreverse forms) skipped)))

(defun line-and-column (text offset)
  "One-based line and column, as emacsclient expects."
  (let ((line-start (or (position #\Newline text :end offset :from-end t) -1)))
    (values (1+ (count #\Newline text :end offset))
            (- offset line-start))))

(defun map-refs (function cst)
  "Call FUNCTION on every symbol REF in CST."
  (labels ((walk (cst)
             (if (cst-children cst)
                 (mapc #'walk (cst-children cst))
                 (when (ref-p (cst-form cst))
                   (funcall function (cst-form cst))))))
    (walk cst)))
