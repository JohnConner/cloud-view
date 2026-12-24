(in-package :ast-graph)

;;; The source of a definition in a popup, with its arguments and docstring on top.

(defun child-text (text cst)
  "The source of CST in one line, without comments getting in the way."
  (let ((source (subseq text (cst-start cst) (min (cst-end cst) (length text)))))
    (string-trim " " (ppcre:regex-replace-all
                      "\\s+" (ppcre:regex-replace-all "(?m)(^|\\s);[^\"\\n]*$" source " ") " "))))

(defun definition-parts (definition text)
  "A property list with what the DEFINITION, whose file has TEXT, says about itself:
:ARGUMENTS, :PARENTS and :VALUE as source, and :DOCUMENTATION. Each may be missing.
The second value is the CST of the docstring."
  (let* ((cst (definition-cst definition)) (kind (definition-kind definition))
         (head (head-name cst))
         (rest (cddr (cst-children cst))) ; after the name
         (list (find-if (lambda (child) (listp (cst-form child))) rest))
         (option (find-if (lambda (child)
                            (let ((form (cst-form child)))
                              (and (consp form) (eq :documentation (first form))
                                   (consp (rest form)) (stringp (second form)))))
                          rest))
         (body (if list (rest (member list rest)) rest))
         (structure-p (equal head "DEFSTRUCT")))
    (flet ((source (cst) (and cst (child-text text cst)))
           (string-of (cst) (and cst (stringp (cst-form cst)) cst)))
      (let ((string
              (cond (option (second (cst-children option)))
                    (structure-p (string-of (first rest)))
                    ((eq kind :variable) (string-of (second rest)))
                    ((or (member kind '(:function :macro :method)) (equal head "DEFTYPE"))
                     ;; A string that is all of the body is its value.
                     (and (rest body) (string-of (first body))))
                    ((eq kind :other) (some #'string-of rest)))))
        (values
         (append
          (cond ((or (member kind '(:function :macro :method :generic)) (equal head "DEFTYPE"))
                 (list :arguments (source list)))
                ((and (eq kind :class) (not structure-p) list (cst-children list))
                 (list :parents (source list)))
                ((and (eq kind :variable) rest)
                 (list :value (source (first rest)))))
          (and string (list :documentation (cst-form string))))
         string)))))

(defun wrap-words (text columns)
  "The lines of TEXT, broken at spaces where they are longer than COLUMNS."
  (loop for line in (wrap-lines text most-positive-fixnum)
        append (loop while (> (length line) columns)
                     collect (let ((space (or (position #\Space line :end columns :from-end t)
                                              columns)))
                               (prog1 (subseq line 0 space)
                                 (setf line (string-left-trim " " (subseq line space)))))
                       into lines
                     finally (return (append lines (list line))))))

(defun expand-tabs (line)
  (if (find #\Tab line)
      (with-output-to-string (out)
        (loop with column = 0
              for char across line
              do (cond ((char= char #\Tab)
                        (loop do (write-char #\Space out) (incf column)
                              until (zerop (mod column 8))))
                       (t (write-char char out) (incf column)))))
      line))

(defun same-source-p (definition text)
  "True if DEFINITION is still where it was when the project was read."
  (let* ((cst (definition-cst definition))
         (again (and (<= (cst-end cst) (length text))
                     (ignore-errors (read-toplevel-form text (cst-start cst))))))
    (and again
         (= (cst-start again) (cst-start cst))
         (= (cst-end again) (cst-end cst))
         ;; Not the whole form, which can depend on the features of the project.
         (equal (head-name again) (head-name cst))
         (or (null (definition-name definition))
             (equal (defined-name (second (cst-form again))) (definition-name definition))))))

(defun source-lines (definition text without)
  "The code of DEFINITION for a popup. The docstring WITHOUT, a CST or NIL, is left out."
  (let* ((cst (definition-cst definition))
         (code (if without
                   (concatenate 'string
                                (subseq text (cst-start cst) (cst-start without))
                                "\"...\""
                                (subseq text (cst-end without) (cst-end cst)))
                   (subseq text (cst-start cst) (cst-end cst)))))
    (loop for line in (wrap-lines code most-positive-fixnum)
          append (wrap-lines (expand-tabs (string-right-trim '(#\Return) line))
                             *popup-columns*))))

(defparameter *docstring-rows* 12 "Most lines of a docstring to show above the code.")

(defun source-popup (node x y)
  "A popup with the source of the definition NODE."
  (let* ((definition (node-definition node)) (text (file-text (definition-file definition)))
         (popup (make-popup :title (node-label node) :node node :explains t :x x :y y
                            :color (kind-color (definition-kind definition))))
         (place (format nil "~(~A~) in ~(~A~), ~A"
                        (or (head-name (definition-cst definition)) "form")
                        (definition-package definition) (node-place node))))
    (if (same-source-p definition text)
        (multiple-value-bind (parts string) (definition-parts definition text)
          (let* ((documentation (getf parts :documentation))
                 (lines (and documentation (wrap-words documentation *popup-columns*)))
                 (long (> (length lines) *docstring-rows*)))
            (setf (popup-header popup)
                  (append (list place)
                          (loop for (label key) in '(("Arguments" :arguments)
                                                     ("Inherits from" :parents)
                                                     ("Value" :value))
                                for part = (getf parts key)
                                when part
                                  append (wrap-words (format nil "~A: ~A" label (clip part 400))
                                                     *popup-columns*))
                          (and lines (list ""))
                          (if long
                              (append (subseq lines 0 (1- *docstring-rows*)) (list "..."))
                              lines))
                  ;; A docstring that is all above needn't be in the code again.
                  (popup-lines popup)
                  (source-lines definition text (and (not long) string)))))
        (setf (popup-header popup)
              (list place "The file has changed since it was read. g reads it again.")))
    popup))

(defun show-source (app node)
  "Show the source of NODE beside it, or where the source of another one is."
  (let ((old (app-popup app)) (bookmark (bookmark-of app node)))
    (multiple-value-bind (x y)
        (if old
            (values (- (popup-x old) 24) (- (popup-y old) 16))
            (funcall (make-projector app) (node-x node) (node-y node) (node-z node)))
      (setf (app-popup app)
            (source-popup node (+ 24 (round (or x 0))) (+ 16 (round (or y 0)))))
      (when (and bookmark (note-text bookmark))
        (setf (popup-header (app-popup app))
              (append (popup-header (app-popup app)) (list "")
                      (wrap-words (format nil "* ~A" (note-text bookmark)) *popup-columns*)))))))

(defun follow-selection (app)
  "Keep a popup with source at the selection."
  (let ((popup (app-popup app)) (node (selected app)))
    (when (and popup (popup-node popup) node)
      (let ((node (definition-of node)))
        (cond ((not (node-definition node)) (setf (app-popup app) nil))
              ((not (eq node (popup-node popup))) (show-source app node)))))))

(setf *command-group* "Moving within a project")

(defcommand preview-definition ("v") (app)
  "Show the arguments, docstring and code of the selection"
  (let* ((popup (app-popup app))
         (node (or (selected app) (app-hover app)))
         (node (and node (definition-of node))))
    (cond ((and popup (popup-node popup)) (setf (app-popup app) nil))
          ((null node) (error "Select a definition first, for example with a right click"))
          ((null (node-definition node)) (error "~A is not a definition" (node-label node)))
          (t (select app node)
             (show-source app node)))))
