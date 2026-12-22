(in-package :ast-graph)

;;; Definitions that nothing in the project refers to. Only hints: code can also be
;;; called by a name that is put together at run time, or from another project.

(defparameter *unused-color* '(1.0 0.42 0.25))
(defparameter *named-color* '(1.0 0.80 0.30))

(defun map-words (function text)
  "Call FUNCTION with the start and end of each run of characters that could be a name."
  (let ((start nil))
    (flet ((delimiter-p (char)
             (or (char<= char #\Space) (find char "()'\"`,;:#|"))))
      (loop for index from 0 below (length text)
            do (if (delimiter-p (char text index))
                   (when start (funcall function start index) (setf start nil))
                   (unless start (setf start index)))
            finally (when start (funcall function start (length text)))))))

(defun mentioned-names (project definitions)
  "A table of the names of DEFINITIONS that are anywhere in the files of PROJECT, other
than in a definition of that name. That includes strings, comments and skipped code."
  (let ((own (make-hash-table :test 'equalp)) (found (make-hash-table :test 'equalp)))
    (dolist (definition definitions) (setf (gethash (definition-name definition) own) '()))
    (dolist (definition (project-definitions project))
      (let ((name (definition-name definition)))
        (when (and name (nth-value 1 (gethash name own)))
          (push definition (gethash name own)))))
    (when definitions
      (dolist (file (project-files project))
        (let ((text (or (ignore-errors (file-text file)) "")))
          (map-words
           (lambda (start end)
             (let ((word (subseq text start end)))
               (multiple-value-bind (definitions known) (gethash word own)
                 (when (and known
                            (notany (lambda (definition)
                                      (let ((cst (definition-cst definition)))
                                        (and (<= (cst-start cst) start) (< start (cst-end cst))
                                             (equal file (definition-file definition)))))
                                    definitions))
                   (setf (gethash word found) t)))))
           text))))
    found))

(defun exported-p (project definition)
  (let ((name (definition-name definition)) (package (definition-package definition)))
    (cond
      ;; The names of the standard, which SBCL's own source defines.
      ((eq :external (nth-value 1 (find-symbol name :common-lisp))))
      ((project-live-p project)
       (let ((package (find-package package)))
         (and package (eq :external (nth-value 1 (find-symbol name package))))))
      (t
        (let ((pkg (find-if (lambda (pkg)
                              (member package (cons (pkg-name pkg) (pkg-nicknames pkg))
                                      :test #'string=))
                            (project-packages project))))
          (and pkg (gethash name (pkg-exports pkg))))))))

(defun unused-nodes (visit)
  "The definitions that are not exported and that nothing else uses, in two lists. The
second one has those whose name is still somewhere in the files."
  (let ((project (visit-project visit)) (graph (visit-graph visit))
        (used (make-hash-table :test 'equal)) (unused '()))
    ;; FOO and (SETF FOO), for example, are one name with two definitions.
    (flet ((key (definition)
             (cons (definition-name definition) (definition-package definition))))
      (loop for edge across (graph-edges graph)
            for to = (node-definition (edge-to edge))
            when (and to (eq :semantic (edge-kind edge)) (null (node-owner (edge-from edge)))
                      (not (equal (key to)
                                  (and (node-definition (edge-from edge))
                                       (key (node-definition (edge-from edge)))))))
              do (setf (gethash (key to) used) t))
      (loop for node across (graph-nodes graph)
            for definition = (node-definition node)
            when (and definition (null (node-owner node)) (definition-name definition)
                      ;; What other macros define is often found in some other way.
                      (member (definition-kind definition)
                              '(:function :macro :generic :class :variable))
                      (not (gethash (key definition) used))
                      (not (exported-p project definition)))
              do (push node unused)))
    (setf unused (nreverse unused))
    (let ((names (mentioned-names project (mapcar #'node-definition unused))))
      (flet ((named-p (node) (gethash (definition-name (node-definition node)) names)))
        (values (remove-if #'named-p unused) (remove-if-not #'named-p unused))))))

(defun unused-marks (visit)
  (multiple-value-bind (certain named) (unused-nodes visit)
    (when (or certain named)
      (let ((marks (make-marks
                    :key "u"
                    :title (format nil "~D definition~:P that nothing here refers to"
                                   (+ (length certain) (length named)))
                    :legend (append
                             (list (list *unused-color* (format nil "~D not at all" (length certain))))
                             (and named
                                  (list (list *named-color*
                                              (format nil "~D only in a string, comment or skipped code"
                                                      (length named))))))
                    :again #'unused-marks)))
        (mark-nodes marks certain *unused-color*)
        (mark-nodes marks named *named-color*)
        marks))))

(setf *command-group* "Moving within a project")

(defcommand show-unused ("u") (app)
  "Mark definitions that nothing refers to, or hide that"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (if (marks-shown-p visit "u")
        (setf (visit-marks visit) nil)
        (let ((marks (unused-marks visit)))
          (cond ((null marks) (say app "Everything that is not exported is used somewhere"))
                (t (show-marks app visit marks)
                   (say app "These are hints: code can also be called by name, or from ~
                             another project. C-n goes to the next")))))))
