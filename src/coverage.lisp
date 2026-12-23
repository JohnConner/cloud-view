(in-package :ast-graph)

;;; Which definitions the test suite reaches. A new Lisp compiles the project so that it
;;; keeps track of what runs, then runs the tests, and says which expressions of which
;;; form did. Here those are matched with the definitions.

(defparameter *reached-color* '(0.40 1.0 0.45))
(defparameter *partly-color* '(0.85 0.90 0.30))
(defparameter *unreached-color* '(0.62 0.62 0.70))

(defstruct coverage
  work   ; what ran, for the title
  failed ; true if it stopped with an error
  (counts (make-hash-table :test 'equal))) ; DEFINITION-KEY -> (ALL RAN) expressions

(defun definition-paths (file definitions)
  "A table from paths like (4 2), the third subform of the fifth form in FILE, to those
of DEFINITIONS, which are the ones in it."
  (let ((starts (make-hash-table)) (paths (make-hash-table :test 'equal)))
    (dolist (definition definitions)
      (setf (gethash (definition-start definition) starts) definition))
    (labels ((visit (cst path)
               (let ((definition (gethash (cst-start cst) starts)))
                 (if (and definition
                          (eql (cst-end cst) (cst-end (definition-cst definition))))
                     (setf (gethash (reverse path) paths) definition)
                     (loop for child in (cst-children cst)
                           for index from 0
                           do (visit child (cons index path)))))))
      (loop for form in (read-forms (file-text file))
            for index from 0
            do (visit form (list index))))
    paths))

(defun valid-coverage-p (files)
  "Whether FILES, from the other Lisp, is like the result of COVERAGE in the runner."
  (flet ((count-p (item) (typep item '(integer 0))))
    (ignore-errors
     (loop for (file . records) in files
           always (and (stringp file)
                       (loop for (path all ran) in records
                             always (and (consp path) (every #'count-p path)
                                         (count-p all) (count-p ran) (<= ran all))))))))

(defun never-ran-p (result)
  "True if RESULT, of a run that failed, says nothing about what the work reaches, because
that never started: a file of the tests didn't compile, or not one expression ran."
  (or (getf result :uncompiled)
      (loop for (nil . records) in (getf result :coverage)
            never (loop for (nil nil ran) in records thereis (plusp ran)))))

(defun match-coverage (project files work &optional failed)
  "The COVERAGE that FILES tell about PROJECT, which should be read anew."
  (unless (valid-coverage-p files) (error "The other Lisp gave no usable answer"))
  (let* ((coverage (make-coverage :work work :failed failed)) (counts (coverage-counts coverage)))
    (dolist (file (project-files project) coverage)
      (let ((records (rest (assoc (uiop:native-namestring (or (probe-file file) file))
                                  files :test #'string=))))
        (when records
          (let ((paths (definition-paths
                        file (remove file (project-definitions project)
                                     :key #'definition-file :test-not #'equal))))
            (loop for (path all ran) in records
                  for definition = (loop for end from 1 to (length path)
                                         thereis (gethash (subseq path 0 end) paths))
                  when definition
                    do (let ((count (or (gethash (definition-key definition) counts)
                                        (setf (gethash (definition-key definition) counts)
                                              (list 0 0)))))
                         (incf (first count) all)
                         (incf (second count) ran)))))))))

(defun reached (coverage definition)
  "How much of DEFINITION ran, from 0 to 1, or NIL if that is not known."
  (let ((count (gethash (definition-key definition) (coverage-counts coverage))))
    (and count (plusp (first count)) (/ (second count) (first count)))))

(defun reach-of-nodes (coverage graph)
  "A table from the nodes of definitions in GRAPH to how much of each ran: a number from 0
to 1, or :UNKNOWN for what doesn't run, like a class, or was not compiled."
  (let ((reach (make-hash-table :test 'eq)) (methods (make-hash-table :test 'equal)))
    (flet ((name (definition) (cons (definition-name definition) (definition-package definition))))
      (loop for node across (graph-nodes graph)
            for definition = (node-definition node)
            when (definition-node-p node)
              do (let ((part (reached coverage definition)))
                   (when (and part (eq :method (definition-kind definition)))
                     (push part (gethash (name definition) methods)))
                   (setf (gethash node reach)
                         (cond ((null part) :unknown)
                               ((plusp part) part)
                               ;; Other definitions run when they are loaded, or compiled.
                               ((member (definition-kind definition) '(:function :method)) 0)
                               (t :unknown)))))
      ;; A generic function runs when one of its methods does.
      (loop for node being the hash-keys of reach using (hash-value part)
            for definition = (node-definition node)
            when (and (eq :generic (definition-kind definition)) (eq part :unknown))
              do (let ((parts (gethash (name definition) methods)))
                   (when parts (setf (gethash node reach) (if (every #'zerop parts) 0 1))))))
    reach))

(defun describe-reach (part)
  (case part
    ((nil :unknown) nil)
    (0 "never reached")
    (1 "all of it ran")
    (t (format nil "~D% of it ran" (max 1 (min 99 (round (* 100 part))))))))

(defun function-node-p (node)
  (member (definition-kind (node-definition node)) '(:function :generic :method)))

(defun coverage-marks (coverage visit)
  (let ((reach (reach-of-nodes coverage (visit-graph visit)))
        (all '()) (partly '()) (never '()) (unknown '()))
    (loop for node across (graph-nodes (visit-graph visit))
          do (case (gethash node reach)
               ((nil))
               (:unknown (push node unknown))
               (0 (push node never))
               (1 (push node all))
               (t (push node partly))))
    (let* ((all-functions (count-if #'function-node-p all))
           (partly-functions (count-if #'function-node-p partly))
           (some (+ all-functions partly-functions))
           (marks (make-marks
                   :key "r"
                   :title (format nil "~A reached ~D of ~D functions and methods~:[~; before ~
                                               the error~]"
                                  (coverage-work coverage) some (+ some (length never))
                                  (coverage-failed coverage))
                   :legend (list (list *reached-color* (format nil "~D fully" all-functions))
                                 (list *partly-color* (format nil "~D partly" partly-functions))
                                 (list *unreached-color* (format nil "~D never" (length never))))
                   :describe (lambda (node) (describe-reach (gethash node reach)))
                   :again (lambda (visit) (coverage-marks coverage visit)))))
      ;; C-n and C-p go through what was missed.
      (mark-nodes marks (reverse never) *unreached-color* t :dim)
      (mark-nodes marks all *reached-color* nil)
      (mark-nodes marks partly *partly-color* nil)
      (dolist (node unknown marks)
        (mark-nodes marks (list node) (node-color node) nil :plain)))))

(defun find-reached (app visit expression)
  "Run EXPRESSION, or the test suite if that is NIL, and mark what it reaches."
  (let* ((project (visit-project visit)) (name (project-name project))
         (user (profile-user project)))
    (unless (or expression (visit-system visit))
      (error "~A has no .asd file, so no test suite. Type an expression to run" name))
    (run-apart
     app project (list :coverage expression)
     (lambda (result)
       (let ((files (getf result :coverage)) (failure (failure-text result)))
         (cond ((and failure (or (null files) (not (valid-coverage-p files))
                                 (never-ran-p result)))
                (say-failure app result (if expression "It did not run" "The tests did not run")))
               ((null files) (say app "Nothing was compiled to look at"))
               (t (match-in-thread app visit files failure
                                   (if expression (clip expression 40) "The test suite")))))))
    (say app "Compiling ~A, then running ~:[its tests~;it~]~@[ as ~A~] to see what is ~
              reached... (C-g stops it)" name expression user)))

(defun match-in-thread (app visit files failure work)
  (bt:make-thread
   (lambda ()
     (let* ((name (project-designator (visit-project visit)))
            (coverage (handler-case (match-coverage (load-project name) files work
                                                    (and failure t))
                        (error (condition) (princ-to-string condition)))))
       (run-in-viewer
        app
        (lambda ()
          (cond ((stringp coverage) (say app "~A" (clip coverage 150)))
                ((known-visit-p app visit)
                 (let ((marks (coverage-marks coverage visit)))
                   (setf (visit-coverage visit) coverage)
                   (show-marks app visit marks)
                   (say app "~:[C-n goes through what was never reached~;~:*It stopped with: ~
                             ~A~]" (and failure (clip failure 120))))))))))
   :name "cloud-view coverage"))

(setf *command-group* "Profiling")

(defcommand show-reached ("r") (app)
  "Run the test suite in a new Lisp and dim what it never reaches, or hide that"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (project (visit-project visit)))
    (cond ((marks-shown-p visit "r") (setf (visit-marks visit) nil))
          ((project-live-p project) (error "SBCL itself is not run to test it"))
          (t
           (read-from-minibuffer
            app (format nil "Show what is reached in ~A by (empty: its test suite): "
                        (project-name project))
            (lambda (text)
              (call-with-permission
               app visit :new :coverage
               (lambda ()
                 (find-reached app visit (if (string= "" (string-trim " " text)) nil text))))))))))
