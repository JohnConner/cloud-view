(in-package :ast-graph)

;;; Correcting the view with what ASDF says in a Lisp that has evaluated the .asd file.
;;; That is one that the project was profiled in, one that the viewer is attached to, or
;;; one that the user has started for the purpose.

(defun describe-lisp (place)
  (if (eq place :new) "a separate Lisp" (describe-place place)))

(defun visit-system (visit)
  "The SYSTEM that VISIT shows, or NIL if it shows something else, like a directory."
  (let* ((project (visit-project visit)) (designator (project-designator project)))
    (and (not (project-live-p project))
         (not (path-designator-p designator))
         (find-system designator))))

(defun known-visit-p (app visit)
  (or (member visit (app-visits app)) (member visit (app-forward app))))

;;; Changing what a visit shows

(defun replace-content (app visit project graph)
  "Show PROJECT, read anew, in VISIT, with everything else as it was."
  (let ((selected (visit-selected visit)) (old (visit-profile visit)))
    (copy-layout (visit-graph visit) graph)
    (setf (visit-project visit) project
          (visit-graph visit) graph
          (visit-selected visit)
          (and selected
               (find-if (lambda (node)
                          (and (eq (node-kind node) (node-kind selected))
                               (string= (node-label node) (node-label selected))
                               (equal (node-file node) (node-file selected))))
                        (graph-nodes graph))))
    (when (eq visit (current-visit app))
      (setf (app-hover app) nil (app-focus app) nil))
    (when old
      (cond ((profile-entry old)
             (setf (visit-profile visit) nil)
             (inherit-timings app visit (second (member visit (app-visits app)))))
            (t
             ;; The samples stay, but the nodes and edges they were for are gone.
             (setf (profile-finder old) nil (profile-index old) nil (profile-added old) '()
                   (profile-scope old) nil (profile-paths old) '()
                   (profile-nodes old) (make-hash-table :test 'eq)
                   (profile-edges old) (make-hash-table :test 'eq)
                   (profile-shown old) (make-hash-table :test 'eq))
             (update-counts app visit))))))

(defun correct-visit (app visit)
  "Bring VISIT in line with the facts about its system, if there are any. Reading
the source again happens in another thread."
  (let* ((project (visit-project visit)) (system (visit-system visit)))
    (when (and system (system-facts system) (not (project-checked project)))
      (let ((trail (rest (or (member visit (app-visits app))
                             (append (reverse (app-forward app)) (app-visits app)))))
            (since (get-universal-time)))
        (flet ((finish (function)
                 (run-in-viewer
                  app (lambda ()
                        (when (and (eq project (visit-project visit)) (known-visit-p app visit))
                          (funcall function)
                          (say-checked app visit))))))
          (bt:make-thread
           (lambda ()
             (handler-case
                 (if (outdated-by-facts-p project system)
                     (let* ((new (load-system-project system)) (graph (build-graph new trail)))
                       (finish (lambda ()
                                 (replace-content app visit new graph)
                                 (keep-opened app (project-designator new) visit since))))
                     (finish (lambda ()
                               (setf (project-checked project)
                                     (facts-place (system-facts system))
                                     (project-doubts project) '()))))
               (error (condition)
                 (run-in-viewer app (lambda () (say app "The view could not be corrected: ~A"
                                                    (clip (princ-to-string condition) 90)))))))
           :name "cloud-view correction"))))))

(defun say-checked (app visit)
  (let ((project (visit-project visit)))
    (when (project-checked project)
      (say app "~A checked in ~A: ~:[no differences~;~:*~A~]" (project-name project)
           (project-checked project) (project-changes project)))))

;;; Where the facts come from

(defun take-facts (app job result)
  "Use what the Lisp of a profile run says about the project."
  (when (and (getf result :facts) (not (job-checked job)))
    (setf (job-checked job) t)
    (note-facts (getf result :facts) (describe-lisp (job-place job)))
    (correct-visit app (job-visit job))))

(defun ask-for-facts (place name)
  "What ASDF in the Lisp at PLACE says about the system NAME, which it only does when
it has the system already."
  (evaluate-to-file place *facts-file* "CLOUD-VIEW-FACTS" "WRITE-FACTS" name))

(defun check-visit (app visit)
  "Correct VISIT with facts there are, or that the attached Lisp may have."
  (let ((system (and visit (visit-system visit))) (place (app-attached app)))
    (cond ((or (null system) (project-checked (visit-project visit))))
          ((system-facts system) (correct-visit app visit))
          (place
           (bt:make-thread
            (lambda ()
              (let ((answer (ignore-errors (ask-for-facts place (system-name system)))))
                (when answer
                  (run-in-viewer app (lambda ()
                                       (note-facts answer (describe-lisp place))
                                       (when (known-visit-p app visit)
                                         (correct-visit app visit)))))))
            :name "cloud-view facts")))))

(defun stop-check (app)
  (let ((stop (shiftf (app-checking app) nil)))
    (when (functionp stop)
      (bt:make-thread (lambda () (ignore-errors (funcall stop))) :name "cloud-view stop"))))

(setf *command-group* "Moving between projects")

(defcommand check-project ("C-c e") (app)
  "Evaluate the .asd file in a separate Lisp, and correct the view"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (project (visit-project visit))
         (system (or (visit-system visit)
                     (error "~A has no .asd file to evaluate" (project-name project))))
         (user (profile-user project))
         (token (lambda ()))) ; until there is a way to stop it
    (when (app-checking app) (error "A check is running already. C-g stops it"))
    (setf (app-checking app) token)
    (say app "Evaluating ~A in a separate Lisp~@[ as ~A~]... (C-g stops it)"
         (file-namestring (system-asd system)) user)
    (flet ((current-p () (eq token (app-checking app))))
      (bt:make-thread
       (lambda ()
         (let ((result (handler-case
                           (run-job project :check :new
                                    (lambda (stop)
                                      (run-in-viewer
                                       app (lambda ()
                                             (if (current-p)
                                                 (setf (app-checking app) stop
                                                       token stop)
                                                 (ignore-errors (funcall stop)))))))
                         (error (condition)
                           (list :failure (princ-to-string condition))))))
           (run-in-viewer
            app
            (lambda ()
              (when (current-p)
                (setf (app-checking app) nil)
                (cond ((getf result :failure)
                       (say app "~A" (clip (substitute #\Space #\Newline (getf result :failure))
                                           150)))
                      (t
                       (note-facts (getf result :facts) (describe-lisp :new))
                       (cond ((not (known-visit-p app visit)))
                             ((system-facts (visit-system visit))
                              (setf (project-checked (visit-project visit)) nil)
                              (correct-visit app visit))
                             (t (say app "That Lisp found ~A in another place"
                                     (project-name project)))))))))))
       :name "cloud-view check"))))

(defun doubt-text (app)
  "What to warn about in the current view, or NIL."
  (let* ((visit (current-visit app)) (project (and visit (visit-project visit))))
    (when (and project (project-doubts project) (not (project-checked project)))
      (project-doubts project))))
