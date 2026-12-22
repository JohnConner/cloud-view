(in-package :ast-graph)

;;; What has been added and edited since a commit.
;;;
;;; Files whose content has another hash than in the commit are compared. In those, the
;;; definitions are looked at one by one, so that code that only moved, or is only
;;; indented differently, does not count.
;;;
;;; "git diff" is not used, because it can run programs that the repository's own
;;; configuration names, such as filters.

(defparameter *added-color* '(0.40 1.0 0.45))
(defparameter *edited-color* '(1.0 0.70 0.20))
(defparameter *touched-color* '(0.55 0.68 1.0))

(defparameter *git-input* nil "A string that git gets as its input, or NIL.")

(defun run-git (directory &rest arguments)
  "The output of git in DIRECTORY. Signals an error if it fails."
  (multiple-value-bind (output error-output code)
      (uiop:run-program (list* "git" "--no-optional-locks" "--no-pager"
                               "-c" "core.fsmonitor=false" "-c"
                               (format nil "core.hooksPath=~A"
                                       (uiop:native-namestring (uiop:null-device-pathname)))
                               "-c" "protocol.allow=never" "-c" "log.showSignature=false"
                               "-C" (uiop:native-namestring directory) arguments)
                        :input (and *git-input* (make-string-input-stream *git-input*))
                        :output :string :error-output '(:string :stripped t)
                        :external-format '(:utf-8 :replacement #\?)
                        :ignore-error-status t)
    (unless (eql 0 code)
      (error "git: ~A" (clip (substitute #\Space #\Newline error-output) 110)))
    output))

(defun split-nul (text)
  (remove "" (uiop:split-string text :separator '(#\Nul)) :test #'string=))

(defun project-repository (project)
  "The top directory of the git repository that PROJECT is in."
  (let ((file (or (first (project-files project)) (error "The project has no files"))))
    (handler-case
        (uiop:parse-native-namestring
         (string-right-trim '(#\Newline)
                            (run-git (uiop:pathname-directory-pathname file)
                                     "rev-parse" "--show-toplevel"))
         :ensure-directory t)
      (error () (error "~A is not in a git repository" (project-name project))))))

(defun find-commit (repository name)
  "The full hash of the commit that NAME means."
  (handler-case
      (string-right-trim '(#\Newline)
                         (run-git repository "rev-parse" "--verify" "--quiet"
                                  "--end-of-options" (format nil "~A^{commit}" name)))
    (error () (error "There is no commit ~A" name))))

(defun recent-commits (repository)
  "Lines to choose from: a name or short hash, then what it is."
  (flet ((lines (&rest arguments)
           (ignore-errors
            (remove "" (uiop:split-string (apply #'run-git repository arguments)
                                          :separator '(#\Newline))
                    :test #'string=))))
    (append (lines "log" "-n" "100" "--date=short" "--format=%h  %ad  %s")
            (lines "for-each-ref" "--format=%(refname:short)  %(objecttype)"
                   "refs/heads" "refs/tags" "refs/remotes"))))

(defun files-in-commit (repository commit)
  "A table of the files in COMMIT, from the full native name to the hash of the content."
  (let ((table (make-hash-table :test 'equal))
        (top (uiop:native-namestring (or (uiop:truename* repository) repository))))
    (dolist (line (split-nul (run-git repository "ls-tree" "-r" "-z" "--full-tree" commit)))
      ;; MODE blob HASH<tab>NAME
      (let ((tab (position #\Tab line)))
        (destructuring-bind (mode type hash) (uiop:split-string (subseq line 0 tab))
          (declare (ignore mode))
          (when (string= type "blob")
            (setf (gethash (concatenate 'string top (subseq line (1+ tab))) table) hash)))))
    table))

(defun file-hashes (repository names)
  "The hashes that git gives to the content of the files NAMES."
  (when names
    (let ((*git-input* (format nil "~{~A~%~}" names)))
      (remove "" (uiop:split-string (run-git repository "hash-object" "--no-filters"
                                             "--stdin-paths")
                                    :separator '(#\Newline))
              :test #'string=))))

(defun source-table (texts)
  "TEXTS is a list of (FILE . SOURCE). Returns a table from the kind, label and package of
each definition to a list of what its source is, with spaces and line ends evened out."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (file . text) in texts
          do (let ((scan (make-scan)))
               (scan-text text file "" scan)
               (dolist (definition (scan-definitions scan))
                 (let ((cst (definition-cst definition)))
                   (push (ppcre:regex-replace-all "\\s+" (subseq text (cst-start cst) (cst-end cst))
                                                  " ")
                         (gethash (definition-key definition) table))))))
    table))

(defun definition-key (definition)
  (list (definition-kind definition) (definition-label definition)
        (definition-package definition)))

(defstruct changes
  (added (make-hash-table :test 'equal))   ; keys from DEFINITION-KEY
  (edited (make-hash-table :test 'equal))
  (files '())    ; full names of the files that differ
  (removed '())) ; labels of definitions that are gone

(defun find-changes (project commit)
  "The CHANGES in PROJECT since COMMIT."
  (let* ((repository (project-repository project))
         (files (loop for file in (project-files project)
                      when (uiop:file-exists-p file) collect (uiop:truename* file)))
         (names (mapcar #'uiop:native-namestring files))
         (committed (files-in-commit repository commit))
         (directories (remove-duplicates (mapcar #'directory-part names) :test #'string=))
         (changes (make-changes)) (now '()) (before '()))
    (flet ((note-before (name hash)
             (push (cons (uiop:parse-native-namestring name)
                         (run-git repository "cat-file" "blob" hash))
                   before)))
      (loop for name in names
            for file in files
            for hash in (file-hashes repository names)
            for old = (gethash name committed)
            unless (equal hash old)
              do (push (cons file (file-text file)) now)
                 (when old (note-before name old)))
      ;; A definition may also come from a file that is gone.
      (loop for name being the hash-keys of committed using (hash-value hash)
            when (and (member (directory-part name) directories :test #'string=)
                      (member (pathname-type (uiop:parse-native-namestring name))
                              '("lisp" "cl" "lsp") :test #'equal)
                      (not (uiop:file-exists-p (uiop:parse-native-namestring name))))
              do (note-before name hash)))
    (let ((new (source-table now)) (old (source-table before)))
      (setf (changes-files changes) (mapcar #'car now))
      (loop for key being the hash-keys of new using (hash-value sources)
            for known = (gethash key old)
            do (cond ((null known) (setf (gethash key (changes-added changes)) t))
                     ((set-difference sources known :test #'string=)
                      (setf (gethash key (changes-edited changes)) t))))
      (setf (changes-removed changes)
            (sort (loop for key being the hash-keys of old
                        unless (or (gethash key new) (eq :form (first key)))
                          collect (second key))
                  #'string<)))
    changes))

(defun directory-part (name)
  (subseq name 0 (1+ (or (position #\/ name :from-end t) -1))))

(defun change-marks (visit changes commit name)
  "MARKS for CHANGES since COMMIT, which the user called NAME, or NIL if there are none."
  (let ((graph (visit-graph visit)) (added '()) (edited '()) (touched '())
        (changed (make-hash-table :test 'eq)))
    (loop for node across (graph-nodes graph)
          for definition = (node-definition node)
          when (and definition (null (node-owner node))
                    (member (node-file node) (changes-files changes) :test #'same-file-p))
            do (let ((key (definition-key definition)))
                 (cond ((gethash key (changes-added changes)) (push node added))
                       ((gethash key (changes-edited changes)) (push node edited)))))
    (dolist (node (append added edited)) (setf (gethash node changed) t))
    (loop for edge across (graph-edges graph)
          when (and (use-edge-p edge) (gethash (edge-to edge) changed)
                    (not (gethash (edge-from edge) changed)))
            do (pushnew (edge-from edge) touched))
    (when (or added edited)
      (let ((marks (make-marks
                    :key "d" :title (format nil "Since ~A:" (clip name 40))
                    :legend (list (list *added-color* (format nil "~D added" (length added)))
                                  (list *edited-color* (format nil "~D edited" (length edited)))
                                  (list *touched-color*
                                        (format nil "~D that use~:[~;s~] them" (length touched)
                                                (= 1 (length touched)))))
                    :again (lambda (visit)
                             (ignore-errors
                              (change-marks visit (find-changes (visit-project visit) commit)
                                            commit name))))))
        (mark-nodes marks (nreverse added) *added-color*)
        (mark-nodes marks (nreverse edited) *edited-color*)
        (mark-nodes marks touched *touched-color* nil)
        marks))))

(defun show-changes (app visit name)
  "Mark in VISIT what differs from the commit NAME. Asking git happens in another thread."
  (say app "Comparing with ~A..." name)
  (let ((project (visit-project visit)))
    (bt:make-thread
     (lambda ()
       (multiple-value-bind (changes commit failure)
           (handler-case (let ((commit (find-commit (project-repository project) name)))
                           (values (find-changes project commit) commit))
             (error (condition) (values nil nil (princ-to-string condition))))
         (run-in-viewer
          app
          (lambda ()
            (cond (failure (say app "~A" (clip (substitute #\Space #\Newline failure) 140)))
                  ((eq project (visit-project visit))
                   (let ((marks (change-marks visit changes commit name))
                         (removed (changes-removed changes)))
                     (when marks (show-marks app visit marks))
                     (say app "~:[Nothing in this project was added or edited since ~A~;~
                               C-n goes through what changed since ~A~]~@[. Removed: ~A~]"
                          marks (clip name 40)
                          (and removed (clip (format nil "~{~A~^, ~}" removed) 80))))))))))
     :name "cloud-view git")))

(setf *command-group* "Moving within a project")

(defcommand show-differences ("d") (app)
  "Mark what was added or edited since a commit, or hide that"
  (let* ((visit (or (current-visit app) (error "Open a project first"))))
    (if (marks-shown-p visit "d")
        (setf (visit-marks visit) nil)
        (let ((commits (recent-commits (project-repository (visit-project visit)))))
          (read-from-minibuffer
           app "Changes since the commit (empty: the last one): "
           (lambda (text)
             (show-changes app visit (if (string= text "")
                                         "HEAD"
                                         (subseq text 0 (search "  " text)))))
           :preselect nil
           :candidates (matching-names commits))))))
