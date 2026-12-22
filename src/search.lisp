(in-package :ast-graph)

;;; Searching for a definition in many projects: those opened since the viewer started,
;;; and those on a list that the user keeps. Projects are read as data, like when they are
;;; opened, but only for the names in them.

;;; The list

(defun search-list-file () (merge-pathnames "search-list.sexp" (saved-profile-directory)))

(defun read-search-list ()
  "The designators on the list. Signals an error if the file has something else in it."
  (let ((file (search-list-file)))
    (when (probe-file file)
      (let ((projects (handler-case (getf (read-result file) :cloud-view-search-list :none)
                        (error () :none))))
        (unless (and (listp projects) (strings-p projects))
          (error "~A has no list of projects that this version can read"
                 (uiop:native-namestring file)))
        projects))))

(defun write-search-list (projects)
  (write-data-file (search-list-file) (list :cloud-view-search-list projects)))

(defun project-choices ()
  "An alist from the names of the projects on this machine to where they come from:
Quicklisp's local-projects first, then its downloaded libraries, then what else ASDF finds."
  (let ((seen (make-hash-table :test 'equal)) (choices '()))
    (flet ((add (names origin)
             (dolist (name (sort (mapcar #'string-downcase names) #'string<))
               ;; Tests and the like are found with the project they belong to.
               (unless (or (find #\/ name) (gethash name seen))
                 (setf (gethash name seen) t)
                 (push (cons name origin) choices))))
           (ql (package symbol)
             (and (find-package package) (uiop:find-symbol* symbol package nil))))
      (ignore-errors
       (when (ql :ql :list-local-systems)
         (add (funcall (ql :ql :list-local-systems)) "local project")))
      (ignore-errors
       (when (ql :ql-dist :all-dists)
         (dolist (dist (funcall (ql :ql-dist :all-dists)))
           (add (mapcar (ql :ql-dist :name) (funcall (ql :ql-dist :installed-systems) dist))
                "downloaded library"))))
      (add (installed-system-names) "found by ASDF"))
    (nreverse choices)))

(defun typed-projects (text)
  "The designators in TEXT, which has a name or path, or several with spaces, commas or
line breaks between them. The second value has those that there are none of."
  (let ((known '()) (unknown '()))
    (flet ((check (word)
             (let ((designator (if (path-designator-p word) (expand-path word)
                                   (string-downcase word))))
               (cond ((if (path-designator-p word)
                          (uiop:probe-file* (uiop:parse-native-namestring designator))
                          (or (find-system designator)
                              (and (string= designator "sbcl") (sbcl-source-directory))))
                      (push designator known))
                     (t (push word unknown))))))
      (if (and (path-designator-p text)
               (uiop:probe-file* (uiop:parse-native-namestring (expand-path text))))
          (check text)               ; this path may have spaces in it
          (mapc #'check (remove "" (ppcre:split "[\\s,]+" text) :test #'string=))))
    (values (nreverse known) (nreverse unknown))))

;;; The window for the list

(defstruct search-list
  (projects '())  ; designators to search
  (choices '())   ; alist from everything to choose from to where it comes from
  minibuffer)

(defun change-search-list (list projects)
  (write-search-list projects)
  (setf (search-list-projects list) projects))

(defun listed-p (list name)
  (member name (search-list-projects list) :test #'string=))

(defun toggle-listed (app list name)
  (let ((listed (listed-p list name)))
    (change-search-list list (if listed
                                 (remove name (search-list-projects list) :test #'string=)
                                 (append (search-list-projects list) (list name))))
    (say app "~:[Added~;Removed~] ~A" listed name)))

(defun add-typed-projects (app list text)
  (multiple-value-bind (known unknown) (typed-projects text)
    (dolist (name known)
      (unless (assoc name (search-list-choices list) :test #'string=)
        (push (cons name (if (path-designator-p name) "path" "system"))
              (search-list-choices list))))
    (let ((new (remove-if (lambda (name) (listed-p list name)) known)))
      (when new (change-search-list list (append (search-list-projects list) new)))
      (say app "Added ~D project~:P~@[. Not found: ~A~]" (length new)
           (and unknown (clip (format nil "~{~A~^, ~}" unknown) 90))))))

(defun shown-choices (list text)
  "The names that match TEXT, by name or by where they come from."
  (let ((text (string-downcase (string-trim " " text))))
    (loop for (name . origin) in (search-list-choices list)
          when (or (search text name :test #'char-equal)
                   (and (> (length text) 2) (uiop:string-prefix-p text origin)))
            collect name)))

(defun accept-project (app list)
  "RET: add what was typed, add or remove the highlighted row, or end when there is neither."
  (let* ((mini (search-list-minibuffer list))
         (text (string-trim " " (minibuffer-text mini)))
         (match (and (minibuffer-index mini)
                     (nth (minibuffer-index mini) (minibuffer-matches mini)))))
    (cond ((and (string= text "") (null match)) (close-search-list app list))
          ((or (path-designator-p text) (find-if (lambda (char) (find char ", ")) text)
               (null match))
           (add-typed-projects app list text)
           (replace-text app ""))
          (t (toggle-listed app list match)
             (unless (string= text "") (replace-text app ""))))))

(defun change-all-shown (app list listed)
  "Add all rows that are shown, or remove them."
  (let* ((names (minibuffer-matches (search-list-minibuffer list)))
         (others (remove-if (lambda (name) (member name names :test #'string=))
                            (search-list-projects list))))
    (when (path-designator-p (minibuffer-text (search-list-minibuffer list)))
      (error "Press RET to add a path"))
    (change-search-list list (if listed (append others names) others))
    (say app "~:[Removed~;Added~] all ~D shown" listed (length names))))

(defun close-search-list (app list)
  (setf (app-minibuffer app) nil)
  (say app "~D project~:P to search. s searches them and what you have opened"
       (length (search-list-projects list))))

(setf *command-group* "Searching many projects")

(defcommand edit-search-list ("l") (app)
  "Choose the projects that s searches"
  (let* ((projects (read-search-list)) (choices (project-choices))
         (list (make-search-list
                :projects projects
                ;; Those on the list come first. They keep their place while this is open.
                :choices (append (loop for name in projects
                                       collect (or (assoc name choices :test #'string=)
                                                   (cons name (if (path-designator-p name)
                                                                  "path" "not found"))))
                                 (remove-if (lambda (choice)
                                              (member (car choice) projects :test #'string=))
                                            choices)))))
    (flet ((guarded (function &rest arguments)
             (lambda ()
               (handler-case (apply function app list arguments)
                 (error (condition) (say app "~A" condition))))))
      (read-from-minibuffer
       app "Names or paths to add, or a part of a name to find: " #'identity
       :preselect nil
       :panel (lambda (app) (draw-search-list app list))
       :candidates (lambda (text)
                     (if (and (string/= text "") (path-designator-p text))
                         (path-candidates text)
                         (shown-choices list text)))
       :change (lambda (text)
                 (let ((mini (app-minibuffer app)))
                   (setf (minibuffer-index mini)
                         (and (string/= text "") (not (path-designator-p text))
                              (minibuffer-matches mini)
                              0))))
       :keys (list (cons "RET" (guarded #'accept-project))
                   (cons "C-j" (guarded #'accept-project))
                   (cons "M-a" (guarded #'change-all-shown t))
                   (cons "M-d" (guarded #'change-all-shown nil))))
      (setf (search-list-minibuffer list) (app-minibuffer app)))))

;;; What is in the projects

(defstruct (entry (:include bookmark))
  "A definition in some project."
  (name "" :type simple-string)) ; the label in lower case

(defstruct searched
  "The definitions of a project, as they were at the time SINCE."
  designator files since entries)

(defun entries-of (project designator definitions)
  (loop for definition in definitions
        when (definition-name definition)
          collect (make-entry :designator designator :project project
                              :kind (definition-kind definition)
                              :label (definition-label definition)
                              :name (coerce (string-downcase (definition-label definition))
                                            'simple-string)
                              :package (definition-package definition)
                              :file (uiop:native-namestring (definition-file definition))
                              :line (definition-line definition))))

(defun current-p (searched files)
  "True if SEARCHED is what is in FILES now."
  (and (equal files (searched-files searched))
       (every (lambda (file)
                (let ((date (ignore-errors (file-write-date file))))
                  (and date (< date (searched-since searched)))))
              files)))

(defun search-project (index designator)
  "The SEARCHED for the project DESIGNATOR, from the table INDEX if nothing has changed."
  (let ((since (get-universal-time)))
    (multiple-value-bind (name designator files reader) (find-source designator)
      (let ((known (gethash designator index)))
        (if (and known (current-p known files))
            known
            (let ((scan (make-scan)))
              (funcall reader
                       (lambda ()
                         (dolist (file files)
                           (handler-case (scan-file file name scan)
                             (file-error ())))))
              (setf (gethash designator index)
                    (make-searched
                     :designator designator :files files :since since
                     :entries (entries-of name designator
                                          (reverse (scan-definitions scan)))))))))))

(defparameter *most-found* 300 "Most definitions to list.")

(defun find-entries (entries text)
  "The ENTRIES, a list of lists, with TEXT in their name: equal ones first, then those
that start with it."
  (declare (optimize speed (safety 1)))
  (let ((text (coerce (string-downcase (string-trim " " text)) 'simple-string))
        (equal '()) (start '()) (inside '()) (count 0))
    (declare (fixnum count))
    (flet ((place (name)
             (declare (simple-string name))
             (let ((last (- (length name) (length text))))
               (loop for start of-type fixnum from 0 to last
                     when (loop for index of-type fixnum from 0 below (length text)
                                always (char= (schar text index) (schar name (+ start index))))
                       return start))))
      (unless (string= text "")
        (dolist (list entries)
          (dolist (entry (the list list))
            (let* ((name (entry-name entry)) (place (place name)))
              (when place
                (cond ((and (eql place 0) (= (length name) (length text))) (push entry equal))
                      ((eql place 0) (push entry start))
                      ((< count (the fixnum *most-found*)) (incf count) (push entry inside)))))))))
    (let ((found (nconc (nreverse equal) (nreverse start) (nreverse inside))))
      (subseq found 0 (min (length found) (the fixnum *most-found*))))))

;;; Searching

(defun projects-to-search (app)
  "The designators of the opened projects, latest first, and of those on the list."
  (let ((opened (remove-duplicates (loop for opened being the hash-values of (app-opened app)
                                         collect opened))))
    (remove-duplicates
     (append (mapcar (lambda (opened)
                       (project-designator (visit-project (opened-visit opened))))
                     (sort opened #'> :key #'opened-since))
             (read-search-list))
     :test #'string= :from-end t)))

(defun entry-row (entry)
  (format nil "~A  ~(~A~) in ~A  ~A:~D" (entry-label entry) (entry-kind entry)
          (entry-project entry) (file-namestring (entry-file entry)) (entry-line entry)))

(defun open-entry (app entry)
  (visit-designator
   app (entry-designator entry)
   :then (lambda (visit)
           (let ((node (find-bookmarked (visit-graph visit) entry)))
             (if node
                 (go-to-node app visit node)
                 (say app "~A is not there any more" (entry-label entry)))))))

(defun search-projects (app designators)
  "Ask for a name, and list what has it while the projects are being read."
  (let ((found '()) (rows (make-hash-table :test 'equal)) (missing '())
        (count (length designators)) (index (app-search-index app)) (mini nil))
    (flet ((prompt (done)
             (format nil "Search ~D project~:P~@[ (read ~D)~]: " count
                     (and (< done count) done))))
      (read-from-minibuffer
       app (prompt 0)
       (lambda (row)
         (let ((entry (gethash row rows)))
           (cond (entry (open-entry app entry))
                 ((string= row "") nil)
                 (t (error "No definition has ~A in its name" row)))))
       :candidates (lambda (text)
                     (clrhash rows)
                     (loop for entry in (find-entries (reverse found) text)
                           for row = (entry-row entry)
                           unless (gethash row rows)
                             do (setf (gethash row rows) entry)
                             and collect row)))
      (setf mini (app-minibuffer app))
      (bt:make-thread
       (lambda ()
         (loop for designator in designators
               for done from 1
               while (eq mini (app-minibuffer app)) ; until the user is through with it
               do (let ((searched (handler-case (search-project index designator)
                                    (error () nil)))
                        (designator designator) (done done))
                    (run-in-viewer
                     app
                     (lambda ()
                       (if searched
                           (push (searched-entries searched) found)
                           (push designator missing))
                       (when (eq mini (app-minibuffer app))
                         (setf (minibuffer-prompt mini) (prompt done))
                         (let ((chosen (minibuffer-index mini)))
                           (update-matches app)
                           ;; New rows come below those of the same rank. Stay about there.
                           (when (and chosen (minibuffer-matches mini))
                             (setf (minibuffer-index mini)
                                   (min chosen (1- (length (minibuffer-matches mini)))))))
                         (when (and missing (= done count))
                           (setf (minibuffer-prompt mini)
                                 (format nil "Search ~D project~:P (can't read ~A): "
                                         (- count (length missing))
                                         (clip (format nil "~{~A~^, ~}" missing) 60))))))))))
       :name "cloud-view search"))))

(defcommand search-all ("s") (app)
  "Find a definition in all opened projects and those chosen with l"
  (search-projects app (or (projects-to-search app)
                           (error "Open a project, or choose some to search with l"))))
