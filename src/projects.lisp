(in-package :ast-graph)

;;; All projects that can be opened by name: what ASDF and Quicklisp of this Lisp would find.
;;;
;;; The places come from them, and only file names are looked at, so nothing of a project is
;;; evaluated or even read. That can take a while with many files, so it happens in another
;;; thread: when the viewer starts, when the user is about to choose, and when a name isn't found.

(defstruct (found-project (:conc-name found-))
  name
  designator         ; what to open: the name, or the path that it was opened from
  file               ; its .asd file, or NIL
  origin             ; where it comes from, for people
  (directories '())  ; names of directories that it may be known by
  said               ; NAME and DIRECTORIES as SPOKEN-FORM has them
  said-directories)

(defvar *projects* :unknown
  "The FOUND-PROJECTs, those in Quicklisp's local-projects first, or :UNKNOWN before the first look.")

(defvar *projects-lock* (bt:make-lock "projects") "Only one thread at a time looks for projects.")

(defun known-projects () (if (eq :unknown *projects*) '() *projects*))

(defun quicklisp-function (package name)
  (and (find-package package) (uiop:find-symbol* name package nil)))

(defun local-project-places ()
  "A list of lists (ASD-FILE DIRECTORY) for Quicklisp's local projects. Quicklisp keeps a list of
its own, which misses files that were added inside a project, and which it writes to the disk."
  (let ((directories (quicklisp-function :ql :*local-project-directories*))
        (files (quicklisp-function :quicklisp-client :local-project-system-files)))
    (when (and directories files)
      (loop for directory in (symbol-value directories)
            append (ignore-errors
                    (let ((depth (length (pathname-directory (truename directory)))))
                      (loop for file in (funcall files (truename directory))
                            collect (list file (nth depth (pathname-directory file))))))))))

(defun downloaded-systems ()
  "A list of lists (NAME ASD-FILE) for the libraries that Quicklisp has installed."
  (let ((dists (quicklisp-function :ql-dist :all-dists)))
    (when dists
      (loop for dist in (funcall dists)
            append (loop for system in (funcall (quicklisp-function :ql-dist :installed-systems) dist)
                         collect (list (funcall (quicklisp-function :ql-dist :name) system)
                                       (ignore-errors
                                        (funcall (quicklisp-function
                                                  :ql-dist :installed-asdf-system-file)
                                                 system))))))))

(defun read-source-registry ()
  "Have ASDF look again at its source registry: the configuration files, CL_SOURCE_REGISTRY and
the usual directories. Returns the .asd files. Other threads see the old ones until it is done."
  (let ((table (make-hash-table :test 'equal)) (*read-eval* nil))
    (asdf:ensure-source-registry)
    (funcall (uiop:find-symbol* :compute-source-registry :asdf/source-registry)
             (symbol-value (uiop:find-symbol* :*source-registry-parameter* :asdf/source-registry))
             table)
    (setf (symbol-value (uiop:find-symbol* :*source-registry* :asdf/source-registry)) table)
    (loop for file being the hash-values of table collect file)))

(defun central-registry-files ()
  "The .asd files in ASDF's older list of directories. It would evaluate the entries that are not
paths, so those are left out here as in FIND-PRIMARY-ASD-FILE."
  (loop for directory in asdf:*central-registry*
        when (typep directory '(or string pathname))
          append (ignore-errors
                  (uiop:directory-files (uiop:ensure-directory-pathname directory) "*.asd"))))

(defun find-all-projects ()
  "The FOUND-PROJECTs that there are now."
  (let ((seen (make-hash-table :test 'equal)) (all '()))
    (labels ((add (name file origin directories)
               (let ((name (string-downcase name)))
                 (unless (gethash name seen)
                   (setf (gethash name seen) t)
                   (push (make-found name file origin directories) all))))
             (add-files (files origin)
               (dolist (file (stable-sort (copy-list files) #'string< :key #'pathname-name))
                 (add (pathname-name file) file origin (last (pathname-directory file))))))
      (loop for (file directory)
              in (stable-sort (ignore-errors (local-project-places)) #'string-lessp
                              :key (lambda (place) (pathname-name (first place))))
            do (add (pathname-name file) file "local project"
                    (remove-duplicates (list directory (first (last (pathname-directory file))))
                                       :test #'equal)))
      (loop for (name . file) in (sort (loop for name being the hash-keys of *opened-asds*
                                               using (hash-value file)
                                             when (probe-file file) collect (cons name file))
                                       #'string< :key #'car)
            do (add name file "opened from a path" (last (pathname-directory file))))
      (loop for (name file) in (sort (ignore-errors (downloaded-systems)) #'string< :key #'first)
            do (add name file "downloaded library" '()))
      (add-files (append (central-registry-files) (ignore-errors (read-source-registry)))
                 "found by ASDF")
      (when (sbcl-source-directory) (add "sbcl" nil "the Lisp itself" '())))
    (nreverse all)))

(defun make-found (name file origin directories &optional (designator name))
  (let ((directories (remove-if-not #'stringp directories)))
    (make-found-project :name name :designator designator :file file :origin origin
                        :directories directories :said (spoken-form name)
                        :said-directories (mapcar #'spoken-form directories))))

(defun scan-projects ()
  "Look for all projects. This can take a while."
  (bt:with-lock-held (*projects-lock*)
    (let ((projects (find-all-projects)) (files (make-hash-table :test 'equal :synchronized t)))
      (dolist (project projects)
        (when (found-file project)
          (setf (gethash (found-name project) files) (found-file project))))
      (setf *known-asds* files)
      ;; The same list again tells that nothing has changed.
      (unless (equalp projects *projects*) (setf *projects* projects)))))

(defun look-for-projects (app &optional then)
  "SCAN-PROJECTS in another thread, and then call THEN in the event loop."
  (bt:make-thread (lambda ()
                    (ignore-errors (scan-projects))
                    (when then (run-in-viewer app then)))
                  :name "cloud-view projects"))

;;; Finding what a name means

(defun projects-called (text &optional (projects (known-projects)))
  "Those of PROJECTS that TEXT, typed or spoken, is the name of. If there are none, those that are
in a directory with that name."
  (let* ((text (ppcre:regex-replace "(?i)(?:\\.| dot )asd$" (squeeze text) ""))
         (said (spoken-form text)))
    (flet ((those (test) (remove-if-not test projects)))
      (or (those (lambda (project) (string-equal text (found-name project))))
          (and (string/= "" said)
               (or (those (lambda (project) (string= said (found-said project))))
                   (those (lambda (project)
                            (member said (found-said-directories project) :test #'string=)))))))))

(defun find-known-system (text)
  "The SYSTEM that TEXT means if it is no exact name, or if it is new. Or NIL."
  (flet ((meant ()
           (or (find-system (string-downcase text))
               (let ((found (projects-called text)))
                 (when (rest found)
                   (error "~D projects are called ~A: ~{~A~^, ~}" (length found) text
                          (mapcar #'found-name found)))
                 (and found (find-system (found-name (first found))))))))
    (or (meant) (progn (scan-projects) (meant)))))

(defun project-candidates (text)
  "The names of the projects that TEXT may be the beginning or a part of, the best first. A space
does for a hyphen, and the name of the directory counts too."
  (let* ((text (string-downcase (string-trim " " text))) (said (spoken-form text)))
    (flet ((rank (project)
             (let ((place (search text (found-name project))))
               (cond ((string= text (found-name project)) 0)
                     ((eql place 0) 1)
                     (place 2)
                     ((string= "" said) nil)
                     ((search said (found-said project)) 3)
                     ((some (lambda (directory) (search said directory))
                            (found-said-directories project))
                      4)))))
      (mapcar #'car
              (stable-sort (loop for project in (known-projects)
                                 for rank = (rank project)
                                 when rank collect (cons (found-name project) rank))
                           #'< :key #'cdr)))))
