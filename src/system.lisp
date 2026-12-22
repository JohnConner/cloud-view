(in-package :ast-graph)

;;; Systems, read from .asd files as data.
;;;
;;; ASDF finds out about a system by evaluating its .asd file, which can run
;;; anything. The viewer must not run code that it reads, so it only asks ASDF and
;;; Quicklisp where the file is, and reads the DEFSYSTEM forms in it itself. What a
;;; form computes when it is evaluated stays unknown.

(defstruct (system (:conc-name system-))
  name
  asd            ; the file that describes it
  (features '()) ; that the file adds for the source
  (files '())
  (dependencies '()))

(defstruct asd
  "What an .asd file says."
  date
  (forms (make-hash-table :test 'equal))  ; system name -> options of its DEFSYSTEM
  (names '())                             ; in order
  (features '()))                         ; that it pushes on *FEATURES*

(defvar *asds* (make-hash-table :test 'equal :synchronized t)
  "File name -> ASD.")
(defvar *opened-asds* (make-hash-table :test 'equal :synchronized t)
  "System name -> file, for .asd files that were opened by path.")
(defvar *other-asds* (make-hash-table :test 'equal :synchronized t)
  "System name -> file, for systems in an .asd file that is named after another one.")
(defvar *package-systems* (make-hash-table :test 'equal :synchronized t)
  "Package name -> system name, from REGISTER-SYSTEM-PACKAGES forms.")

;;; Finding the file

(defun primary-name (name)
  (subseq name 0 (position #\/ name)))

(defun find-asd-file (name)
  "The .asd file for the system NAME, without loading it, or NIL."
  (or (find-primary-asd-file (primary-name name))
      ;; ASDF, too, knows these only when it has seen the file.
      (gethash name *other-asds*)))

(defun find-primary-asd-file (name)
  (flet ((existing (path)
           (and (pathnamep path) (equal "asd" (pathname-type path)) (probe-file path))))
    (or (existing (gethash name *opened-asds*))
        ;; ASDF would evaluate the entries that are not paths.
        (loop for directory in asdf:*central-registry*
                thereis (and (typep directory '(or string pathname))
                             (ignore-errors
                              (existing (uiop:subpathname
                                         (uiop:ensure-directory-pathname directory)
                                         (concatenate 'string name ".asd"))))))
        (loop for search in asdf:*system-definition-search-functions*
              ;; The first of these evaluates entries, and the second loads systems.
              thereis (and (not (member (symbol-name search)
                                        '("SYSDEF-CENTRAL-REGISTRY-SEARCH"
                                          "SYSDEF-PACKAGE-INFERRED-SYSTEM-SEARCH")
                                        :test #'string=))
                           (existing (ignore-errors (funcall search name))))))))

;;; Reading it

(defun data-name (form)
  "The name of a system or component as ASDF would have it, or NIL if it is computed."
  (typecase form
    (string form)
    (null nil)
    (symbol (string-downcase form))
    (ref (string-downcase (ref-name form)))))

(defun operator-p (form name)
  (and (consp form) (ref-p (first form)) (string= name (ref-name (first form)))))

(defun option (options key)
  "The value of KEY in a property list from source, which may be malformed."
  (loop for rest = options then (cddr rest)
        while (and (consp rest) (consp (cdr rest)))
        when (eq key (first rest)) return (second rest)))

(defun note-registered-packages (form)
  (destructuring-bind (&optional system packages) (rest form)
    (when (operator-p packages "QUOTE") (setf packages (second packages)))
    (when (and (consp packages) (eq (first packages) 'quote)) (setf packages (second packages)))
    (dolist (package (if (listp packages) packages (list packages)))
      (when (and (data-name system) (data-name package))
        (setf (gethash (string-upcase (data-name package)) *package-systems*)
              (data-name system))))))

(defun pushed-feature (form)
  "The feature that FORM, like (PUSHNEW :FAST *FEATURES*), adds, or NIL."
  (and (or (operator-p form "PUSHNEW") (operator-p form "PUSH"))
       (listp (cdr (last form)))
       (= 3 (length form))
       (keywordp (second form))
       (equal "*FEATURES*" (designator-name (third form)))
       (second form)))

(defun read-asd (file)
  (let ((asd (make-asd :date (file-write-date file)))
        (*source-features* *source-features*))
    (labels ((visit (form)
               (cond ((or (operator-p form "DEFSYSTEM") (operator-p form "DEFSYSTEM*"))
                      (let ((name (data-name (second form))))
                        (when name
                          (unless (gethash name (asd-forms asd)) (push name (asd-names asd)))
                          (setf (gethash name (asd-forms asd)) (cddr form)))))
                     ((operator-p form "REGISTER-SYSTEM-PACKAGES")
                      (ignore-errors (note-registered-packages form)))
                     ((pushed-feature form)
                      (push (pushed-feature form) (asd-features asd))
                      (push (pushed-feature form) *source-features*))
                     ((or (operator-p form "PROGN") (operator-p form "EVAL-WHEN"))
                      (mapc #'visit (rest form))))))
      ;; What a form adds to the features counts for the forms after it.
      (read-forms (file-text file) (lambda (cst) (visit (cst-form cst)))))
    (setf (asd-names asd) (nreverse (asd-names asd)))
    asd))

(defun asd-at (file)
  "The ASD in FILE, read again when the file has changed."
  (let* ((key (namestring file)) (known (gethash key *asds*)))
    (if (and known (eql (asd-date known) (file-write-date file)))
        known
        (let ((asd (read-asd file)))
          (dolist (name (asd-names asd))
            (setf (gethash name *other-asds*) file))
          (setf (gethash key *asds*) asd)))))

(defun open-asd (file)
  "Make the systems in FILE known, wherever it is. Returns their names."
  (let* ((file (truename file)) (names (asd-names (asd-at file))))
    (dolist (name names names)
      (setf (gethash (primary-name name) *opened-asds*) file))))

;;; Its files

(defun feature-holds-p (expression)
  (or (null expression)
      (handler-case (let ((*features* (append *source-features* *features*)))
                      (uiop:featurep (ref-to-keyword expression)))
        (error () nil))))

(defun file-type-of-class (class)
  "The type of the files of a component class like CL-SOURCE-FILE.CL, or NIL for
those that are not Lisp."
  (let ((class (or (designator-name class) "FILE")))
    (cond ((member class '("STATIC-FILE" "DOC-FILE" "HTML-FILE" "C-SOURCE-FILE"
                           "JAVA-SOURCE-FILE")
                   :test #'string=)
           nil)
          ((uiop:string-suffix-p class ".CL") "cl")
          ((uiop:string-suffix-p class ".LSP") "lsp")
          ;; Other classes usually are kinds of Lisp files, such as CFFI's.
          (t "lisp"))))

(defun lisp-files-directly-in (directory)
  (directory (merge-pathnames "*.lisp" directory)))

(defun component-files (components directory class)
  "The Lisp files among COMPONENTS. Where the .asd file computes a name instead of
giving it, these are all the files that it could be."
  (cond
    ((or (null components)
         (and (consp components) (consp (first components)) (null (cdr (last components)))))
     (loop for component in components
           append (and (consp component) (consp (rest component))
                       (designator-name (first component))
                       (feature-holds-p (option (cddr component) :if-feature))
                       (one-component-files component directory class))))
    ;; This is what #.(...) and `(...) look like.
    (t (lisp-files-below directory))))

(defun one-component-files (component directory class)
  (destructuring-bind (type name &rest options) component
    (let* ((place (or (option options :pathname) (data-name name)))
           (known (typep place '(or string pathname))))
      (if (string= "MODULE" (designator-name type))
          (let ((below (if known (place-below directory place :directory) directory)))
            (component-files (option options :components) below
                             (or (option options :default-component-class) class)))
          (let ((file-type (file-type-of-class
                            (if (string= "FILE" (designator-name type)) class type))))
            (cond ((null file-type) '())
                  ((not known) (lisp-files-directly-in directory))
                  (t (let ((file (probe-file (place-below directory place file-type))))
                       (and file (list file))))))))))

(defun place-below (directory place type)
  (if place (uiop:subpathname directory place :type type) directory))

(defun asd-directory (asd-file options)
  "Where the components of a system are."
  (let ((place (option options :pathname)))
    (place-below (uiop:pathname-directory-pathname asd-file)
                 (and (typep place '(or string pathname)) place)
                 :directory)))

(defun lisp-files-in (asd-file options)
  (component-files (option options :components) (asd-directory asd-file options)
                   (option options :default-component-class)))

;;; What it depends on

(defun needed-system (specification)
  "The system name in a :DEPENDS-ON entry, or NIL if it doesn't apply here."
  (cond ((atom specification) (data-name specification))
        ((eq (first specification) :feature)
         (and (feature-holds-p (second specification))
              (needed-system (third specification))))
        ((member (first specification) '(:version :require))
         (needed-system (second specification)))))

(defun needed-systems (options)
  (flet ((entries (key)
           (let ((value (option options key)))
             (and (listp value) (null (cdr (last value))) value))))
    (remove-duplicates
     (remove nil (mapcar #'needed-system (append (entries :defsystem-depends-on)
                                                 (entries :depends-on))))
     :test #'string= :from-end t)))

;;; Package-inferred systems, where each file is a system that depends on the
;;; packages named at its top

(defun packages-used-by (form)
  "The packages that a DEFPACKAGE or UIOP:DEFINE-PACKAGE form names."
  (loop for option in (cddr form)
        when (and (consp option) (listp (cdr option)))
          append (case (first option)
                   ((:use :mix :reexport :use-reexport :mix-reexport)
                    (mapcar #'designator-name (rest option)))
                   ((:import-from :shadowing-import-from)
                    (list (designator-name (second option))))
                   (:local-nicknames
                    (loop for pair in (rest option)
                          when (and (consp pair) (consp (cdr pair)))
                            collect (designator-name (second pair)))))))

(defun package-system (package)
  "The system that a package-inferred system expects PACKAGE to come from."
  (cond ((member package '("COMMON-LISP" "CL" "COMMON-LISP-USER" "CL-USER" "KEYWORD")
                 :test #'string=)
         nil)
        ((gethash package *package-systems*))
        ((uiop:string-prefix-p "SB-" package) "sbcl")
        (t (string-downcase package))))

(defun inferred-system (name asd-file options)
  "The system that the file for NAME, like \"project/part\", makes up."
  (let ((file (probe-file (uiop:subpathname (asd-directory asd-file options)
                                            (subseq name (1+ (position #\/ name)))
                                            :type "lisp"))))
    (when file
      (let ((form (find-if (lambda (form)
                             (or (operator-p form "DEFPACKAGE")
                                 (operator-p form "DEFINE-PACKAGE")))
                           (mapcar #'cst-form (read-forms (file-text file))))))
        (make-system :name name :asd asd-file :files (list file)
                     :dependencies (remove-duplicates
                                    (remove nil (mapcar #'package-system
                                                        (remove nil (packages-used-by form))))
                                    :test #'string= :from-end t))))))

;;; All together

(defun find-system-in (asd-file name)
  (let* ((asd (asd-at asd-file))
         (*source-features* (append (asd-features asd) *source-features*))
         (system (system-from asd asd-file name)))
    (when system (setf (system-features system) (asd-features asd)))
    system))

(defun system-from (asd asd-file name)
  (multiple-value-bind (options known) (gethash name (asd-forms asd))
    (cond
      (known
       (make-system :name name :asd asd-file
                    :files (remove-duplicates (lisp-files-in asd-file options)
                                              :test #'equal :from-end t)
                    :dependencies (needed-systems options)))
      ;; The class of a package-inferred system can have any name, so don't look at
      ;; that. When there is a file, that is what is meant.
      ((find #\/ name)
       (inferred-system name asd-file (gethash (primary-name name) (asd-forms asd))))
      ;; A macro of the project's own defines the system.
      ((equal name (pathname-name asd-file))
       (make-system :name name :asd asd-file
                    :files (lisp-files-below (uiop:pathname-directory-pathname asd-file)))))))

(defun find-system (name)
  "The SYSTEM called NAME, or NIL when there is none that can be read."
  (let ((file (find-asd-file name)))
    (and file (ignore-errors (find-system-in file name)))))

(defun split-dependencies (system)
  "The files of SYSTEM and the other systems it needs.
Systems that share its primary name, as in package-inferred projects, are part
of the project and not dependencies. When one of those is made by a macro, there is
no telling what is in it, so take every file there is."
  (let ((primary (primary-name (system-name system)))
        (seen (list (system-name system)))
        (files (system-files system))
        (outside '()))
    (labels ((visit (names)
               (dolist (name names)
                 (unless (member name seen :test #'string=)
                   (push name seen)
                   (let ((inside (and (string= primary (primary-name name))
                                      (find-system name))))
                     (cond (inside
                            (visit (system-dependencies inside))
                            (setf files (append files (system-files inside))))
                           ((string= primary (primary-name name))
                            (setf files (append files
                                                (lisp-files-below (uiop:pathname-directory-pathname
                                                                   (system-asd system))))))
                           (t (push name outside))))))))
      (visit (system-dependencies system)))
    (values (remove-duplicates files :test #'equal :from-end t)
            (nreverse outside))))
