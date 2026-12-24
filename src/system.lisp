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
  (dependencies '())
  (doubts '())   ; why this may differ from what ASDF would say, as strings
  (facts nil))   ; the FACTS that this comes from, or NIL if it was read as data

(defstruct asd
  "What an .asd file says."
  date
  (forms (make-hash-table :test 'equal))  ; system name -> options of its DEFSYSTEM
  (names '())                             ; in order
  (features '())                          ; that it pushes on *FEATURES*
  (doubts '()))

(defvar *asds* (make-hash-table :test 'equal :synchronized t)
  "File name -> ASD.")
(defvar *opened-asds* (make-hash-table :test 'equal :synchronized t)
  "System name -> file, for .asd files that were opened by path.")
(defvar *other-asds* (make-hash-table :test 'equal :synchronized t)
  "System name -> file, for systems in an .asd file that is named after another one.")
(defvar *known-asds* (make-hash-table :test 'equal :synchronized t)
  "System name -> file, for what SCAN-PROJECTS has found.")
(defvar *package-systems* (make-hash-table :test 'equal :synchronized t)
  "Package name -> system name, from REGISTER-SYSTEM-PACKAGES forms.")

;;; Finding the file

(defun primary-name (name)
  (subseq name 0 (position #\/ name)))

(defun find-asd-file (name)
  "The .asd file for the system NAME, without loading it, or NIL."
  (or (find-primary-asd-file (primary-name name))
      ;; ASDF, too, knows these only when it has seen the file.
      (existing-file (gethash name *other-asds*))
      ;; Quicklisp doesn't notice a file that was added inside a local project.
      (existing-file (gethash (primary-name name) *known-asds*))))

(defun existing-file (file)
  "FILE, unless it is NIL or not there any more."
  (and file (probe-file file)))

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

;;; When in doubt
;;;
;;; A form can only be ignored without a doubt if evaluating it could not change what
;;; the systems consist of.

(defvar *doubts* '() "Reasons found so far why the reading of an .asd file may be wrong.")

(defun doubt (control &rest arguments)
  (pushnew (apply #'format nil control arguments) *doubts* :test #'string=)
  nil)

(defparameter *harmless-forms*
  '("IN-PACKAGE" "DEFPACKAGE" "DEFINE-PACKAGE" "DECLAIM" "DEFUN" "DEFVAR" "DEFPARAMETER"
    "DEFCONSTANT" "DEFCLASS" "DEFGENERIC" "DEFSTRUCT" "DEFTYPE" "DEFINE-CONDITION"))

(defparameter *harmless-methods*
  '("PERFORM" "OPERATION-DONE-P" "EXPLAIN" "OUTPUT-FILES" "PRINT-OBJECT"))

(defparameter *settled-features*
  '("ALLEGRO" "LISPWORKS" "CCL" "CLOZURE" "OPENMCL" "MCL" "DIGITOOL" "CMU" "CMUCL" "SCL" "ECL"
    "CLISP" "ABCL" "ARMEDBEAR" "CLASP" "MKCL" "GCL" "GENERA" "CORMANLISP" "CORMAN" "LUCID"
    "XCL" "MEZZANO" "JSCL" "EXCL" "KCL" "AKCL" "IBCL" "POPLOG" "DOTCL" "CL-AMIGA"
    "LISPWORKS4" "LISPWORKS5" "LISPWORKS6" "CCL-5.1" "OPENMCL-NATIVE-THREADS" "WIN64"
    "WIN32" "WINDOWS" "MSWINDOWS" "OS-WINDOWS" "DARWIN" "MACOSX" "OS-MACOSX" "MACOS" "BSD"
    "FREEBSD" "OPENBSD" "NETBSD" "SUNOS" "SOLARIS" "ANDROID" "HAIKU" "LINUX" "UNIX" "OS-UNIX"
    "SBCL" "X86" "X86-64" "ARM" "ARM64" "PPC" "PPC64" "64-BIT" "32-BIT" "BIG-ENDIAN"
    "LITTLE-ENDIAN" "ANSI-CL" "COMMON-LISP" "IEEE-FLOATING-POINT" "ASDF" "ASDF2" "ASDF3"
    "NOT-A-KEYWORD" "ASDF3.1" "ASDF3.2" "ASDF3.3" "ASDF-UNICODE" "NIL" "T" "SB-THREAD" "SB-UNICODE"
    "PACKAGE-LOCAL-NICKNAMES" "GENCGC" "SB-PACKAGE-LOCKS")
  "Features that are the same in every SBCL on this machine. Libraries may add others.")

(defun doubt-features (table)
  (loop for name being the hash-keys of table
        unless (member name *settled-features* :test #'string=)
          do (doubt "it depends on the feature ~(~A~)" name)))

(defun computed-p (form)
  "True if FORM holds a #.(...) or a backquote anywhere."
  (loop for rest = form then (cdr rest)
        while (consp rest)
        thereis (or (member (car rest) '(:read-time-value eclector.reader:quasiquote))
                    (computed-p (car rest)))))

(defun doubt-options (name options)
  "Look for what is computed in a DEFSYSTEM form, or done by other code."
  (loop for key in '(:components :depends-on :defsystem-depends-on :pathname :class
                     :default-component-class)
        when (computed-p (option options key))
          do (doubt "~A computes its ~(~A~)" name (substitute #\Space #\- (symbol-name key))))
  (unless (typep (option options :pathname) '(or null string pathname))
    (doubt "~A computes its pathname" name))
  (when (option options :defsystem-depends-on)
    (doubt "~A loads an extension of ASDF" name))
  (let ((class (option options :class)))
    (unless (or (null class)
                (member (designator-name class) '("SYSTEM" "PACKAGE-INFERRED-SYSTEM")
                        :test #'equal))
      (doubt "~A has a class of its own" name))))

(defun doubt-form (form)
  "Note a toplevel form that could do anything."
  (cond ((atom form))
        ((some (lambda (name) (operator-p form name)) *harmless-forms*)
         (when (computed-p form) (doubt "it runs code while it is read")))
        ((and (operator-p form "DEFMETHOD")
              (member (designator-name (second form)) *harmless-methods* :test #'equal)))
        (t (doubt "it runs (~(~A~) ...)" (or (designator-name (first form)) "...")))))

(defun read-asd (file)
  (let ((asd (make-asd :date (file-write-date file)))
        (*source-features* *source-features*)
        (*asked-features* (make-hash-table :test 'equal))
        (*doubts* '()))
    (labels ((visit (form)
               (cond ((or (operator-p form "DEFSYSTEM") (operator-p form "DEFSYSTEM*"))
                      (let ((name (data-name (second form))))
                        (cond (name
                               (unless (gethash name (asd-forms asd)) (push name (asd-names asd)))
                               (doubt-options name (cddr form))
                               (setf (gethash name (asd-forms asd)) (cddr form)))
                              (t (doubt "it computes the name of a system")))))
                     ((operator-p form "REGISTER-SYSTEM-PACKAGES")
                      (handler-case (note-registered-packages form)
                        (error () (doubt-form form))))
                     ((pushed-feature form)
                      (push (pushed-feature form) (asd-features asd))
                      (push (pushed-feature form) *source-features*))
                     ((or (operator-p form "PROGN") (operator-p form "EVAL-WHEN"))
                      (mapc #'visit (if (operator-p form "PROGN") (rest form) (cddr form))))
                     (t (doubt-form form)))))
      ;; What a form adds to the features counts for the forms after it.
      (let ((skipped (nth-value 1 (read-forms (file-text file)
                                              (lambda (cst) (visit (cst-form cst)))))))
        (when (plusp skipped) (doubt "parts of it are not readable"))))
    (doubt-features *asked-features*)
    (setf (asd-names asd) (nreverse (asd-names asd))
          (asd-doubts asd) *doubts*)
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

(defun component-feature (expression)
  "The feature EXPRESSION of a component or dependency, with symbols instead of REFs.
Unlike after #+, a name without a colon is no feature here."
  (typecase expression
    (ref (or (find (ref-name expression) '(:and :or :not) :test #'string=)
             :not-a-keyword))
    (cons (cons (component-feature (car expression)) (component-feature (cdr expression))))
    (t expression)))

(defun feature-holds-p (expression)
  (or (null expression)
      (handler-case (let ((*features* (append *source-features* *features*))
                          (expression (component-feature expression)))
                      (note-features expression)
                      (uiop:featurep expression))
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
                       (if file
                           (list file)
                           (doubt "there is no file ~A.~A" place file-type))))))))))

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

(defparameter *contribs*
  '("SB-POSIX" "SB-BSD-SOCKETS" "SB-INTROSPECT" "SB-CLTL2" "SB-SPROF" "SB-ROTATE-BYTE"
    "SB-MD5" "SB-CONCURRENCY" "SB-COVER" "SB-GMP" "SB-MPFR" "SB-SIMD" "SB-ACLREPL" "SB-RT"
    "SB-EXECUTABLE" "SB-CAPSTONE" "SB-GRAPH" "SB-QUEUE" "SB-MANUAL" "SB-SIMPLE-STREAMS")
  "Packages that come with SBCL but are systems to load.")

(defun package-system (package)
  "The system that a package-inferred system expects PACKAGE to come from."
  (cond ((member package '("COMMON-LISP" "CL" "COMMON-LISP-USER" "CL-USER" "KEYWORD")
                 :test #'string=)
         nil)
        ((gethash package *package-systems*))
        ((member package *contribs* :test #'string=) (string-downcase package))
        ;; These are always there, so ASDF leaves them out.
        ((ppcre:scan "^(SB-|UIOP$|UIOP/|ASDF/|SEQUENCE$)" package) nil)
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
         (*asked-features* (make-hash-table :test 'equal))
         (*doubts* '())
         (system (system-from asd asd-file name)))
    (when system
      (doubt-features *asked-features*)
      (setf (system-features system) (asd-features asd)
            (system-doubts system) (union (asd-doubts asd) *doubts* :test #'string=)))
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
       (doubt "a macro defines ~A" name)
       (make-system :name name :asd asd-file
                    :files (lisp-files-below (uiop:pathname-directory-pathname asd-file)))))))

;;; Facts: what ASDF in another Lisp says, which is exact. They count until the .asd
;;; file changes.

(defstruct facts
  asd date files dependencies
  features   ; all the features of that Lisp, as keywords
  place)     ; which Lisp, for people

(defvar *facts* (make-hash-table :test 'equal :synchronized t)
  "System name -> FACTS.")

(defun strings-p (list)
  (and (listp list) (null (cdr (last list))) (every #'stringp list)))

(defun note-facts (answer place)
  "Remember ANSWER, from FACTS in asdf-facts.lisp in the Lisp at PLACE. Its contents
come from a program that may do anything, so take nothing for granted."
  (let ((features (ignore-errors (getf answer :features)))
        (systems (ignore-errors (getf answer :systems))))
    (when (and (strings-p features) (listp systems))
      (dolist (system systems)
        (ignore-errors
         (destructuring-bind (&key name asd files dependencies) system
           (when (and (stringp name) (stringp asd) (strings-p files) (strings-p dependencies))
             (let ((asd (probe-file (uiop:parse-native-namestring asd))))
               (when asd
                 (setf (gethash name *facts*)
                       (make-facts
                        :asd asd :date (file-write-date asd)
                        :files (remove nil (mapcar (lambda (file)
                                                     (probe-file (uiop:parse-native-namestring file)))
                                                   files))
                        :dependencies dependencies
                        :features (mapcar (lambda (name) (intern name :keyword)) features)
                        :place place)))))))))))

(defun facts-about (name asd-file)
  "The FACTS for the system NAME, if they are about ASD-FILE as it is now."
  (let ((facts (gethash name *facts*)))
    (and facts
         (equal (facts-asd facts) asd-file)
         (eql (facts-date facts) (file-write-date asd-file))
         facts)))

(defvar *estimate* nil "True to leave the facts aside.")

(defun find-system (name)
  "The SYSTEM called NAME, or NIL when there is none that can be read."
  (let* ((file (find-asd-file name))
         (facts (and file (not *estimate*) (facts-about name file))))
    (cond (facts (make-system :name name :asd file :facts facts
                              :files (facts-files facts)
                              :dependencies (facts-dependencies facts)))
          (file (ignore-errors (find-system-in file name))))))

(defun split-dependencies (system)
  "The files of SYSTEM and the other systems it needs.
Systems that share its primary name, as in package-inferred projects, are part
of the project and not dependencies. When one of those is made by a macro, there is
no telling what is in it, so take every file there is. The third value has the doubts."
  (let ((primary (primary-name (system-name system)))
        (seen (list (system-name system)))
        (files (system-files system))
        (doubts (system-doubts system))
        (outside '()))
    (labels ((visit (names)
               (dolist (name names)
                 (unless (member name seen :test #'string=)
                   (push name seen)
                   (let ((inside (and (string= primary (primary-name name))
                                      (find-system name))))
                     (cond (inside
                            (visit (system-dependencies inside))
                            (setf files (append files (system-files inside))
                                  doubts (union doubts (system-doubts inside) :test #'string=)))
                           ((string= primary (primary-name name))
                            (push (format nil "~A is not in it" name) doubts)
                            (setf files (append files
                                                (lisp-files-below (uiop:pathname-directory-pathname
                                                                   (system-asd system))))))
                           (t (push name outside))))))))
      (visit (system-dependencies system)))
    (values (remove-duplicates files :test #'equal :from-end t)
            (nreverse outside)
            doubts)))
