(in-package :ast-graph)

;;; What a project contains and where its code reaches into other projects.
;;;
;;; A project is an ASDF system, a directory of Lisp files, or a single file.
;;; A dependency is another ASDF system. Working out which system a symbol
;;; belongs to only needs the package definitions of the dependencies, so only
;;; those are read until a dependency is opened.

(defstruct (package-info (:conc-name pkg-))
  name system file (start 0)
  (nicknames '()) (local-nicknames '())
  (uses '()) (reexports '()) (shadows '())
  (imports (make-hash-table :test 'equal))   ; symbol name -> package name
  (exports (make-hash-table :test 'equal)))

(defstruct definition
  name        ; upcased symbol name, or NIL for a toplevel form without one
  label       ; what the viewer shows
  kind        ; :function :macro :generic :method :class :variable :other :form
  package     ; name of the package it is in
  file start line column
  cst
  (local-uses '())       ; definitions in this project
  (dependency-uses '())) ; names of other systems

(defstruct dependency
  name
  status  ; :openable, :missing (not installed) or :builtin (no source to show)
  (users '()))

(defstruct project
  name
  designator  ; pass this to LOAD-PROJECT to read it again
  files
  packages    ; PACKAGE-INFOs with at least one definition or a package form
  definitions
  dependencies
  (skipped 0) ; toplevel forms the reader could not make sense of
  live-p      ; true for SBCL itself, whose packages are those of this Lisp
  declared    ; names of the systems that its own system says it needs
  asked       ; features that its source asks for: list of (NAME . T or NIL)
  (doubts '()) ; why ASDF might see it differently, as strings
  checked     ; the Lisp whose ASDF says that this is right, for people, or NIL
  changes)    ; what that Lisp corrected, as text, or NIL

(define-condition project-not-found (error)
  ((designator :initarg :designator :reader project-not-found-designator))
  (:report (lambda (condition stream)
             (format stream "No project, package or file called ~A."
                     (project-not-found-designator condition)))))

;; These structures are deep and circular; keep them readable in the REPL.
(defmethod print-object ((definition definition) stream)
  (print-unreadable-object (definition stream :type t)
    (princ (definition-label definition) stream)))
(defmethod print-object ((project project) stream)
  (print-unreadable-object (project stream :type t)
    (princ (project-name project) stream)))

;;; How far opening a project is

(defparameter *stages*
  '((:read 0.0 0.58 "Reading the source")
    (:index 0.58 0.63 "Looking up dependencies")
    (:link 0.63 0.66 "Finding what uses what")
    (:layout 0.66 1.0 "Arranging the cloud"))
  "The parts of opening a project, with their shares of the time for a large one.")

(defvar *report-progress* nil
  "NIL, or a function to call with the share that is done and the name of the stage.
It may leave with THROW, so call it only where nothing is half done.")

(defun note-progress (stage done total)
  "DONE of TOTAL in STAGE are done."
  (when *report-progress*
    (destructuring-bind (start end name) (rest (assoc stage *stages*))
      (funcall *report-progress*
               (+ start (* (- end start) (if (plusp total) (min 1.0 (/ done total 1.0)) 1.0)))
               name))))

(defun file-size (file)
  (or (ignore-errors (with-open-file (in file :element-type '(unsigned-byte 8))
                       (file-length in)))
      0))

;;; Finding systems

(defun installed-system-names ()
  "Every system name we can find on this machine, for completion."
  (let ((names (and (sbcl-source-directory) (list "sbcl"))))
    (flet ((add (name) (push (string-downcase name) names))
           (ql (package symbol)
             (and (find-package package) (uiop:find-symbol* symbol package nil))))
      (ignore-errors
       (asdf:ensure-source-registry)
       (maphash (lambda (name path) (declare (ignore path)) (add name))
                (symbol-value (uiop:find-symbol* :*source-registry* :asdf/source-registry))))
      (ignore-errors
       (when (ql :ql :list-local-systems)
         (mapc #'add (funcall (ql :ql :list-local-systems)))))
      (ignore-errors
       (when (ql :ql-dist :all-dists)
         (dolist (dist (funcall (ql :ql-dist :all-dists)))
           (dolist (system (funcall (ql :ql-dist :installed-systems) dist))
             (add (funcall (ql :ql-dist :name) system)))))))
    (sort (remove-duplicates names :test #'string=) #'string<)))

;;; Reading definitions

(defun designator-name (form)
  "The name in a string designator as written in source, or NIL."
  (typecase form
    (ref (ref-name form))
    (string form)
    ((and symbol (not null)) (symbol-name form))
    (character (string form))))

(defun head-name (cst)
  "The name of the operator of CST, if it is a list form that has one."
  (let ((first (first (cst-children cst))))
    (and (consp (cst-form cst))
         first
         (eq (car (cst-form cst)) (cst-form first))
         (ref-p (cst-form first))
         (ref-name (cst-form first)))))

(defun parse-package-form (form system file start)
  "A PACKAGE-INFO for a DEFPACKAGE or UIOP:DEFINE-PACKAGE form."
  (let ((pkg (make-package-info :name (designator-name (second form))
                                :system system :file file :start start)))
    (dolist (option (cddr form) (and (pkg-name pkg) pkg))
      (when (and (consp option) (keywordp (first option)) (listp (cdr option)))
        (let ((names (remove nil (mapcar #'designator-name (rest option)))))
          (case (first option)
            (:nicknames (setf (pkg-nicknames pkg) (append names (pkg-nicknames pkg))))
            ((:use :mix) (setf (pkg-uses pkg) (append (pkg-uses pkg) names)))
            ((:use-reexport :mix-reexport)
             (setf (pkg-uses pkg) (append (pkg-uses pkg) names)
                   (pkg-reexports pkg) (append (pkg-reexports pkg) names)))
            (:reexport (setf (pkg-reexports pkg) (append (pkg-reexports pkg) names)))
            (:shadow (setf (pkg-shadows pkg) (append names (pkg-shadows pkg))))
            (:export (dolist (name names) (setf (gethash name (pkg-exports pkg)) t)))
            ((:import-from :shadowing-import-from)
             (dolist (name (rest names))
               (setf (gethash name (pkg-imports pkg)) (first names))))
            (:local-nicknames
             (dolist (pair (rest option))
               (when (and (consp pair) (consp (cdr pair)))
                 (push (cons (designator-name (first pair)) (designator-name (second pair)))
                       (pkg-local-nicknames pkg)))))))))))

(defparameter *kinds*
  '((:function "DEFUN" "DEFINE-COMPILER-MACRO" "DEFSUBST" "DEFCFUN")
    (:macro "DEFMACRO" "DEFINE-MODIFY-MACRO" "DEFINE-SETF-EXPANDER" "DEFSETF"
     "DEFINE-SYMBOL-MACRO" "DEFMACRO*")
    (:generic "DEFGENERIC" "DEFINE-METHOD-COMBINATION")
    (:method "DEFMETHOD")
    (:class "DEFCLASS" "DEFSTRUCT" "DEFTYPE" "DEFINE-CONDITION")
    (:variable "DEFVAR" "DEFPARAMETER" "DEFCONSTANT" "DEFINE-CONSTANT" "DEFGLOBAL"
     "DEFCONSTANT-EQX" "DEFINE-LOAD-TIME-GLOBAL")))

(defun plain-head (head)
  "HEAD without the ! that SBCL puts before some of its defining macros."
  (string-left-trim "!" head))

(defun kind-of-form (head)
  (let ((head (plain-head head)))
    (or (car (find-if (lambda (entry) (member head (rest entry) :test #'string=)) *kinds*))
        :other)))

(defun defining-head-p (head)
  (let ((head (plain-head head)))
    (and (> (length head) 3) (string= "DEF" head :end2 3))))

(defun defined-name (form)
  "The symbol name being defined, and how to show it."
  (cond ((designator-name form)
         (let ((name (designator-name form)))
           (values name (if (stringp form) name (string-downcase name)))))
        ((and (consp form) (ref-p (first form)) (string= (ref-name (first form)) "SETF")
              (consp (cdr form)) (designator-name (second form)))
         (let ((name (designator-name (second form))))
           (values name (format nil "(setf ~(~A~))" name))))
        ((consp form) (defined-name (first form)))))

(defun method-specializers (form)
  "The specializers of a DEFMETHOD form, as strings."
  (let ((lambda-list (find-if #'listp (cddr form))))
    (loop for parameter in (and (consp lambda-list) lambda-list)
          until (and (ref-p parameter)
                     (plusp (length (ref-name parameter)))
                     (char= #\& (char (ref-name parameter) 0)))
          collect (let ((class (and (consp parameter) (consp (cdr parameter))
                                    (second parameter))))
                    (cond ((designator-name class))
                          ((consp class) ; (eql x)
                           (format nil "=~A" (or (and (consp (cdr class))
                                                      (designator-name (second class)))
                                                 "?")))
                          (t "t"))))))

(defun method-signature (form)
  "The specializers of a DEFMETHOD form, to show after its name."
  (format nil "~{ ~(~A~)~}" (method-specializers form)))

(defun accessor-names (head form)
  "Other function names that a DEFSTRUCT or DEFCLASS form defines."
  (let ((name (defined-name (second form))))
    (cond ((null name) '())
          ((string= head "DEFSTRUCT")
           (let* ((options (and (consp (second form)) (rest (second form))))
                  (conc (find-if (lambda (option)
                                   (and (consp option) (eq (first option) :conc-name)))
                                 options))
                  (prefix (cond ((null conc) (format nil "~A-" name))
                                ((and (consp (cdr conc)) (designator-name (second conc))))
                                (t ""))))
             (append
              (list (format nil "MAKE-~A" name) (format nil "~A-P" name)
                    (format nil "COPY-~A" name))
              (loop for option in options
                    when (and (consp option) (eq (first option) :constructor)
                              (consp (cdr option)) (designator-name (second option)))
                      collect (designator-name (second option)))
              (loop for slot in (cddr form)
                    for slot-name = (designator-name (if (consp slot) (first slot) slot))
                    when (and slot-name (not (stringp slot)))
                      collect (concatenate 'string prefix slot-name)))))
          ((member head '("DEFCLASS" "DEFINE-CONDITION") :test #'string=)
           (loop for slot in (and (listp (fourth form)) (fourth form))
                 when (consp slot)
                   append (loop for (key value) on (rest slot) by #'cddr
                                when (member key '(:accessor :reader :writer))
                                  collect (nth-value 0 (defined-name value))))))))

(defparameter *wrappers*
  '(("PROGN" . 1) ("EVAL-WHEN" . 2) ("LOCALLY" . 1) ("LET" . 2) ("LET*" . 2)
    ("FLET" . 2) ("LABELS" . 2) ("MACROLET" . 2) ("SYMBOL-MACROLET" . 2))
  "Forms whose bodies can hold definitions, and how many subforms come first.")

(defparameter *ignored-forms* '("DECLAIM" "PROCLAIM"))

(defun package-form-p (head)
  (member head '("DEFPACKAGE" "DEFINE-PACKAGE") :test #'equal))

(defun clip (string length)
  (if (> (length string) length)
      (concatenate 'string (subseq string 0 (- length 3)) "...")
      string))

(defstruct scan
  "What reading the files of a project produces."
  (packages '()) (definitions '()) (loads '()) (skipped 0))

(defparameter *test-heads*
  '("TEST" "DEF-TEST" "DEFTEST" "DEFINE-TEST" "DEFINE-TEST-CASE" "TEST-CASE" "SUBTEST")
  "What the usual test libraries define a test with.")

(defun test-label (head form)
  "The label of a test with a name, whose definition doesn't start with DEF, or NIL."
  (and (member head *test-heads* :test #'equal)
       (consp (cdr form))
       (let ((name (nth-value 1 (defined-name (second form)))))
         (and name (format nil "test ~A" name)))))

(defun scan-file (file system scan)
  (scan-text (file-text file) file system scan))

(defun scan-text (text file system scan)
  "Put what is in TEXT, the source in FILE, into SCAN."
  (let* ((current "COMMON-LISP-USER"))
    (labels ((add (cst name label kind)
               (multiple-value-bind (line column) (line-and-column text (cst-start cst))
                 (push (make-definition :name name :label (clip label 60) :kind kind
                                        :package current :file file
                                        :start (cst-start cst) :line line :column column
                                        :cst cst)
                       (scan-definitions scan))))
             (visit (cst)
               (let* ((form (cst-form cst))
                      (head (head-name cst))
                      (wrapper (assoc head *wrappers* :test #'equal)))
                 (cond
                   ((not (consp form)))
                   ((equal head "IN-PACKAGE")
                    (let ((name (or (designator-name (second form)) current)))
                      (setf current (if (string= name "CL-USER") "COMMON-LISP-USER" name))))
                   ((package-form-p head)
                    (let ((pkg (parse-package-form form system file (cst-start cst))))
                      (when pkg (push pkg (scan-packages scan)))))
                   ((equal head "EXPORT")
                    (note-exports form))
                   ((member head *ignored-forms* :test #'equal))
                   (wrapper
                    (let ((before (scan-definitions scan)))
                      (mapc #'visit (nthcdr (cdr wrapper) (cst-children cst)))
                      ;; Don't lose what the bindings use. With definitions inside, only
                      ;; the bindings get a node, and only if there is code in them.
                      (unless (member head '("PROGN" "EVAL-WHEN" "LOCALLY") :test #'equal)
                        (let ((bindings (second (cst-children cst))))
                          (cond ((eq before (scan-definitions scan)) (add-toplevel-form cst head))
                                ((and bindings
                                      (some (lambda (binding)
                                              (some #'cst-children (rest (cst-children binding))))
                                            (cst-children bindings)))
                                 (add-toplevel-form bindings head)))))))
                   ((and head (defining-head-p head) (consp (cdr form)) (defined-name (second form)))
                    (multiple-value-bind (name label) (defined-name (second form))
                      (let ((kind (kind-of-form head)))
                        (add cst name
                             (if (eq kind :method)
                                 (concatenate 'string label (method-signature form))
                                 label)
                             kind))))
                   (t
                    (note-loads form head)
                    (add-toplevel-form cst head)))))
             (add-toplevel-form (cst head)
               (add cst nil (or (test-label head (cst-form cst))
                                (format nil "(~(~A~) ...)" (or head "")))
                    :form))
             (note-exports (form)
               (let ((names (second form)))
                 (when (and (consp names) (eq (first names) 'quote))
                   (setf names (second names)))
                 (let ((pkg (find current (scan-packages scan)
                                  :key #'pkg-name :test #'equal)))
                   (when pkg
                     (dolist (name (if (listp names) names (list names)))
                       (when (designator-name name)
                         (setf (gethash (designator-name name) (pkg-exports pkg)) t)))))))
             (note-loads (form head)
               ;; A loose file says what it needs with ql:quickload and friends.
               (when (member head '("QUICKLOAD" "LOAD-SYSTEM" "LOAD-SYSTEMS" "REQUIRE")
                             :test #'equal)
                 (labels ((collect (argument)
                            (cond ((and (consp argument) (eq (first argument) 'quote))
                                   (collect (second argument)))
                                  ((and (consp argument) (ref-p (first argument))
                                        (string= "LIST" (ref-name (first argument))))
                                   (mapc #'collect (rest argument)))
                                  ((consp argument) (mapc #'collect argument))
                                  ((designator-name argument)
                                   (pushnew (string-downcase (designator-name argument))
                                            (scan-loads scan) :test #'string=)))))
                   (collect (second form))))))
      (multiple-value-bind (forms skipped) (read-forms text)
        (incf (scan-skipped scan) skipped)
        (mapc #'visit forms)))))

;;; Which system defines which package

(defvar *package-index* (make-hash-table :test 'equal :synchronized t)
  "Package names and nicknames -> PACKAGE-INFO, for every system looked at.")
(defvar *indexed-systems* (make-hash-table :test 'equal :synchronized t))

(defun index-package (pkg)
  (dolist (name (cons (pkg-name pkg) (pkg-nicknames pkg)))
    (setf (gethash name *package-index*) pkg)))

(defparameter *package-form-scanner*
  (ppcre:create-scanner "^[ \\t]*\\((?:[\\w./+-]+::?)?(?:defpackage|define-package)\\s"
                        :multi-line-mode t :case-insensitive-mode t))

(defun index-system (name)
  "Note the packages defined by the system NAME and by everything it depends on."
  (unless (gethash name *indexed-systems*)
    (setf (gethash name *indexed-systems*) t)
    (let ((system (find-system name)))
      (when system
        (dolist (file (system-files system))
          (let ((text (ignore-errors (file-text file))))
            (when text
              (ppcre:do-matches (start end *package-form-scanner* text)
                (let* ((cst (ignore-errors
                             (read-toplevel-form text (position #\( text :start start))))
                       (pkg (and cst (consp (cst-form cst))
                                 (parse-package-form (cst-form cst) name file
                                                     (cst-start cst)))))
                  (when (and pkg (not (gethash (pkg-name pkg) *package-index*)))
                    (index-package pkg)))))))
        (mapc #'index-system (system-dependencies system))))))

(defun live-package-system (name)
  "The system to blame for a package that only exists in the running Lisp."
  (cond ((uiop:string-prefix-p "SB-" name) "sbcl")
        ((uiop:string-prefix-p "UIOP" name) "uiop")
        ((uiop:string-prefix-p "ASDF" name) "asdf")
        ((uiop:string-prefix-p "QL" name) "quicklisp")))

;;; The source of SBCL, which has no system. SBCL keeps where it is in the
;;; translations of the logical host SYS. Those are always there, but point to the
;;; machine that SBCL was built on until someone sets them, so look for the files.
;;; If they aren't there, look around the places that the running SBCL names.

(defun sbcl-source-pattern ()
  "Where SYS says that the source is, as a string, or NIL when it says nothing."
  (let ((translation (ignore-errors
                      (translate-logical-pathname "SYS:SRC;CODE;LIST.LISP"))))
    (and translation
         (uiop:native-namestring (three-up translation)))))

(defun three-up (file)
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname file))))

(defun sbcl-places ()
  "Directories around which the source may be: those that the running SBCL and its
library are in, all above them, and the home directory."
  (let ((places '()))
    (dolist (file (list sb-ext:*runtime-pathname* (sb-int:sbcl-homedir-pathname)))
      (let ((directory (and file (ignore-errors
                                  (uiop:pathname-directory-pathname (truename file))))))
        (loop while directory
              do (pushnew directory places :test #'equal)
                 (let ((parent (uiop:pathname-parent-directory-pathname directory)))
                   (setf directory (and (not (equal parent directory)) parent))))))
    (nreverse (adjoin (user-homedir-pathname) places :test #'equal))))

(defun source-of-this-sbcl-p (directory)
  "Whether DIRECTORY has the source of SBCL, and not that of another version if it says."
  (flet ((file (name) (ignore-errors (probe-file (merge-pathnames name directory)))))
    (and (file "src/code/list.lisp")
         (let ((version (file "version.lisp-expr")))
           (or (null version)
               (let ((text (uiop:read-file-string version))
                     (this (lisp-implementation-version)))
                 (loop for number in (list this (version-number this))
                       thereis (search (format nil "\"~A\"" number) text))))))))

(defun version-number (version)
  "VERSION without what a distribution has added, as in 2.2.9.debian."
  (string-right-trim "." (subseq version 0 (position-if-not (lambda (char)
                                                              (or (digit-char-p char)
                                                                  (char= char #\.)))
                                                            version))))

(defun look-for-sbcl-source (places)
  "The source of the running SBCL in or near one of PLACES, or NIL."
  (let ((names (list "" (format nil "sbcl-~A/" (version-number (lisp-implementation-version)))
                     "sbcl/" "sbcl-source/")))
    (dolist (place places)
      (dolist (between '("" "src/" "share/"))
        (dolist (name names)
          (let ((directory (merge-pathnames (concatenate 'string between name) place)))
            (when (source-of-this-sbcl-p directory)
              (return-from look-for-sbcl-source (truename directory)))))))))

(defvar *found-sbcl-source* :unknown
  "What LOOK-FOR-SBCL-SOURCE has found, because this is asked for every cube.")

(defun sbcl-source-directory ()
  "The top directory of the SBCL source, or NIL if it isn't there."
  (let ((file (ignore-errors (probe-file "SYS:SRC;CODE;LIST.LISP"))))
    (cond (file (three-up file))
          ((eq *found-sbcl-source* :unknown)
           (setf *found-sbcl-source* (look-for-sbcl-source (sbcl-places))))
          (t *found-sbcl-source*))))

(defun sbcl-source-advice ()
  (format nil "~:[SYS has no translations~;~:*No SBCL source in ~A~]. ~
               Put (sb-ext:set-sbcl-source-location DIRECTORY) in ~A"
          (let ((pattern (sbcl-source-pattern)))
            (and pattern (clip pattern 60)))
          ;; There is none when SBCL was started without an init file.
          (let ((init-file (and sb-ext:*userinit-pathname-function*
                                (funcall sb-ext:*userinit-pathname-function*))))
            (if init-file (uiop:native-namestring init-file) "your SBCL init file"))))

(defun sbcl-features ()
  "Features that SBCL was built with but keeps out of *FEATURES*."
  (let ((symbol (uiop:find-symbol* "+INTERNAL-FEATURES+" "SB-IMPL" nil)))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defparameter *sbcl-architectures*
  '("x86-64" "x86" "arm64" "arm" "ppc64" "ppc" "riscv" "loongarch64" "mips" "sparc"))

(defun sbcl-architecture ()
  (find-if (lambda (name) (member name *features* :test #'string-equal))
           *sbcl-architectures*))

(defun sbcl-build-order (file)
  "The source files, without directory and type, that FILE says SBCL is made of."
  (let ((stems '()))
    (labels ((walk (form)
               (cond ((and (stringp form) (uiop:string-prefix-p "src/" form))
                      (pushnew (ppcre:regex-replace-all "{arch}" form (sbcl-architecture))
                               stems :test #'string=))
                     ((not (consp form)))
                     ;; Those are only for the Lisp that builds SBCL.
                     ((and (stringp (car form)) (listp (cdr form))
                           (member :not-target (cdr form))))
                     (t (loop for rest = form then (cdr rest)
                              while (consp rest) do (walk (car rest)))))))
      (mapc (lambda (cst) (walk (cst-form cst))) (read-forms (file-text file))))
    (nreverse stems)))

(defun sbcl-files (directory)
  "The files of SBCL for this kind of machine, in the order they are compiled."
  (let ((order (find-if #'probe-file
                        (list (merge-pathnames "src/cold/build-order.lisp-expr" directory)
                              (merge-pathnames "build-order.lisp-expr" directory)))))
    (or (and order
             (loop for stem in (sbcl-build-order order)
                   for file = (probe-file (merge-pathnames (concatenate 'string stem ".lisp")
                                                           directory))
                   when file collect file))
        ;; Without the list, leave out only what is for other machines.
        (let ((others (remove (sbcl-architecture) *sbcl-architectures* :test #'equal)))
          (remove-if (lambda (file)
                       (intersection others (rest (pathname-directory file)) :test #'equal))
                     (lisp-files-below (merge-pathnames "src/" directory)))))))

(defun load-sbcl-project ()
  (let ((directory (or (sbcl-source-directory) (error "~A" (sbcl-source-advice))))
        (*source-features* (sbcl-features)))
    (build-project "sbcl" "sbcl" (sbcl-files directory) '() :live-p t)))

;;; Resolving symbols

(defstruct resolver
  (packages (make-hash-table :test 'equal))    ; this project's packages
  (definitions (make-hash-table :test 'equal)) ; (package . name) -> definition
  live-p                                       ; see LIVE-HOME
  (cache (make-hash-table :test 'equal)))

(defun find-pkg (resolver name)
  (or (gethash name (resolver-packages resolver))
      (gethash name *package-index*)))

(defun standard-symbol-p (name)
  (eq :external (nth-value 1 (find-symbol name :common-lisp))))

(defun common-lisp-name-p (name)
  (member name '("COMMON-LISP" "CL") :test #'string=))

(defun exports-p (resolver pkg name &optional seen)
  (or (gethash name (pkg-exports pkg))
      (and (not (member pkg seen))
           (some (lambda (other)
                   (let ((other (find-pkg resolver other)))
                     (and other (exports-p resolver other name (cons pkg seen)))))
                 (pkg-reexports pkg)))))

(defun symbol-home (resolver pkg name &optional seen)
  "The package NAME comes from when read in PKG: a PACKAGE-INFO, the name of a
package we have no source for, or NIL for standard Common Lisp symbols."
  (if (member pkg seen)
      pkg
      (let ((seen (cons pkg seen))
            (import (gethash name (pkg-imports pkg))))
        (flet ((from (other-name)
                 (let ((other (find-pkg resolver other-name)))
                   (cond (other (symbol-home resolver other name seen))
                         ((common-lisp-name-p other-name) nil)
                         (t other-name)))))
          (cond
            (import (from import))
            ((or (gethash (cons (pkg-name pkg) name) (resolver-definitions resolver))
                 (member name (pkg-shadows pkg) :test #'string=))
             pkg)
            ((standard-symbol-p name) nil)
            (t
             (dolist (used (append (pkg-uses pkg) (pkg-reexports pkg)) pkg)
               (let ((other (find-pkg resolver used)))
                 (cond ((and other (exports-p resolver other name))
                        (return (from used)))
                       ((and (null other) (not (common-lisp-name-p used))
                             (live-package-system used) (find-package used)
                             (eq :external (nth-value 1 (find-symbol name used))))
                        (return used)))))))))))

(defun live-home (package name)
  "The home package, in this Lisp, of the symbol NAME as read in PACKAGE.
SBCL's own packages are too entangled to work out from its source, but they are all here."
  (let* ((found (find-package (if (string= package "SB-XC") "COMMON-LISP" package)))
         (home (and found (symbol-package (find-symbol name found)))))
    (if home (package-name home) package)))

(defun resolve-live (resolver ref package-name)
  "What RESOLVE does, for the source of SBCL."
  (unless (eq :uninterned (ref-package ref))
    (let ((home (live-home (or (ref-package ref) package-name) (ref-name ref))))
      ;; As in other projects, CAR and LET are not worth a line each time.
      (unless (string= home "COMMON-LISP")
        (values (gethash (cons home (ref-name ref)) (resolver-definitions resolver)))))))

(defun symbol-place (resolver ref package-name)
  "The home of the symbol that REF is in the package PACKAGE-NAME, as from SYMBOL-HOME."
  (let* ((name (ref-name ref))
         (here (find-pkg resolver package-name))
         (prefix (ref-package ref))
         (written (and (stringp prefix)
                       (or (and here (cdr (assoc prefix (pkg-local-nicknames here)
                                                 :test #'string=)))
                           prefix))))
    (cond ((eq prefix :uninterned) nil)
          (written
           (let ((pkg (find-pkg resolver written)))
             (cond (pkg (symbol-home resolver pkg name))
                   ((common-lisp-name-p written) nil)
                   (t written))))
          (here (symbol-home resolver here name)))))

(defun resolve-from-source (resolver ref package-name)
  (let ((home (symbol-place resolver ref package-name)))
    (typecase home
      (string (live-package-system home))
      (package-info
       (if (eq home (gethash (pkg-name home) (resolver-packages resolver)))
           (gethash (cons (pkg-name home) (ref-name ref)) (resolver-definitions resolver))
           (pkg-system home))))))

(defun resolve (resolver ref package-name)
  "What REF means in the package PACKAGE-NAME.
Returns a DEFINITION of this project, the name of another system, or NIL."
  (let* ((key (list package-name (ref-package ref) (ref-name ref)))
         (cached (gethash key (resolver-cache resolver) :none)))
    (if (not (eq cached :none))
        cached
        (setf (gethash key (resolver-cache resolver))
              (if (resolver-live-p resolver)
                  (resolve-live resolver ref package-name)
                  (resolve-from-source resolver ref package-name))))))

(defun make-project-resolver (packages definitions &optional live-p)
  (let ((resolver (make-resolver :live-p live-p)))
    (dolist (pkg packages)
      (dolist (name (cons (pkg-name pkg) (pkg-nicknames pkg)))
        (setf (gethash name (resolver-packages resolver)) pkg)))
    (flet ((note (definition name &optional replace)
             (let* ((pkg (find-pkg resolver (definition-package definition)))
                    (home (if pkg (pkg-name pkg) (definition-package definition)))
                    (key (cons (if live-p (live-home home name) home) name)))
               (when (or replace (not (gethash key (resolver-definitions resolver))))
                 (setf (gethash key (resolver-definitions resolver)) definition)))))
      ;; Names go to real definitions first, so a method never hides its
      ;; generic function and an accessor never hides a function.
      (dolist (definition definitions)
        (when (and (definition-name definition)
                   (not (member (definition-kind definition) '(:method :other))))
          (note definition (definition-name definition))))
      (dolist (definition definitions)
        (when (definition-name definition)
          (note definition (definition-name definition))
          (when (eq :class (definition-kind definition))
            (dolist (name (accessor-names (head-name (definition-cst definition))
                                          (cst-form (definition-cst definition))))
              (when name (note definition name)))))))
    resolver))

(defun system-status (name)
  (let ((system (find-system name)))
    (cond ((and (string= name "sbcl") (sbcl-source-directory)) :openable)
          ((and system (split-dependencies system)) :openable)
          ;; A system that only pulls in others is still worth opening.
          ((and system (system-dependencies system)) :openable)
          ((or system (member name '("sbcl" "quicklisp" "asdf" "uiop") :test #'string=)
               (uiop:string-prefix-p "sb-" name))
           :builtin)
          (t :missing))))

;;; Local names. A parameter called LIST or START is not a use of the function START.

(defparameter *binding-forms*
  '((:pairs "LET" "LET*" "PROG" "PROG*" "DO" "DO*" "SYMBOL-MACROLET" "WITH-SLOTS"
     "WITH-ACCESSORS" "WHEN-LET" "WHEN-LET*" "IF-LET")
    (:first "DOLIST" "DOTIMES" "DO-SYMBOLS" "DO-EXTERNAL-SYMBOLS" "WITH-OPEN-FILE"
     "WITH-OUTPUT-TO-STRING" "WITH-INPUT-FROM-STRING" "WITH-OPEN-STREAM")
    (:lambda-list "LAMBDA" "MULTIPLE-VALUE-BIND" "DESTRUCTURING-BIND")
    (:functions "FLET" "LABELS" "MACROLET"))
  "Forms whose second element binds names, by what it looks like.")

(defun local-names (cst)
  "A function that tells whether a symbol of a name in CST can be a use of something
outside, and is not only a local variable or function. It takes standard binding forms
into account, and doesn't know those of other macros."
  (let ((bound (make-hash-table :test 'equal))     ; name -> T, or :FUNCTION
        (called (make-hash-table :test 'equal)))   ; names of functions, classes or quoted
    (labels ((name-of (cst) (and (ref-p (cst-form cst)) (ref-name (cst-form cst))))
             (unquote-p (cst)
               ;; Code for the macro itself, in a backquoted form
               (and (consp (cst-form cst))
                    (member (first (cst-form cst))
                            '(eclector.reader:unquote eclector.reader:unquote-splicing))))
             (bind (cst)
               (let ((name (name-of cst)))
                 (cond ((unquote-p cst) (walk cst))
                       ((null name) (mapc #'bind (cst-children cst)))
                       ((uiop:string-prefix-p "&" name))
                       ((not (gethash name bound)) (setf (gethash name bound) t)))))
             (call (cst) (when (name-of cst) (setf (gethash (name-of cst) called) t)))
             (walk-all (csts) (mapc #'walk csts))
             (pairs (csts)
               (dolist (cst csts)
                 (cond ((unquote-p cst) (walk cst))
                       ((cst-children cst)
                        (bind (first (cst-children cst)))
                        (when (second (cst-children cst)) (call (second (cst-children cst))))
                        (walk-all (rest (cst-children cst))))
                       (t (bind cst)))))
             (lambda-list (cst)
               ;; (PARAMETER CLASS), (PARAMETER DEFAULT SUPPLIED-P) or a name
               (dolist (parameter (cst-children cst))
                 (let ((parts (cst-children parameter)))
                   (cond ((or (null parts) (unquote-p parameter)) (bind parameter))
                         (t (bind (first parts))
                            (when (second parts) (call (second parts)) (walk (second parts)))
                            (mapc #'bind (cddr parts)))))))
             (walk (cst)
               (let* ((form (cst-form cst)) (children (cst-children cst))
                      (head (head-name cst)) (second (second children))
                      (kind (and head
                                 (car (find-if (lambda (entry)
                                                 (member head (rest entry) :test #'string=))
                                               *binding-forms*)))))
                 (cond
                   ((or (atom form) (null children)))
                   ((member (car form) '(quote function))
                    (map-refs (lambda (ref) (setf (gethash (ref-name ref) called) t)) cst)
                    (walk-all children))
                   ((null head) (walk-all children))
                   (t
                    (call (first children))
                    (case (if (and second (unquote-p second)) :unknown kind)
                      (:pairs (pairs (and second (cst-children second)))
                       (walk-all (cddr children)))
                      (:first
                       (when (and second (cst-children second))
                         (bind (first (cst-children second)))
                         (walk-all (rest (cst-children second))))
                       (walk-all (cddr children)))
                      (:lambda-list (when second (lambda-list second))
                       (walk-all (cddr children)))
                      (:functions
                       (dolist (one (and second (cst-children second)))
                         (when (cst-children one)
                           (let ((name (name-of (first (cst-children one)))))
                             (when name (setf (gethash name bound) :function)))
                           (when (second (cst-children one))
                             (lambda-list (second (cst-children one))))
                           (walk-all (cddr (cst-children one)))))
                       (walk-all (cddr children)))
                      (t
                       (cond
                         ((string= head "LOOP")
                          (loop for (word next) on (rest children)
                                when (and next (member (name-of word) '("FOR" "AS" "WITH" "INTO")
                                                       :test #'equal))
                                  do (bind next)
                                else do (walk word)))
                         ((and (defining-head-p head)
                               (member (kind-of-form head) '(:function :macro :method :generic)))
                          (let ((parameters (find-if (lambda (child) (listp (cst-form child)))
                                                     (cddr children))))
                            (when parameters (lambda-list parameters))
                            (walk-all (remove parameters (cddr children)))))
                         (t (walk-all (rest children)))))))))))
      (walk cst))
    (lambda (name)
      (case (gethash name bound)
        ((nil) t)
        (:function nil)
        (t (gethash name called))))))

(defun map-uses (function definition resolver)
  "Call FUNCTION with each REF in DEFINITION that stands for something outside of it, and
with what RESOLVE says about that."
  (let ((outside-p nil)) ; function from LOCAL-NAMES, once it is needed
    (map-refs
     (lambda (ref)
       (let ((target (resolve resolver ref (definition-package definition))))
         (when (and target
                    ;; Only a variable is used by binding it.
                    (or (and (definition-p target)
                             (or (eq :variable (definition-kind target))
                                 (uiop:string-prefix-p "*" (ref-name ref))))
                        (funcall (or outside-p
                                     (setf outside-p (local-names (definition-cst definition))))
                                 (ref-name ref))))
           (funcall function ref target))))
     (definition-cst definition))))

(defun link-project (name packages definitions declared &optional live-p)
  "Fill in what each definition uses. Returns the project's dependencies."
  (let ((resolver (make-project-resolver packages definitions live-p))
        (dependencies (make-hash-table :test 'equal))
        (order '()) (done 0) (total (length definitions)))
    (flet ((dependency (system)
             (or (gethash system dependencies)
                 (progn (push system order)
                        (setf (gethash system dependencies)
                              (make-dependency :name system
                                               :status (system-status system)))))))
      (mapc #'dependency declared)
      (dolist (definition definitions)
        (when (zerop (mod (incf done) 100)) (note-progress :link done total))
        (map-uses
         (lambda (ref target)
           (declare (ignore ref))
           (etypecase target
             (definition
              (unless (eq target definition)
                (pushnew target (definition-local-uses definition))))
             (string
              (unless (or (string= target name)
                          (member target (definition-dependency-uses definition)
                                  :test #'string=))
                (push target (definition-dependency-uses definition))
                (push definition (dependency-users (dependency target)))))))
         definition resolver)))
    (mapcar (lambda (system) (gethash system dependencies)) (nreverse order))))

;;; Loading

(defun build-project (name designator files declared &key live-p)
  (let ((scan (make-scan)) (asked (make-hash-table :test 'equal)))
    (loop with sizes = (mapcar #'file-size files)
          with total = (reduce #'+ sizes)
          for file in files
          for size in sizes
          for done = 0 then (+ done before)
          for before = size
          do (note-progress :read done total)
             (handler-case (let ((*asked-features* asked)) (scan-file file name scan))
               (file-error () (incf (scan-skipped scan)))))
    (let* ((definitions (nreverse (scan-definitions scan)))
           (packages (nreverse (scan-packages scan)))
           (stated declared)
           (declared (or declared (remove name (nreverse (scan-loads scan)) :test #'string=))))
      ;; Definitions in a package that this project doesn't define itself.
      (dolist (used (remove-duplicates (mapcar #'definition-package definitions)
                                       :test #'string=))
        (unless (find-if (lambda (pkg)
                           (member used (cons (pkg-name pkg) (pkg-nicknames pkg))
                                   :test #'string=))
                         packages)
          (let ((definition (find used definitions :key #'definition-package :test #'string=)))
            (push (make-package-info :name used :system name
                                     :file (definition-file definition))
                  packages))))
      (loop with total = (length declared)
            for system in declared
            for done from 0
            do (note-progress :index done total)
               (index-system system))
      ;; What the others see of SBCL comes from its live packages.
      (unless live-p (mapc #'index-package packages))
      (make-project :name name :designator designator :files files
                    :packages packages :definitions definitions
                    :dependencies (link-project name packages definitions declared live-p)
                    :skipped (scan-skipped scan) :live-p live-p :declared stated
                    :asked (loop for name being the hash-keys of asked using (hash-value truth)
                                 collect (cons name truth))))))

(defun call-with-system-features (system function)
  "Call FUNCTION with the features that the source of SYSTEM is read with."
  (let ((facts (system-facts system)))
    (if facts
        (let ((*features* (facts-features facts)) (*source-features* '())) (funcall function))
        (let ((*source-features* (append (system-features system) *source-features*)))
          (funcall function)))))

(defun load-system-project (system)
  (multiple-value-bind (files outside doubts) (split-dependencies system)
    (let* ((name (system-name system))
           (facts (system-facts system))
           (project (call-with-system-features
                     system (lambda () (build-project name name files outside)))))
      (cond (facts (setf (project-checked project) (facts-place facts)
                         (project-changes project) (describe-changes project)))
            (t (setf (project-doubts project) doubts)))
      project)))

;;; Comparing what was made out of an .asd file with what ASDF says

(defun differing-features (system asked)
  "The features in ASKED that are not the same for SYSTEM."
  (call-with-system-features
   system
   (lambda ()
     (let ((features (append *source-features* *features*)))
       (loop for (name . truth) in asked
             unless (eq truth (and (member name features :test #'string=) t))
               collect name)))))

(defun describe-changes (project)
  "What is different in PROJECT, read by the facts, from what it would be without them,
or NIL if nothing is."
  (let ((estimate (let ((*estimate* t)) (find-system (project-designator project)))))
    (multiple-value-bind (files declared)
        (if estimate (let ((*estimate* t)) (split-dependencies estimate)) (values '() '()))
      (flet ((lost (old new) (set-difference old new :test #'equal))
             (names (items)
               (format nil "~{~A~^, ~}~:[~;, ...~]"
                       (mapcar (lambda (item) (if (pathnamep item) (file-namestring item) item))
                               (subseq items 0 (min 3 (length items))))
                       (> (length items) 3))))
        (let* ((now (project-files project)) (needed (project-declared project))
               (added (lost now files)) (gone (lost files now))
               (new (lost needed declared)) (old (lost declared needed))
               (features (and estimate (differing-features estimate (project-asked project))))
               (parts (remove nil
                              (list (and added (format nil "~D file~:P added (~A)"
                                                       (length added) (names added)))
                                    (and gone (format nil "~D file~:P left out (~A)"
                                                      (length gone) (names gone)))
                                    (and new (format nil "needs ~A" (names new)))
                                    (and old (format nil "doesn't need ~A" (names old)))
                                    (and features (format nil "~(~A~) differ~:[~;s~]"
                                                          (names features)
                                                          (null (rest features))))))))
          (and parts (format nil "~{~A~^; ~}" parts)))))))

(defun outdated-by-facts-p (project system)
  "True if PROJECT must be read again to agree with SYSTEM, which comes from facts."
  (multiple-value-bind (files declared) (split-dependencies system)
    (or (set-exclusive-or files (project-files project) :test #'equal)
        (set-exclusive-or declared (project-declared project) :test #'string=)
        (differing-features system (project-asked project)))))

(defun asd-in-directory (directory)
  "The system file that describes DIRECTORY, if there is one."
  (let ((files (directory (merge-pathnames "*.asd" directory)))
        (name (car (last (pathname-directory directory)))))
    (or (find name files :key #'pathname-name :test #'equal)
        (first (sort files #'< :key (lambda (file) (length (pathname-name file))))))))

(defun lisp-files-below (directory)
  (let ((files '()))
    (uiop:collect-sub*directories
     directory
     (constantly t)
     (lambda (path)
       (not (uiop:string-prefix-p "." (car (last (pathname-directory path))))))
     (lambda (path)
       (setf files (append files (directory (merge-pathnames "*.lisp" path))))))
    files))

(defun load-path-project (path)
  (let ((path (or (uiop:directory-exists-p path) path)))
    (cond ((uiop:directory-pathname-p path)
           (let ((asd (asd-in-directory path)))
             (if asd
                 (load-path-project asd)
                 (let ((files (lisp-files-below path)))
                   (unless files (error 'project-not-found :designator path))
                   (build-project (car (last (pathname-directory path)))
                                  (namestring path) files '())))))
          ((equal (pathname-type path) "asd")
           (let ((names (open-asd path)))
             (load-system-project
              (or (find-system (or (find (pathname-name path) names :test #'string=)
                                   (first names)
                                   ""))
                  (error 'project-not-found :designator (pathname-name path))))))
          (t (build-project (file-namestring path) (namestring path) (list path) '())))))

(defun find-source (designator)
  "What the project DESIGNATOR would be read from: its name, the designator that it gets,
its files, and a function that calls another one with the features they are read with."
  (labels ((from-system (system)
             (values (system-name system) (system-name system)
                     (split-dependencies system)
                     (lambda (function) (call-with-system-features system function))))
           (from-files (name path files)
             (values name (namestring path) files #'funcall))
           (from-path (path)
             (let ((path (or (uiop:directory-exists-p path) path)))
               (cond ((uiop:directory-pathname-p path)
                      (let ((asd (asd-in-directory path)))
                        (if asd
                            (from-path asd)
                            (from-files (car (last (pathname-directory path))) path
                                        (lisp-files-below path)))))
                     ((equal (pathname-type path) "asd")
                      (let ((names (open-asd path)))
                        (from-system (find-system
                                      (or (find (pathname-name path) names :test #'string=)
                                          (first names))))))
                     (t (from-files (file-namestring path) path (list path)))))))
    (cond ((path-designator-p designator)
           (from-path (truename (uiop:parse-native-namestring (expand-path designator)))))
          ((string= designator "sbcl")
           (values "sbcl" "sbcl" (sbcl-files (sbcl-source-directory))
                   (lambda (function)
                     (let ((*source-features* (sbcl-features))) (funcall function)))))
          (t (from-system (or (find-system designator)
                              (error 'project-not-found :designator designator)))))))

(defun path-designator-p (string)
  (or (find #\~ string :end (min 1 (length string)))
      (find #\. string :end (min 1 (length string)))
      (uiop:string-prefix-p "/" string)
      ;; Systems like cloud-view/tests have a slash, too.
      (and (find #\/ string) (null (find-system (string-downcase string))))
      (uiop:string-suffix-p string ".lisp") (uiop:string-suffix-p string ".asd")))

(defun starting-directory ()
  "Where relative paths start: the directory that SBCL says it is in."
  (merge-pathnames *default-pathname-defaults* (uiop:getcwd)))

(defun expand-path (string)
  "STRING as an absolute path, with a leading ~ meaning the home directory."
  (uiop:native-namestring
   (uiop:ensure-absolute-pathname
    (uiop:parse-native-namestring
     (cond ((string= string "~") (uiop:native-namestring (user-homedir-pathname)))
           ((uiop:string-prefix-p "~/" string)
            (concatenate 'string (uiop:native-namestring (user-homedir-pathname))
                         (subseq string 2)))
           (t string)))
    (starting-directory))))

(defun load-project (designator)
  "Read the project DESIGNATOR names: an ASDF system, a path, or a package."
  (let ((string (string-trim " " (princ-to-string designator))))
    (cond ((string= string "") (error 'project-not-found :designator "an empty name"))
          ((path-designator-p string)
           (let ((path (uiop:probe-file* (uiop:parse-native-namestring (expand-path string))
                                         :truename t)))
             (if path
                 (load-path-project path)
                 (error 'project-not-found :designator string))))
          ((string-equal string "sbcl") (load-sbcl-project))
          ((find-system (string-downcase string))
           (load-system-project (find-system (string-downcase string))))
          (t
           (let ((pkg (gethash (string-upcase string) *package-index*)))
             (if (and pkg (pkg-system pkg)
                      (not (string-equal (pkg-system pkg) string))
                      (find-system (pkg-system pkg)))
                 (load-project (pkg-system pkg))
                 (error 'project-not-found :designator string)))))))
