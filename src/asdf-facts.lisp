;;; What ASDF knows about a system, asked in a Lisp that has it. The viewer reads
;;; .asd files as data, and corrects what it made of them with this.
;;;
;;; FACTS asks only about systems that are defined already, because ASDF:FIND-SYSTEM
;;; evaluates .asd files. DEFINE does that, in a Lisp that was started for it.

(require :asdf)
(defpackage :cloud-view-facts (:use :cl))
(in-package :cloud-view-facts)

(defun needed (specification)
  "The system name in a :DEPENDS-ON entry, or NIL if it doesn't apply in this Lisp."
  (cond ((null specification) nil)
        ((atom specification) (string-downcase specification))
        ((eq (first specification) :feature)
         (and (uiop:featurep (second specification)) (needed (third specification))))
        ((member (first specification) '(:version :require))
         (needed (second specification)))))

(defun lisp-files (system)
  (let ((files '()))
    (labels ((walk (component)
               (let ((feature (asdf::component-if-feature component)))
                 (when (or (null feature) (uiop:featurep feature))
                   (typecase component
                     (asdf:cl-source-file
                      (let ((path (asdf:component-pathname component)))
                        (when path (push (uiop:native-namestring path) files))))
                     (asdf:parent-component
                      (mapc #'walk (asdf:component-children component))))))))
      (walk system))
    (nreverse files)))

(defun outdated-p (system)
  "True if the .asd file has changed since this Lisp evaluated it, as far as ASDF knows."
  (let* ((file (asdf:system-source-file system))
         (define (uiop:find-symbol* '#:define-op :asdf nil))
         (time (uiop:find-symbol* '#:component-operation-time :asdf/action nil))
         (then (and define time
                    (ignore-errors (funcall time (asdf:make-operation define) system)))))
    ;; THEN can be later than the file, when evaluating it involved a newer one.
    (and (integerp then) file (> (or (ignore-errors (file-write-date file)) 0) then))))

(defun facts (name)
  "A property list for each system that NAME leads to and that is defined here."
  (let ((seen (make-hash-table :test 'equal)) (facts '()))
    (labels ((visit (name)
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (let ((system (asdf:registered-system name)))
                   (when (and system (asdf:system-source-file system)
                              (not (outdated-p system)))
                     (let ((needed (remove-duplicates
                                    (remove nil (mapcar #'needed
                                                        (append (asdf:system-defsystem-depends-on system)
                                                                (asdf:system-depends-on system))))
                                    :test #'string= :from-end t)))
                       (push (list :name name
                                   :asd (uiop:native-namestring (asdf:system-source-file system))
                                   :files (lisp-files system)
                                   :dependencies needed)
                             facts)
                       (mapc #'visit needed)))))))
      (visit name))
    (and facts
         (list :features (mapcar #'symbol-name (remove-if-not #'keywordp *features*))
               :systems (nreverse facts)))))

(defun define (name)
  "Evaluate the .asd file of NAME, and define the systems of the project it is part of."
  (let ((primary (asdf:primary-system-name name)) (seen '()))
    (labels ((visit (name)
               (unless (member name seen :test #'string=)
                 (push name seen)
                 ;; A part that can't be found is no reason not to describe the rest.
                 (let ((system (if (rest seen)
                                   (ignore-errors (asdf:find-system name))
                                   (asdf:find-system name))))
                   (dolist (next (and system
                                      (remove nil (mapcar #'needed (asdf:system-depends-on system)))))
                     (when (string= primary (asdf:primary-system-name next))
                       (visit next)))))))
      (visit name))))

(defun write-facts (name file)
  (let ((facts (facts name)))
    (with-open-file (out file :direction :output :if-exists :supersede
                              :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil)) (prin1 facts out))))))
