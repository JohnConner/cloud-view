(in-package :ast-graph)

;;; Which version runs. ASDF calls NOTE-VERSION when it has loaded the code, and not when
;;; the window opens: the files may be newer by then than what is in this Lisp.

(defvar *version* nil "A string like \"0.2.0 a52c0c9\", or NIL if ASDF didn't load this.")

(defun commit-of-code (directory)
  "The short hash of the commit that DIRECTORY has, with a + if files in git were changed
since. NIL without git, or if DIRECTORY isn't the top of a repository: another repository
that it happens to be in says nothing about this code."
  (ignore-errors
   (let ((top (string-right-trim '(#\Newline) (run-git directory "rev-parse" "--show-toplevel"))))
     (when (equal (truename directory) (truename (uiop:ensure-directory-pathname
                                                  (uiop:parse-native-namestring top))))
       (format nil "~A~:[+~;~]"
               (string-right-trim '(#\Newline) (run-git directory "rev-parse" "--short" "HEAD"))
               (string= "" (run-git directory "status" "--porcelain" "--untracked-files=no")))))))

(defun note-version (number directory)
  (setf *version* (format nil "~A~@[ ~A~]" number (commit-of-code directory))))

(defun window-title ()
  (format nil "Cloud View~@[ ~A~]" *version*))
