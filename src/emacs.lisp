(in-package :ast-graph)

;;; Opening source in Emacs

(defvar *emacs-command* '("emacsclient" "-c" "-n" "-a" "")
  "The command that opens an Emacs frame. +LINE:COLUMN and the file name are added.
With -a \"\", emacsclient starts an Emacs daemon if no server is running.
The environment variable CLOUD_VIEW_EMACS, split at spaces, takes its place.")

(defun emacs-command (file line column)
  (let ((override (uiop:getenvp "CLOUD_VIEW_EMACS")))
    (append (if override
                (remove "" (uiop:split-string override :separator " ") :test #'string=)
                *emacs-command*)
            (list (format nil "+~D:~D" line column)
                  (uiop:native-namestring file)))))

(defun run-outside (name command report)
  "Run COMMAND, which opens NAME, without waiting for it.
Calls REPORT, from another thread, with a message if that fails."
  (bt:make-thread
   (lambda ()
     (handler-case
         (multiple-value-bind (output error-output code)
             (uiop:run-program command :ignore-error-status t :output nil
                                       :error-output '(:string :stripped t))
           (declare (ignore output))
           (unless (eql code 0)
             (funcall report (format nil "~A did not open: ~A" name
                                     (clip (substitute #\Space #\Newline error-output) 110)))))
       (error (condition)
         (funcall report (format nil "Could not run ~A: ~A" (first command)
                                 (clip (substitute #\Space #\Newline
                                                   (princ-to-string condition))
                                       90))))))
   :name (format nil "cloud-view ~A" name)))

(defun open-in-emacs (file line column report)
  "Open FILE in a new Emacs frame. Calls REPORT with a message if that fails."
  (run-outside "Emacs" (emacs-command file line column) report))
