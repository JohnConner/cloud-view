(in-package :ast-graph)

;;; Running the test suite of a project in a new Lisp, only to see how it goes.

(defparameter *failure-counts*
  (list "(?i)\\bfail(?:ed|ures?|s)?\\s*:\\s*(\\d+)" "(?i)\\b(\\d+)\\s+(?:[a-z]+\\s+)?fail(?:ed|ures?)\\b")
  "How the usual test libraries say how much failed.")

(defun failures-in (text)
  "The largest number of failures that TEXT, the output of a test suite, speaks of. NIL if it
doesn't say."
  (let ((largest nil))
    (dolist (expression *failure-counts*)
      (ppcre:do-register-groups ((#'parse-integer count)) (expression text)
        (setf largest (max count (or largest 0)))))
    ;; Some say no more than this.
    (or largest (and (ppcre:scan "(?i)\\ball (?:the )?tests (?:have )?passed\\b" text) 0))))

(defun show-test-result (app name result)
  (let* ((said (getf result :said)) (text (if (stringp said) said ""))
         (count (failures-in text)) (failure (failure-text result))
         (outcome (cond ((and failure (string= "" text)) nil)
                        (failure (format nil "The tests of ~A stopped with: ~A" name failure))
                        ((null count)
                         (format nil "The tests of ~A ran to the end. Whether all passed is in ~
                                      what they say" name))
                        ((plusp count) (format nil "Tests of ~A failed: ~D" name count))
                        (t (format nil "The tests of ~A passed" name)))))
    (cond ((null outcome) (say-failure app result "The tests did not run"))
          (t
           (setf (app-popup app)
                 (make-popup :title (clip outcome 100) :x 60 :y 60
                             :color (cond ((or failure (and count (plusp count))) *alarm-color*)
                                          (t *notice-color*))
                             :lines (or (wrap-lines text *popup-columns*)
                                        (list "They printed nothing"))))
           (scroll-popup (app-popup app) most-positive-fixnum)
           (say app "~A" (clip outcome 150))))))

(defun run-test-suite (app visit)
  "Run the tests of VISIT's project, if the user agrees, and show what they say."
  (let* ((project (visit-project visit)) (name (project-name project))
         (user (profile-user project)))
    (when (project-live-p project) (error "SBCL itself is not run to test it"))
    (unless (visit-system visit) (error "~A has no .asd file, so no test suite" name))
    (call-with-permission
     app visit :new :test
     (lambda ()
       (run-apart app project :test (lambda (result) (show-test-result app name result)))
       (say app "Compiling and testing ~A~@[ as ~A~]... (C-g stops it)" name user)))))

(setf *command-group* "Profiling")

(defcommand run-tests ("C-c t") (app)
  "Run the test suite in a new Lisp and show what it says"
  (run-test-suite app (or (current-visit app) (error "Open a project first"))))
