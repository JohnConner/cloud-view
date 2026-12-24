(in-package :ast-graph)

;;; Watching the calls of a function in a Lisp that is running. The function gets a
;;; wrapper there, which tracer.lisp takes away as soon as a file from us is gone or no
;;; longer changes. So that happens too if this viewer is killed.

(defparameter *tracer*
  (asdf:system-relative-pathname "cloud-view" "src/tracer.lisp"))

(defstruct (tracing (:conc-name tracing-))
  label                ; of the function
  place                ; where it runs: :EMACS or a port
  report life          ; files: what it did, and that we are still here
  (stop nil)           ; true once it should end
  (ended nil)          ; true once the function is as it was
  (count 0)
  (calls '())          ; TRACED-CALLs, latest first
  (first 0)            ; the call at the top of the panel
  (box nil))           ; (x y width height) once it has been drawn

(defstruct (traced-call (:type list))
  number depth thread state arguments results seconds error)

(defun traceable-p (node)
  (let ((definition (node-definition node)))
    (and definition (definition-name definition)
         (member (definition-kind definition) '(:function :generic :method)))))

(defun setf-definition-p (definition)
  (eql 0 (search "(setf " (definition-label definition))))

;;; The files

(defun write-life (tracing number)
  (with-open-file (out (tracing-life tracing) :direction :output :if-exists :overwrite
                                              :if-does-not-exist :create)
    (format out "~8,'0D~%" number)))

(defun valid-call-p (call)
  "Whether CALL, from the other Lisp, is what a TRACED-CALL should be."
  (flet ((strings-p (list) (and (listp list) (null (cdr (last list))) (every #'stringp list))))
    (and (consp call) (eql 8 (ignore-errors (length call)))
         (integerp (traced-call-number call))
         (typep (traced-call-depth call) '(integer 0))
         (stringp (traced-call-thread call))
         (member (traced-call-state call) '(:running :returned :left))
         (strings-p (traced-call-arguments call))
         (strings-p (traced-call-results call))
         (typep (traced-call-seconds call) '(or null real))
         (typep (traced-call-error call) '(or null string)))))

(defun read-report (tracing)
  "The latest report as a property list, or NIL if there is none that can be read."
  (let ((report (ignore-errors (read-result (tracing-report tracing)))))
    (when (ignore-errors (and (integerp (getf report :count)) (integerp (getf report :round))
                              (every #'valid-call-p (getf report :calls))))
      report)))

(defun delete-trace-files (tracing)
  (dolist (file (list (tracing-life tracing) (tracing-report tracing)))
    (ignore-errors (uiop:delete-file-if-exists file))))

;;; Starting and stopping

(defun start-tracing (app node)
  "Show the calls of the function NODE in the Lisp that the viewer is attached to."
  (stop-tracing app)
  (let* ((definition (node-definition node)) (place (app-attached app))
         (base (format nil "trace-~36R" (random (expt 36 8) (make-random-state t))))
         (tracing (make-tracing
                   :label (if (eq :method (definition-kind definition))
                              (string-downcase (definition-name definition))
                              (definition-label definition))
                   :place place
                   :report (merge-pathnames (format nil "~A.calls" base) (profile-directory))
                   :life (merge-pathnames (format nil "~A.life" base) (profile-directory)))))
    (setf (app-tracing app) tracing)
    (say app "Asking ~A to trace ~A..." (describe-place place) (tracing-label tracing))
    (bt:make-thread (lambda () (follow-trace app tracing definition))
                    :name "cloud-view trace")))

(defun follow-trace (app tracing definition)
  "Start the trace and bring its reports to the window until it ends."
  (flet ((deliver (function)
           (run-in-viewer app (lambda ()
                                (when (eq tracing (app-tracing app)) (funcall function))))))
    (handler-case
        (progn
          (ensure-directories-exist (tracing-life tracing))
          (write-life tracing 0)
          (evaluate-in (tracing-place tracing)
                       (remote-call *tracer* "CLOUD-VIEW-TRACER" "START"
                                    (definition-package definition) (definition-name definition)
                                    (setf-definition-p definition)
                                    (uiop:native-namestring (tracing-report tracing))
                                    (uiop:native-namestring (tracing-life tracing))))
          (deliver (lambda ()
                     (say app "Tracing ~A in ~A. t stops it" (tracing-label tracing)
                          (describe-place (tracing-place tracing)))))
          (follow-reports app tracing #'deliver))
      (error (condition)
        (setf (tracing-ended tracing) t)
        (let ((text (substitute #\Space #\Newline (princ-to-string condition))))
          (deliver (lambda ()
                     (setf (app-tracing app) nil)
                     (say app "Not traced: ~A" (clip text 140)))))))
    (delete-trace-files tracing)))

(defun describe-end (tracing ended)
  (let ((label (tracing-label tracing)))
    (case ended
      (:stopped (format nil "~A is no longer traced" label))
      ((nil) (format nil "No answer from ~A. If it still runs, the trace of ~A ends by itself"
                     (describe-place (tracing-place tracing)) label))
      (t (format nil "The trace of ~A did not end well. To be sure, load that function again"
                 label)))))

(defun follow-reports (app tracing deliver)
  "Until the other Lisp says that it has ended, or says nothing for too long."
  (loop with asked = nil                ; when it was asked to stop
        with heard = (get-internal-real-time)
        with last = nil
        for number from 1
        for now = (get-internal-real-time)
        do (flet ((longer-p (seconds since)
                    (> (- now since) (* seconds internal-time-units-per-second))))
             (if (tracing-stop tracing)
                 (unless asked
                   (setf asked now)
                   (uiop:delete-file-if-exists (tracing-life tracing)))
                 (write-life tracing number))
             (let* ((report (read-report tracing)) (ended (getf report :ended)))
               (when (and report (not (eql last (getf report :round))))
                 (setf last (getf report :round) heard now)
                 (funcall deliver (lambda () (show-calls app tracing report))))
               (when (or ended (and asked (longer-p 10 asked)) (longer-p 30 heard))
                 (setf (tracing-ended tracing) t)
                 ;; Said even if the panel is closed or shows another function.
                 (run-in-viewer
                  app
                  (lambda ()
                    (when (eq tracing (app-tracing app)) (setf (app-tracing app) nil))
                    (say app "~A" (describe-end tracing ended))))
                 (return))))
           (sleep 0.2)))

(defun stop-tracing (app)
  "Have the function put back as it was. The panel closes at once."
  (let ((tracing (app-tracing app)))
    (when tracing
      (setf (tracing-stop tracing) t
            (app-tracing app) nil)
      (say app "Putting ~A back as it was..." (tracing-label tracing))
      tracing)))

(defun end-tracing (app)
  "Before the viewer quits: stop, and wait a moment until the function is as it was."
  (let ((tracing (stop-tracing app)))
    (when tracing
      ;; Also if the thread that should do it is stuck.
      (ignore-errors (uiop:delete-file-if-exists (tracing-life tracing)))
      (loop repeat 40 until (tracing-ended tracing) do (sleep 0.05)))))

(defun attach (app place)
  "Make PLACE, :EMACS, a port or NIL, the running Lisp to look in. Tracing in another ends."
  (let ((tracing (app-tracing app)))
    (when (and tracing (not (eql place (tracing-place tracing)))) (stop-tracing app)))
  (setf (app-attached app) place))

(defun toggle-tracing (app)
  (let ((node (selected app)))
    (cond ((app-tracing app) (stop-tracing app))
          ((null node) (say app "Select a function first, then t shows its calls"))
          ((not (traceable-p node)) (say app "~A is not a function" (node-label node)))
          ((app-attached app) (start-tracing app node))
          (t (ask-where-to-look app (lambda () (start-tracing app node))
                                "Trace in (or type a Swank port): ")))))

;;; Showing the calls

(defparameter *trace-rows* 18 "Calls to show at a time.")

(defun show-calls (app tracing report)
  (declare (ignore app))
  (let ((new (getf report :calls)) (old (tracing-calls tracing)))
    ;; Someone who has scrolled back keeps looking at the same calls.
    (when (and (plusp (tracing-first tracing)) old)
      (incf (tracing-first tracing)
            (or (position (traced-call-number (first old)) new :key #'traced-call-number) 0)))
    (setf (tracing-count tracing) (getf report :count)
          (tracing-calls tracing) new)
    (scroll-calls tracing 0)))

(defun scroll-calls (tracing calls)
  (setf (tracing-first tracing)
        (max 0 (min (+ (tracing-first tracing) calls)
                    (- (length (tracing-calls tracing)) *trace-rows*)))))

(defun describe-outcome (call)
  (ecase (traced-call-state call)
    (:running "is running")
    (:returned (format nil "=> ~:[no values~;~:*~{~A~^, ~}~]" (traced-call-results call)))
    (:left (format nil "left without returning~@[ (~A)~]" (traced-call-error call)))))

(defun call-line (tracing call)
  (format nil "~A~A~{ ~A~}  ~A" (make-string (* 2 (min 10 (traced-call-depth call)))
                                              :initial-element #\Space)
          (tracing-label tracing) (traced-call-arguments call) (describe-outcome call)))

(defun duration-text (seconds)
  (cond ((>= seconds 1) (format nil "~,2F s" seconds))
        ((>= seconds 0.001) (format nil "~,1F ms" (* 1000 seconds)))
        (t (format nil "~D us" (round (* 1000000 seconds))))))

(defun open-call (app tracing call x y)
  "Show all there is about CALL in a popup."
  (setf (app-popup app)
        (make-popup
         :title (format nil "~A, call ~:D" (tracing-label tracing) (traced-call-number call))
         :color (kind-color :function) :x x :y y :explains t
         :header (list (format nil "In the thread ~A~@[, ~A~]"
                               (clip (traced-call-thread call) 60)
                               (and (traced-call-seconds call)
                                    (duration-text (traced-call-seconds call)))))
         :lines (loop for text in (append (or (loop for argument in (traced-call-arguments call)
                                                    for number from 1
                                                    collect (format nil "~D: ~A" number argument))
                                              '("no arguments"))
                                          (if (eq :returned (traced-call-state call))
                                              (or (loop for result in (traced-call-results call)
                                                        collect (format nil "=> ~A" result))
                                                  '("=> no values"))
                                              (list (describe-outcome call))))
                      append (wrap-lines text *popup-columns*)))))

(setf *command-group* "Moving within a project")

(defcommand trace-function ("t") (app)
  "Show the calls of the selected function as they happen in the running Lisp that the viewer is attached to, or stop that"
  (toggle-tracing app))
