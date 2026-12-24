(in-package :ast-graph)

;;; The value of a variable, from a Lisp that is running, in a popup.

(defparameter *value-printer*
  (asdf:system-relative-pathname "cloud-view" "src/value-printer.lisp"))

(defparameter *popup-rows* 28 "Most lines of a value to show at a time.")
(defparameter *popup-columns* 100)

(defstruct popup
  title
  (node nil)  ; the definition whose source it shows, or NIL for a value
  (color (kind-color :variable))
  (header '()) ; lines about the value, above the value itself
  (lines '())
  (first 0)   ; the line at the top
  (shown 1)   ; how many lines fit
  x y         ; where the user clicked
  (box nil)   ; (x y width height) once it has been drawn
  (explains nil)) ; true for an answer, code or a value, which "thanks" closes. The rest stays

(defun box-at-p (box x y)
  (when box
    (destructuring-bind (left top width height) box
      (and (<= left x (+ left width)) (<= top y (+ top height))))))

(defun explanation-open-p (app)
  "True if a popup explains something, and nothing is asked over it."
  (and (app-popup app) (popup-explains (app-popup app)) (null (app-minibuffer app))))

(defun popup-at-p (popup x y) (box-at-p (popup-box popup) x y))

(defun scroll-popup (popup lines)
  (setf (popup-first popup)
        (max 0 (min (+ (popup-first popup) lines)
                    (- (length (popup-lines popup)) (popup-shown popup))))))

(defun say-failure (app result &optional outcome)
  "Say why the run that gave RESULT failed. If the compiler had something to say, open a
popup with that. OUTCOME says what that means for the work, like \"The tests did not run\"."
  (let ((failure (failure-text result)) (details (getf result :details)))
    (cond ((and (stringp details) (string/= "" details))
           (say app "~A" (clip (format nil "~:[It did not compile~;~:*~A~]: ~A" outcome
                                       (substitute #\Space #\Newline details))
                               150))
           (setf (app-popup app)
                 (make-popup :title (format nil "~:[It did not compile~;~:*~A: a file did not compile~]" outcome)
                             :header (wrap-lines failure *popup-columns*)
                             :lines (wrap-lines details *popup-columns*)
                             :x 60 :y 120)))
          (t (say app "~A" (clip (format nil "~@[~A: ~]~A" outcome failure) 150))))))

(defun wrap-lines (text columns)
  "The lines of TEXT, with those longer than COLUMNS cut into pieces."
  (loop for line in (or (uiop:split-string (string-right-trim '(#\Newline) text)
                                           :separator '(#\Newline))
                        '("")) ; an empty line is one too
        append (loop for start from 0 by columns
                     collect (subseq line start (min (length line) (+ start columns)))
                     while (< (+ start columns) (length line)))))

(defun variable-node-p (node)
  (let ((definition (node-definition node)))
    (and definition (definition-name definition)
         (eq :variable (definition-kind definition)))))

(defun evaluate-to-file (place source package function &rest arguments)
  "In the Lisp in PLACE, :EMACS or a port, load SOURCE and call FUNCTION of PACKAGE with
ARGUMENTS and the name of a file for its answer. Returns the answer, read as data.
Signals an error if that Lisp can't be reached."
  (let ((file (merge-pathnames (format nil "answer-~36R.lisp"
                                       (random (expt 36 8) (make-random-state t)))
                               (profile-directory))))
    (ensure-directories-exist file)
    (unwind-protect
         (progn
           (evaluate-in place (apply #'remote-call source package function
                                     (append arguments
                                             (list (uiop:native-namestring file)))))
           (read-result file))
      (uiop:delete-file-if-exists file))))

(defun read-variable (place definition)
  "What the Lisp in PLACE has for the variable DEFINITION: a property list from LOOK-UP
in value-printer.lisp."
  (evaluate-to-file place *value-printer* "CLOUD-VIEW-VALUES" "WRITE-VARIABLE"
                    (definition-package definition) (definition-name definition)))

(defun describe-place (place)
  (if (eq place :emacs) "the Lisp in Emacs" (format nil "the Lisp on port ~D" place)))

(defun fill-popup (popup answer definition place)
  (let ((lisp (describe-place place)) (declared (getf answer :declared)))
    (setf (popup-header popup)
          (ecase (getf answer :status)
            (:bound (list (format nil "Declared type: ~:[none~;~:*~A~]" declared)
                          (format nil "Type of value: ~A" (getf answer :type))
                          (format nil "Value in ~A:~@[ ~A~]" lisp (getf answer :summary))))
            (:unbound (list (format nil "Declared type: ~:[none~;~:*~A~]" declared)
                            (format nil "No value in ~A" lisp)))
            (:no-symbol (list (format nil "Not defined in ~A" lisp)))
            (:no-package (list (format nil "The package ~(~A~) is not loaded in ~A"
                                       (definition-package definition) lisp))))
          ;; A long type goes on in the next line.
          (popup-header popup)
          (loop for line in (popup-header popup)
                append (wrap-lines line *popup-columns*))
          (popup-lines popup)
          (and (eq :bound (getf answer :status))
               (wrap-lines (getf answer :text) *popup-columns*)))))

(defun show-variable (app node x y)
  "Open a popup at X, Y with the value of the variable NODE."
  (cond ((null node))
        ((not (variable-node-p node))
         (say app "~A is not a variable. Control-click shows the value of one"
              (node-label node)))
        ((app-attached app) (open-popup app node x y))
        (t (ask-where-to-look app (lambda () (open-popup app node x y))))))

(defun ask-where-to-look (app then &optional (prompt "Read variables in (or type a Swank port): "))
  (let ((places '("Lisp in Emacs (SLIME or Sly)")))
    (read-from-minibuffer app prompt
                          (lambda (text)
                            (let ((place (parse-place text)))
                              (when (eq place :new)
                                (error "This needs a Lisp that is running already"))
                              (attach app place)
                              (funcall then)))
                          :candidates (lambda (text)
                                        (remove-if-not (lambda (place)
                                                         (search text place :test #'char-equal))
                                                       places)))))

(defun open-popup (app node x y)
  (let* ((definition (node-definition node)) (place (app-attached app))
         (popup (make-popup :title (format nil "~A  ~(~A~)" (definition-label definition)
                                           (definition-package definition))
                            :header '("Reading its value...") :x x :y y :explains t)))
    (select app (or (node-owner node) node))
    (setf (app-popup app) popup)
    (bt:make-thread
     (lambda ()
       (let ((answer (handler-case (read-variable place definition)
                       (error (condition)
                         (substitute #\Space #\Newline (princ-to-string condition))))))
         (run-in-viewer
          app
          (lambda ()
            (cond ((stringp answer)
                   ;; Ask again next time, since that Lisp may be gone.
                   (when (eql place (app-attached app)) (attach app nil))
                   (when (eq popup (app-popup app)) (setf (app-popup app) nil))
                   (say app "~A" (clip answer 140)))
                  (t
                   (when (eq popup (app-popup app)) ; not closed in the meantime
                     (fill-popup popup answer definition place))
                   (check-visit app (current-visit app))))))))
     :name "cloud-view variable")))
