(in-package :ast-graph)

;;; Marks: some definitions that stand out while everything else fades, to show a path
;;; or what git says has changed, for example.

(defstruct marks
  key      ; the key that shows and hides them
  title
  ;; Node -> (COLOR NUMBER LOOK). The number is for the label, or NIL. LOOK is NIL to stand
  ;; out, :DIM to fade but keep the label, or :PLAIN to look as if nothing was marked.
  (nodes (make-hash-table :test 'eq))
  (order '())   ; the nodes in the order to go through them
  (edges '())
  (styles (make-hash-table :test 'eq))   ; edge -> (COLOR ALPHA WIDTH), if not the usual one
  (directed nil)                         ; whether edges at the selection show which way they go
  (sizes (make-hash-table :test 'eq))    ; node -> factor for its size, if not the usual one
  (warnings (make-hash-table :test 'eq)) ; nodes to put a ring around, all with the value T
  (legend '())  ; list of (COLOR LABEL)
  (describe (constantly nil)) ; function from a node to a line about it, or NIL
  again)        ; function that makes them again for a VISIT with a new graph, or NIL

(defun mark-node (marks node color &optional number)
  (unless (gethash node (marks-nodes marks))
    (setf (marks-order marks) (append (marks-order marks) (list node))))
  (setf (gethash node (marks-nodes marks)) (list color number)))

(defun mark-nodes (marks nodes color &optional (ordered t) look)
  "Mark NODES, and unless ORDERED is NIL go through them after those before."
  (dolist (node nodes) (setf (gethash node (marks-nodes marks)) (list color nil look)))
  (when ordered (setf (marks-order marks) (append (marks-order marks) nodes))))

(defun marked-p (visit node)
  "The mark of NODE, or of the definition it is a piece of."
  (let ((marks (visit-marks visit)))
    (and marks (gethash (definition-of node) (marks-nodes marks)))))

(defun describe-mark (visit node)
  "What there is to say about NODE, or NIL."
  (let ((marks (visit-marks visit)))
    (and marks (funcall (marks-describe marks) (definition-of node)))))

(defun show-marks (app visit marks)
  "Show MARKS in VISIT, and all the project if a circle hides some of them."
  (let ((circle (visit-circle visit)))
    (setf (visit-marks visit) marks)
    (when (and circle
               (or (and (circle-key circle) (null (circle-title circle))) ; it was all marks
                   (notevery (lambda (node) (gethash node (circle-places circle)))
                             (marks-order marks))))
      (leave-circle visit)
      (when (eq visit (current-visit app)) (reset-view app)))))

(defun marks-shown-p (visit key)
  (let ((marks (visit-marks visit)))
    (and marks (string= key (marks-key marks)))))

(defun make-marks-again (visit)
  "The graph of VISIT is a new one. Find out anew what to mark in it."
  (let ((marks (shiftf (visit-marks visit) nil)))
    (when (and marks (marks-again marks))
      (setf (visit-marks visit) (funcall (marks-again marks) visit)))))
