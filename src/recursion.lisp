(in-package :ast-graph)

;;; Which code calls itself, also around several corners, as seen in a profile: in a
;;; sample of it a definition was called again before it returned, and all that is between
;;; two of its places on the stack belongs to the same loop. A function that is there twice
;;; only because something calls a lambda of it back doesn't call itself: the runner tells
;;; these apart, see ADD-FRAME.

(defstruct recursion
  head      ; the node that is most often there again
  members   ; the nodes of all definitions in it, the head first
  (depth 1)) ; how often the head was on the stack at most

(defun profile-recursions (profile)
  "Node -> the RECURSION that it is part of, for the samples that PROFILE shows."
  (let ((paths (profile-paths profile)))
    (unless (and (profile-recursions-cache profile)
                 (eq paths (car (profile-recursions-cache profile))))
      (setf (profile-recursions-cache profile)
            (cons paths (find-recursions paths (profile-repeated profile)))))
    (cdr (profile-recursions-cache profile))))

(defun recursion-of (profile node)
  (and profile node (values (gethash node (profile-recursions profile)))))

(defun loop-of (profile node)
  "The RECURSION with NODE if it goes through more than one definition."
  (let ((recursion (recursion-of profile node)))
    (and recursion (rest (recursion-members recursion)) recursion)))

(defun find-recursions (paths repeated)
  "A table from nodes to RECURSIONs for PATHS, a list of (COUNT . NODES) with the outermost
first. REPEATED says in how many samples nodes were called again before they returned, as a list
of (NODE . COUNT)."
  (let ((above (make-hash-table :test 'eq)) (table (make-hash-table :test 'eq))
        (paths (loop for (count . path) in paths collect (cons count (remove-if #'cube-p path)))))
    (labels ((root (node)
               (let ((next (gethash node above)))
                 (cond ((null next) nil)
                       ((eq next node) node)
                       (t (setf (gethash node above) (root next))))))
             (note (node) (unless (gethash node above) (setf (gethash node above) node)))
             (join (a b)
               (note a) (note b)
               (setf (gethash (root b) above) (root a))))
      (mapc #'note (mapcar #'car repeated))
      (loop for (nil . path) in paths
            do (join-repeated path repeated #'join))
      (let ((groups (make-hash-table :test 'eq)))
        (loop for node in (loop for node being the hash-keys of above collect node)
              do (push node (gethash (root node) groups)))
        (loop for members being the hash-values of groups
              for recursion = (make-recursion :members members)
              do (dolist (node members) (setf (gethash node table) recursion))))
      (choose-heads paths repeated table)
      table)))

(defun join-repeated (path repeated join)
  "Call JOIN with each two neighbors in PATH that are between two places of one node of
REPEATED."
  (let ((last (make-hash-table :test 'eq))
        (reach (make-array (length path) :initial-element 0)))
    ;; How far the loops that start at each place go
    (loop for node in path
          for place from 0
          for before = (and (assoc node repeated) (gethash node last))
          do (when before (setf (aref reach before) place))
             (setf (gethash node last) place))
    (loop with end = 0
          for (node next) on path
          for place from 0
          do (setf end (max end (aref reach place)))
             (when (< place end) (funcall join node next)))))

(defun choose-heads (paths repeated table)
  "Find the heads of the RECURSIONs in TABLE, and how deep they go."
  (let ((entries (make-hash-table :test 'eq)))
    (loop for (count . path) in paths
          do (let ((loops '()))
               (dolist (node path)
                 (let ((recursion (gethash node table)))
                   (when (and recursion (not (member recursion loops)))
                     (push recursion loops)
                     (incf (gethash node entries 0) count))))))
    (flet ((entered (node) (gethash node entries 0))
           (repeats (node) (or (cdr (assoc node repeated)) 0)))
      (dolist (recursion (remove-duplicates (loop for recursion being the hash-values of table
                                                  collect recursion)))
        (let* ((members (stable-sort (sort (copy-list (recursion-members recursion)) #'string<
                                           :key #'node-label)
                                     #'> :key #'repeats))
               ;; Of those that often are, the one that the loop is entered through
               (most (repeats (first members)))
               (head (first (stable-sort (remove-if (lambda (node) (< (repeats node) (* 0.5 most)))
                                                    members)
                                         #'> :key #'entered))))
          (setf (recursion-members recursion) (cons head (remove head members))
                (recursion-head recursion) head
                (recursion-depth recursion)
                (loop for (nil . path) in paths maximize (count head path))))))))

(defun files-of (recursion)
  (remove-duplicates (mapcar #'node-file (recursion-members recursion)) :test #'equal))

(defun recursive-p (profile node)
  "True if NODE is what a loop in PROFILE is named after."
  (let ((recursion (recursion-of profile node)))
    (and recursion (eq node (recursion-head recursion)))))

(defun describe-recursion (profile node)
  "How NODE calls itself, in words, or NIL."
  (let ((recursion (recursion-of profile node)))
    (when recursion
      (destructuring-bind (head &rest others) (recursion-members recursion)
        (cond ((null others) "calls itself")
              ((eq node head)
               (format nil "calls itself through ~{~A~^, ~}~@[ and ~D more~]~@[, up to ~D deep~]"
                       (mapcar #'node-label (subseq others 0 (min 3 (length others))))
                       (and (nthcdr 3 others) (- (length others) 3))
                       (and (< 1 (recursion-depth recursion)) (recursion-depth recursion))))
              (t (format nil "in the loop of ~A" (node-label head))))))))
