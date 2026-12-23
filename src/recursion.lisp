(in-package :ast-graph)

;;; Which code calls itself, also around several corners, as seen in a profile. Definitions
;;; that lead to each other are one loop, so that following the calls never goes around in
;;; circles. It is recursion if one of them was called again before it returned. A function
;;; can also be on the stack twice because something calls a lambda of it back: the runner
;;; tells these apart, see ADD-FRAME.

(defstruct recursion
  head      ; the node that is most often there again
  members   ; the nodes of all definitions in it, the head first
  (depth 1) ; how often the head was on the stack at most
  called-again) ; true if a member was called again before it returned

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
  (let ((next (make-hash-table :test 'eq)) (nodes '()) (table (make-hash-table :test 'eq))
        (paths (loop for (count . path) in paths collect (cons count (remove-if #'cube-p path)))))
    (loop for (nil . path) in paths
          do (loop for (node callee) on path
                   do (multiple-value-bind (callees known) (gethash node next)
                        (unless known (push node nodes) (setf (gethash node next) '()))
                        (when (and callee (not (eq callee node)) (not (member callee callees)))
                          (push callee (gethash node next))))))
    (dolist (members (components (nreverse nodes) (lambda (node) (gethash node next))))
      (when (or (rest members) (assoc (first members) repeated))
        (let ((recursion (make-recursion
                          :members members
                          :called-again (some (lambda (node) (assoc node repeated)) members))))
          (dolist (node members) (setf (gethash node table) recursion)))))
    (choose-heads paths repeated table)
    table))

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
           (repeats (node)
             (if repeated
                 (or (cdr (assoc node repeated)) 0)
                 ;; Earlier versions didn't note that, so take all that is there twice.
                 (loop for (count . path) in paths
                       when (rest (member node path))
                         sum (if (member node (rest (member node path))) count 0)))))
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

(defun depth-of (recursion)
  "How deep RECURSION went, or NIL if it isn't known to go any deeper."
  (and (recursion-called-again recursion) (< 1 (recursion-depth recursion))
       (recursion-depth recursion)))

(defun recursion-word (profile recursion)
  "What to call RECURSION in PROFILE, in one word."
  (if (and (profile-notes-calls profile) (recursion-called-again recursion)) "recursive" "loop"))

(defun describe-recursion (profile node)
  "How NODE calls itself, in words, or NIL."
  (let ((recursion (recursion-of profile node)))
    (when recursion
      (destructuring-bind (head &rest others) (recursion-members recursion)
        (cond ((null others) "calls itself")
              ((eq node head)
               (format nil "~:[in a loop with~;calls itself through~] ~{~A~^, ~}~
                            ~@[ and ~D more~]~@[, up to ~D deep~]"
                       (recursion-called-again recursion)
                       (mapcar #'node-label (subseq others 0 (min 3 (length others))))
                       (and (nthcdr 3 others) (- (length others) 3))
                       (depth-of recursion)))
              (t (format nil "in the loop of ~A" (node-label head))))))))
