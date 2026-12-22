(in-package :ast-graph)

;;; How one definition reaches another.

(defparameter *path-color* '(0.55 0.95 1.0))

(defun shortest-path (graph from to)
  "The edges of a shortest way from FROM to TO, each going to what the last one uses.
NIL if there is none. A cube can only be the end."
  (let ((uses (make-hash-table :test 'eq)) (came-by (make-hash-table :test 'eq))
        (ring (list from)))
    (loop for edge across (graph-edges graph)
          when (use-edge-p edge) do (push edge (gethash (edge-from edge) uses)))
    (loop while (and ring (not (gethash to came-by)))
          do (setf ring
                   (loop for node in ring
                         append (loop for edge in (reverse (gethash node uses))
                                      for next = (edge-to edge)
                                      unless (or (eq next from) (gethash next came-by))
                                        do (setf (gethash next came-by) edge)
                                        and unless (cube-p next) collect next))))
    (let ((path '()))
      (loop for edge = (gethash to came-by) then (gethash (edge-from edge) came-by)
            while edge do (push edge path))
      path)))

(defun path-marks (visit from to)
  "MARKS for the way between FROM and TO, in whichever direction there is one, or NIL.
The second value is true if it is the way back."
  (let* ((graph (visit-graph visit))
         (there (shortest-path graph from to))
         (edges (or there (shortest-path graph to from))))
    (when edges
      (let ((marks (make-marks
                    :key "p" :edges edges
                    :legend (list (list *path-color* "each uses the next"))
                    :again (lambda (visit)
                             (let ((from (find-same-node from (visit-graph visit)))
                                   (to (find-same-node to (visit-graph visit))))
                               (and from to (values (path-marks visit from to))))))))
        (loop for node in (cons (edge-from (first edges)) (mapcar #'edge-to edges))
              for number from 1
              do (mark-node marks node *path-color* number))
        (setf (marks-title marks)
              (format nil "From ~A to ~A: ~D step~:P"
                      (clip (node-label (first (marks-order marks))) 30)
                      (clip (node-label (first (last (marks-order marks)))) 30)
                      (length edges)))
        (values marks (null there))))))

(defun show-path (app visit from to)
  (multiple-value-bind (marks back) (path-marks visit from to)
    (cond ((eq from to) (error "That is where the path starts"))
          ((null marks)
           (error "Neither ~A nor ~A leads to the other in this project"
                  (node-label from) (node-label to)))
          (t (show-marks app visit marks)
             (setf (app-focus app) nil)
             (say app "~:[~;Only the other way: ~]~A"
                  back (clip (format nil "~{~A~^ -> ~}" (mapcar #'node-label (marks-order marks)))
                             130))))))

(defun node-names (graph)
  "An alist from names for the user to choose from to the definitions and cubes of GRAPH.
Where a label is there twice, the place tells them apart."
  (let ((counts (make-hash-table :test 'equal)))
    (flet ((wanted-p (node)
             (or (cube-p node) (and (node-definition node) (null (node-owner node))
                                    (definition-name (node-definition node))))))
      (loop for node across (graph-nodes graph)
            when (wanted-p node) do (incf (gethash (node-label node) counts 0)))
      (loop for node across (graph-nodes graph)
            when (wanted-p node)
              collect (cons (if (and (= 1 (gethash (node-label node) counts)))
                                (node-label node)
                                (format nil "~A  ~:[cube~;~:*~A~]" (node-label node)
                                        (and (node-file node) (node-place node))))
                            node)))))

(setf *command-group* "Moving within a project")

(defcommand show-path-to ("p") (app)
  "Show how the selection reaches another definition, or hide that"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (from (and (selected app) (definition-of (selected app)))))
    (cond ((marks-shown-p visit "p")
           (setf (visit-marks visit) nil))
          ((or (null from) (hub-p from) (not (find from (graph-nodes (visit-graph visit)))))
           (error "Select the definition where the path starts first"))
          (t
           (let ((names (node-names (visit-graph visit))))
             (read-from-minibuffer
              app (format nil "Path from ~A to (type it or click it): " (node-label from))
              (lambda (name)
                (show-path app visit from
                           (or (cdr (assoc name names :test #'string=))
                               (error "There is no ~A here" name))))
              :candidates (matching-names (mapcar #'car names))
              :pick (lambda (node)
                      (unless (or (node-definition node) (cube-p node))
                        (error "~A is not a definition or a cube here" (node-label node)))
                      (show-path app visit from (definition-of node)))))))))
