(in-package :ast-graph)

;;; A circle: one definition with what it uses and what uses it, and nothing else.
;;;
;;; It is a graph of its own, but made of the same nodes and edges as the whole
;;; project, so the selection, the timings and the keys work on it as they are.

(defstruct circle
  center  ; the node it is about, or NIL
  steps   ; how far it goes
  graph
  ;; Other views than the circle around a node are flat drawings of a part of the project.
  key     ; the key that shows and hides such a view, or NIL for a circle
  title   ; what to say about it, or NIL when its marks say it
  about   ; what the view needs to know besides, such as an IMPACT
  again   ; function that draws it again for a VISIT with a new graph
  (places (make-hash-table :test 'eq))) ; node -> where it is in the whole project

(defun flat-view (visit)
  "The key of the flat view that VISIT shows, or NIL."
  (and (visit-circle visit) (circle-key (visit-circle visit))))

(defun view-shown-p (visit key)
  (equal key (flat-view visit)))

(defun circle-nodes (circle)
  "Its definitions and cubes, without pieces of syntax trees."
  (remove-if #'node-owner (graph-nodes (circle-graph circle))))

(defun nodes-within (graph center steps)
  "CENTER, what it uses and what uses it, directly or in up to STEPS steps.
A cube is where the project ends, so nothing is followed through one."
  (let ((uses (make-hash-table :test 'eq)) (users (make-hash-table :test 'eq))
        (found (make-hash-table :test 'eq)) (nodes (list center)))
    (loop for edge across (graph-edges graph)
          when (use-edge-p edge)
            do (push (edge-to edge) (gethash (edge-from edge) uses))
               (push (edge-from edge) (gethash (edge-to edge) users)))
    (setf (gethash center found) t)
    (dolist (next (list uses users))
      ;; Each way by itself. Turning around would soon reach everything.
      (let ((ring (list center)) (seen (make-hash-table :test 'eq)))
        (loop repeat steps
              while ring
              do (setf ring
                       (loop for node in ring
                             unless (and (cube-p node) (not (eq node center)))
                               append (loop for other in (gethash node next)
                                            unless (or (eq other center) (gethash other seen))
                                              collect other
                                              and do (setf (gethash other seen) t)
                                                     (unless (gethash other found)
                                                       (setf (gethash other found) t)
                                                       (push other nodes))))))))
    (nreverse nodes)))

(defun node-position (node) (list (node-x node) (node-y node) (node-z node)))

(defun move-node (node position)
  (destructuring-bind (x y z) position
    (setf (node-x node) x (node-y node) y (node-z node) z
          (node-vx node) 0.0 (node-vy node) 0.0 (node-vz node) 0.0)))

(defun circle-graph-of (whole nodes heat)
  (let ((graph (make-graph :heat heat)) (shown (make-hash-table :test 'eq)))
    (dolist (node nodes)
      (setf (gethash node shown) t)
      (vector-push-extend node (graph-nodes graph)))
    (loop for edge across (graph-edges whole)
          when (and (not (eq :syntax (edge-kind edge)))
                    (gethash (edge-from edge) shown) (gethash (edge-to edge) shown))
            do (vector-push-extend edge (graph-edges graph)))
    graph))

(defun contract-all (graph)
  "Take away the syntax trees in GRAPH."
  (loop for owner = (some #'node-owner (graph-nodes graph))
        while owner do (contract-node graph owner)))

(defun draw-circle-around (visit center steps)
  "Show only the circle around CENTER in VISIT."
  (when (or (current-inside visit) (visit-busy visit)) (leave-circle visit))
  (let* ((old (visit-circle visit)) (whole (visit-graph visit)))
    (cond (old (contract-all (circle-graph old)))
          (t (contract-all whole)))
    (let* ((nodes (nodes-within whole center steps))
           (large (> (length nodes) *large-graph*))
           (circle (make-circle :center center :steps steps
                                :graph (circle-graph-of whole nodes (if large 0.0 1.0)))))
      (dolist (node nodes)
        (setf (gethash node (circle-places circle))
              (or (and old (gethash node (circle-places old))) (node-position node))))
      ;; Those that were on screen stay where they were.
      (unless large
        (let ((around (node-position center)))
          (dolist (node nodes)
            (unless (or (eq node center) (and old (gethash node (circle-places old))))
              (move-node node (mapcar (lambda (place) (jitter place 3.0)) around))))))
      (when old
        (loop for node being the hash-keys of (circle-places old) using (hash-value place)
              unless (gethash node (circle-places circle)) do (move-node node place)))
      (setf (visit-circle visit) circle))))

(defun show-view (visit key nodes edges &key title again)
  "Show only NODES, which have their places already, and EDGES in VISIT. NODES are a list
of lists like (NODE X Y). Those from its graph go back to where they were afterwards."
  (leave-circle visit)
  (contract-all (visit-graph visit))
  (let* ((graph (make-graph :heat 0.0))
         (circle (make-circle :key key :graph graph :title title :again again)))
    (loop for (node x y) in nodes
          do (setf (gethash node (circle-places circle)) (node-position node))
             (move-node node (list (float x 1.0) (float y 1.0) 0.0))
             (vector-push-extend node (graph-nodes graph)))
    (dolist (edge edges) (vector-push-extend edge (graph-edges graph)))
    (unless (find (visit-selected visit) (graph-nodes graph))
      (setf (visit-selected visit) nil))
    (setf (visit-circle visit) circle)))

(defun leave-circle (visit)
  "Show the whole project again, as it was. While timings are on screen, see REFRESH-BUSY."
  (when (leave-busy visit) (setf (visit-away visit) t))
  (let ((circle (shiftf (visit-circle visit) nil)))
    (when circle
      ;; A flat view may have marks that make no sense without it.
      (when (and (visit-marks visit) (equal (circle-key circle) (marks-key (visit-marks visit))))
        (setf (visit-marks visit) nil))
      (when (inside-p (circle-about circle)) (stop-watching visit (circle-about circle)))
      (contract-all (circle-graph circle))
      (maphash #'move-node (circle-places circle))
      (let ((selected (visit-selected visit)))
        (when (and selected (node-owner selected))
          (setf (visit-selected visit) (node-owner selected))))
      ;; A flat view can have nodes of its own, some of which stand for others.
      (when (and (circle-key circle) (visit-selected visit)
                 (not (find (visit-selected visit) (graph-nodes (visit-graph visit)))))
        (setf (visit-selected visit)
              (find-same-node (visit-selected visit) (visit-graph visit)))))))

(defun find-same-node (node graph)
  "The node of GRAPH, another graph of the same project, that stands for the same as NODE."
  (and node
       (find-if (lambda (other)
                  (and (eq (node-kind other) (node-kind node))
                       (string= (node-label other) (node-label node))
                       (equal (node-file other) (node-file node))))
                (graph-nodes graph))))

(defun change-graph (visit project graph)
  "Show PROJECT, read anew as GRAPH, in VISIT: same layout, selection and circle."
  (let ((circle (visit-circle visit)))
    (leave-circle visit)
    (copy-layout (visit-graph visit) graph)
    (setf (visit-project visit) project
          (visit-graph visit) graph
          (visit-selected visit) (find-same-node (visit-selected visit) graph))
    (make-marks-again visit)
    (let ((center (and circle (find-same-node (circle-center circle) graph))))
      (cond ((and circle (circle-again circle))
             ;; There may be nothing left to show.
             (ignore-errors (funcall (circle-again circle) visit)))
            (center (draw-circle-around visit center (circle-steps circle)))))))
