(in-package :ast-graph)

;;; How much detail the top level of a project shows. The levels are
;;;   1  packages and dependencies,
;;;   2  the files in them too,
;;;   3  and the definitions in those, which is the cloud as BUILD-GRAPH makes it,
;;;   4  and the forms in the definitions, and from there on the forms inside those.
;;;
;;; A line between two packages or files stands for all uses of the one by the other. The
;;; levels other than 3 are drawn like the busy code in busy.lisp: with the same nodes in a
;;; graph of its own, and everything goes back to its place afterwards.

(defparameter *form-limit* 4000 "How many forms to show at once.")

(defun level-of (node)
  "The first level that has NODE."
  (cond ((or (cube-p node) (member (node-kind node) '(:project :package))) 1)
        ((eq :file (node-kind node)) 2)
        (t 3)))

(defun detail-name (level)
  (case level
    (1 "Packages") (2 "Files") (3 "Definitions") (4 "Forms")
    (t (format nil "Forms, ~D deep" (- level 3)))))

(defun has-files-p (visit)
  "A project with one file has no nodes for files."
  (find :file (graph-nodes (visit-graph visit)) :key #'node-kind))

(defun level-places (visit level all)
  "The table for where nodes were when VISIT showed LEVEL last."
  (if (and (= 3 level) (not all))
      (visit-busy-places visit)
      (let ((key (+ (* 2 level) (if all 1 0))) (tables (visit-level-places visit)))
        (or (gethash key tables)
            (setf (gethash key tables) (make-hash-table :test 'eq))))))

(defun same-graph (graph)
  "A graph with the nodes and edges of GRAPH, to add to."
  (flet ((copy (vector) (make-array (length vector) :adjustable t :fill-pointer t
                                                    :initial-contents vector)))
    (make-graph :nodes (copy (graph-nodes graph)) :edges (copy (graph-edges graph))
                :arranged (graph-arranged graph) :heat 0.0)))

;;; Packages and files

(defun part-finder (visit level)
  "A function from a node of VISIT to the package or, at LEVEL 2, the file that it is in. A cube
stands for itself. NIL for the project."
  (let ((above (make-hash-table :test 'eq)) (files (make-hash-table :test 'equal))
        (homes (make-hash-table :test 'equal)) (packages (make-hash-table :test 'equal))
        (known (make-hash-table :test 'eq)) (project (visit-project visit)))
    (loop for edge across (graph-edges (visit-graph visit))
          for from = (edge-from edge)
          for to = (edge-to edge)
          when (member (edge-kind edge) '(:syntax :method))
            do (setf (gethash to above) from)
               (when (eq :file (node-kind to))
                 (setf (gethash (cons (node-label from) (node-file to)) files) to))
               (when (eq :package (node-kind to))
                 (setf (gethash (node-label to) packages) to)))
    (labels ((home (definition)
               ;; IN-PACKAGE may have used a nickname.
               (let ((name (definition-package definition)))
                 (or (gethash name homes)
                     (setf (gethash name homes) (string-downcase (package-home project name))))))
             (up (node)
               (cond ((or (null node) (eq :project (node-kind node))) nil)
                     ((or (eq :package (node-kind node))
                          (and (= 2 level) (eq :file (node-kind node))))
                      node)
                     (t (up (gethash node above)))))
             (find-part (node)
               ;; A method hangs from its function, which may be in another file.
               (let* ((definition (node-definition node))
                      (home (and definition (home definition))))
                 (or (and home (= 2 level)
                          (gethash (cons home (definition-file definition)) files))
                     (and home (= 1 level) (gethash home packages))
                     (up node)))))
      (lambda (node)
        (let ((node (definition-of node)))
          (if (cube-p node)
              node
              (multiple-value-bind (part known-p) (gethash node known)
                (if known-p part (setf (gethash node known) (find-part node))))))))))

(defun find-sum (sums from to)
  (cdr (assoc to (gethash from sums))))

(defun package-ties (project graph)
  "What the package definitions in PROJECT say about which package needs which, as a list of
(NODE . NODE)."
  (let ((nodes (make-hash-table :test 'equal)))
    (loop for node across (graph-nodes graph)
          when (eq :package (node-kind node)) do (setf (gethash (node-label node) nodes) node))
    (flet ((named (name) (gethash (string-downcase (package-home project name)) nodes)))
      (loop for pkg in (project-packages project)
            for from = (named (pkg-name pkg))
            append (loop for name in (append (pkg-uses pkg) (pkg-reexports pkg)
                                             (loop for name being the hash-values
                                                     of (pkg-imports pkg)
                                                   collect name))
                         for to = (and name (named name))
                         when (and from to (not (eq from to))) collect (cons from to))))))

(defun add-up (busy visit nodes)
  "Give BUSY its graph for level 1 or 2: the packages, files and cubes in NODES, and one line
for all uses of one by another. The project itself is left out."
  (let* ((whole (visit-graph visit)) (level (busy-level busy)) (part (busy-part busy))
         (graph (make-graph)) (shown (make-hash-table :test 'eq))
         (sums (make-hash-table :test 'eq)) (weights (make-hash-table :test 'eq))
         (root (find :project (graph-nodes whole) :key #'node-kind))
         (parts (remove-if-not (lambda (node)
                                 (and (<= (level-of node) level) (not (eq node root))))
                               (graph-nodes whole))))
    (flet ((show (node)
             (unless (gethash node shown)
               (setf (gethash node shown) t)
               (vector-push-extend node (graph-nodes graph))))
           (sum (from to count)
             (when (and from to (not (eq from to)) (gethash from shown) (gethash to shown)
                        ;; Where there are files, those are what uses each other.
                        (or (= 1 level) (not (find :package (list from to) :key #'node-kind))))
               (let ((edge (or (find-sum sums from to)
                               (let ((edge (make-edge :from from :to to
                                                      :kind (if (cube-p to) :boundary :semantic))))
                                 (vector-push-extend edge (graph-edges graph))
                                 (push (cons to edge) (gethash from sums))
                                 edge))))
                 (incf (gethash edge weights 0) count)))))
      (dolist (node nodes) (when (find node parts) (show node)))
      (loop for edge across (graph-edges whole)
            when (and (eq :file (node-kind (edge-to edge))) (gethash (edge-to edge) shown))
              do (show (edge-from edge)))
      (loop for edge across (graph-edges whole)
            for from = (edge-from edge)
            for to = (edge-to edge)
            do (ecase (edge-kind edge)
                 ((:semantic :boundary) (sum (funcall part from) (funcall part to) 1))
                 ;; A method needs the function that it belongs to.
                 (:method (when (node-definition from)
                            (sum (funcall part to) (funcall part from) 1)))
                 ((:syntax :trail)
                  (when (and (gethash from shown) (gethash to shown))
                    (vector-push-extend edge (graph-edges graph))))))
      (when (= 1 level)
        (loop for (from . to) in (package-ties (visit-project visit) whole)
              do (sum from to 0))))
    ;; Most files use many others, and would end up in a heap.
    (setf (graph-pull graph) 0.15
          (graph-room graph) (if (< (length (graph-nodes graph)) 200) 17.0 6.0)
          (busy-graph busy) graph
          (busy-weights busy) weights
          (busy-others busy) (count-if-not (lambda (node) (gethash node shown)) parts))
    busy))

(defun part-counter (busy)
  "A function that counts samples like COUNT-SAMPLES, for the packages or files in BUSY."
  (let ((sums (make-hash-table :test 'eq)) (above (make-hash-table :test 'eq))
        (part (busy-part busy)))
    (loop for edge across (graph-edges (busy-graph busy))
          do (if (eq :syntax (edge-kind edge))
                 (setf (gethash (edge-to edge) above) (edge-from edge))
                 (push (cons (edge-to edge) edge) (gethash (edge-from edge) sums))))
    (flet ((edge (from to)
             (or (find-sum sums from to)
                 ;; A dependency calling back shares the line of the call into it.
                 (and (cube-p from) (find-sum sums to from))
                 (let ((edge (make-edge :from from :to to
                                        :kind (if (or (cube-p from) (cube-p to))
                                                  :boundary
                                                  :semantic))))
                   (push (cons to edge) (gethash from sums))
                   edge))))
      (lambda (paths)
        (let ((edges (make-hash-table :test 'eq)) (nodes (make-hash-table :test 'eq))
              (own (make-hash-table :test 'eq)) (total 0))
          (loop for (count . path) in paths
                for parts = (remove nil (mapcar part path))
                when parts
                  do (incf total count)
                     (incf (gethash (first (last parts)) own 0) count)
                     (dolist (node (remove-duplicates
                                    (append parts
                                            (loop for node in parts
                                                  for package = (gethash node above)
                                                  when package collect package))))
                       (incf (gethash node nodes 0) count))
                     (dolist (edge (remove-duplicates
                                    (loop for (from to) on parts
                                          when (and to (not (eq from to)))
                                            collect (edge from to))))
                       (incf (gethash edge edges 0) count)))
          (values edges nodes total own))))))

(defun start-adding-up (visit busy)
  "Have the timings of VISIT count for the packages or files in BUSY."
  (let ((profile (visit-profile visit)))
    (when profile
      (clrhash (profile-shown profile))
      (setf (profile-view profile) (part-counter busy))
      (measure (visit-graph visit) profile))))

(defun stop-adding-up (visit busy)
  (let ((profile (busy-profile busy)))
    (when profile
      (clrhash (profile-shown profile))
      (setf (profile-view profile) nil)
      (when (eq profile (visit-profile visit)) (measure (visit-graph visit) profile)))))

(defun describe-sums (visit node)
  "What the package or file NODE uses and what uses it, most often first, or NIL."
  (let ((weights (and (visit-busy visit) (busy-weights (visit-busy visit)))))
    (when weights
      (flet ((names (here there)
               (let* ((edges (sort (loop for edge being the hash-keys of weights
                                         when (eq node (funcall here edge)) collect edge)
                                   #'> :key (lambda (edge) (gethash edge weights)))))
                 (and edges
                      (format nil "~{~A~@[ ~D~]~^, ~}~:[~;, ...~]"
                              (loop for edge in edges
                                    repeat 4
                                    for weight = (gethash edge weights)
                                    collect (node-label (funcall there edge))
                                    ;; Only the package definition says so.
                                    collect (and (plusp weight) weight))
                              (nthcdr 4 edges))))))
        (let ((uses (names #'edge-from #'edge-to)) (users (names #'edge-to #'edge-from)))
          (and (or uses users)
               (format nil "~@[uses ~A~]~:[~;; ~]~@[used by ~A~]" uses (and uses users) users)))))))

;;; Forms

(defun expand-forms (graph depth selected)
  "Show the forms in the definitions of GRAPH, up to DEPTH inside each other, first in the file
of the node SELECTED. Returns NIL if that is all there is, :DEEPER if there are more inside
those, or :FULL if there is no room for more. The second value is how many definitions are
complete to that depth, and the third how many there are."
  (let* ((texts (make-hash-table :test 'equal)) (left *form-limit*) (deeper nil) (done 0)
         (definitions (remove-if-not #'definition-node-p (graph-nodes graph)))
         (near (and selected (node-file selected))))
    (flet ((near-p (node) (equal near (node-file node))))
      (loop for node across (concatenate 'vector (remove-if-not #'near-p definitions)
                                         (remove-if #'near-p definitions))
            for definition = (node-definition node)
            for file = (definition-file definition)
            do (multiple-value-bind (count more) (count-forms definition depth)
                 (when more (setf deeper t))
                 (cond ((zerop count) (incf done))
                       ((<= count left)
                        (decf left count)
                        (incf done)
                        (expand-node graph node
                                     :depth depth
                                     :text (or (gethash file texts)
                                               (setf (gethash file texts) (file-text file)))))))))
    (values (cond ((< done (length definitions)) :full) (deeper :deeper))
            done (length definitions))))

(defun show-forms (busy selected)
  (let ((graph (busy-graph busy)))
    (setf (busy-cut busy)
          (multiple-value-list (expand-forms graph (- (busy-level busy) 3) selected)))
    (cond ((> (length (graph-nodes graph)) (+ *form-limit* *large-graph*))
           (setf (graph-heat graph) 0.0))
          (t (setf (graph-heat graph) 0.8)
             (settle-soon graph)))))

;;; Going from one level to another

(defun choose-for-level (visit level)
  "What to select in VISIT at LEVEL: the selection, what it is in, or what was selected in that
before the user went to a level that doesn't have it."
  (let* ((selected (and (visit-selected visit) (definition-of (visit-selected visit))))
         (chosen (visit-chosen visit))
         (node (if (and chosen (eq selected (car chosen))) (cdr chosen) selected))
         (new (and node (if (<= (level-of node) level)
                            node
                            (funcall (part-finder visit level) node)))))
    (setf (visit-chosen visit) (and new (cons new node)))
    new))

(defun show-level (app level)
  "Show the whole project at LEVEL."
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (level (if (and (= 2 level) (not (has-files-p visit)))
                    (if (< (visit-level visit) 2) 3 1)
                    level)))
    (leave-circle visit)
    (setf (visit-marks visit) nil
          (visit-away visit) nil)
    (let ((new (choose-for-level visit level)))
      (setf (visit-level visit) level
            (visit-selected visit) new)
      (refresh-busy visit)
      (setf (app-hover app) nil)
      (reset-view app)
      (select app new)
      (say app "~A" (describe-level visit)))))

(defun describe-level (visit)
  (let ((level (visit-level visit)))
    (destructuring-bind (&optional cut (done 0) (all 0))
        (and (visit-busy visit) (busy-cut (visit-busy visit)))
      (format nil "~A. ~@[~A~]"
              (case level
                (1 "Packages and dependencies")
                (2 "Packages and files")
                (3 "Definitions")
                (4 "The forms in each definition")
                (t (format nil "Forms up to ~D inside each other" (- level 3))))
              (cond ((eq :full cut)
                     (format nil "There is room for those of ~D of ~D definitions, first the file ~
                                  of the selection. [ shows less" done all))
                    ((= 1 level) "] shows more")
                    ((and (> level 3) (null cut)) "That is all there is. [ shows less")
                    (t "[ shows less, ] shows more"))))))

(setf *command-group* "Moving within a project")

(defcommand less-detail ("[") (app)
  "Show less detail: only files and packages, then only packages"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (cond ((visit-circle visit) (show-level app (visit-level visit)))
          ((and (visit-marks visit) (< (visit-level visit) 3)) (show-level app (visit-level visit)))
          ((= 1 (visit-level visit)) (say app "These are the packages. ] shows more"))
          (t (show-level app (1- (visit-level visit)))))))

(defcommand more-detail ("]") (app)
  "Show more detail: files, then definitions, then the forms in them"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (busy (visit-busy visit)) (level (visit-level visit)))
    (cond ((visit-circle visit) (error "This is for the whole project. y goes there"))
          ((and (> level 3) busy (eq :full (first (busy-cut busy))))
           (error "There is no room for more. + shows all of the selected definition"))
          ((and (> level 3) busy (null (first (busy-cut busy))))
           (error "There is nothing more inside the forms"))
          (t (show-level app (1+ level))))))
