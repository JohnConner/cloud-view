(in-package :ast-graph)

;;; Going into a file or a definition: only what is in the file, or what the definition
;;; uses, as a drawing that reads from left to right. With timings on screen that is only
;;; what took time. What leads out of a file ends at the other file or project.
;;;
;;; This is a flat view, see SHOW-VIEW, with lines of its own.

(defparameter *inside-key* "z")
(defparameter *inside-least* 0.005 "Code with a smaller share of the time is left out.")
(defparameter *inside-rows* 24 "How many names to put above each other.")

(defstruct inside
  center                                ; the node of the file or definition
  all                                   ; true to show also what took no time
  (levels '())                          ; the LEVELs to go back out to, innermost first
  profile                               ; the one it was drawn for
  signature                             ; see PROFILE-SIGNATURE
  (others 0)                            ; how many nodes are left out
  (names (make-hash-table :test 'eq))   ; see LONGER-NAMES and SHORTEN-METHODS
  inner                                 ; function: whether a node belongs to it
  place                                 ; function: the node that stands for a node, or NIL
  loop                                  ; the RECURSION that the center belongs to, or NIL
  part                                  ; or the one that it was gone into from
  (curves '())                          ; list of CURVEs, for lines that lead back in a loop
  (loops '())                           ; see LOOP-SIGNATURE
  (edges (make-hash-table :test 'eq)))  ; node -> list of (NODE . EDGE) for lines from it

(defstruct curve
  "A line from a node back to one further left, in an arc above the rest."
  from to
  top) ; how high it goes

(defstruct level
  "What was on screen before going in."
  name       ; of the file or definition, or NIL
  center     ; its node, or NIL
  again      ; function that draws it in a VISIT, or NIL for the whole project
  camera selected)

(defun current-inside (visit)
  "The INSIDE that VISIT shows, or NIL."
  (and visit (view-shown-p visit *inside-key*) (circle-about (visit-circle visit))))

(defun scope-node (visit)
  "What the timings in VISIT should be beneath: the selection, or what the user went into."
  (let ((inside (current-inside visit)))
    (if inside (inside-center inside) (visit-selected visit))))

(defun current-node (visit node)
  "NODE, or what stands for the same in the graph of VISIT if that was read again."
  (and node
       (if (find node (graph-nodes (visit-graph visit)))
           node
           (find-same-node (definition-of node) (visit-graph visit)))))

(defun in-center-p (inside node)
  "True if NODE is what INSIDE shows, or part of the loop that it shows."
  (or (eq node (inside-center inside))
      (and (inside-loop inside) (member node (recursion-members (inside-loop inside))) t)))

(defun in-part-p (inside node)
  "True if INSIDE shows only one definition of a loop, and NODE is another one."
  (and (inside-part inside) (not (eq node (inside-center inside)))
       (member node (recursion-members (inside-part inside))) t))

(defun in-file-p (node file)
  (and (node-definition node) (null (node-owner node)) (equal (node-file node) (node-file file))))

(defun flow-edge (inside from to)
  "The line between two nodes of the drawing."
  (or (cdr (assoc to (gethash from (inside-edges inside))))
      (let ((edge (make-edge :from from :to to
                             :kind (cond ((cube-p to) :boundary)
                                         ((hub-p from) :syntax)
                                         (t :semantic)))))
        (push (cons to edge) (gethash from (inside-edges inside)))
        edge)))

(defun home-files (graph)
  "A function from a node of GRAPH to the node of the file that it is in, or NIL."
  (let ((files (make-hash-table :test 'equal)))
    (loop for node across (graph-nodes graph)
          when (eq :file (node-kind node)) do (setf (gethash (node-file node) files) node))
    (lambda (node) (values (gethash (node-file node) files)))))

(defun inside-label (visit node)
  "The label of NODE, with its directory for a file when VISIT shows the inside of something
in a project that has several files of that name."
  (let ((inside (current-inside visit)))
    (or (and inside (gethash node (inside-names inside))) (node-label node))))

(defun longer-names (graph)
  "File node -> label with the directory, for the files in GRAPH that share their name."
  (let ((files (remove :file (graph-nodes graph) :key #'node-kind :test-not #'eq))
        (names (make-hash-table :test 'eq)))
    (loop for node across files
          when (< 1 (count (node-label node) files :key #'node-label :test #'string=))
            do (setf (gethash node names)
                     (format nil "~@[~A/~]~A"
                             (first (last (pathname-directory (node-file node))))
                             (node-label node))))
    names))

(defun prepare-inside (inside graph profile)
  "Find out what belongs to INSIDE, and what stands for the rest."
  (setf (inside-names inside) (longer-names graph)
        (values (inside-loop inside) (inside-part inside)) (loop-shown inside profile)
        (inside-loops inside) (loop-signature profile))
  (let ((center (inside-center inside)) (home (home-unless-open inside graph)))
    (multiple-value-bind (inner place)
        (ecase (group-of center)
          (:file
           (values (lambda (node) (in-file-p node center))
                   (lambda (node)
                     (if (or (cube-p node) (in-file-p node center)) node (funcall home node)))))
          (:project
           (values (lambda (node) (eq :file (node-kind node)))
                   (lambda (node) (if (cube-p node) node (funcall home node)))))
          (:trail
           ;; What the other project uses itself, and only the files of what that uses.
           (let ((entries (make-hash-table :test 'eq)))
             (dolist (node (append (written-entries graph center)
                                   (and profile (measured-entries center profile))))
               (setf (gethash node entries) t))
             (values (lambda (node) (or (gethash node entries) (eq :file (node-kind node))))
                     (lambda (node)
                       (if (or (cube-p node) (gethash node entries)) node (funcall home node))))))
          (:definition
           (values (constantly t) #'identity)))
      (when (and profile (not (inside-all inside)) (not (eq :definition (group-of center))))
        (setf (values inner place) (with-loops center profile inner place)))
      (setf (inside-inner inside) (lambda (node)
                                    (and node (not (eq node center)) (not (cube-p node))
                                         (funcall inner node)))
            (inside-place inside) place))))

(defun loop-shown (inside profile)
  "The RECURSION in PROFILE that INSIDE shows, or as a second value the one that it shows only
one definition of, because the user came from the loop."
  (let* ((center (inside-center inside)) (recursion (loop-of profile center)))
    (cond ((null recursion) nil)
          ((and (not (eq center (recursion-head recursion)))
                (find-if (lambda (level) (member (level-center level) (recursion-members recursion)))
                         (inside-levels inside)))
           (values nil recursion))
          (t recursion))))

(defun home-unless-open (inside graph)
  "Like HOME-FILES, but what is in a file that the user came through stands for itself. Files
often use each other, and going back and forth between them would never end."
  (let ((home (home-files graph)) (open (mapcar #'level-center (inside-levels inside))))
    (lambda (node)
      (let ((file (funcall home node)))
        (if (and file (member file open) (node-definition node)) node file)))))

(defun with-loops (center profile inner place)
  "INNER and PLACE from PREPARE-INSIDE, changed so that code in PROFILE that calls itself
around corners is one node: the definition it recurses on. Going from file to file through
the same loop again and again says nothing."
  (flet ((loop-head (node)
           (let ((recursion (and (not (cube-p node)) (loop-of profile node))))
             (and recursion
                  (let ((head (recursion-head recursion)))
                    (if (eq :file (group-of center))
                        (cond ((in-file-p head center) head)
                              ;; The part of a loop that is in this file stays as it is.
                              ((in-file-p node center) nil)
                              ((rest (files-of recursion)) head))
                        ;; What stays within one file shows inside that file.
                        (and (rest (files-of recursion)) head)))))))
    (values (lambda (node)
              (let ((head (loop-head node)))
                (cond ((null head) (funcall inner node))
                      ((eq :file (group-of center)) (and (eq node head) (funcall inner node)))
                      (t (eq node head)))))
            (lambda (node) (or (loop-head node) (funcall place node))))))

(defun loop-signature (profile)
  "Something that is not EQUAL any more when PROFILE has other loops."
  (and profile
       (sort (loop for node being the hash-keys of (profile-recursions profile)
                     using (hash-value recursion)
                   when (and (eq node (recursion-head recursion)) (rest (recursion-members recursion)))
                     collect (cons (node-id-text node) (length (recursion-members recursion))))
             #'string< :key #'car)))

(defun node-id-text (node)
  (format nil "~A ~A:~A" (node-label node) (node-file node) (node-line node)))

(defun group-of (center)
  "The kind of view that shows what is in CENTER."
  (cond ((member (node-kind center) '(:file :project :trail)) (node-kind center))
        ((node-definition center) :definition)))

(defun measured-entries (center profile)
  "The definitions that ran straight from the project behind the cube CENTER."
  (let ((entries (make-hash-table :test 'eq)))
    (dolist (paths (list (profile-paths profile)
                         (and (profile-comparison profile)
                              (comparison-paths (profile-comparison profile)))))
      (loop for (nil . path) in paths
            do (loop for (caller callee) on (cons center path)
                     when (and callee (eq caller center) (not (cube-p callee)))
                       do (setf (gethash callee entries) t))))
    (loop for node being the hash-keys of entries collect node)))

(defvar *written-entries* (make-hash-table :test 'eq #+sbcl :weakness #+sbcl :key)
  "Cube of a project on the trail -> what that project uses here.")

(defun written-entries (graph cube)
  "The definitions in GRAPH that the source of the project behind CUBE uses."
  (multiple-value-bind (entries known) (gethash cube *written-entries*)
    (if known
        entries
        (setf (gethash cube *written-entries*) (find-written-entries graph cube)))))

(defun find-written-entries (graph cube)
  (let* ((user (visit-project (node-visit cube))) (keys (make-hash-table :test 'equal))
         (nodes (remove-if-not #'definition-node-p (graph-nodes graph)))
         (homes (make-hash-table :test 'equal)))
    (dolist (one (users-in user (remove nil (project-definitions user)
                                        :key #'definition-dependency-uses)))
      (dolist (key (user-uses one)) (setf (gethash key keys) t)))
    (loop for node across nodes
          for definition = (node-definition node)
          for package = (definition-package definition)
          for home = (or (gethash package homes)
                         (let ((pkg (gethash package *package-index*)))
                           ;; It may be a nickname.
                           (setf (gethash package homes) (if pkg (pkg-name pkg) package))))
          when (and (definition-name definition) (not (eq :method (definition-kind definition)))
                    (gethash (cons home (definition-name definition)) keys))
            collect node)))

;;; Time

(defun flow-counter (inside)
  "A function that counts samples like COUNT-SAMPLES, for the lines inside."
  (let ((definition-p (eq :definition (group-of (inside-center inside)))))
    (lambda (paths)
      (let ((edges (make-hash-table :test 'eq)) (nodes (make-hash-table :test 'eq)) (total 0)
            (own (make-hash-table :test 'eq)))
        (loop for (count . path) in paths
              do (multiple-value-bind (seen-nodes seen-edges counts)
                     (if definition-p (flow-beneath inside path) (flow-through inside path))
                   (when counts (incf total count))
                   (let ((last (funcall (inside-place inside) (first (last path)))))
                     (when (member last seen-nodes) (incf (gethash last own 0) count)))
                   (dolist (node seen-nodes) (incf (gethash node nodes 0) count))
                   (dolist (edge seen-edges) (incf (gethash edge edges 0) count))))
        (values edges nodes total own)))))

(defun flow-through (inside path)
  "The nodes and lines that PATH goes through in a file or a project. Time that comes from
elsewhere enters at the center."
  (let ((center (inside-center inside)) (nodes '()) (edges '()) (previous nil))
    (dolist (node path)
      (let ((node (if (eq node center) nil (funcall (inside-place inside) node))))
        (cond ((funcall (inside-inner inside) node)
               (pushnew node nodes)
               (unless (eq node previous)
                 (pushnew (flow-edge inside (or previous center) node) edges))
               (setf previous node))
              (t
               (when (and node previous)
                 (pushnew node nodes)
                 (pushnew (flow-edge inside previous node) edges))
               (setf previous nil)))))
    (values (and nodes (cons center nodes)) edges t)))

(defun flow-beneath (inside path)
  "The nodes that the definition calls in PATH, and the lines to them. If it calls itself
around corners, that is what the whole loop calls. The third value is false if it isn't in
PATH."
  (let* ((nodes '()) (edges '())
         (path (member-if (lambda (node) (in-center-p inside node)) path)))
    (when path (push (first path) nodes))
    (loop for (caller callee) on path
          when (and callee (not (eq callee caller)) (in-center-p inside caller))
            do (pushnew callee nodes)
               (pushnew (flow-edge inside caller callee) edges))
    (when path (pushnew (inside-center inside) nodes))
    (values nodes edges (and path t))))

(defun measured-flow (inside profile)
  "What took enough time to be shown inside, as a table from nodes to shares, a list of the
lines between them, and a table from lines to shares."
  (let ((count (flow-counter inside)) (shares (make-hash-table :test 'eq)) (lines '())
        (times (make-hash-table :test 'eq)))
    (dolist (paths (list (profile-paths profile)
                         (and (profile-comparison profile)
                              (comparison-paths (profile-comparison profile)))))
      (multiple-value-bind (edges nodes total) (funcall count paths)
        (loop for node being the hash-keys of nodes using (hash-value count)
              for share = (/ (float count 1.0) (max 1 total))
              when (> share *inside-least*)
                do (setf (gethash node shares) (max share (gethash node shares 0.0))))
        (loop for edge being the hash-keys of edges using (hash-value count)
              for share = (/ (float count 1.0) (max 1 total))
              do (pushnew edge lines)
                 (setf (gethash edge times) (max share (gethash edge times 0.0))))))
    (values shares (remove-if-not (lambda (edge) (and (gethash (edge-from edge) shares)
                                                      (gethash (edge-to edge) shares)))
                                  lines)
            times)))

(defun profile-signature (profile)
  "Something that is not EQUAL any more when PROFILE shows other samples."
  (and profile
       (list (profile-measure profile) (profile-recent profile) (profile-comparison profile)
             (profile-samples profile) (profile-seconds profile))))

(defun watch-flow (visit inside)
  "Have the profile of VISIT count for the lines inside."
  (let ((old (inside-profile inside)) (profile (visit-profile visit)))
    (when (and old (not (eq old profile))) (setf (profile-view old) nil))
    (setf (inside-profile inside) profile)
    (when profile
      (clrhash (profile-shown profile))
      (setf (profile-view profile) (flow-counter inside))
      (measure (visit-graph visit) profile)
      (set-scope (visit-graph visit) profile (inside-center inside)))
    (setf (inside-signature inside) (profile-signature profile))))

(defun stop-watching (visit inside)
  "The profiles show the whole project again."
  (dolist (profile (remove-duplicates (list (inside-profile inside) (visit-profile visit))))
    (when (and profile (profile-view profile))
      (setf (profile-view profile) nil)
      (clrhash (profile-shown profile))
      (when (eq profile (visit-profile visit)) (measure (visit-graph visit) profile)))))

;;; What the source says

(defun written-flow (inside graph)
  "All nodes inside, and the lines between them, from the source."
  (let* ((center (inside-center inside)) (group (group-of center))
         (place (inside-place inside)) (inner (inside-inner inside))
         (nodes (make-hash-table :test 'eq)) (order '())
         (used (make-hash-table :test 'eq)) (lines (make-hash-table :test 'eq)))
    (flet ((note (node)
             (unless (gethash node nodes) (setf (gethash node nodes) t) (push node order)))
           (inner-p (node) (funcall inner node)))
      (note center)
      (loop for node across (graph-nodes graph)
            when (and (not (eq group :definition)) (inner-p node)
                      ;; Of a dependency only what is used, and the files that lead to.
                      (not (and (eq group :trail) (eq :file (node-kind node)))))
              do (note node))
      (loop for edge across (graph-edges graph)
            for from = (and (use-edge-p edge)
                            (if (eq group :definition)
                                (and (in-center-p inside (edge-from edge)) (edge-from edge))
                                (funcall place (edge-from edge))))
            when (and from (or (eq group :definition) (inner-p from))
                      (or (not (eq group :trail)) (node-definition from)))
              do (let ((to (funcall place (edge-to edge))))
                   (when (and to (not (eq to from)) (not (eq to center)))
                     (note from)
                     (when (inner-p to) (setf (gethash to used) t))
                     (note to)
                     (setf (gethash (flow-edge inside from to) lines) t))))
      (unless (eq group :definition)
        (dolist (node order)
          (when (and (inner-p node)
                     (or (not (gethash node used)) (and (eq group :trail) (node-definition node))))
            (setf (gethash (flow-edge inside center node) lines) t))))
      (values (nreverse order) (loop for line being the hash-keys of lines collect line)))))

;;; The drawing

(defun distances (center next)
  "A table from the nodes that CENTER leads to through the table NEXT to how far away
they are."
  (let ((found (make-hash-table :test 'eq)))
    (setf (gethash center found) 0)
    (loop with ring = (list center)
          for number from 1
          while ring
          do (setf ring (loop for node in ring
                              append (loop for other in (gethash node next)
                                           unless (gethash other found)
                                             collect other
                                             and do (setf (gethash other found) number)))))
    found))

(defun way-costs (center lines shares)
  "A table from the nodes that CENTER leads to through LINES to how long the way there is,
where a line is the shorter the more time is in it. SHARES says how much that is."
  (let ((costs (make-hash-table :test 'eq)))
    (setf (gethash center costs) 0.0)
    (loop for changed = nil
          do (dolist (line lines)
               (let ((from (gethash (edge-from line) costs)) (to (gethash (edge-to line) costs)))
                 (when from
                   (let ((cost (+ from (/ (max 0.001 (gethash line shares 0.0))))))
                     (when (or (null to) (< cost (- to 0.001)))
                       (setf (gethash (edge-to line) costs) cost changed t))))))
          while changed)
    costs))

(defun flow-columns (center nodes lines &key (outside-p (constantly nil))
                                          (shares (make-hash-table :test 'eq)))
  "NODES as a list of columns, each to the right of what leads there. Those that pass
OUTSIDE-P are in the last one. SHARES is a table from lines to the time in them."
  (let ((next (make-hash-table :test 'eq)) (column (make-hash-table :test 'eq))
        (inner (remove-if outside-p nodes)))
    (dolist (line lines)
      (unless (funcall outside-p (edge-to line))
        (push (edge-to line) (gethash (edge-from line) next))))
    (flet ((widest () (loop for number being the hash-values of column maximize number))
           (groups () (components inner (lambda (node) (gethash node next)))))
      (let ((distances (distances center next)) (costs (way-costs center lines shares))
            (group-of (make-hash-table :test 'eq)))
        ;; Code that calls itself around a corner goes from left to right as well, along
        ;; the way that took the most time, so leave out what leads back.
        (dolist (group (groups)) (dolist (node group) (setf (gethash node group-of) group)))
        (dolist (node inner)
          (setf (gethash node next)
                (remove-if (lambda (other)
                             (and (eq (gethash node group-of) (gethash other group-of))
                                  (<= (gethash other costs 0) (gethash node costs 0))))
                           (gethash node next))))
        ;; As far right as the longest way there.
        (loop for (node) in (reverse (groups))
              for here = (gethash node column (if (eq node center) 0 1))
              do (setf (gethash node column) here)
                 (dolist (other (gethash node next))
                   (setf (gethash other column) (max (1+ here) (gethash other column 1)))))
        (when (> (widest) 7)
          ;; Too wide to read, so take the shortest way.
          (dolist (node inner)
            (setf (gethash node column) (gethash node distances 1)))))
      (let ((last (1+ (widest))))
        (dolist (node nodes)
          (when (funcall outside-p node) (setf (gethash node column) last)))
        (loop for number from 0 to last
              for here = (remove number nodes :test-not #'eql
                                              :key (lambda (node) (gethash node column)))
              when here collect here)))))

(defun leads-back-p (circle edge)
  "True if CIRCLE shows a loop and EDGE is one of the lines left out by FORWARD-LINES."
  (let ((inside (circle-about circle)))
    (and (inside-p inside) (inside-loop inside)
         (<= (node-x (edge-to edge)) (node-x (edge-from edge))))))

(defun forward-lines (inside lines columns)
  "Those of LINES that lead to the right in COLUMNS. INSIDE gets a CURVE for each that leads
back to where the loop begins."
  (flet ((column (node) (position node columns :test #'member)))
    (setf (inside-curves inside)
          (loop for line in (sort (remove (inside-center inside) lines
                                          :key #'edge-to :test-not #'eq)
                                  #'< :key (lambda (line) (column (edge-from line))))
                collect (make-curve :from (edge-from line) :to (edge-to line))))
    (remove-if-not (lambda (line) (< (column (edge-from line)) (column (edge-to line)))) lines)))

(defun raise-curves (inside places)
  "Have the curves go above all that is in the loop at PLACES, each higher than the one
before."
  (let ((top (loop for (node nil y) in places
                   when (in-center-p inside node) maximize y))
        (room (max 1.0 (/ (- (reduce #'max places :key #'third) (reduce #'min places :key #'third))
                          12.0))))
    (loop for curve in (inside-curves inside)
          for height from (* 1.4 room) by (* 0.9 room)
          do (setf (curve-top curve) (+ top height)))))

(defun shorten-methods (inside nodes profile)
  "Leave the specializers out of the names of methods where that is clear, and for what
the view is about: the center, and what a loop is named after."
  (let ((methods (remove-if-not (lambda (node)
                                  (and (node-definition node)
                                       (eq :method (definition-kind (node-definition node)))))
                                nodes)))
    (flet ((short (node) (string-downcase (definition-name (node-definition node)))))
      (dolist (node methods)
        (when (or (eq node (inside-center inside))
                  (and (recursive-p profile node) (loop-of profile node))
                  (= 1 (count (short node) nodes :test #'string-equal
                                                 :key (lambda (other)
                                                        (if (member other methods)
                                                            (short other)
                                                            (node-label other))))))
          (setf (gethash node (inside-names inside)) (short node)))))))

(defun flow-places (columns &optional (loop-p (constantly nil)))
  "Places as a list of lists like (NODE X Y) for COLUMNS, the first of each at the top. What
passes LOOP-P has more room, because all in a loop is busy and close together."
  (let ((parts (loop for column in columns
                     append (loop while column
                                  collect (loop repeat *inside-rows*
                                                while column collect (pop column)))))
        (room 1.0))
    (labels ((height (node)
               (cond ((cube-p node) 2.6) ((funcall loop-p node) room) (t 1.0)))
             (tallest () (reduce #'max parts :key (lambda (part) (reduce #'+ part :key #'height)))))
      (setf room (max 1.0 (/ (tallest) 12.0)))
      (let ((gap (/ (* 1.6 (max 8.0 (tallest))) (max 2 (1- (length parts))))))
        (loop for part in parts
              for x from 0.0 by gap
              for number from 0
              for looping = (funcall loop-p (first part))
              ;; A long name should not run into the node to its right.
              for lower = (* (mod number 3) (if looping room 1/3))
              append (let ((y (- (/ (reduce #'+ part :key #'height) 2.0) lower)))
                       ;; Leave room for the legend below.
                       (when looping (incf y (* 3 room)))
                       (loop for node in part
                             collect (list node x (- y (/ (height node) 2.0)))
                             do (decf y (height node)))))))))

(defun inside-title (inside shown profile quiet)
  "QUIET is true if nothing took enough time to be shown alone."
  (format nil "~{~A > ~}~@[~A by ~]~A~@[ (~A)~]~@[: ~A~]"
          (reverse (remove nil (mapcar #'level-name (inside-levels inside))))
          (and (eq :trail (node-kind (inside-center inside))) "Used")
          (or (gethash (inside-center inside) (inside-names inside))
              (node-label (inside-center inside)))
          (let ((recursion (inside-loop inside)))
            (and recursion
                 (format nil "~:[loop~;calls itself~], ~D functions~@[, up to ~D deep~]"
                         (recursion-called-again recursion)
                         (length (recursion-members recursion))
                         (depth-of recursion))))
          (cond ((plusp (inside-others inside))
                 (format nil "~D of ~D shown" shown (+ shown (inside-others inside))))
                (quiet (format nil "all ~D, none with ~,1F%" shown (* 100 *inside-least*)))
                ((and profile (inside-all inside)) (format nil "all ~D" shown)))))

(defun draw-inside (visit center all levels)
  "Show in VISIT what is in the file or project CENTER, what the definition CENTER uses, or
what the project behind the cube CENTER uses here."
  (let* ((graph (visit-graph visit)) (profile (visit-profile visit))
         (inside (make-inside :center center :all all :levels levels))
         (shares (make-hash-table :test 'eq)) (times (make-hash-table :test 'eq))
         (selected (visit-selected visit)))
    ;; Pieces of syntax trees are in the way of telling what is where.
    (leave-circle visit)
    (contract-all graph)
    (prepare-inside inside graph profile)
    (multiple-value-bind (nodes lines) (written-flow inside graph)
      (when profile
        (multiple-value-bind (measured busy busy-times) (measured-flow inside profile)
          (setf shares measured times busy-times)
          (let ((others (set-difference (loop for node being the hash-keys of measured collect node)
                                        nodes)))
            (cond ((or all (< (hash-table-count measured) 2))
                   (setf nodes (append nodes others) lines (union lines busy)))
                  (t (let ((shown (append (remove-if-not (lambda (node) (gethash node measured))
                                                         nodes)
                                          others)))
                       (setf (inside-others inside) (- (+ (length nodes) (length others))
                                                       (length shown))
                             nodes shown lines busy)))))))
      (when (null (rest nodes))
        (error "~A ~:[uses nothing in this project~;has nothing in it~]" (node-label center)
               (hub-p center)))
      ;; The busiest at the top, and otherwise as in the file.
      (let ((columns (mapcar (lambda (column)
                               (stable-sort (stable-sort (copy-list column) #'< :key #'node-line)
                                            #'> :key (lambda (node) (gethash node shares 0.0))))
                             (flow-columns
                              center nodes lines
                              :shares times
                              :outside-p
                              (cond ((inside-loop inside)
                                     (lambda (node) (not (in-center-p inside node))))
                                    ((eq :definition (group-of center)) (constantly nil))
                                    (t (lambda (node)
                                         (not (or (eq node center)
                                                  (funcall (inside-inner inside) node))))))))))
        ;; In a loop, lines that lead back would only cross the others.
        (when (inside-loop inside) (setf lines (forward-lines inside lines columns)))
        (shorten-methods inside nodes profile)
        (show-view visit *inside-key*
                   (let ((places (flow-places columns (if (inside-loop inside)
                                                          (lambda (node) (in-center-p inside node))
                                                          (constantly nil)))))
                     (raise-curves inside places)
                     places)
                   lines
                   :title (inside-title inside (1- (length nodes)) profile
                                        (and profile (< (hash-table-count shares) 2)))
                   :again (lambda (visit)
                            (let ((center (current-node visit center)))
                              (when center (draw-inside visit center all levels))))))
      (setf (circle-about (visit-circle visit)) inside
            (visit-selected visit) (or (find selected nodes) center))
      (watch-flow visit inside))
    inside))

(defun refresh-inside (visit)
  "Draw the inside again if the timings show other code by now. Call once a frame."
  (let ((inside (current-inside visit)))
    (when inside
      (let* ((profile (visit-profile visit)) (signature (profile-signature profile))
             (old (inside-signature inside)))
        (unless (and (eq profile (inside-profile inside)) (equal signature old))
          (setf (inside-signature inside) signature)
          (when (or (not (eq profile (inside-profile inside)))
                    (not (equal (subseq signature 0 3) (subseq old 0 3)))
                    (not (equal (loop-signature profile) (inside-loops inside)))
                    (loop for node being the hash-keys
                            of (measured-flow inside profile)
                            thereis (not (find node (graph-nodes (shown-graph visit))))))
            (draw-inside visit (inside-center inside) (inside-all inside)
                         (inside-levels inside))))))))

;;; Going in and out

(defun camera-state (app)
  (finish-gliding app)
  (list (app-rot-x app) (app-rot-y app) (app-distance app) (app-auto-fit app)
        (app-center app) (app-pan app) (app-focus app) (app-focus-size app)
        (app-magnification app) (app-roll app)))

(defun restore-camera (app visit state)
  (reset-view app)
  (destructuring-bind (rot-x rot-y distance auto-fit center pan focus focus-size magnification
                       roll)
      state
    (setf (app-rot-x app) rot-x (app-rot-y app) rot-y (app-distance app) distance
          (app-magnification app) magnification (app-roll app) roll
          (app-auto-fit app) auto-fit (app-center app) center (app-pan app) pan
          (app-focus app) (and focus (current-node visit focus))
          (app-focus-size app) focus-size)))

(defun current-level (app visit)
  "What is on screen, to come back to it."
  (let ((inside (current-inside visit)) (circle (visit-circle visit)))
    (make-level :center (and inside (inside-center inside))
                :name (and inside (not (member (node-kind (inside-center inside))
                                               '(:trail :project)))
                           (inside-label visit (inside-center inside)))
                :camera (camera-state app) :selected (visit-selected visit)
                :again (cond ((null circle) nil)
                             ((circle-key circle) (circle-again circle))
                             (t (let ((center (circle-center circle)) (steps (circle-steps circle)))
                                  (lambda (visit)
                                    (draw-circle-around visit (current-node visit center)
                                                        steps))))))))

(defun can-go-in-p (node)
  (and node (group-of (definition-of node))))

(defun go-in (app node)
  "Show only what is in NODE: a file, a definition, the project, or the cube of the project
that the user came from."
  (let* ((visit (current-visit app)) (inside (current-inside visit))
         (chosen (current-node visit (and node (definition-of node))))
         (recursion (loop-of (visit-profile visit) chosen))
         (in-loop (and inside (inside-loop inside) (in-center-p inside chosen)))
         ;; A loop is shown from where it starts, whichever part of it was chosen, and only
         ;; from there one goes on to what a part of it calls.
         (node (if (and recursion (not in-loop)) (recursion-head recursion) chosen))
         (outer (and inside (find node (inside-levels inside) :key #'level-center))))
    (cond ((not (can-go-in-p chosen)) (error "Select a file or a definition"))
          ((and inside (eq chosen (inside-center inside)))
           (say app "This is ~:[what is in~;used by~] ~A. ^ goes back out"
                (eq :trail (node-kind chosen)) (node-label chosen)))
          ((and in-loop (not (leaves-loop-p visit chosen)))
           (say app "~A calls nothing outside the loop that is on screen. RET opens it in Emacs"
                (node-label chosen)))
          ;; The user came through here, so going on would lead around in circles.
          (outer
           (return-to-level app visit outer)
           (when (find chosen (graph-nodes (shown-graph visit))) (select app chosen))
           (say app "Back in ~A, which you came through" (node-label node)))
          (t
           (let ((level (current-level app visit)))
             (handler-bind ((error (lambda (condition)
                                     (declare (ignore condition))
                                     (return-to-level app visit level))))
               (draw-inside visit node nil (cons level (and inside (inside-levels inside)))))
             (reset-view app)
             (select app (or (find chosen (graph-nodes (shown-graph visit))) node)))))))

(defun return-to-level (app visit level)
  (leave-circle visit)
  (when (level-again level) (ignore-errors (funcall (level-again level) visit)))
  (restore-camera app visit (level-camera level))
  (let ((selected (current-node visit (level-selected level))))
    (select app (and selected (find selected (graph-nodes (shown-graph visit)))))))

(setf *command-group* "Moving within a project")

(defcommand go-into ("z") (app)
  "Go into the selected file or function, or show the files of the whole project"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (go-in app (or (selected app)
                   (find :project (graph-nodes (visit-graph visit)) :key #'node-kind)))))

(defun enter-dependency (app visit from)
  "Show in VISIT, which was just opened from the visit FROM, only what is used from there, if
the user was inside something or timings are on screen."
  (let ((cube (find from (graph-nodes (visit-graph visit)) :key #'node-visit))
        (message (app-message app)))
    (when (and cube (or (current-inside from) (visit-profile visit)))
      (handler-case (draw-inside visit cube nil '())
        (error () (leave-circle visit))
        (:no-error (inside)
          (declare (ignore inside))
          (reset-view app)
          (select app cube)
          (say app "~A" message))))))

(defcommand go-out ("^") (app)
  "Go back out, one level at a time, also to the previous project"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (inside (current-inside visit)))
    (cond ((and inside (inside-levels inside))
           (return-to-level app visit (first (inside-levels inside)))
           (let ((outer (current-inside visit)))
             (say app "Back ~:[out~;in ~:*~A~]"
                  (cond (outer (node-label (inside-center outer)))
                        ((and (null (visit-circle visit)) (visit-profile visit)) "the top level")
                        ((null (visit-circle visit)) "the whole project")))))
          ;; The user came straight here from the project before.
          ((and (rest (app-visits app)) (or inside (null (visit-circle visit))))
           (return-to app (second (app-visits app)))
           (let ((outer (current-inside (current-visit app))))
             (say app "Back in ~@[~A of ~]~A" (and outer (node-label (inside-center outer)))
                  (project-name (visit-project (current-visit app))))))
          ((visit-circle visit) (show-whole app))
          (t (say app "This is the ~:[whole project~;top level~]" (and (visit-busy visit) (only-measured-p visit)))))))

(defcommand show-project ("y") (app)
  "Show the top level of the project again, from however far inside"
  (unless (current-visit app) (error "Open a project first"))
  (show-whole app))

(defcommand show-others ("h") (app)
  "With timings or after z: show or hide what took no time"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (inside (current-inside visit)))
    (cond ((and (null inside) (visit-profile visit) (top-level-p visit))
           (setf (visit-all visit) (not (visit-all visit)))
           (refresh-busy visit)
           (reset-view app)
           (say app "~:[Only what took time~;Everything, also what took no time~]. h switches"
                (visit-all visit)))
          ((null inside) (error "This is for timings, or for a file or a function after z"))
          ((and (not (inside-all inside)) (zerop (inside-others inside)))
           (say app "Nothing is left out here"))
          (t (let ((all (not (inside-all inside))))
               (draw-inside visit (inside-center inside) all (inside-levels inside))
               (reset-view app)
               (say app "~:[Only what took time~;Everything, also what took no time~]. h switches"
                    all))))))
