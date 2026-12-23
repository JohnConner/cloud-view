(in-package :ast-graph)

;;; Going into a file or a definition: only what is in the file, or what the definition
;;; uses, as a drawing that reads from left to right. With timings on screen that is only
;;; what took time. What leads out of a file ends at the other file or project.
;;;
;;; This is a flat view, see SHOW-VIEW, with lines of its own.

(defparameter *inside-key* "^")
(defparameter *inside-least* 0.005 "Code with a smaller share of the time is left out.")
(defparameter *inside-rows* 24 "How many names to put above each other.")

(defstruct inside
  center                                ; the node of the file or definition
  all                                   ; true to show also what took no time
  (levels '())                          ; the LEVELs to go back out to, innermost first
  profile                               ; the one it was drawn for
  signature                             ; see PROFILE-SIGNATURE
  (others 0)                            ; how many nodes are left out
  (edges (make-hash-table :test 'eq)))  ; node -> list of (NODE . EDGE) for lines from it

(defstruct level
  "What was on screen before going in."
  name       ; of the file or definition, or NIL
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

(defun place-finder (graph center)
  "A function from a node of GRAPH to the node that stands for it inside CENTER, or NIL. In
a file, definitions elsewhere are shown as the file that they are in."
  (if (eq :file (node-kind center))
      (let ((files (make-hash-table :test 'equal)))
        (loop for node across (graph-nodes graph)
              when (eq :file (node-kind node))
                do (setf (gethash (node-file node) files) node))
        (lambda (node)
          (if (or (cube-p node) (in-file-p node center))
              node
              (values (gethash (node-file node) files)))))
      #'identity))

;;; Time

(defun flow-counter (inside graph)
  "A function that counts samples like COUNT-SAMPLES, for the lines inside."
  (let* ((center (inside-center inside)) (place (place-finder graph center)))
    (lambda (paths)
      (let ((edges (make-hash-table :test 'eq)) (nodes (make-hash-table :test 'eq)) (total 0))
        (loop for (count . path) in paths
              do (multiple-value-bind (seen-nodes seen-edges counts)
                     (if (eq :file (node-kind center))
                         (flow-in-file inside place path)
                         (flow-beneath inside path))
                   (when counts (incf total count))
                   (dolist (node seen-nodes) (incf (gethash node nodes 0) count))
                   (dolist (edge seen-edges) (incf (gethash edge edges 0) count))))
        (values edges nodes total)))))

(defun flow-in-file (inside place path)
  "The nodes and lines that PATH goes through in the file. Time that comes from elsewhere
enters at the file."
  (let ((center (inside-center inside)) (nodes '()) (edges '()) (previous nil))
    (dolist (node path)
      (let ((node (funcall place node)))
        (cond ((and node (in-file-p node center))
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
  "The nodes that the definition calls in PATH, and the lines to them. The third value is
false if it isn't in PATH."
  (let* ((center (inside-center inside)) (nodes '()) (edges '()) (path (member center path)))
    (loop for (caller callee) on path
          when (and (eq caller center) callee (not (eq callee center)))
            do (pushnew callee nodes)
               (pushnew (flow-edge inside center callee) edges))
    (values (and path (cons center nodes)) edges (and path t))))

(defun measured-flow (inside graph profile)
  "What took enough time to be shown inside, as a table from nodes to shares, and a list
of the lines between them."
  (let ((count (flow-counter inside graph)) (shares (make-hash-table :test 'eq)) (lines '()))
    (dolist (paths (list (profile-paths profile)
                         (and (profile-comparison profile)
                              (comparison-paths (profile-comparison profile)))))
      (multiple-value-bind (edges nodes total) (funcall count paths)
        (loop for node being the hash-keys of nodes using (hash-value count)
              for share = (/ (float count 1.0) (max 1 total))
              when (> share *inside-least*)
                do (setf (gethash node shares) (max share (gethash node shares 0.0))))
        (loop for edge being the hash-keys of edges do (pushnew edge lines))))
    (values shares (remove-if-not (lambda (edge) (and (gethash (edge-from edge) shares)
                                                      (gethash (edge-to edge) shares)))
                                  lines))))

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
      (setf (profile-view profile) (flow-counter inside (visit-graph visit)))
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
  (let* ((center (inside-center inside)) (place (place-finder graph center))
         (nodes (list center)) (used (make-hash-table :test 'eq)) (lines '())
         (file-p (eq :file (node-kind center))))
    (when file-p
      (loop for node across (graph-nodes graph)
            when (in-file-p node center) do (push node nodes)))
    (loop for edge across (graph-edges graph)
          for from = (edge-from edge)
          when (and (use-edge-p edge) (if file-p (in-file-p from center) (eq from center)))
            do (let ((to (funcall place (edge-to edge))))
                 (when (and to (not (eq to from)) (not (eq to center)))
                   (when (or (not file-p) (in-file-p to center)) (setf (gethash to used) t))
                   (pushnew to nodes)
                   (pushnew (flow-edge inside from to) lines))))
    (when file-p
      (dolist (node nodes)
        (when (and (in-file-p node center) (not (gethash node used)))
          (push (flow-edge inside center node) lines))))
    (values (nreverse nodes) lines)))

;;; The drawing

(defun flow-columns (center nodes lines)
  "NODES as a list of columns, each to the right of what leads there. What isn't in the file
CENTER is in the last one."
  (let ((next (make-hash-table :test 'eq)) (column (make-hash-table :test 'eq))
        (file-p (eq :file (node-kind center))))
    (flet ((outside-p (node)
             (and file-p (not (eq node center)) (not (in-file-p node center))))
           (widest () (loop for number being the hash-values of column maximize number)))
      (dolist (line lines)
        (unless (outside-p (edge-to line)) (push (edge-to line) (gethash (edge-from line) next))))
      (let ((inner (remove-if #'outside-p nodes)))
        ;; As far right as the longest way there.
        (dolist (group (reverse (components inner (lambda (node) (gethash node next)))))
          (let ((here (reduce #'max group :key (lambda (node)
                                                 (gethash node column (if (eq node center) 0 1))))))
            (dolist (node group) (setf (gethash node column) here))
            (dolist (node group)
              (dolist (other (gethash node next))
                (unless (member other group)
                  (setf (gethash other column) (max (1+ here) (gethash other column 1))))))))
        (when (> (widest) 7)
          ;; Too wide to read, so take the shortest way.
          (clrhash column)
          (setf (gethash center column) 0)
          (loop with ring = (list center)
                for number from 1
                while ring
                do (setf ring (loop for node in ring
                                    append (loop for other in (gethash node next)
                                                 unless (gethash other column)
                                                   collect other
                                                   and do (setf (gethash other column) number)))))
          ;; Some may need only each other.
          (dolist (node inner) (unless (gethash node column) (setf (gethash node column) 1)))))
      (let ((last (1+ (widest))))
        (dolist (node nodes) (when (outside-p node) (setf (gethash node column) last)))
        (loop for number from 0 to last
              for here = (remove number nodes :test-not #'eql
                                              :key (lambda (node) (gethash node column)))
              when here collect here)))))

(defun flow-places (columns)
  "Places as a list of lists like (NODE X Y) for COLUMNS, the first of each at the top."
  (let ((parts (loop for column in columns
                     append (loop while column
                                  collect (loop repeat *inside-rows*
                                                while column collect (pop column))))))
    (flet ((height (node) (if (cube-p node) 2.6 1.0)))
      (let* ((tallest (reduce #'max parts :key (lambda (part) (reduce #'+ part :key #'height))))
             (gap (/ (* 1.6 (max 8.0 tallest)) (max 2 (1- (length parts))))))
        (loop for part in parts
              for x from 0.0 by gap
              for number from 0
              ;; A long name should not run into the node to its right.
              for lower = (/ (mod number 3) 3.0)
              append (let ((y (- (/ (reduce #'+ part :key #'height) 2.0) lower)))
                       (loop for node in part
                             collect (list node x (- y (/ (height node) 2.0)))
                             do (decf y (height node)))))))))

(defun inside-title (inside shown profile quiet)
  "QUIET is true if nothing took enough time to be shown alone."
  (format nil "~{~A > ~}~A~@[: ~A~]"
          (reverse (remove nil (mapcar #'level-name (inside-levels inside))))
          (node-label (inside-center inside))
          (cond ((plusp (inside-others inside))
                 (format nil "~D shown, ~D with less than ~,1F% left out" shown
                         (inside-others inside) (* 100 *inside-least*)))
                (quiet (format nil "all ~D, none with ~,1F%" shown (* 100 *inside-least*)))
                ((and profile (inside-all inside)) (format nil "all ~D" shown)))))

(defun draw-inside (visit center all levels)
  "Show in VISIT what is in the file CENTER, or what the definition CENTER uses."
  (let* ((graph (visit-graph visit)) (profile (visit-profile visit))
         (inside (make-inside :center center :all all :levels levels))
         (shares (make-hash-table :test 'eq)) (selected (visit-selected visit)))
    ;; Pieces of syntax trees are in the way of telling what is where.
    (leave-circle visit)
    (contract-all graph)
    (multiple-value-bind (nodes lines) (written-flow inside graph)
      (when profile
        (multiple-value-bind (measured busy) (measured-flow inside graph profile)
          (setf shares measured)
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
               (eq :file (node-kind center))))
      ;; The busiest at the top, and otherwise as in the file.
      (let ((columns (mapcar (lambda (column)
                               (stable-sort (stable-sort (copy-list column) #'< :key #'node-line)
                                            #'> :key (lambda (node) (gethash node shares 0.0))))
                             (flow-columns center nodes lines))))
        (show-view visit *inside-key* (flow-places columns) lines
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
                    (loop for node being the hash-keys
                            of (measured-flow inside (visit-graph visit) profile)
                            thereis (not (find node (graph-nodes (shown-graph visit))))))
            (draw-inside visit (inside-center inside) (inside-all inside)
                         (inside-levels inside))))))))

;;; Going in and out

(defun camera-state (app)
  (list (app-rot-x app) (app-rot-y app) (app-distance app) (app-auto-fit app)
        (app-center app) (app-pan app) (app-focus app)))

(defun restore-camera (app visit state)
  (reset-view app)
  (destructuring-bind (rot-x rot-y distance auto-fit center pan focus) state
    (setf (app-rot-x app) rot-x (app-rot-y app) rot-y (app-distance app) distance
          (app-auto-fit app) auto-fit (app-center app) center (app-pan app) pan
          (app-focus app) (and focus (current-node visit focus)))))

(defun current-level (app visit)
  "What is on screen, to come back to it."
  (let ((inside (current-inside visit)) (circle (visit-circle visit)))
    (make-level :name (and inside (node-label (inside-center inside)))
                :camera (camera-state app) :selected (visit-selected visit)
                :again (cond ((null circle) nil)
                             ((circle-key circle) (circle-again circle))
                             (t (let ((center (circle-center circle)) (steps (circle-steps circle)))
                                  (lambda (visit)
                                    (draw-circle-around visit (current-node visit center)
                                                        steps))))))))

(defun can-go-in-p (node)
  (and node (or (eq :file (node-kind node)) (node-definition (definition-of node)))))

(defun go-in (app node)
  "Show only what is in NODE, a file or a definition."
  (let* ((visit (current-visit app)) (inside (current-inside visit))
         (node (current-node visit (and node (definition-of node)))))
    (cond ((not (can-go-in-p node)) (error "Select a file or a definition first"))
          ((and inside (eq node (inside-center inside)))
           (say app "This is what is in ~A. ^ goes back out" (node-label node)))
          (t
           (let ((level (current-level app visit)))
             (handler-bind ((error (lambda (condition)
                                     (declare (ignore condition))
                                     (return-to-level app visit level))))
               (draw-inside visit node nil (cons level (and inside (inside-levels inside)))))
             (reset-view app)
             (select app node))))))

(defun return-to-level (app visit level)
  (leave-circle visit)
  (when (level-again level) (ignore-errors (funcall (level-again level) visit)))
  (restore-camera app visit (level-camera level))
  (let ((selected (current-node visit (level-selected level))))
    (select app (and selected (find selected (graph-nodes (shown-graph visit)))))))

(setf *command-group* "Moving within a project")

(defcommand go-into ("z") (app)
  "Show only what is in the selected file, or what the selected function uses"
  (unless (current-visit app) (error "Open a project first"))
  (go-in app (selected app)))

(defcommand go-out ("^") (app)
  "Go back out, one level at a time"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (inside (current-inside visit)))
    (cond (inside
           (return-to-level app visit (first (inside-levels inside)))
           (let ((outer (current-inside visit)))
             (say app "Back ~:[out~;in ~:*~A~]"
                  (cond (outer (node-label (inside-center outer)))
                        ((null (visit-circle visit)) "the whole project")))))
          ((visit-circle visit) (show-whole app))
          (t (say app "This is the whole project")))))

(defcommand show-others ("h") (app)
  "After z: show or hide what took no time"
  (let* ((visit (current-visit app))
         (inside (or (current-inside visit) (error "Go into a file or a function with z first"))))
    (cond ((and (not (inside-all inside)) (zerop (inside-others inside)))
           (say app "Nothing is left out here"))
          (t (let ((all (not (inside-all inside))))
               (draw-inside visit (inside-center inside) all (inside-levels inside))
               (reset-view app)
               (say app "~:[Only what took time~;Everything, also what took no time~]. h switches"
                    all))))))
