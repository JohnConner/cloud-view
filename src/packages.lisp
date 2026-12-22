(in-package :ast-graph)

;;; Which package uses which, as a drawing with users above what they use. Packages that
;;; need each other are drawn as a ring in red. A project with only one package is shown
;;; by its files instead.

(defparameter *tie-color* '(0.45 0.62 0.90))
(defparameter *circular-color* '(1.0 0.34 0.28))

(defstruct tie
  "That one package or file uses another."
  from to          ; nodes
  (count 0)        ; how many definitions it does so with, or 0 if only its DEFPACKAGE says so
  example)         ; (USER . USED), two definitions

(defun find-parts (project graph)
  "The packages of PROJECT as nodes, or its files if there is only one package. The second
value is a function from a definition to its node, and the third is :PACKAGE or :FILE."
  (let ((nodes (make-hash-table :test 'equal)) (order '()) (kind :package))
    (flet ((note (key node) (unless (gethash key nodes)
                              (setf (gethash key nodes) node)
                              (push node order)))
           (hub (kind test)
             (find-if (lambda (node) (and (eq kind (node-kind node)) (funcall test node)))
                      (graph-nodes graph))))
      (dolist (pkg (project-packages project))
        (let ((label (string-downcase (pkg-name pkg))))
          (note (pkg-name pkg)
                (or (hub :package (lambda (node) (string= label (node-label node))))
                    ;; Nothing is defined in it.
                    (make-node :label label :kind :package :color (kind-color :package)
                               :file (pkg-file pkg))))))
      (when (< (length order) 2)
        (clrhash nodes)
        (setf kind :file order '())
        (dolist (file (project-files project))
          (let ((node (hub :file (lambda (node) (equal file (node-file node))))))
            (when node (note (namestring file) node)))))
      (values (reverse order)
              (if (eq :package kind)
                  (let ((homes (make-hash-table :test 'equal)))
                    (lambda (definition)
                      (let ((name (definition-package definition)))
                        (gethash (or (gethash name homes)
                                     (setf (gethash name homes) (package-home project name)))
                                 nodes))))
                  (lambda (definition) (gethash (namestring (definition-file definition)) nodes)))
              kind))))

(defun find-ties (project part kind nodes)
  "The TIEs between NODES. PART and KIND are from FIND-PARTS."
  (let ((ties (make-hash-table :test 'equal)) (order '()))
    (flet ((tie (from to)
             (and from to (not (eq from to))
                  (let ((key (cons (position from nodes) (position to nodes))))
                    (or (gethash key ties)
                        (first (push (setf (gethash key ties) (make-tie :from from :to to))
                                     order)))))))
      (dolist (definition (project-definitions project))
        (let ((seen '()))
          (dolist (used (definition-local-uses definition))
            (let ((tie (tie (funcall part definition) (funcall part used))))
              (when (and tie (not (member tie seen)))
                (push tie seen)
                (unless (tie-example tie) (setf (tie-example tie) (cons definition used)))
                (incf (tie-count tie)))))))
      (when (eq :package kind)
        (flet ((named (name)
                 (let ((label (string-downcase (package-home project name))))
                   (find label nodes :key #'node-label :test #'string=))))
          (dolist (pkg (project-packages project))
            (dolist (name (append (pkg-uses pkg) (pkg-reexports pkg)
                                  (loop for name being the hash-values of (pkg-imports pkg)
                                        collect name)))
              (when name (tie (named (pkg-name pkg)) (named name))))))))
    (nreverse order)))

(defun components (nodes successors)
  "NODES in groups that can reach each other through the function SUCCESSORS, each group
after those that it leads to. This is Tarjan's algorithm."
  (let ((index (make-hash-table :test 'eq)) (low (make-hash-table :test 'eq))
        (stack '()) (on-stack (make-hash-table :test 'eq)) (count 0) (groups '()))
    (labels ((visit (node)
               (setf (gethash node index) count (gethash node low) count
                     (gethash node on-stack) t)
               (incf count)
               (push node stack)
               (dolist (next (funcall successors node))
                 (cond ((not (gethash next index))
                        (visit next)
                        (setf (gethash node low) (min (gethash node low) (gethash next low))))
                       ((gethash next on-stack)
                        (setf (gethash node low) (min (gethash node low) (gethash next index))))))
               (when (= (gethash node low) (gethash node index))
                 (push (loop for one = (pop stack)
                             do (remhash one on-stack)
                             collect one
                             until (eq one node))
                       groups))))
      (dolist (node nodes) (unless (gethash node index) (visit node))))
    (nreverse groups)))

(defun layered-places (groups successors)
  "Places as a list of lists like (NODE X Y) for GROUPS, from COMPONENTS: each group above
all that it uses, and a group of several as a ring."
  (let ((group-of (make-hash-table :test 'eq)) (layer (make-hash-table :test 'eq))
        (below (make-hash-table :test 'eq)) (above (make-hash-table :test 'eq))
        (x (make-hash-table :test 'eq)) (layers '()) (places '()))
    (labels ((radius (group) (if (rest group) (max 1.6 (* 0.42 (length group))) 0.0))
             (width (group) (+ 4.5 (* 2 (radius group))))
             (arrange (groups)
               ;; Next to each other, with the middle of the row at 0.
               (let ((left (/ (reduce #'+ groups :key #'width) -2.0)))
                 (dolist (group groups)
                   (setf (gethash group x) (+ left (/ (width group) 2.0)))
                   (incf left (width group)))))
             (pull (group others)
               (let ((others (gethash group others)))
                 (if others
                     (/ (reduce #'+ others :key (lambda (other) (gethash other x)))
                        (length others))
                     (gethash group x)))))
      (dolist (group groups) (dolist (node group) (setf (gethash node group-of) group)))
      (dolist (group groups)
        (dolist (node group)
          (dolist (next (funcall successors node))
            (let ((other (gethash next group-of)))
              (unless (eq other group)
                (pushnew other (gethash group below))
                (pushnew group (gethash other above))))))
        (setf (gethash group layer)
              (reduce #'max (gethash group below)
                      :key (lambda (other) (1+ (gethash other layer))) :initial-value 0)))
      (setf layers (loop for level from 0 to (reduce #'max groups :initial-value 0
                                                                  :key (lambda (group)
                                                                         (gethash group layer)))
                         collect (remove level groups :test-not #'eql
                                                      :key (lambda (group) (gethash group layer)))))
      ;; Sort each row by what its groups are tied to, going up and down a few times.
      (mapc #'arrange layers)
      (loop repeat 6
            for others = above then (if (eq others above) below above)
            do (setf layers (mapcar (lambda (row)
                                      (let ((row (stable-sort (copy-list row) #'<
                                                              :key (lambda (group)
                                                                     (pull group others)))))
                                        (arrange row)
                                        row))
                                    layers)))
      (let ((y 0.0) (previous 0.0))
        (loop with shifts = '(0.0 2.0 -1.2 3.2 1.0 -2.2)
              for row in layers
              for level from 0
              ;; Or a line past a package would be hidden by those to and from it.
              for aside = (nth (mod level (length shifts)) shifts)
              for tallest = (reduce #'max row :key #'radius)
              do (unless (zerop level) (incf y (+ 3.5 previous tallest)))
                 (setf previous tallest)
                 (loop for group in row
                       for number from 0
                       for middle = (+ aside (gethash group x))
                       do (loop for node in group
                                for index from 0
                                for angle = (* 2 pi (/ index (length group)))
                                do (push (list node
                                               (+ middle (* (radius group) (cos angle)))
                                               ;; Names in a full row would cover each other.
                                               (+ y (* (radius group) (sin angle))
                                                  (if (oddp number) 0.9 0.0)))
                                         places)))))
      (nreverse places))))

(defun describe-tie (tie)
  (let ((example (tie-example tie)))
    (format nil "~A uses ~A ~:[only in its package definition~;~:*~D time~:P, like ~A in ~A~]"
            (node-label (tie-from tie)) (node-label (tie-to tie))
            (and example (tie-count tie))
            (and example (definition-label (cdr example)))
            (and example (definition-label (car example))))))

(defun describe-part (node ties group)
  "What there is to say about a package or file and the TIEs of all."
  (flet ((names (key other)
           (let ((mine (stable-sort (remove node ties :key key :test-not #'eq)
                                    #'> :key #'tie-count)))
             (and mine
                  (clip (format nil "~{~A~^, ~}"
                                (loop for tie in mine
                                      collect (format nil "~A~[~:; ~:*~D~]"
                                                      (node-label (funcall other tie))
                                                      (tie-count tie))))
                        60)))))
    (let ((uses (names #'tie-from #'tie-to)) (users (names #'tie-to #'tie-from))
          (inside (and (rest group)
                       (remove-if-not (lambda (tie) (and (member (tie-from tie) group)
                                                         (member (tie-to tie) group)))
                                      ties))))
      (format nil "~:[uses nothing here~;~:*uses ~A~]~@[; used by ~A~]~@[; loosest tie in its ~
                   circle: ~A~]"
              uses users
              (and inside
                   (describe-tie (reduce (lambda (a b) (if (< (tie-count b) (tie-count a)) b a))
                                         inside)))))))

(defun draw-packages (visit)
  "Show in VISIT which package uses which, or which file."
  (leave-circle visit)
  (contract-all (visit-graph visit))
  (let ((project (visit-project visit)) (next (make-hash-table :test 'eq))
        (marks (make-marks :key "k" :directed t)) (selected (visit-selected visit)))
    (multiple-value-bind (nodes part kind) (find-parts project (visit-graph visit))
      (when (null (rest nodes))
        (error "~A has only one package and one file" (project-name project)))
      (let* ((ties (find-ties project part kind nodes))
             (groups (progn
                       (dolist (tie ties) (push (tie-to tie) (gethash (tie-from tie) next)))
                       (components nodes (lambda (node) (reverse (gethash node next))))))
             (circles (remove-if-not #'rest groups))
             (places (layered-places groups (lambda (node) (reverse (gethash node next)))))
             (group-of (make-hash-table :test 'eq)) (edges '())
             (kind-name (if (eq :package kind) "package" "file")))
        (dolist (group groups) (dolist (node group) (setf (gethash node group-of) group)))
        (dolist (tie ties)
          (let* ((circular (eq (gethash (tie-from tie) group-of) (gethash (tie-to tie) group-of)))
                 (edge (make-edge :from (tie-from tie) :to (tie-to tie) :kind :semantic)))
            (push edge edges)
            (setf (gethash edge (marks-styles marks))
                  (list (if circular *circular-color* *tie-color*)
                        (cond (circular 0.9) ((zerop (tie-count tie)) 0.3) (t 0.55))
                        (min 8.0 (+ 1.0 (float (round (log (1+ (tie-count tie)) 2)))))))))
        ;; C-n goes through the circles first, and then from the top down.
        (dolist (group circles) (mark-nodes marks (reverse group) *circular-color*))
        (loop for (node) in (sort (copy-list places) #'> :key #'third)
              unless (rest (gethash node group-of))
                do (mark-nodes marks (list node) (kind-color kind)))
        (dolist (node nodes) (setf (gethash node (marks-sizes marks)) 1.0))
        (setf (marks-edges marks) edges
              (marks-title marks)
              (format nil "~D ~A~:P, each above what it uses. ~[Nothing is circular~:;~:*~D ~
                           circle~:P with ~D ~A~:P that need each other~]"
                      (length nodes) kind-name (length circles)
                      (reduce #'+ circles :key #'length) kind-name)
              (marks-legend marks)
              (append (and circles (list (list *circular-color* "circular")))
                      (list (list *tie-color* "uses, thicker the more")))
              (marks-describe marks)
              (lambda (node)
                (and (gethash node group-of) (describe-part node ties (gethash node group-of)))))
        (show-view visit "k" places edges :again #'draw-packages)
        (setf (visit-marks visit) marks
              (visit-selected visit)
              (cond ((find selected nodes) selected)
                    ;; Where the selected definition is.
                    ((and selected (node-definition selected))
                     (funcall part (node-definition selected)))))
        circles))))

(setf *command-group* "Moving within a project")

(defcommand show-packages ("k") (app)
  "Show which package uses which, with circles in red, or everything"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (if (view-shown-p visit "k")
        (show-whole app)
        (let ((circles (draw-packages visit)))
          (reset-view app)
          (say app "~:[C-n goes from the top down~;C-n goes through the circles first~]. ~
                    Lines from the selection are green to what it uses, pink from what uses it"
               circles)))))
