(in-package :ast-graph)

;;; DATA STRUCTURES
(defstruct node
  label
  kind        ; :project :package :file, a definition kind, :list or :atom, or a cube:
              ; :dependency (not visited) or :trail (where the user came from)
  (x 0.0 :type single-float) (y 0.0 :type single-float) (z 0.0 :type single-float)
  (vx 0.0 :type single-float) (vy 0.0 :type single-float) (vz 0.0 :type single-float)
  (fx 0.0 :type single-float) (fy 0.0 :type single-float) (fz 0.0 :type single-float)
  (charge 1.0 :type single-float)  ; how hard it pushes other nodes away
  (degree 0 :type fixnum)
  color
  definition  ; the DEFINITION this node shows or is part of
  dependency  ; the DEPENDENCY behind a cube
  visit       ; the VISIT behind a :trail cube
  file (line 1) (column 1)
  opens       ; for a cube that does more than opening a project: function of the APP
  owner)      ; for syntax tree nodes, the definition node they hang from

(defstruct edge
  from to
  kind)  ; :syntax (parent->child), :semantic (uses), :boundary (into a cube), :trail, or
         ; :method (generic function->method), :inherits (class->superclass)

(defstruct graph
  (nodes (make-array 0 :adjustable t :fill-pointer 0))
  (edges (make-array 0 :adjustable t :fill-pointer 0))
  (heat 1.0)   ; cools to 0 as the layout settles
  (room 1.0)   ; larger where there are few nodes, whose names should fit between them
  (pull 1.0)   ; how much what uses each other is drawn together
  (arranged nil)) ; true once the user has moved nodes, which then stay where they are

(defstruct visit
  "A project the user has opened."
  project graph
  (circle nil) ; the CIRCLE that is shown instead of all of GRAPH, or NIL
  (marks nil)  ; MARKS on some of its nodes, or NIL
  (named nil) ; true if the user opened it by itself, and not from the graph of another
  selected   ; a NODE or NIL
  bookmarks  ; what BOOKMARKED-NODES found last
  (hidden nil) ; the profile that q has hidden, to show it again
  coverage   ; the last COVERAGE of its project, or NIL
  (busy nil) ; the BUSY that is shown instead of all of GRAPH while there are timings, or NIL
  (busy-places (make-hash-table :test 'eq)) ; where nodes were there last
  (away nil) ; true after the user went from there into something
  (all nil)  ; true to show also what took no time
  (level 3)  ; how much detail to show of all of GRAPH, see SHOW-LEVEL
  (level-places (make-hash-table)) ; like BUSY-PLACES, for each other level
  (chosen nil) ; (NODE . NODE): what was selected before a level that only has the first
  profile)   ; a PROFILE while its timings are shown

(defun cube-p (node)
  (member (node-kind node) '(:dependency :trail)))

(defun hub-p (node)
  (member (node-kind node) '(:project :package :file)))

(defun outside-class-p (node)
  "True for a class from another project, which only the view of the classes has."
  (and (eq :class (node-kind node)) (null (node-definition node))))

(defun definition-of (node)
  "NODE, or for a piece of a syntax tree the definition that it is in."
  (or (node-owner node) node))

(defun use-edge-p (edge)
  "True if EDGE goes from something to what it uses. Whoever calls a generic function
uses its methods."
  (member (edge-kind edge) '(:semantic :boundary :method)))

(defun end-node-p (node)
  "True for nodes with source to edit: definitions and pieces of their syntax."
  (and (node-definition node) t))

;;; COLORS
(defparameter *colors*
  '((:project    0.95 0.95 1.0)
    (:package    0.80 0.82 0.92)
    (:file       0.55 0.58 0.70)
    (:function   0.25 0.62 1.0)
    (:macro      0.85 0.45 1.0)
    (:generic    0.20 0.85 0.90)
    (:method     0.15 0.62 0.68)
    (:class      0.25 0.90 0.45)
    (:variable   1.0  0.50 0.25)
    (:other      0.70 0.70 0.74)
    (:form       0.42 0.44 0.52)
    (:dependency 0.26 0.34 0.52)   ; dim, so that the trail stands out
    (:trail      1.0  0.84 0.20)))

(defun kind-color (kind)
  (rest (assoc kind *colors*)))

;;; 1. BUILD GRAPH
(defun add-node (graph &rest initargs)
  (let ((node (apply #'make-node initargs)))
    (vector-push-extend node (graph-nodes graph))
    node))

(defun add-edge (graph from to kind)
  (incf (node-degree from))
  (incf (node-degree to))
  (let ((edge (make-edge :from from :to to :kind kind)))
    (vector-push-extend edge (graph-edges graph))
    edge))

(defun jitter (center spread)
  (+ center (- (random (* 2.0 spread)) spread)))

(defun add-node-near (graph parent spread &rest initargs)
  "Add a node at a random spot near PARENT, so clusters start out together."
  (apply #'add-node graph
         :x (jitter (if parent (node-x parent) 0.0) spread)
         :y (jitter (if parent (node-y parent) 0.0) spread)
         :z (jitter (if parent (node-z parent) 0.0) spread)
         initargs))

(defun add-trail-cubes (graph root trail)
  "Chain a bright cube for each VISIT in TRAIL, most recent nearest to ROOT."
  (loop with previous = root
        for visit in trail
        for brightness = 1.0 then (max 0.65 (* brightness 0.88))
        for project = (visit-project visit)
        for cube = (add-node-near graph previous 4.0
                                  :label (project-name project) :kind :trail :visit visit
                                  :charge 8.0
                                  :color (mapcar (lambda (c) (* c brightness))
                                                 (kind-color :trail)))
        do (add-edge graph previous cube :trail)
           (setf previous cube)))

;;; Methods hang from their generic function

(defun function-label (definition)
  "The label of the function that the method or generic function DEFINITION is of."
  (nth-value 1 (defined-name (second (cst-form (definition-cst definition))))))

(defun mentions (definition name)
  "How often the symbol NAME is in DEFINITION."
  (let ((count 0))
    (map-refs (lambda (ref) (when (string= name (ref-name ref)) (incf count)))
              (definition-cst definition))
    count))

(defun group-methods (definitions)
  "A table from each method in DEFINITIONS to its generic function there. A method that
has none there goes to (LABEL . PACKAGE), if others are like it."
  (let ((generics (make-hash-table :test 'equal)) (alone (make-hash-table :test 'equal))
        (owners (make-hash-table :test 'eq)))
    (dolist (definition definitions)
      (when (string= "DEFGENERIC" (or (head-name (definition-cst definition)) ""))
        (push definition (gethash (function-label definition) generics))))
    (dolist (definition definitions)
      (when (and (eq :method (definition-kind definition)) (definition-name definition))
        (let* ((label (function-label definition))
               (candidates (gethash label generics))
               (generic (or (find-if (lambda (generic)
                                       (member generic (definition-local-uses definition)))
                                     candidates)
                            (find (definition-package definition) candidates
                                  :key #'definition-package :test #'string=))))
          (if generic
              (setf (gethash definition owners) generic)
              (push definition (gethash (cons label (definition-package definition)) alone))))))
    (maphash (lambda (key methods)
               (when (rest methods)
                 (dolist (method methods) (setf (gethash method owners) key))))
             alone)
    owners))

(defun methods-behind (definitions owners)
  "DEFINITIONS with the methods of each generic function right after it."
  (let ((methods (make-hash-table :test 'eq)))
    (dolist (definition (reverse definitions))
      (let ((owner (gethash definition owners)))
        (when (definition-p owner) (push definition (gethash owner methods)))))
    (loop for definition in definitions
          unless (definition-p (gethash definition owners))
            append (cons definition (gethash definition methods)))))

(defun build-graph (project trail)
  "The cloud for PROJECT: its own definitions, and a cube where it meets each dependency."
  (let* ((graph (make-graph))
         (root (add-node graph :label (project-name project) :kind :project
                               :charge 3.0 :color (kind-color :project)))
         (hubs (make-hash-table :test 'equal))
         (nodes (make-hash-table :test 'eq))
         (several-files (rest (project-files project)))
         (owners (group-methods (project-definitions project)))
         (definitions (methods-behind (project-definitions project) owners))
         (spread (+ 4.0 (sqrt (float (length (project-definitions project)))))))
    (labels ((package-hub (name)
               (or (gethash name hubs)
                   (let* ((pkg (find name (project-packages project) :test #'string=
                                     :key #'pkg-name))
                          (hub (add-node-near graph root spread
                                              :label (string-downcase name) :kind :package
                                              :charge 6.0 :color (kind-color :package)
                                              :file (and pkg (pkg-file pkg)))))
                     (when (and pkg (pkg-file pkg))
                       (setf (node-line hub)
                             (line-and-column (file-text (pkg-file pkg)) (pkg-start pkg))))
                     (add-edge graph root hub :syntax)
                     (setf (gethash name hubs) hub))))
             (file-hub (package file)
               (let ((key (cons package (namestring file)))
                     (parent (package-hub package)))
                 (cond ((not several-files) parent)
                       ((gethash key hubs))
                       (t
                        (let ((hub (add-node-near graph parent (* 0.5 spread)
                                                  :label (file-namestring file) :kind :file
                                                  :charge 4.0 :color (kind-color :file)
                                                  :file file)))
                          (add-edge graph parent hub :syntax)
                          (setf (gethash key hubs) hub))))))
             (method-hub (owner method)
               ;; Methods of a function that is not defined here, like PRINT-OBJECT.
               (or (gethash owner hubs)
                   (let* ((parent (package-hub (package-name-of method)))
                          (hub (add-node-near graph parent (* 0.5 spread)
                                              :label (first owner) :kind :generic
                                              :charge 2.0 :color (kind-color :generic))))
                     (add-edge graph parent hub :syntax)
                     (setf (gethash owner hubs) hub))))
             (package-name-of (definition)
               ;; IN-PACKAGE may have used a nickname.
               (let* ((name (definition-package definition))
                      (pkg (find-if (lambda (pkg)
                                      (or (string= name (pkg-name pkg))
                                          (member name (pkg-nicknames pkg) :test #'string=)))
                                    (project-packages project))))
                 (if pkg (pkg-name pkg) name))))
      ;; Also those with nothing in them that would hang from them.
      (dolist (pkg (project-packages project)) (package-hub (pkg-name pkg)))
      (dolist (definition definitions)
        (let* ((owner (gethash definition owners))
               (hub (cond ((definition-p owner) (gethash owner nodes))
                          (owner (method-hub owner definition))
                          (t (file-hub (package-name-of definition)
                                       (definition-file definition))))))
          (let ((node (add-node-near graph hub 1.5
                                     :label (definition-label definition)
                                     :kind (definition-kind definition)
                                     :color (kind-color (definition-kind definition))
                                     :definition definition
                                     :file (definition-file definition)
                                     :line (definition-line definition)
                                     :column (definition-column definition))))
            (setf (gethash definition nodes) node)
            (add-edge graph hub node (if owner :method :syntax)))))
      (dolist (definition definitions)
        ;; A file may have nothing but methods, which hang from functions elsewhere.
        (file-hub (package-name-of definition) (definition-file definition))
        (dolist (used (definition-local-uses definition))
          ;; That a method has the name of its function in it is not a use.
          (let* ((owner (gethash definition owners)) (group (gethash used owners))
                 ;; A name with nothing but methods leads to one of them. Go to all.
                 (used (if (consp group) (gethash group hubs) (gethash used nodes))))
            (unless (and owner
                         (eq used (gethash owner (if (consp owner) hubs nodes)))
                         (= 1 (mentions definition (definition-name definition))))
              (add-edge graph (gethash definition nodes) used :semantic)))))
      (add-trail-cubes graph root trail)
      (dolist (dependency (project-dependencies project))
        ;; A dependency we already came through keeps its bright trail cube.
        (let ((cube (or (find-if (lambda (node)
                                   (and (eq :trail (node-kind node))
                                        (string= (node-label node) (dependency-name dependency))))
                                 (graph-nodes graph))
                        (add-node-near graph root (* 1.5 spread)
                                       :label (dependency-name dependency)
                                       :kind :dependency
                                       ;; Busy cubes would sink into the cloud.
                                       :charge (+ 5.0 (* 3.0 (sqrt (float (length (dependency-users dependency))))))
                                       :color (kind-color :dependency)))))
          (setf (node-dependency cube) dependency)
          (if (dependency-users dependency)
              (dolist (user (dependency-users dependency))
                (add-edge graph (gethash user nodes) cube :boundary))
              (add-edge graph root cube :boundary)))))
    graph))

;;; Syntax trees, hung from a definition on request

(defparameter *syntax-tree-limit* 1500
  "Most nodes that one definition's syntax tree may add.")

(defun atom-label (form)
  (clip (typecase form
          (ref (string-downcase (ref-name form)))
          (t (let ((*print-length* 4) (*print-level* 2))
               (substitute #\Space #\Newline (prin1-to-string form)))))
        40))

(defun cst-label (cst)
  (let ((children (cst-children cst)))
    (if children
        (clip (format nil "(~A ...)" (cst-label (first children))) 48)
        (atom-label (cst-form cst)))))

(defun expanded-p (graph node)
  (find node (graph-nodes graph) :key #'node-owner))

(defun body-forms (definition)
  "The pieces of syntax in DEFINITION, without what says the same as its label."
  (let* ((cst (definition-cst definition)) (children (cst-children cst))
         (named (definition-name definition)))
    (cond ((null named) (rest children))
          ((member (head-name cst) '("DEFUN" "DEFMACRO" "DEFMETHOD" "DEFGENERIC")
                   :test #'equal)
           ;; Not the parameters either, which come after the qualifiers of a method.
           (rest (member-if #'listp (nthcdr 2 children) :key #'cst-form)))
          (t (nthcdr 2 children)))))

(defun count-forms (definition depth)
  "How many lists there are in DEFINITION, up to DEPTH deep. The second value is true if there
are more further down."
  (let ((count 0) (more nil))
    (labels ((walk (cst left)
               (when (cst-children cst)
                 (cond ((zerop left) (setf more t))
                       (t (incf count)
                          (dolist (child (cst-children cst)) (walk child (1- left))))))))
      (dolist (form (body-forms definition)) (walk form depth)))
    (values count more)))

(defun expand-node (graph node &key depth text)
  "Show the syntax tree of the definition NODE. With a DEPTH that is only the lists in it, that
many inside each other. TEXT is that of its file, if the caller has it."
  (let* ((definition (node-definition node))
         (symbol-table (make-hash-table :test 'equal))
         (text (or text (file-text (definition-file definition))))
         (budget *syntax-tree-limit*))
    (labels ((walk (cst parent left)
               (when (and (plusp budget)
                          (or (null left) (and (plusp left) (cst-children cst))))
                 (decf budget)
                 (let* ((form (cst-form cst))
                        (children (cst-children cst))
                        (color (cond (depth (kind-color :form))
                                     (children '(0.2 0.6 1.0))      ; Lists = Blue
                                     ((ref-p form) '(0.2 0.9 0.4))  ; Symbols = Green
                                     (t '(1.0 0.5 0.2))))           ; Literals = Orange
                        (current (add-node-near graph parent 0.8
                                                :label (cst-label cst)
                                                :kind (if children :list :atom)
                                                :charge 0.6
                                                :color color :definition definition
                                                :file (definition-file definition)
                                                :owner node)))
                   (set-node-position-in-file current text (cst-start cst))
                   (add-edge graph parent current :syntax)
                   ;; Link identical symbols
                   (when (ref-p form)
                     (let ((first-use (gethash (ref-name form) symbol-table)))
                       (if first-use
                           (add-edge graph first-use current :semantic)
                           (setf (gethash (ref-name form) symbol-table) current))))
                   (dolist (child children)
                     (walk child current (and left (1- left))))))))
      (dolist (child (if depth
                         (body-forms definition)
                         (cst-children (definition-cst definition))))
        (walk child node depth)))
    (setf (graph-heat graph) 1.0)))

(defun set-node-position-in-file (node text offset)
  (multiple-value-bind (line column) (line-and-column text (min offset (length text)))
    (setf (node-line node) line (node-column node) column)))

(defun contract-node (graph node)
  "Take away the syntax tree of the definition NODE, or those of all if it is NIL."
  (flet ((owned-p (other) (if node (eq node (node-owner other)) (node-owner other))))
    (let ((kept-edges (remove-if (lambda (edge)
                                   (when (or (owned-p (edge-from edge)) (owned-p (edge-to edge)))
                                     (decf (node-degree (edge-from edge)))
                                     (decf (node-degree (edge-to edge)))
                                     t))
                                 (graph-edges graph)))
          (kept-nodes (remove-if #'owned-p (graph-nodes graph))))
      (flet ((refill (vector) (make-array (length vector) :adjustable t :fill-pointer t
                                                          :initial-contents vector)))
        (setf (graph-edges graph) (refill kept-edges)
              (graph-nodes graph) (refill kept-nodes)
              (graph-heat graph) 0.6)))))

(defun map-node-keys (function graph)
  "Call FUNCTION with each node of GRAPH and a key that finds the same node in another
graph of the project: its label and file, and how many like it came before."
  (let ((counts (make-hash-table :test 'equal)))
    (loop for node across (graph-nodes graph)
          unless (node-owner node) ; pieces of a syntax tree
            do (let ((key (list (if (cube-p node) :cube (node-kind node)) (node-label node)
                                (and (node-file node) (namestring (node-file node))))))
                 ;; A file with code in two packages has two nodes, for example.
                 (funcall function node (cons (incf (gethash key counts 0)) key))))))

(defun copy-layout (from to)
  "Put the nodes of TO where the same nodes are in FROM."
  (let ((places (make-hash-table :test 'equal)) (new nil))
    (map-node-keys (lambda (node key) (setf (gethash key places) node)) from)
    (map-node-keys (lambda (node key)
                     (let ((old (gethash key places)))
                       (if old
                           (setf (node-x node) (node-x old)
                                 (node-y node) (node-y old)
                                 (node-z node) (node-z old))
                           (setf new t))))
                   to)
    ;; Only what is new has to find its place.
    (setf (graph-arranged to) (graph-arranged from)
          (graph-heat to) (cond ((graph-arranged from) 0.0)
                                (new (max 0.3 (graph-heat from)))
                                (t (min 0.3 (graph-heat from)))))))

;;; 2. FORCE-DIRECTED 3D PHYSICS STEP

(deftype floats () '(simple-array single-float (*)))
(deftype indices () '(simple-array fixnum (*)))

(defun repel (nodes repulsion)
  "All nodes push each other apart.
Nodes in neighboring cells of a coarse grid push individually; a cell further
away pushes as one. That keeps projects with thousands of definitions moving."
  (declare (optimize (speed 3) (safety 0) (sb-ext:inhibit-warnings 3))
           (type single-float repulsion) (type vector nodes))
  (let* ((n (length nodes))
         (side (cond ((< n 400) 1) ((< n 2000) 8) (t 16)))
         (cells (* side side side))
         (px (make-array n :element-type 'single-float))
         (py (make-array n :element-type 'single-float))
         (pz (make-array n :element-type 'single-float))
         (q (make-array n :element-type 'single-float))
         (next (make-array n :element-type 'fixnum))
         (head (make-array cells :element-type 'fixnum :initial-element -1))
         (cx (make-array cells :element-type 'single-float :initial-element 0.0))
         (cy (make-array cells :element-type 'single-float :initial-element 0.0))
         (cz (make-array cells :element-type 'single-float :initial-element 0.0))
         (cq (make-array cells :element-type 'single-float :initial-element 0.0))
         (occupied (make-array (min n cells) :element-type 'fixnum)) ; cells with nodes in them
         (filled 0)
         (low 1e30) (high -1e30))
    (declare (type fixnum n cells filled) (type (integer 1 16) side) (type single-float low high)
             (type floats px py pz q cx cy cz cq) (type indices next head occupied))
    (dotimes (i n)
      (let ((node (aref nodes i)))
        (setf (aref px i) (node-x node) (aref py i) (node-y node) (aref pz i) (node-z node)
              (aref q i) (node-charge node)
              low (min low (node-x node) (node-y node) (node-z node))
              high (max high (node-x node) (node-y node) (node-z node)))))
    (let ((scale (/ (float side 1.0) (max 1e-3 (* 1.0001 (- high low))))))
      (declare (type single-float scale))
      (flet ((cell (value)
               (declare (type single-float value))
               (max 0 (min (1- side)
                           (the (signed-byte 32)
                                (truncate (the (single-float -1e6 1e6) (* scale (- value low)))))))))
        (declare (inline cell))
        (dotimes (i n)
          (let ((c (+ (cell (aref px i))
                      (the fixnum (* side (+ (cell (aref py i))
                                             (the fixnum (* side (cell (aref pz i))))))))))
            (declare (type fixnum c))
            (setf (aref next i) (aref head c) (aref head c) i)
            (incf (aref cx c) (* (aref q i) (aref px i)))
            (incf (aref cy c) (* (aref q i) (aref py i)))
            (incf (aref cz c) (* (aref q i) (aref pz i)))
            (incf (aref cq c) (aref q i))))
        (dotimes (c cells)
          (when (plusp (aref cq c))
            (let ((w (/ (aref cq c))))
              (setf (aref occupied filled) c)
              (incf filled)
              (setf (aref cx c) (* w (aref cx c))
                    (aref cy c) (* w (aref cy c))
                    (aref cz c) (* w (aref cz c))))))
        (dotimes (i n)
          (let ((x (aref px i)) (y (aref py i)) (z (aref pz i))
                (fx 0.0) (fy 0.0) (fz 0.0) (strength (* repulsion (aref q i))))
            (declare (type single-float x y z fx fy fz strength))
            (let ((ci (cell x)) (cj (cell y)) (ck (cell z)))
              (flet ((push-from (ox oy oz charge)
                       (declare (type single-float ox oy oz charge))
                       (let* ((dx (- x ox)) (dy (- y oy)) (dz (- z oz))
                              (d2 (+ (* dx dx) (* dy dy) (* dz dz) 0.05))
                              (d (sqrt (the (single-float 0.0) d2)))
                              (f (/ (* strength charge) (* d2 d))))
                         (declare (type single-float dx dy dz d2 d f))
                         (incf fx (* f dx)) (incf fy (* f dy)) (incf fz (* f dz)))))
                (declare (inline push-from))
                (dotimes (u filled)
                  (let* ((c (aref occupied u))
                         (h (mod c side))
                         (rest (truncate c side))
                         (j (mod rest side))
                         (k (truncate rest side)))
                    (declare (type (unsigned-byte 31) c rest h j k))
                    (if (and (<= (abs (- h ci)) 1) (<= (abs (- j cj)) 1) (<= (abs (- k ck)) 1))
                        (loop with o of-type fixnum = (aref head c)
                              until (minusp o)
                              do (unless (= o i)
                                   (push-from (aref px o) (aref py o) (aref pz o) (aref q o)))
                                 (setf o (aref next o)))
                        (push-from (aref cx c) (aref cy c) (aref cz c) (aref cq c)))))))
            (let ((node (aref nodes i)))
              (incf (node-fx node) fx)
              (incf (node-fy node) fy)
              (incf (node-fz node) fz))))))))

(defun edge-spring (kind)
  "Natural length and stiffness."
  (ecase kind
    (:syntax (values 1.2 2.0))
    (:method (values 1.2 1.0))
    (:semantic (values 3.0 0.05))   ; weaker, or shared helpers crush the cloud
    (:boundary (values 5.0 0.2))
    (:trail (values 7.0 1.5))))

(defun step-physics (graph &key (dt 0.04) (repulsion (* 3.0 (graph-room graph))) (damping 0.85))
  "Move every node a little. Does nothing once the layout has settled."
  (let ((nodes (graph-nodes graph)) (edges (graph-edges graph)) (heat (graph-heat graph))
        (arranged (graph-arranged graph)))
    (when (> heat 0.01)
      ;; Reset forces + apply gentle gravity toward origin (0,0,0)
      (loop for node across nodes
            for pull = (cond ((not (cube-p node)) -0.08)
                             ;; Among few nodes cubes would push each other far away.
                             ((< (graph-pull graph) 1.0) -0.45)
                             (t -0.12))
            do (setf (node-fx node) (* pull (node-x node))
                     (node-fy node) (* pull (node-y node))
                     (node-fz node) (* pull (node-z node))))
      (repel nodes repulsion)
      ;; Spring attraction along edges. Dividing by the degree keeps a hub with
      ;; hundreds of springs from being thrown around.
      (loop for edge across edges
            for a = (edge-from edge)
            for b = (edge-to edge)
            do (multiple-value-bind (target-len stiffness) (edge-spring (edge-kind edge))
                 (let* ((dx (- (node-x b) (node-x a)))
                        (dy (- (node-y b) (node-y a)))
                        (dz (- (node-z b) (node-z a)))
                        (target-len (if (member (edge-kind edge) '(:syntax :method))
                                        (* target-len (graph-room graph))
                                        target-len))
                        (stiffness (if (member (edge-kind edge) '(:semantic :boundary))
                                       (* stiffness (graph-pull graph))
                                       stiffness))
                        (dist (max 0.01 (sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))
                        (force (/ (* stiffness (- dist target-len)) dist))
                        (wa (/ force (max 1.0 (* 0.15 (node-degree a)))))
                        (wb (/ force (max 1.0 (* 0.15 (node-degree b))))))
                   (incf (node-fx a) (* wa dx)) (incf (node-fy a) (* wa dy))
                   (incf (node-fz a) (* wa dz))
                   (decf (node-fx b) (* wb dx)) (decf (node-fy b) (* wb dy))
                   (decf (node-fz b) (* wb dz)))))
      ;; Integrate velocities & positions
      (flet ((speed (v f)
               (max -40.0 (min 40.0 (* damping (+ v (* f dt)))))))
        (loop for node across nodes
              ;; Pieces of a syntax tree still move when the rest has its place.
              unless (and arranged (null (node-owner node)))
              do (setf (node-vx node) (speed (node-vx node) (node-fx node))
                       (node-vy node) (speed (node-vy node) (node-fy node))
                       (node-vz node) (speed (node-vz node) (node-fz node)))
                 (incf (node-x node) (* (node-vx node) dt heat))
                 (incf (node-y node) (* (node-vy node) dt heat))
                 (incf (node-z node) (* (node-vz node) dt heat))))
      (setf (graph-heat graph) (* heat 0.9965)))))
