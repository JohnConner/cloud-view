(in-package :ast-graph)

;;; Class inheritance as a view of its own: a tree that grows to the right, in place of
;;; the cloud. Like a circle, it is made of the nodes of the project, where it has them.

(defun superclass-refs (definition)
  "The REFs of the direct superclasses that DEFINITION names, or :NONE if it is no class."
  (let* ((form (cst-form (definition-cst definition)))
         (head (plain-head (or (head-name (definition-cst definition)) ""))))
    (cond ((member head '("DEFCLASS" "DEFINE-CONDITION") :test #'string=)
           (and (listp (third form)) (remove-if-not #'ref-p (third form))))
          ((string= head "DEFSTRUCT")
           (let ((include (and (consp (second form))
                               (find-if (lambda (option)
                                          (and (consp option) (eq :include (first option))))
                                        (rest (second form))))))
             (and include (ref-p (second include)) (list (second include)))))
          (t :none))))

(defparameter *plain-superclasses* '("STANDARD-OBJECT" "STRUCTURE-OBJECT" "T"))

(defparameter *class-step* 5.0 "How far a subclass is to the right.")
(defparameter *class-gap* 0.7 "How far the classes below each other are apart.")

(defun class-tree (project whole)
  "The classes of PROJECT in a tree, with nodes from its graph WHOLE, as a list of lists
like (NODE X Y), and the edges between them. A superclass from elsewhere gets a node of
its own. Other superclasses than the first are lines across."
  (let ((placed '()) (edges '()) (heights (make-hash-table :test 'eq))
        (resolver (make-project-resolver (project-packages project) (project-definitions project)
                                         (project-live-p project)))
        (nodes (make-hash-table :test 'eq)) (outside (make-hash-table :test 'equal))
        (parents (make-hash-table :test 'eq)) ; node -> its superclasses
        (classes '()) (roots '()) (children (make-hash-table :test 'eq))
        (used (make-hash-table :test 'eq)))
    (loop for node across (graph-nodes whole)
          when (and (node-definition node) (null (node-owner node)))
            do (setf (gethash (node-definition node) nodes) node))
    (flet ((parent (ref definition)
             (let ((target (resolve resolver ref (definition-package definition))))
               (cond ((definition-p target)
                      (and (not (eq target definition))
                           (not (eq :none (superclass-refs target)))
                           (gethash target nodes)))
                     ((member (ref-name ref) *plain-superclasses* :test #'string=) nil)
                     (t (let ((key (cons target (ref-name ref))))
                          (or (gethash key outside)
                              (setf (gethash key outside)
                                    (make-node :label (string-downcase (ref-name ref))
                                               :kind :class
                                               :dependency
                                               (find target (project-dependencies project)
                                                     :key #'dependency-name :test #'equal)
                                               :color (mapcar (lambda (c) (* 1.5 c))
                                                              (kind-color :dependency)))))))))))
      (dolist (definition (project-definitions project))
        (let ((refs (superclass-refs definition)) (node (gethash definition nodes)))
          (unless (eq refs :none)
            (push node classes)
            (setf (gethash node parents)
                  (remove nil (mapcar (lambda (ref) (parent ref definition)) refs)))))))
    (setf classes (append (loop for node being the hash-values of outside collect node)
                          (nreverse classes)))
    (flet ((beneath-p (node top)
             ;; A circle of superclasses is an error in the project, but must not hang us.
             (loop for one = node then (first (gethash one parents))
                   repeat 1000 while one thereis (eq one top))))
      (dolist (node classes)
        (let ((parent (first (gethash node parents))))
          (cond ((or (null parent) (beneath-p parent node))
                 (push node roots)
                 (when parent (pop (gethash node parents))))
                (t (push node (gethash parent children)))))))
    ;; Families first, large ones on top, and classes that are by themselves below.
    (labels ((size (node) (reduce #'+ (mapcar #'size (gethash node children))
                                  :initial-value 1))
             (depth (node) (1+ (reduce #'max (mapcar #'depth (gethash node children))
                                       :initial-value 0)))
             (leaves (node) (max 1 (reduce #'+ (mapcar #'leaves (gethash node children)))))
             (name< (a b) (string< (node-label a) (node-label b)))
             (place (node x top)
               "Put NODE and what is beneath it from TOP down. Returns the next free Y."
               (setf (gethash node used) t)
               (let ((y top) (below (sort (copy-list (gethash node children)) #'name<)))
                 (dolist (child below)
                   (setf y (place child (+ x *class-step*) y)))
                 (setf (gethash node heights)
                       (if below
                           (/ (+ (gethash (first below) heights)
                                 (gethash (first (last below)) heights))
                              2.0)
                           top))
                 (push (list node x (gethash node heights)) placed)
                 (if below y (- top *class-gap*)))))
      (setf roots (sort roots (lambda (a b)
                                (let ((m (size a)) (n (size b)))
                                  (if (= m n) (name< a b) (> m n))))))
      ;; In columns, so that the whole is about as wide as a window.
      (let* ((total (reduce #'+ (mapcar #'leaves roots)))
             (deepest (reduce #'max (mapcar #'depth roots) :initial-value 1))
             (rows (max 24 (ceiling (sqrt (* total deepest 0.55 (/ *class-step* *class-gap*))))))
             (x 0.0) (y 0.0) (width 0))
        (dolist (root roots)
          (when (and (minusp y) (> (+ (/ (- y) *class-gap*) (leaves root)) rows))
            (incf x (* *class-step* (+ width 0.3)))
            (setf y 0.0 width 0))
          (setf width (max width (depth root)))
          (setf y (- (place root x y) (if (gethash root children) (* 0.6 *class-gap*) 0.0))))))
    (loop for (node) in placed
          do (dolist (parent (gethash node parents))
               (when (gethash parent used)
                 (push (make-edge :from node :to parent :kind :inherits) edges))))
    (values (nreverse placed) (nreverse edges))))

(defun draw-classes (visit)
  "Show the class tree in VISIT."
  (leave-circle visit)
  (contract-all (visit-graph visit))
  (multiple-value-bind (nodes edges) (class-tree (visit-project visit) (visit-graph visit))
    (when (null nodes) (error "~A defines no classes" (project-name (visit-project visit))))
    (show-view visit "c" nodes edges
               :title (format nil "~D classes, each to the right of its superclass"
                              (length nodes))
               :again #'draw-classes)))

(defun open-class (app node)
  "Go to a superclass that another project defines."
  (let ((name (node-label node)))
    (if (and (node-dependency node) (eq :openable (dependency-status (node-dependency node))))
        (visit-designator
         app (dependency-name (node-dependency node)) :from-graph t
         :then (lambda (visit)
                 (let ((class (find-if (lambda (other)
                                         (and (eq :class (node-kind other))
                                              (string= name (node-label other))))
                                       (graph-nodes (visit-graph visit)))))
                   (when class (select app class :focus t)))))
        (say app "~A is not defined in a project that can be opened" name))))

(setf *command-group* "Moving within a project")

(defcommand show-classes ("c") (app)
  "Show which class inherits from which, or everything"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (cond ((view-shown-p visit "c") (show-whole app))
          (t (draw-classes visit)
             (reset-view app)
             (say app "Each class is to the right of its first superclass. c shows everything")))))
