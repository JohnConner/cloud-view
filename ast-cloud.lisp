(ql:quickload '(:sdl2 :cl-opengl))

(defpackage :ast-graph
  (:use :cl)
  (:export :visualize-file))

(in-package :ast-graph)

;;; DATA STRUCTURES
(defstruct node
  id label kind
  (x 0.0) (y 0.0) (z 0.0)
  (vx 0.0) (vy 0.0) (vz 0.0)
  (fx 0.0) (fy 0.0) (fz 0.0)
  color)

(defstruct edge
  from to kind) ; :syntax (parent->child) or :semantic (shared symbol)

;;; 1. PARSE & BUILD GRAPH
(defun read-file-forms (filepath)
  (with-open-file (stream filepath :direction :input)
    (loop for form = (read stream nil :eof)
          until (eq form :eof)
          collect form)))

(defun build-graph (forms)
  (let ((nodes (make-array 0 :adjustable t :fill-pointer 0))
        (edges (make-array 0 :adjustable t :fill-pointer 0))
        (symbol-table (make-hash-table :test 'eq))
        (next-id 0))
    (labels ((add-node (label kind color)
               (let ((n (make-node :id next-id
                                   :label label
                                   :kind kind
                                   ;; Start in a small random 3D cloud
                                   :x (- (random 6.0) 3.0)
                                   :y (- (random 6.0) 3.0)
                                   :z (- (random 6.0) 3.0)
                                   :color color)))
                 (incf next-id)
                 (vector-push-extend n nodes)
                 n))
             (walk (form parent)
               (let* ((is-list (consp form))
                      (color (cond (is-list '(0.2 0.6 1.0))      ; Lists = Blue
                                   ((symbolp form) '(0.2 0.9 0.4)) ; Symbols = Green
                                   (t '(1.0 0.5 0.2))))            ; Literals = Orange
                      (curr (add-node form (if is-list :list :atom) color)))
                 ;; 1. Structural edge (Parent -> Child)
                 (when parent
                   (vector-push-extend (make-edge :from parent :to curr :kind :syntax) edges))
                 ;; 2. Semantic edge (Link identical symbols in the same file)
                 (when (and (symbolp form) (not (keywordp form)) (not (null form)))
                   (let ((hub (gethash form symbol-table)))
                     (if hub
                         (vector-push-extend (make-edge :from hub :to curr :kind :semantic) edges)
                         (setf (gethash form symbol-table) curr))))
                 ;; Recurse on list children
                 (when is-list
                   (loop for item on form
                         do (walk (car item) curr)
                         when (and (cdr item) (atom (cdr item)))
                         do (walk (cdr item) curr))))))
      (walk forms nil)
      (values nodes edges))))

;;; 2. FORCE-DIRECTED 3D PHYSICS STEP
(defun step-physics (nodes edges &key (dt 0.04) (repulsion 1.2) (damping 0.85))
  (let ((n (length nodes)))
    ;; Reset forces + apply gentle gravity toward origin (0,0,0)
    (loop for i below n
          for node = (aref nodes i)
          do (setf (node-fx node) (* -0.15 (node-x node))
                   (node-fy node) (* -0.15 (node-y node))
                   (node-fz node) (* -0.15 (node-z node))))

    ;; Pairwise Repulsion (all nodes push slightly apart)
    (loop for i below n
          for a = (aref nodes i)
          do (loop for j from (1+ i) below n
                   for b = (aref nodes j)
                   for dx = (- (node-x a) (node-x b))
                   for dy = (- (node-y a) (node-y b))
                   for dz = (- (node-z a) (node-z b))
                   for dist-sq = (+ (* dx dx) (* dy dy) (* dz dz) 0.05)
                   for dist = (sqrt dist-sq)
                   for force = (/ repulsion dist-sq)
                   for fx = (* force (/ dx dist))
                   for fy = (* force (/ dy dist))
                   for fz = (* force (/ dz dist))
                   do (incf (node-fx a) fx) (incf (node-fy a) fy) (incf (node-fz a) fz)
                      (decf (node-fx b) fx) (decf (node-fy b) fy) (decf (node-fz b) fz)))

    ;; Spring Attraction along edges
    (loop for edge across edges
          for a = (edge-from edge)
          for b = (edge-to edge)
          for is-syntax = (eq (edge-kind edge) :syntax)
          for target-len = (if is-syntax 0.6 1.2)
          for stiffness = (if is-syntax 2.5 0.6) ; Syntax springs are stiffer than symbol links
          for dx = (- (node-x b) (node-x a))
          for dy = (- (node-y b) (node-y a))
          for dz = (- (node-z b) (node-z a))
          for dist = (max 0.01 (sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
          for force = (* stiffness (- dist target-len))
          for fx = (* force (/ dx dist))
          for fy = (* force (/ dy dist))
          for fz = (* force (/ dz dist))
          do (incf (node-fx a) fx) (incf (node-fy a) fy) (incf (node-fz a) fz)
             (decf (node-fx b) fx) (decf (node-fy b) fy) (decf (node-fz b) fz))

    ;; Integrate velocities & positions
    (loop for node across nodes
          do (setf (node-vx node) (* (+ (node-vx node) (* (node-fx node) dt)) damping)
                   (node-vy node) (* (+ (node-vy node) (* (node-fy node) dt)) damping)
                   (node-vz node) (* (+ (node-vz node) (* (node-fz node) dt)) damping))
             (incf (node-x node) (* (node-vx node) dt))
             (incf (node-y node) (* (node-vy node) dt))
             (incf (node-z node) (* (node-vz node) dt)))))

;;; 3. RENDER: OpenGL Points + Blended Lines
(defun visualize-file (filepath)
  (multiple-value-bind (nodes edges) (build-graph (read-file-forms filepath))
    (let ((rot-x 20.0)
          (rot-y 0.0)
          (zoom -15.0)
          (paused nil))
      (format t "Loaded ~A nodes and ~A edges.~%" (length nodes) (length edges))
      (sdl2:with-init (:everything)
        (sdl2:with-window (win :title (format nil "3D AST Graph: ~A" filepath)
                               :w 1200 :h 800
                               :flags '(:opengl :shown))
          (sdl2:with-gl-context (gl-context win)
            (gl:enable :depth-test)
            (gl:enable :point-smooth)
            (gl:enable :blend)
            (gl:blend-func :src-alpha :one-minus-src-alpha)
            (gl:point-size 5.5)

            (gl:matrix-mode :projection)
            (gl:load-identity)
            (let ((aspect (/ 1200.0 800.0)))
              (gl:frustum (* -0.1 aspect) (* 0.1 aspect) -0.1 0.1 0.1 150.0))
            (gl:matrix-mode :modelview)

            (sdl2:with-event-loop (:method :poll)
              (:mousewheel (:y y)
                           (incf zoom (* y 1.0)))
              (:mousemotion (:xrel dx :yrel dy :state state)
                            (when (= state 1)
                              (incf rot-y (* dx 0.5))
                              (incf rot-x (* dy 0.5))))
              (:keydown (:keysym keysym)
                        (let ((sc (sdl2:scancode-value keysym)))
                          (cond ((sdl2:scancode= sc :scancode-escape)
                                 (sdl2:push-event :quit))
                                ((sdl2:scancode= sc :scancode-space)
                                 (setf paused (not paused))))))
              (:idle ()
                     (unless paused
                       (step-physics nodes edges))

                     (gl:clear-color 0.04 0.04 0.07 1.0)
                     (gl:clear :color-buffer :depth-buffer)
                     (gl:load-identity)
                     (gl:translate 0.0 0.0 zoom)
                     (gl:rotate rot-x 1.0 0.0 0.0)
                     (gl:rotate rot-y 0.0 1.0 0.0)

                     ;; Draw Edges first (translucent lines)
                     (gl:line-width 1.2)
                     (gl:begin :lines)
                     (loop for edge across edges
                           for a = (edge-from edge)
                           for b = (edge-to edge)
                           do (if (eq (edge-kind edge) :syntax)
                                  (gl:color 0.35 0.55 0.85 0.45)  ; Cool blue: AST hierarchy
                                  (gl:color 0.25 0.90 0.55 0.18)) ; Faint green: shared symbols
                              (gl:vertex (node-x a) (node-y a) (node-z a))
                              (gl:vertex (node-x b) (node-y b) (node-z b)))
                     (gl:end)

                     ;; Draw Nodes on top
                     (gl:begin :points)
                     (loop for node across nodes
                           for (r g b) = (node-color node)
                           do (gl:color r g b 1.0)
                              (gl:vertex (node-x node) (node-y node) (node-z node)))
                     (gl:end)

                     (sdl2:gl-swap-window win)
                     (sdl2:delay 16))
              (:quit () t))))))))
