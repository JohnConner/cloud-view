(in-package :ast-graph)

;;; 3. RENDER: OpenGL points, blended lines and cubes, with an overlay for text

(defparameter *slope* 0.577 "Tangent of half the vertical field of view.")
(defparameter *bar-height* 34)
(defparameter *line-height* 20)
(defparameter *rows* 12 "Most matches listed above the minibuffer.")


;;; Camera

(defun cloud-bounds (graph)
  "The middle of GRAPH as a list, and the distance from there to its farthest node."
  (let* ((nodes (graph-nodes graph)) (count (length nodes))
         (x 0.0) (y 0.0) (z 0.0) (farthest 0.0))
    (declare (type single-float x y z farthest))
    (loop for node across nodes
          do (incf x (node-x node)) (incf y (node-y node)) (incf z (node-z node)))
    (setf x (/ x count) y (/ y count) z (/ z count))
    (loop for node across nodes
          do (setf farthest (max farthest (+ (expt (- (node-x node) x) 2)
                                             (expt (- (node-y node) y) 2)
                                             (expt (- (node-z node) z) 2)))))
    (values (list x y z) (sqrt farthest))))

(defun flat-bounds (app graph)
  "The middle of GRAPH, a flat view, and how far away the camera has to be to see it all."
  (let ((bounds (list nil nil nil nil)) (room 1.35) (tall 1.35) (shift 0.07))
    (flet ((widen (index value function)
             (setf (nth index bounds)
                   (if (nth index bounds) (funcall function value (nth index bounds)) value))))
      (loop for node across (graph-nodes graph)
            do (widen 0 (node-x node) #'min) (widen 1 (node-x node) #'max)
               (widen 2 (node-y node) #'min) (widen 3 (node-y node) #'max)))
    (destructuring-bind (left right bottom top) bounds
      ;; The bars at the top and the names at the right need some room.
      (when (current-inside (current-visit app))
        (let ((width (- right left)))
          (incf right (* 0.27 width))
          ;; A cube is wider than a point.
          (dolist (curve (inside-curves (current-inside (current-visit app))))
            (setf top (max top (curve-top curve))))
          (loop for node across (graph-nodes graph)
                when (cube-p node)
                  do (setf top (max top (+ (node-y node) 1.3))
                           bottom (min bottom (- (node-y node) 1.3))))
          (when (cube-p (inside-center (current-inside (current-visit app))))
            (decf left (* 0.08 width)))
          (setf room 1.12 tall 1.32 shift 0.1)))
      (values (list (/ (+ left right) 2.0) (+ (/ (+ bottom top) 2.0) (* shift (- top bottom))) 0.0)
              (max 5.0 (/ (max (* tall (- top bottom))
                               (/ (* room (- right left) (app-height app)) (app-width app)))
                          (* 2.0 *slope*)))))))

(defun turned-bounds (app graph)
  "The middle of GRAPH as it is turned now, and how far away the camera has to be to see it
all. With few nodes that fills the window better than room for each way to turn them."
  (let* ((a (* (app-rot-x app) (/ pi 180.0))) (b (* (app-rot-y app) (/ pi 180.0)))
         (ca (coerce (cos a) 'single-float)) (sa (coerce (sin a) 'single-float))
         (cb (coerce (cos b) 'single-float)) (sb (coerce (sin b) 'single-float))
         ;; To the right, up and towards the camera, as in MAKE-PROJECTOR
         (places (loop for node across (graph-nodes graph)
                       for x = (node-x node)
                       for y = (node-y node)
                       for z = (node-z node)
                       for z1 = (- (* cb z) (* sb x))
                       collect (list (+ (* cb x) (* sb z)) (- (* ca y) (* sa z1))
                                     (+ (* sa y) (* ca z1))))))
    (flet ((middle (key)
             (/ (+ (reduce #'min places :key key) (reduce #'max places :key key)) 2.0)))
      (let ((x (middle #'first)) (z (middle #'third))
            ;; A little lower in the window, because there is a bar with buttons above.
            (y (+ (middle #'second)
                  (* 0.09 (- (reduce #'max places :key #'second)
                             (reduce #'min places :key #'second)))))
            (wide (/ (float (app-width app) 1.0) (app-height app))))
        (values
         ;; Back from the turned directions
         (let ((z1 (- (* ca z) (* sa y))))
           (list (- (* cb x) (* sb z1)) (+ (* ca y) (* sa z)) (+ (* sb x) (* cb z1))))
         (max 5.0
              (loop for (px py pz) in places
                    ;; Names are at the right, and bars above.
                    maximize (+ (- pz z) (/ (max (/ (abs (- px x)) (* 0.72 wide))
                                                 (/ (abs (- py y)) 0.72))
                                            *slope*)))))))))

(defun slope (app)
  "Tangent of half the vertical angle that the window shows, which zooming in narrows."
  (/ *slope* (app-magnification app)))

(defparameter *zoom-speed* 0.3 "How much of the zoom that is left is done in each frame.")

(defun magnify (app factor x y)
  "Enlarge the picture by FACTOR around X, Y in the window.
The camera stays where it is, so all of the picture grows alike, near or far. Moving the
camera closer instead enlarges what is near more than the rest, and no single place in the
window could stay put."
  (let* ((old (app-magnification app)) (new (max *smallest-picture* (min *largest-picture* (* factor old))))
         (factor (/ new old)))
    (setf (app-magnification app) new)
    (destructuring-bind (pan-x pan-y) (app-pan app)
      (flet ((shift (place middle pan)
               (let ((from (- place middle))) (+ from (* factor (- pan from))))))
        (setf (app-pan app) (list (shift x (/ (app-width app) 2.0) pan-x)
                                  (shift y (/ (app-height app) 2.0) pan-y)))))))

(defun advance-zoom (app)
  "Do the next part of a zoom, so that a turn of the wheel takes a few frames."
  (let ((left (app-zoom-left app)))
    (unless (zerop left)
      (let ((step (if (< (abs left) 0.005) left (* *zoom-speed* left))))
        (decf (app-zoom-left app) step)
        (magnify app (exp step) (first (app-zoom-place app)) (second (app-zoom-place app)))))))

(defun fitting-view (app graph middle radius)
  "What the camera looks at, and from how far away, to have all of GRAPH in the window. MIDDLE and
RADIUS are its CLOUD-BOUNDS."
  (let ((visit (current-visit app)))
    (cond ((visit-busy visit) (turned-bounds app graph))
          ;; A flat view has no corner to turn into view, and may be wide and low.
          ((flat-view visit) (flat-bounds app graph))
          (t (values middle (focus-distance radius))))))

(defun focus-distance (radius)
  "How far away the camera is from a focused node, in a cloud with that RADIUS."
  (* 1.9 (max 3.0 radius)))

(defun follow-camera (app)
  "Ease the camera towards the focused node, or fit the cloud. Once the user has zoomed,
the camera stays, and only the picture changes."
  (let ((graph (current-graph app)) (focus (app-focus app)))
    (when graph
      (advance-zoom app)
      (advance-turn app)
      (advance-pan app)
      (multiple-value-bind (middle radius) (cloud-bounds graph)
        (setf (app-radius app) (max 3.0 radius))
        (let ((fit (focus-distance radius)))
          (cond ((app-auto-fit app)
                 (unless focus
                   (setf (values middle fit) (fitting-view app graph middle radius)))
                 (incf (app-distance app) (* 0.08 (- fit (app-distance app))))
                 (incf (app-magnification app)
                       (* 0.08 (- (if focus (app-focus-size app) 1.0) (app-magnification app)))))
                ((< (app-distance app) (* 1.05 (app-radius app)))
                 ;; The user zoomed while the camera was still on its way out, or the cloud has
                 ;; grown. Back off until all is in front of the camera, at the same size.
                 (let ((distance (+ (app-distance app) (* 0.08 (- fit (app-distance app))))))
                   (setf (app-magnification app) (* (app-magnification app)
                                                    (/ distance (app-distance app)))
                         (app-distance app) distance)))))
        (when (or focus (app-auto-fit app))
          (setf (app-center app)
                (mapcar (lambda (now goal) (+ now (* 0.12 (- goal now))))
                        (app-center app)
                        (if focus (list (node-x focus) (node-y focus) (node-z focus)) middle))))
        ;; What was panned away, or is far off after zooming, has to come to the middle.
        (when focus
          (setf (app-pan app) (mapcar (lambda (pan) (* 0.88 pan)) (app-pan app))))))))

(defun make-projector (app)
  "A function from a point to window X and Y and its depth, or NIL if it is behind us."
  (destructuring-bind (tx ty tz) (app-center app)
    (let* ((a (* (app-rot-x app) (/ pi 180.0))) (b (* (app-rot-y app) (/ pi 180.0)))
           (ca (coerce (cos a) 'single-float)) (sa (coerce (sin a) 'single-float))
           (cb (coerce (cos b) 'single-float)) (sb (coerce (sin b) 'single-float))
           (w (/ (app-width app) 2.0)) (h (/ (app-height app) 2.0))
           (distance (app-distance app))
           (roll (* (app-roll app) (/ pi 180.0)))
           (cr (coerce (cos roll) 'single-float)) (sr (coerce (sin roll) 'single-float))
           (scale (/ h (slope app))))
      (destructuring-bind (pan-x pan-y) (app-pan app)
        (lambda (x y z)
          (let* ((x (- x tx)) (y (- y ty)) (z (- z tz))
                 (x1 (+ (* cb x) (* sb z)))
                 (z1 (- (* cb z) (* sb x)))
                 (y1 (- (* ca y) (* sa z1)))
                 (depth (- distance (+ (* sa y) (* ca z1)))))
            (when (> depth 0.1)
              (values (+ w pan-x (/ (* scale (+ (* cr x1) (* sr y1))) depth))
                      (- (+ h pan-y) (/ (* scale (- (* cr y1) (* sr x1))) depth))
                      depth))))))))

(defun point-at (app x y depth)
  "The point DEPTH away that is drawn at X, Y in the window. Undoes MAKE-PROJECTOR."
  (flet ((turn (degrees)
           (let ((angle (* degrees (/ pi 180.0))))
             (values (coerce (cos angle) 'single-float) (coerce (sin angle) 'single-float)))))
    (multiple-value-bind (ca sa) (turn (app-rot-x app))
      (multiple-value-bind (cb sb) (turn (app-rot-y app))
        (destructuring-bind (pan-x pan-y) (app-pan app)
          (let* ((w (/ (app-width app) 2.0)) (h (/ (app-height app) 2.0))
                 (size (/ (* depth (slope app)) h))
                 (across (* size (- x w pan-x)))
                 (high (* size (- (+ h pan-y) y)))
                 (cr (turn (app-roll app))) (sr (nth-value 1 (turn (app-roll app))))
                 (right (- (* cr across) (* sr high)))
                 (up (+ (* sr across) (* cr high)))
                 (near (- (app-distance app) depth))
                 (back (- (* ca near) (* sa up))))
            (mapcar #'+ (app-center app)
                    (list (- (* cb right) (* sb back))
                          (+ (* ca up) (* sa near))
                          (+ (* sb right) (* cb back))))))))))

(defun depth-near (app x y)
  "How far away the code at X, Y in the window is: an average, mostly of the nodes nearest
to there."
  (let ((project (make-projector app)) (total 0.0) (weights 0.0))
    (loop for node across (graph-nodes (current-graph app))
          do (multiple-value-bind (node-x node-y depth)
                 (funcall project (node-x node) (node-y node) (node-z node))
               (when node-x
                 (let ((weight (/ (expt (+ 900.0 (expt (- node-x x) 2) (expt (- node-y y) 2))
                                        2))))
                   (incf total (* weight depth))
                   (incf weights weight)))))
    (if (plusp weights) (/ total weights) (app-distance app))))

(defun find-pivot (app)
  "The point to turn the cloud around: its middle, or what is in the middle of the window once
the user has zoomed, so that this doesn't swing out of sight."
  (unless (or (app-auto-fit app) (app-focus app) (null (current-graph app)))
    (let ((x (/ (app-width app) 2.0)) (y (/ (app-height app) 2.0)))
      (point-at app x y (depth-near app x y)))))

(defun turn-camera (app dx dy &optional (roll 0.0))
  "Turn the cloud by so many degrees around APP-PIVOT, which stays where it is drawn. ROLL turns
the picture itself, clockwise."
  (let ((pivot (app-pivot app)))
    (multiple-value-bind (x y depth)
        (and pivot (apply (make-projector app) pivot))
      (incf (app-rot-y app) dx)
      (incf (app-rot-x app) dy)
      (incf (app-roll app) roll)
      (when x
        (setf (app-center app)
              (mapcar (lambda (center pivot now) (+ center (- pivot now)))
                      (app-center app) pivot (point-at app x y depth)))))))

;;; Turns and pans that are asked for with a number take some frames, and end exactly there.

(defparameter *glide-frames* 24 "How many frames a turn or a pan by a command takes.")

(defun glide-share (frame)
  "What part of the way that is left to do in FRAME, counted from 0: slowly at both ends."
  (flet ((done (frame) (let ((part (/ (float frame 1.0) *glide-frames*))) (* part part (- 3 (* 2 part))))))
    (if (>= (1+ frame) *glide-frames*)
        1.0
        (/ (- (done (1+ frame)) (done frame)) (- 1.0 (done frame))))))

(defun lasting-pivot (app)
  "FIND-PIVOT, but the same as last time while that is still in the middle of the window. How far away
the code there is depends on how it is turned, so turning back would else end somewhere else."
  (let ((last (app-turned-around app)) (pivot (find-pivot app)))
    (setf (app-turned-around app)
          (if (and last pivot
                   (multiple-value-bind (x y) (apply (make-projector app) last)
                     (and x (< (abs (- x (/ (app-width app) 2.0))) 0.5)
                          (< (abs (- y (/ (app-height app) 2.0))) 0.5))))
              last
              pivot))))

(defun turn-smoothly (app across tilt roll)
  "Turn the cloud by so many degrees over the next frames, after what is left of the last turn."
  (let ((last (app-turning app)))
    (setf (app-turning app)
          (make-turning :across (+ (if last (turning-across last) (app-rot-y app)) across)
                        :tilt (+ (if last (turning-tilt last) (app-rot-x app)) tilt)
                        :roll (+ (if last (turning-roll last) (app-roll app)) roll)
                        :pivot (lasting-pivot app)))))

(defun advance-turn (app)
  (let ((turning (app-turning app)))
    (when turning
      (let ((share (glide-share (turning-frame turning))) (dragged-around (app-pivot app)))
        (flet ((part (goal now) (* share (- goal now))))
          (setf (app-pivot app) (turning-pivot turning))
          (turn-camera app (part (turning-across turning) (app-rot-y app))
                       (part (turning-tilt turning) (app-rot-x app))
                       (part (turning-roll turning) (app-roll app)))
          (setf (app-pivot app) dragged-around))
        (when (>= (incf (turning-frame turning)) *glide-frames*)
          ;; Not the sum of the parts, which is a little off
          (setf (app-rot-y app) (rem (turning-across turning) 360.0)
                (app-rot-x app) (rem (turning-tilt turning) 360.0)
                (app-roll app) (mod (turning-roll turning) 360.0)
                (app-turning app) nil))))))

(defun pan-smoothly (app dx dy)
  "PAN over the next frames, after what is left of the last time."
  (pan app 0.0 0.0)
  (destructuring-bind (frame x y) (or (app-panning app) '(0 0.0 0.0))
    (declare (ignore frame))
    (setf (app-panning app) (list 0 (+ x dx) (+ y dy)))))

(defun advance-pan (app)
  (when (app-panning app)
    (if (app-focus app)
        ;; Something else is to come to the middle since.
        (setf (app-panning app) nil)
        (destructuring-bind (frame x y) (app-panning app)
          (let* ((share (glide-share frame)) (dx (* share x)) (dy (* share y)))
            (pan app dx dy)
            (setf (app-panning app)
                  (unless (>= (1+ frame) *glide-frames*) (list (1+ frame) (- x dx) (- y dy)))))))))

(defun camera-moves-p (app)
  "True while a command that moves the camera is still under way."
  (or (app-turning app) (app-panning app) (/= 0 (app-zoom-left app))))

(defun finish-gliding (app)
  "Do at once what is left of a turn and a pan."
  (loop while (or (app-turning app) (app-panning app))
        do (advance-turn app)
           (advance-pan app)))

(defun set-camera (app)
  (let* ((near 0.1)
         (top (* near (slope app)))
         (right (* top (/ (float (app-width app)) (app-height app)))))
    (destructuring-bind (pan-x pan-y) (app-pan app)
      ;; Panning shifts the frustum, so it moves everything by whole pixels.
      (let ((dx (* right 2.0 (/ pan-x (app-width app))))
            (dy (* top 2.0 (/ pan-y (app-height app)))))
        (gl:matrix-mode :projection)
        (gl:load-identity)
        (gl:frustum (- (- right) dx) (- right dx) (+ (- top) dy) (+ top dy) near 2000.0)))
    (gl:matrix-mode :modelview)
    (gl:load-identity)
    (gl:translate 0.0 0.0 (- (app-distance app)))
    (gl:rotate (- (app-roll app)) 0.0 0.0 1.0)
    (gl:rotate (app-rot-x app) 1.0 0.0 0.0)
    (gl:rotate (app-rot-y app) 0.0 1.0 0.0)
    (destructuring-bind (x y z) (app-center app)
      (gl:translate (- x) (- y) (- z)))))

(defun cube-half (app node)
  "Half the side of a cube. It grows with the cloud, to stay easy to click."
  (* (if (eq :trail (node-kind node)) 1.5 1.0)
     (max 0.45 (* 0.032 (app-radius app)))))

;;; The cloud

(defun draw-edge-line (edge)
  (let ((a (edge-from edge)) (b (edge-to edge)))
    (gl:vertex (node-x a) (node-y a) (node-z a))
    (gl:vertex (node-x b) (node-y b) (node-z b))))

(defparameter *uses-color* '(0.25 0.90 0.55))
(defparameter *used-by-color* '(1.0 0.45 0.60))
(defparameter *part-color* '(0.35 0.55 0.85))
(defparameter *boundary-color* '(0.68 0.48 0.95))
(defparameter *inherits-color* '(0.25 0.90 0.45))

(defun draw-edges (graph lit profile circle marks)
  "Edges of the node LIT are drawn brighter, and those from its users in another color.
With a PROFILE, see DRAW-TIMINGS."
  (let* ((edges (graph-edges graph)) (weights (and (busy-p circle) (busy-weights circle)))
         (fade (* (if (or profile marks) 0.35 1.0)
                  (min 1.0 (sqrt (/ 500.0 (max 1 (length edges))))))))
    (when weights (draw-sums weights edges lit profile fade))
    (gl:line-width 1.2)
    (gl:begin :lines)
    (loop for edge across edges
          unless (or (eq :trail (edge-kind edge))
                     (and weights (gethash edge weights))
                     (and profile (gethash edge (profile-shown profile))))
            do (let ((bright (and lit (or (eq (edge-from edge) lit) (eq (edge-to edge) lit)))))
                 (ecase (edge-kind edge)
                   ((:syntax :method) (destructuring-bind (r g b) *part-color*
                                        (gl:color r g b (if bright 0.9 (* 0.40 (max 0.4 fade))))))
                   (:semantic (destructuring-bind (r g b)
                                  (if (and bright (eq (edge-to edge) lit))
                                      *used-by-color*
                                      *uses-color*)
                                (gl:color r g b (cond (bright 0.8)
                                                      ;; There is room to see them.
                                                      (circle (* 0.40 fade))
                                                      (t (* 0.18 fade))))))
                   (:inherits (destructuring-bind (r g b) *inherits-color*
                                (gl:color r g b (if bright 0.95 0.45))))
                   (:boundary (destructuring-bind (r g b) *boundary-color*
                                (gl:color r g b (if bright 0.8 (* 0.35 fade))))))
                 (draw-edge-line edge)))
    (gl:end)
    (gl:line-width 2.5)
    (gl:begin :lines)
    (loop for edge across edges
          when (eq :trail (edge-kind edge))
            do (destructuring-bind (r g b) (kind-color :trail) (gl:color r g b 0.85))
               (draw-edge-line edge))
    (gl:end)))

(defun draw-sums (weights edges lit profile fade)
  "The lines in EDGES that stand for many uses, as WEIGHTS says: thicker for more of them."
  (loop for edge across edges
        for weight = (gethash edge weights)
        when (and weight (not (and profile (gethash edge (profile-shown profile)))))
          do (let ((from-lit (eq lit (edge-from edge))) (to-lit (eq lit (edge-to edge)))
                   (boundary (eq :boundary (edge-kind edge))))
               (destructuring-bind (r g b) (cond (boundary *boundary-color*)
                                                 (to-lit *used-by-color*)
                                                 (t *uses-color*))
                 (gl:color r g b (cond ((and lit (or from-lit to-lit)) 0.95)
                                       ;; Many lines would hide what they are between.
                                       (t (* fade (max 0.12 (min 0.6 (/ 25.0 (length edges)))))))))
               (gl:line-width (sum-width weight))
               (gl:begin :lines)
               (draw-edge-line edge)
               (gl:end))))

(defun sum-width (weight)
  "The thickness of a line that stands for WEIGHT uses."
  (min 7.0 (+ 1.0 (* 0.9 (log (max 1 weight) 2.0)))))

(defun heat-style (heat)
  "Red, green, blue, opacity and thickness of a line, for a HEAT from 0 to 1."
  (values (+ 0.45 (* 0.55 heat)) (+ 0.08 (* 0.52 heat)) (+ 0.05 (* 0.25 heat heat))
          (+ 0.25 (* 0.75 heat))
          (+ 1.0 (* 7.0 heat))))

(defun draw-timings (profile circle &optional busy)
  "Lines are brighter, more opaque and thicker the more CPU time was spent in the call. Only
those in CIRCLE or BUSY, if there is one."
  (let ((edges (sort (loop for edge being the hash-keys of (profile-shown profile)
                             using (hash-value heat)
                           when (or (and (null circle)
                                         (or (null busy)
                                             (and (gethash (edge-from edge) (busy-places busy))
                                                  (gethash (edge-to edge) (busy-places busy))
                                                  (or (profile-comparison profile)
                                                      (> (gethash edge (profile-edges profile) 0.0)
                                                         *inside-least*)))))
                                    (and circle
                                         (gethash (edge-from edge) (circle-places circle))
                                         (gethash (edge-to edge) (circle-places circle))
                                         (not (leads-back-p circle edge))))
                             collect (cons heat edge))
                     #'< :key #'car)))
    (loop for (heat . edge) in edges
          do (multiple-value-bind (r g b alpha width) (line-style profile edge heat)
               (gl:line-width width)
               (gl:begin :lines)
               (gl:color r g b alpha)
               (draw-edge-line edge)
               (gl:end)))))

(defun draw-marked-edges (marks lit)
  (let ((by-width (make-hash-table)))
    (dolist (edge (marks-edges marks))
      (destructuring-bind (color alpha width)
          (or (gethash edge (marks-styles marks))
              (list (first (gethash (edge-to edge) (marks-nodes marks))) 0.95 4.0))
        (cond ((not (marks-directed marks)))
              ((eq lit (edge-from edge)) (setf color *uses-color* alpha 1.0))
              ((eq lit (edge-to edge)) (setf color *used-by-color* alpha 1.0)))
        (push (list* edge alpha color) (gethash width by-width))))
    (loop for width being the hash-keys of by-width using (hash-value edges)
          do (gl:line-width width)
             (gl:begin :lines)
             (loop for (edge alpha r g b) in edges
                   do (gl:color r g b alpha)
                      (draw-edge-line edge))
             (gl:end))))

(defun mark-size (visit node)
  "What the marks in VISIT say about the size of NODE, or 1."
  (let ((marks (visit-marks visit)))
    (if marks (gethash (definition-of node) (marks-sizes marks) 1.0) 1.0)))

(defun point-size (app node)
  (* (max 0.8 (min 1.6 (/ (app-height app) 800.0)))
     (let ((mark (marked-p (current-visit app) node)))
       (if (and mark (null (third mark)) (null (node-owner node))) 1.5 1.0))
     (mark-size (current-visit app) node)
     (case (node-kind node)
       (:project 18.0) (:package 13.0) (:file 9.0)
       ((:list :atom) (if (> (visit-level (current-visit app)) 3) 4.0 5.5))
       (:form 5.0)
       (t 7.5))))

(defun draw-points (app graph profile)
  "With a PROFILE, code that took no time fades, so that the lines stand out. So does
what is not marked, when something is."
  (let* ((by-size (make-hash-table)) (visit (current-visit app)) (marks (visit-marks visit)))
    (loop for node across (graph-nodes graph)
          unless (cube-p node)
            do (push node (gethash (point-size app node) by-size)))
    (loop for size being the hash-keys of by-size using (hash-value nodes)
          do (gl:point-size size)
             (gl:begin :points)
             (dolist (node nodes)
               (let ((mark (marked-p visit node)))
                 (destructuring-bind (r g b)
                     (if (and mark (null (node-owner node))) (first mark) (node-color node))
                   (gl:color r g b (cond (marks (cond ((null mark) 0.25)
                                                       ((eq :dim (third mark)) 0.45)
                                                       (t 1.0)))
                                         ((and profile (node-definition node)
                                               (not (ran-p profile node)))
                                          0.3)
                                         (t 1.0)))))
               (gl:vertex (node-x node) (node-y node) (node-z node)))
             (gl:end))))

(defparameter *cube-faces*
  ;; shade, then corners
  '((1.00 (-1 1 -1) (-1 1 1) (1 1 1) (1 1 -1))
    (0.45 (-1 -1 -1) (1 -1 -1) (1 -1 1) (-1 -1 1))
    (0.85 (-1 -1 1) (1 -1 1) (1 1 1) (-1 1 1))
    (0.60 (-1 -1 -1) (-1 1 -1) (1 1 -1) (1 -1 -1))
    (0.72 (1 -1 -1) (1 1 -1) (1 1 1) (1 -1 1))
    (0.55 (-1 -1 -1) (-1 -1 1) (-1 1 1) (-1 1 -1))))

(defun draw-cube (app node lit)
  "Openable cubes are solid. A cube that can't be opened is an outline."
  (let ((half (cube-half app node))
        (dependency (node-dependency node)))
    (destructuring-bind (r g b) (node-color node)
      (flet ((corners (face)
               (loop for (x y z) in (rest face)
                     do (gl:vertex (+ (node-x node) (* half x))
                                   (+ (node-y node) (* half y))
                                   (+ (node-z node) (* half z))))))
        (when (or (eq :trail (node-kind node)) (eq :openable (dependency-status dependency)))
          (gl:begin :quads)
          (dolist (face *cube-faces*)
            (let ((shade (* (first face) (if (eq node lit) 1.35 1.0))))
              (gl:color (* r shade) (* g shade) (* b shade) 1.0))
            (corners face))
          (gl:end))
        (gl:line-width 1.5)
        (let ((edge (if (eq node lit) 2.2 1.5)))
          (gl:color (min 1.0 (* r edge)) (min 1.0 (* g edge)) (min 1.0 (* b edge)) 1.0))
        (dolist (face *cube-faces*)
          (gl:begin :line-loop)
          (corners face)
          (gl:end))))))

(defun draw-cloud (app)
  (let* ((visit (current-visit app))
        (graph (current-graph app))
        (profile (visit-profile visit))
        (lit (or (app-hover app) (selected app))))
    (set-camera app)
    (gl:enable :depth-test)
    (loop for node across (graph-nodes graph)
          when (cube-p node) do (draw-cube app node lit))
    ;; Lines are translucent, so they must not hide the points behind them.
    (gl:depth-mask nil)
    (draw-edges graph lit profile (or (visit-circle visit) (visit-busy visit)) (visit-marks visit))
    (when profile (draw-timings profile (visit-circle visit) (visit-busy visit)))
    (when (visit-marks visit) (draw-marked-edges (visit-marks visit) lit))
    (gl:depth-mask t)
    (draw-points app graph profile)
    (gl:disable :depth-test)))

(defun node-under-mouse (app)
  "The node to act on if the user clicks now."
  (let ((graph (current-graph app)) (project (make-projector app))
        (mx (app-mouse-x app)) (my (app-mouse-y app))
        (best nil) (best-score 1.0))
    (when (and graph (not (region-at app mx my)))
      (loop for node across (graph-nodes graph)
            do (multiple-value-bind (x y depth)
                   (funcall project (node-x node) (node-y node) (node-z node))
                 (when x
                   (let* ((reach (if (cube-p node)
                                     (max 9.0 (/ (* 1.3 (cube-half app node) (app-height app) 0.5)
                                                 (* (slope app) depth)))
                                     (+ 4.0 (* 0.5 (point-size app node)))))
                          (score (/ (sqrt (+ (expt (- x mx) 2) (expt (- y my) 2))) reach)))
                     (when (< score best-score)
                       (setf best node best-score score)))))))
    best))

;;; The overlay

(defun draw-box (x y width height color &optional (alpha 1.0))
  (destructuring-bind (r g b) color
    (gl:color r g b alpha))
  (gl:begin :quads)
  (gl:vertex x y) (gl:vertex (+ x width) y)
  (gl:vertex (+ x width) (+ y height)) (gl:vertex x (+ y height))
  (gl:end))

(defun add-region (app x y width height function)
  (push (list x y width height function) (app-regions app)))

(defun region-at (app x y)
  "The function to call for a click at X, Y on the overlay, or NIL."
  (loop for (left top width height function) in (app-regions app)
        when (and (<= left x (+ left width)) (<= top y (+ top height)))
          return function))

(defun mouse-in-p (app x y width height)
  (and (<= x (app-mouse-x app) (+ x width)) (<= y (app-mouse-y app) (+ y height))))

(defvar *for-image* nil "True while drawing what is saved, without buttons and prompts.")

(defun draw-button (app label x y height function &key (color *text*) (fill '(0.16 0.18 0.26)))
  "Returns the X after the button."
  (when *for-image* (return-from draw-button x))
  (let* ((font (app-font app)) (width (+ 18 (text-width font label))))
    (draw-box x y width height
              (if (mouse-in-p app x y width height) '(0.28 0.32 0.46) fill) 0.95)
    (draw-text font label (+ x 9) (+ y (floor (- height (font-cell-height font)) 2)) color)
    (add-region app x y width height function)
    (+ x width 6)))

(defun draw-toolbar (app)
  (draw-box 0 0 (app-width app) *bar-height* '(0.08 0.09 0.13) 0.95)
  (add-region app 0 0 (app-width app) *bar-height* #'identity)
  (loop with x = 6
        for (label command) in '(("Open project  C-x C-f" find-project)
                                 ("Back  M-," previous-package)
                                 ("Forward  C-x right" next-package)
                                 ("Find  C-s" isearch-forward)
                                 ("Fit  C-l" recenter)
                                 ("Refresh  g" refresh-package)
                                 ("Profile  C-c p" profile-package)
                                 ("Keys  ?" describe-bindings))
        do (let ((command command))
             (setf x (draw-button app label x 5 (- *bar-height* 10)
                                  (lambda (app)
                                    (unless (app-minibuffer app)
                                      (setf (app-message app) "")
                                      (funcall command app))))))
        finally (when *version*
                  ;; The title of the window has it as well.
                  (let ((left (- (app-width app) (text-width (app-font app) *version*) 12)))
                    (when (> left x)
                      (draw-text (app-font app) *version* left 8 *dim-text*))))))

(defun draw-trail (app)
  "The way back as a row of names, oldest first."
  (let ((x 8) (y (+ *bar-height* 8)) (font (app-font app)))
    (dolist (visit (if *for-image* (list (current-visit app)) (reverse (app-visits app))))
      (let ((name (project-name (visit-project visit))) (visit visit))
        (cond ((eq visit (current-visit app))
               (draw-text font name (+ x 4) (+ y 3) *text*))
              (t
               (setf x (draw-button app name x y 24
                                    (lambda (app) (return-to app visit))
                                    :color (kind-color :trail) :fill '(0.18 0.16 0.08)))
               (draw-text font ">" x (+ y 3) *dim-text*)
               (incf x 16)))))))

(defun draw-levels (app)
  "How much detail of the whole project is on screen, with buttons for less and more. Other
views have their own bars there."
  (let ((visit (current-visit app)) (font (app-font app)) (y (+ *bar-height* 88)))
    (when (and visit (not *for-image*) (null (visit-circle visit)) (null (visit-marks visit)))
      (let* ((now (visit-level visit))
             (entries (append '(("Less  [" less-detail))
                              (loop for level from 1 to (max 4 now)
                                    unless (or (and (= 2 level) (not (has-files-p visit)))
                                               (< 3 level (max 4 now)))
                                      collect (list (detail-name level) level))
                              '(("More  ]" more-detail))))
             (x (- (app-width app) 6
                   (loop for (label) in entries sum (+ 24 (text-width font label))))))
        (loop for (label action) in entries
              do (let ((action action))
                   (setf x (draw-button app label x y 24
                                        (lambda (app)
                                          (unless (app-minibuffer app)
                                            (handler-case (if (integerp action)
                                                              (show-level app action)
                                                              (funcall action app))
                                              (error (condition) (say app "~A" condition)))))
                                        :color (if (eql action now) '(1.0 1.0 1.0) *text*)
                                        :fill (if (eql action now)
                                                  '(0.24 0.40 0.74)
                                                  '(0.16 0.18 0.26))))))))))

(defun draw-behind (x y width)
  "Dim what is behind a line of text, so that it can be read."
  (draw-box (- x 4) y (+ width 8) 24 '(0.04 0.04 0.07) 0.8))

(defun draw-circle-bar (app)
  "What is on screen when it is not the whole project, and the ways to change that.
Returns true if there is anything to say about it."
  (let* ((visit (current-visit app)) (circle (and visit (visit-circle visit)))
         (font (app-font app)) (y (+ *bar-height* 88))
         (top (and visit (null circle) (null (visit-marks visit))
                   (or (visit-profile visit) (/= 3 (visit-level visit)))))
         (text (if top
                   (describe-top-level visit)
                   (and circle
                    (if (circle-key circle)
                        (circle-title circle)
                        (format nil "Around ~A: ~D of ~D, ~D step~:P"
                                (clip (node-label (circle-center circle)) 40)
                                (length (circle-nodes circle))
                                (length (project-definitions (visit-project visit)))
                                (circle-steps circle))))))
         (x 8))
    (when text
      (draw-behind (+ x 4) y (text-width font text))
      (draw-text font text (+ x 4) (+ y 3) '(1.0 1.0 1.0))
      (incf x (+ 18 (text-width font text)))
      (loop for (label command) in (cond
                                     (top '())    ; See DRAW-HIDDEN-NOTICE.
                                     ((current-inside visit)
                                      '(("Back  ^" go-out) ("Top level  y" show-project)))
                                     ((circle-key circle)
                                       (list (list (format nil "All  ~A" (circle-key circle))
                                                   'show-whole)))
                                     (t '(("Wider  w" widen-circle)
                                          ("Narrower  n" narrow-circle)
                                          ("All  f" show-whole))))
            do (let ((command command))
                 (setf x (draw-button app label x y 24
                                      (lambda (app)
                                        (handler-case (funcall command app)
                                          (error (condition) (say app "~A" condition)))))))))
    text))

(defun count-top-level (visit)
  "How many definitions and cubes the top level of VISIT shows, or packages or files at the
levels that have only those, and how many there are."
  (when (and (visit-busy visit) (busy-weights (visit-busy visit)))
    (let* ((busy (visit-busy visit))
           (shown (count :project (graph-nodes (busy-graph busy)) :key #'node-kind :test-not #'eq)))
      (return-from count-top-level (values shown (+ shown (busy-others busy))))))
  (let ((all (+ (length (project-definitions (visit-project visit)))
                (count-if #'cube-p (graph-nodes (visit-graph visit))))))
    (values (if (visit-busy visit)
                (count-if (lambda (node) (and (null (node-owner node)) (not (hub-p node))))
                          (graph-nodes (busy-graph (visit-busy visit))))
                all)
            all)))

(defun describe-top-level (visit)
  (when (and (> (visit-level visit) 3) (visit-busy visit) (busy-all (visit-busy visit)))
    (return-from describe-top-level
      (format nil "~A: ~D form~:P in ~D definition~:P" (project-name (visit-project visit))
              (count-if #'node-owner (graph-nodes (busy-graph (visit-busy visit))))
              (length (project-definitions (visit-project visit))))))
  (when (and (visit-busy visit) (busy-weights (visit-busy visit)) (busy-all (visit-busy visit)))
    (return-from describe-top-level
      (flet ((number (test) (count-if test (graph-nodes (busy-graph (visit-busy visit))))))
        (let ((files (number (lambda (node) (eq :file (node-kind node))))))
          (format nil "~A: ~D package~:P, ~@[~D file~:P, ~]~D dependenc~:@P"
                  (project-name (visit-project visit))
                  (number (lambda (node) (eq :package (node-kind node))))
                  (and (plusp files) files)
                  (number (lambda (node) (eq :dependency (node-kind node)))))))))
  (multiple-value-bind (shown all) (count-top-level visit)
    (format nil "~A: ~:[all ~D~;~D of ~D shown~]" (project-name (visit-project visit))
            (< shown all) shown all)))

(defun describe-hidden (visit)
  "Lines about the unused code that isn't on screen, or that is although H can hide it. NIL if
there is none. The second value is true if it is hidden."
  (let* ((inside (current-inside visit)) (profile (visit-profile visit))
         (hidden (cond (inside (inside-others inside))
                       ((visit-busy visit)
                        (multiple-value-bind (shown all) (count-top-level visit) (- all shown)))
                       (t 0))))
    (cond ((plusp hidden)
           (values (list "UNUSED CODE IS HIDDEN.  Press h to show it"
                         (format nil "~D ~A~2:*~P~* ~:[or~;and~] cube~P took less than ~
                                      ~,1F% of the ~:[time~;memory~]"
                                 hidden
                                 (cond (inside "definition")
                                       (t (case (visit-level visit)
                                            (1 "package") (2 "file") (t "definition"))))
                                 (/= 1 hidden) hidden (* 100 *inside-least*)
                                 (and profile (eq :memory (profile-measure profile)))))
                   t))
          ((and profile
                (if inside
                    (inside-all inside)
                    (and (visit-all visit) (null (visit-circle visit)) (null (visit-marks visit)))))
           (list "UNUSED CODE IS SHOWN.  Press h to hide it")))))

(defun draw-hidden-notice (app)
  "Say for as long as code is hidden that it is, and how to show it. A click does that too."
  (let ((visit (current-visit app)) (font (app-font app)))
    (when visit
      (multiple-value-bind (lines hidden) (describe-hidden visit)
        ;; There are no keys to press in an image.
        (when (and lines *for-image*)
          (setf lines (and hidden (list* "Unused code is hidden" (rest lines)))))
        (when lines
          (let* ((width (+ 28 (reduce #'max lines :key (lambda (line) (text-width font line)))))
                 (height (+ 8 (* *line-height* (length lines))))
                 (x (max 4 (floor (- (app-width app) width) 2)))
                 (y (- (app-height app) *echo-height* height 8
                       ;; Above the bar of a playback
                       (if (current-playback app) 88 0))))
            (draw-box x y width height (if hidden '(0.42 0.86 1.0) '(0.16 0.18 0.26))
                      (if (mouse-in-p app x y width height) 1.0 0.94))
            (loop for line in lines
                  for top from (+ y 5) by *line-height*
                  do (draw-text font line (+ x 14) top (if hidden '(0.0 0.05 0.09) *text*)))
            (unless *for-image*
              (add-region app x y width height
                          (lambda (app)
                            (unless (app-minibuffer app)
                              (run-command app (gethash "h" *keymap*))))))))))))

(defun draw-remote-notice (app)
  "Say for as long as other programs can drive the viewer that they can, and what they did last. A
click stops it."
  (when (app-control app)
    (draw-corner-notice app '(0.80 0.64 1.0) "C-c d"
                        "OTHER PROGRAMS CAN DRIVE THIS.  C-c d stops it"
                        (clip (format nil "Last: ~A" (or (app-control-last app) "nothing yet")) 46))))

(defun draw-corner-notice (app color chord &rest lines)
  "Draw LINES at the lower right. A click does what CHORD does."
  (let* ((font (app-font app))
         (width (+ 28 (reduce #'max lines :key (lambda (line) (text-width font line)))))
         (height (+ 8 (* *line-height* (length lines))))
         (x (max 4 (- (app-width app) width 8)))
         (y (- (app-height app) *echo-height* height 8 (if (current-playback app) 88 0)
               ;; Above the notice in the middle if that leaves no room beside it
               (if (< (app-width app) 1250) (+ height 8) 0))))
    (draw-box x y width height color (if (mouse-in-p app x y width height) 1.0 0.94))
    (loop for line in lines
          for top from (+ y 5) by *line-height*
          do (draw-text font line (+ x 14) top '(0.06 0.0 0.12)))
    (add-region app x y width height
                (lambda (app)
                  (unless (app-minibuffer app)
                    (run-command app (gethash chord *keymap*)))))))

(defun hide-marks (app visit)
  "Take the marks in VISIT away, and the flat view that they belong to."
  (if (equal (flat-view visit) (marks-key (visit-marks visit)))
      (show-whole app)
      (setf (visit-marks visit) nil)))

(defun draw-marks-bar (app below)
  "What is marked, and the way to end that. BELOW is true if the bar above it is there."
  (let* ((visit (current-visit app)) (marks (and visit (visit-marks visit)))
         (font (app-font app)) (y (+ *bar-height* 88 (if below 30 0))))
    (when marks
      (let ((x 12))
        (draw-behind x y (text-width font (marks-title marks)))
        (draw-text font (marks-title marks) x (+ y 3) '(1.0 1.0 1.0))
        (cond ((> (length (marks-title marks)) 60) (incf y 24))
              (t (incf x (+ 14 (text-width font (marks-title marks))))))
        (draw-behind x y (reduce #'+ (marks-legend marks)
                                     :key (lambda (entry) (+ 27 (text-width font (second entry))))))
        (loop for (color label) in (marks-legend marks)
              do (draw-box x (+ y 9) 8 8 color)
                 (draw-text font label (+ x 13) (+ y 3) *dim-text*)
                 (incf x (+ 27 (text-width font label))))
        (draw-button app (format nil "Hide  ~A" (marks-key marks)) x y 24
                     (lambda (app)
                       (hide-marks app visit)
                       (say app "")))))))

(defun label-rank (app node)
  "Lower ranks get their label first. NIL means no label."
  (cond ((eq node (selected app)) 0)
        ((eq node (app-hover app)) 0)
        ((and (visit-marks (current-visit app)) (null (node-owner node)))
         (cond ((marked-p (current-visit app) node)
                (ecase (third (marked-p (current-visit app) node))
                  ((nil) 1.5) (:dim 1.6) (:plain 8)))
               ((or (cube-p node) (eq :project (node-kind node))) 3)))
        ((and (current-inside (current-visit app)) (not (cube-p node)) (null (node-owner node)))
         (if (> (abs (node-share app node)) *inside-least*) 1.5 5))
        ;; The busiest code is what a profile is for.
        ((and (visit-profile (current-visit app)) (node-definition node)
              (> (abs (node-share app node)) 0.03))
         1.5)
        ((and (null (node-owner node)) (bookmark-of app node)) 1.7)
        (t (case (node-kind node)
             (:trail 1) (:project 2) (:dependency 3) (:package 4) (:file 5)
             ((:atom :list) (and (selected app)
                                 (eq (node-owner node)
                                     (or (node-owner (selected app)) (selected app)))
                                 7))
             (t 6)))))

(defun node-share (app node)
  "The share of the profiled time spent in NODE, or 0. In a comparison, how much that
changed."
  (let* ((profile (visit-profile (current-visit app)))
         (comparison (and profile (profile-comparison profile))))
    (cond (comparison
           (let ((change (gethash node (comparison-nodes comparison))))
             (if (and change (change-clear change)) (change-size change) 0.0)))
          (profile (gethash node (profile-nodes profile) 0.0))
          (t 0.0))))

(defun recursion-mark (visit node)
  "What to say beside NODE about code that calls itself, or NIL."
  (let ((inside (current-inside visit)))
    (cond ((and inside (in-part-p inside node)) "in the loop")
          ((recursive-p (visit-profile visit) node)
           (recursion-word (visit-profile visit) (recursion-of (visit-profile visit) node))))))

;;; Curves that lead back in a loop, as dots

(defparameter *loop-color* '(0.25 1.0 1.0))

(defun loops-to-itself-p (visit node)
  "True if NODE should have a curve of its own: it calls itself, and nothing on screen shows
how."
  (let ((inside (current-inside visit)))
    (and inside (recursive-p (visit-profile visit) node) (not (in-part-p inside node))
         (not (and (eq node (inside-center inside)) (inside-curves inside))))))

(defun draw-dot (x y radius)
  (gl:begin :triangle-fan)
  (dotimes (i 10)
    (let ((angle (* i 0.2 (coerce pi 'single-float))))
      (gl:vertex (+ x (* radius (cos angle))) (+ y (* radius (sin angle))))))
  (gl:end))

(defun draw-dotted (points &key (radius 2.2) (gap 8.0))
  "Dots along the line through POINTS, a list of (X Y) in the window, and an arrow at its end."
  (destructuring-bind (r g b) *loop-color* (gl:color r g b 1.0))
  (let ((next 0.0))
    (loop for ((x y) other) on points
          while other
          do (destructuring-bind (to-x to-y) other
               (let ((length (sqrt (+ (expt (- to-x x) 2) (expt (- to-y y) 2)))))
                 (loop while (< next length)
                       do (let ((part (/ next length)))
                            (draw-dot (+ x (* part (- to-x x))) (+ y (* part (- to-y y))) radius))
                          (incf next gap))
                 (decf next length)))))
  (destructuring-bind ((x y) (from-x from-y)) (list (first (last points)) (first (last points 2)))
    (let* ((dx (- x from-x)) (dy (- y from-y))
           (length (max 0.001 (sqrt (+ (* dx dx) (* dy dy)))))
           (dx (/ dx length)) (dy (/ dy length)))
      (gl:begin :triangles)
      (gl:vertex x y)
      (gl:vertex (- x (* 11 dx) (* 5 dy)) (+ (- y (* 11 dy)) (* 5 dx)))
      (gl:vertex (+ (- x (* 11 dx)) (* 5 dy)) (- y (* 11 dy) (* 5 dx)))
      (gl:end))))

(defun curve-points (curve)
  "Places along CURVE in the drawing: up, back to the left, and down."
  (let* ((x (node-x (curve-from curve))) (y (node-y (curve-from curve)))
         (to-x (node-x (curve-to curve))) (to-y (node-y (curve-to curve)))
         ;; The curve goes three quarters of the way to the points that pull it.
         (pull (+ (/ (+ y to-y) 2) (* 4/3 (- (curve-top curve) (/ (+ y to-y) 2))))))
    (loop for i from 0 to 40
          for part = (/ i 40.0)
          for rest = (- 1 part)
          collect (flet ((mix (a b c d)
                           (+ (* rest rest rest a) (* 3 rest rest part b)
                              (* 3 rest part part c) (* part part part d))))
                    (list (mix x x to-x to-x) (mix y pull pull to-y))))))

(defun draw-loops (app)
  "How the code on screen leads back to where a recursion begins."
  (let* ((visit (current-visit app)) (inside (current-inside visit)))
    (when inside
      (let ((project (make-projector app)))
        (dolist (curve (inside-curves inside))
          (let ((points (loop for (x y) in (curve-points curve)
                              for place = (multiple-value-list (funcall project x y 0.0))
                              when (first place) collect (subseq place 0 2))))
            (when (rest points) (draw-dotted points))))
        (loop for node across (graph-nodes (current-graph app))
              when (loops-to-itself-p visit node)
                do (multiple-value-bind (x y)
                       (funcall project (node-x node) (node-y node) (node-z node))
                     (when x
                       (draw-dotted (loop for i from 1 to 23
                                          for angle = (+ (/ pi 2) (* i pi 1/12))
                                          collect (list (+ x (* 13 (cos angle)))
                                                        (+ y -15 (* 13 (sin angle)))))
                                    :radius 1.7 :gap 6.0))))))))

(defun loops-shown-p (app)
  (let* ((visit (current-visit app)) (inside (current-inside visit)))
    (and inside (or (inside-curves inside)
                    (find-if (lambda (node) (loops-to-itself-p visit node))
                             (graph-nodes (current-graph app)))))))

(defun own-percent (app node)
  "The percentage of the profiled time in the code of NODE itself, or NIL if there is none
to speak of. Unlike the shares with all that is called, these add up."
  (let ((profile (visit-profile (current-visit app))))
    (and profile (not (profile-comparison profile)) (not (cube-p node))
         (let ((own (round (* 100 (gethash node (profile-own profile) 0.0)))))
           (and (plusp own) own)))))

(defun label-order (app node rank depth)
  "Among nodes of the same RANK, those with a lower number get their label first: the
busiest, or else the nearest."
  (if (and (eql rank 1.5) (plusp (abs (node-share app node))))
      (- (abs (node-share app node)))
      (/ depth (mark-size (current-visit app) node))))

(defun label-place (lefts top width height used)
  "The first of LEFTS where a label covers none of USED, a list of (LEFT TOP WIDTH)."
  (find-if-not (lambda (left)
                 (loop for (l tp w) in used
                         thereis (and (< l (+ left width 6)) (< left (+ l w 6))
                                      (< (abs (- tp top)) (- height 1)))))
               lefts))

(defun draw-labels (app)
  "Name as many nodes as fit without names covering each other."
  (let ((project (make-projector app)) (font (app-font app))
        (wanted '()) (used '()) (drawn 0))
    (loop for node across (graph-nodes (current-graph app))
          for rank = (label-rank app node)
          when rank
            do (multiple-value-bind (x y depth)
                   (funcall project (node-x node) (node-y node) (node-z node))
                 (when (and x (< -50 x (app-width app)) (< *bar-height* y (app-height app)))
                   (push (list rank (label-order app node rank depth) node x y) wanted))))
    (setf wanted (sort wanted (lambda (a b)
                                (or (< (first a) (first b))
                                    (and (= (first a) (first b)) (< (second a) (second b)))))))
    (loop for (rank nil node x y) in wanted
          while (< drawn 90)
          do (let* ((number (second (marked-p (current-visit app) node)))
                    (label (format nil "~@[~D. ~]~:[~;* ~]~A~@[ (~A)~]~@[ ~A%~]~@[, own ~D%~]" number
                                   (and (null (node-owner node)) (bookmark-of app node))
                                   (inside-label (current-visit app) node)
                                   (recursion-mark (current-visit app) node)
                                   (let ((share (round (* 100 (node-share app node)))))
                                     (cond ((zerop (node-share app node)) nil)
                                           ((profile-comparison
                                             (visit-profile (current-visit app)))
                                            (format nil "~@D" share))
                                           (t share)))
                                   (own-percent app node)))
                    (width (text-width font label))
                    (height (font-cell-height font))
                    (offset (if (cube-p node) (* 1.1 (cube-reach app node)) 4))
                    (top (if (cube-p node) (+ y offset 4) (- y (/ height 2))))
                    (lefts (cond ((cube-p node) (list (- x (/ width 2))))
                                 ;; Busy code may have its name on the other side.
                                 ((or (eql rank 1.5) (hub-p node)) (list (+ x 9) (- x width 9)))
                                 (t (list (+ x 9)))))
                    (left (if (plusp rank)
                              (label-place lefts top width height used)
                              (first lefts))))
               ;; Inside something, busy code should not go without a name, so try higher and
               ;; lower. Where names are close together, that would name the wrong node.
               (when (and (null left)
                          (if (current-inside (current-visit app))
                              (and (eql rank 1.5)
                                   (not (inside-all (current-inside (current-visit app)))))
                              (and (hub-p node) (< (visit-level (current-visit app)) 3)
                                   (visit-busy (current-visit app)))))
                 (loop for aside in '(-0.9 0.9 -1.3 1.3)
                       for there = (+ top (* aside height))
                       until left
                       do (setf left (label-place lefts there width height used))
                          (when left (setf top there))))
               (when left
                 (push (list left top width) used)
                 (incf drawn)
                 (when (< rank 5)
                   (draw-box (- left 3) top (+ width 6) height '(0.04 0.04 0.07) 0.65))
                 (draw-text font label left top
                            (case rank
                              (0 '(1.0 1.0 1.0))
                              (1 (kind-color :trail))
                              (1.5 '(1.0 0.80 0.60))
                              (1.7 '(1.0 0.92 0.55))
                              (3 '(0.66 0.74 0.95))
                              ((2 4) '(0.92 0.93 1.0))
                              (t *dim-text*))
                            (if (< rank 5) 1.0 0.85)))))))

(defun cube-reach (app node)
  "Half the side of a cube, in pixels."
  (let ((depth (nth-value 2 (funcall (make-projector app)
                                     (node-x node) (node-y node) (node-z node)))))
    (/ (* (cube-half app node) (app-height app) 0.5) (* (slope app) depth))))

(defun draw-ring (app node &optional (color '(1.0 1.0 1.0)) (wider 5))
  (multiple-value-bind (x y depth)
      (funcall (make-projector app) (node-x node) (node-y node) (node-z node))
    (when x
      (let ((radius (if (cube-p node)
                        (/ (* 1.9 (cube-half app node) (app-height app) 0.5) (* (slope app) depth))
                        (+ wider (* 0.5 (point-size app node))))))
        (gl:line-width 2.0)
        (destructuring-bind (r g b) color (gl:color r g b 0.9))
        (gl:begin :line-loop)
        (dotimes (i 32)
          (let ((angle (* i 2.0 (/ (coerce pi 'single-float) 32.0))))
            (gl:vertex (+ x (* radius (cos angle))) (+ y (* radius (sin angle))))))
        (gl:end)))))

(defun describe-share (node share profile)
  (when (and profile (profile-comparison profile))
    (return-from describe-share (describe-change (profile-comparison profile) node)))
  (and (plusp share)
       (format nil "~,1F% of the ~A~@[ in ~A~]~@[, ~,1F% in its own code~]" (* 100 share)
               (measure-name profile)
               (and (profile-scope profile) (node-label (profile-scope profile)))
               (and (not (cube-p node)) (* 100 (gethash node (profile-own profile) 0.0))))))

(defun describe-node (node share profile selected &optional inside)
  "Lines for the box beside the mouse. SHARE is its part of the time in PROFILE. INSIDE says
what a click does inside something: :GOES-IN or :EDITS."
  (let ((dependency (node-dependency node)) (definition (node-definition node)))
    (remove
     nil
     (cond
       ((eq :trail (node-kind node))
        (list (node-label node) "viewed before this project" "click: go back to it"))
       ((node-opens node) (list (node-label node) "click: open it there"))
       ((outside-class-p node)
        (list (node-label node)
              (if dependency
                  (format nil "class in ~A" (dependency-name dependency))
                  "class of the Lisp system, or not known")
              (and dependency (eq :openable (dependency-status dependency))
                   "click: open it there")))
       (dependency
        (list (dependency-name dependency)
              (format nil "used by ~D definition~:P" (length (dependency-users dependency)))
              (describe-share node share profile)
              (ecase (dependency-status dependency)
                (:openable "click: open it here")
                (:builtin "part of the Lisp system")
                (:missing "not installed"))))
       (definition
        (list (node-label node)
              (format nil "~(~A~) in ~(~A~)"
                      (or (head-name (definition-cst definition)) "form")
                      (definition-package definition))
              (node-place node)
              (describe-share node share profile)
              (describe-recursion profile node)
              (cond ((eq :goes-in inside) "click: what it calls")
                    ((or inside (null profile) (eq node selected)) "click: edit in Emacs")
                    (t "click: time beneath it, twice: edit in Emacs"))
              (and (variable-node-p node) "C-click: its value in a running Lisp")))
       (t (list (node-label node) (string-downcase (node-kind node))
                (describe-share node share profile)
                (and (eq :file (node-kind node)) "click: go into it")))))))

(defun draw-node-box (app node)
  (let* ((font (app-font app)) (bookmark (bookmark-of app node))
         (lines (append (describe-node node (node-share app node)
                                       (visit-profile (current-visit app)) (selected app)
                                       (and (current-inside (current-visit app))
                                            (if (goes-in-p app node) :goes-in :edits)))
                        (let ((line (describe-mark (current-visit app) node)))
                          (and line (list line)))
                        (and bookmark (null (note-text bookmark)) (list "* bookmark"))
                        (and bookmark (note-text bookmark)
                             (wrap-words (format nil "* ~A" (note-text bookmark)) 60))))
         (width (+ 16 (reduce #'max lines :key (lambda (line) (text-width font line)))))
         (height (+ 12 (* *line-height* (length lines))))
         (x (min (+ (app-mouse-x app) 16) (- (app-width app) width 4)))
         (y (min (+ (app-mouse-y app) 16) (- (app-height app) height 30))))
    (draw-box x y width height '(0.12 0.13 0.20) 0.95)
    (loop for line in lines
          for top from (+ y 6) by *line-height*
          for color = *text* then *dim-text*
          do (draw-text font line (+ x 8) top color))))

(defun line-legend (app)
  "What the lines on screen stand for, apart from timings and marks, which have legends of
their own: a list of rows, each a list of (COLOR LABEL)."
  (let* ((visit (current-visit app)) (graph (current-graph app)) (marks (visit-marks visit))
         (profile (visit-profile visit)) (lit (or (app-hover app) (selected app)))
         (marked (make-hash-table :test 'eq))
         (uses nil) (out nil) (in nil) (inherits nil) (boundary nil) (trail nil) (wholes '()))
    (flet ((note-use (edge)
             (when (eq lit (edge-from edge)) (setf out t))
             (when (eq lit (edge-to edge)) (setf in t))))
      (when marks
        (dolist (edge (marks-edges marks))
          (setf (gethash edge marked) t)
          (when (marks-directed marks) (note-use edge))))
      (loop for edge across (graph-edges graph)
            unless (or (gethash edge marked)
                       (and profile (not (eq :trail (edge-kind edge)))
                            (gethash edge (profile-shown profile))))
              do (ecase (edge-kind edge)
                   (:semantic (setf uses t) (note-use edge))
                   (:inherits (setf inherits t))
                   (:boundary (setf boundary t))
                   (:trail (setf trail t))
                   (:method (pushnew "generic function" wholes :test #'string=))
                   (:syntax (pushnew (case (node-kind (edge-from edge))
                                       (:file "file") (:package "package") (:project "project")
                                       (t "form"))
                                     wholes :test #'string=)))))
    ;; Where files are, it goes without saying that packages and projects consist of them.
    (when (member "file" wholes :test #'string=)
      (setf wholes (set-difference wholes '("package" "project") :test #'string=)))
    (let ((wholes (remove-if-not (lambda (name) (member name wholes :test #'string=))
                                 '("project" "package" "file" "generic function"
                                   "form"))))
      (remove nil
              (list (and wholes
                         (list (list *part-color*
                                     (format nil "belongs to its ~{~#[~;~A~;~A or ~A~:;~@{~A~#[~; or ~:;, ~]~}~]~}"
                                             wholes))))
                    (and boundary (list (list *boundary-color* "uses a dependency")))
                    (and inherits (list (list *inherits-color* "inherits from")))
                    (and trail (list (list (kind-color :trail) "the way you came")))
                    ;; On one row, so that the rest doesn't move with the mouse.
                    (cond ((or in out)
                           (append (and (or uses out) (list (list *uses-color* "what it uses")))
                                   (and in (list (list *used-by-color* "what uses it")))))
                          (uses (list (list *uses-color* "one uses the other"))))
                    (and (visit-busy visit) (busy-weights (visit-busy visit))
                         (or uses boundary)
                         (list (list *dim-text* "thicker: in more places"))))))))

(defun outline-shown-p (app)
  "True if there is a cube on screen that can't be opened."
  (find-if (lambda (node)
             (and (eq :dependency (node-kind node))
                  (not (eq :openable (dependency-status (node-dependency node))))))
           (graph-nodes (current-graph app))))

(defun draw-legend (app)
  (let* ((font (app-font app))
         (entries '((:function "function") (:macro "macro") (:generic "generic")
                    (:method "method") (:class "class, struct, type") (:variable "variable")
                    (:other "other definition") (:form "form")
                    (:dependency "dependency") (:trail "where you came from")))
         (y (- (app-height app) 34 (* 18 (length entries)))))
    (loop for (kind label) in entries
          for top from y by 18
          for cube = (member kind '(:dependency :trail))
          do (draw-box (if cube 9 11) (+ top (if cube 4 6)) (if cube 11 7) (if cube 11 7)
                       (kind-color kind))
             (draw-text font label 28 top *dim-text*))
    (when (outline-shown-p app)
      (let ((color (mapcar (lambda (part) (* 1.5 part)) (kind-color :dependency))))
        (loop for (x top width height) in '((9 0 11 1) (9 10 11 1) (9 0 1 11) (19 0 1 11))
              do (draw-box x (+ (- y 14) top) width height color)))
      (draw-text font "dependency that can't be opened" 28 (- y 18) *dim-text*)
      (decf y 18))
    (decf y 4)
    (dolist (row (line-legend app))
      (loop for (color label) in row
            for x in '(9 160)
            do (draw-box x (- y 10) 14 2 color)
               (draw-text font label (+ x 19) (- y 18) *dim-text*))
      (decf y 18))
    (decf y 2)
    (when (loops-shown-p app)
      (destructuring-bind (r g b) *loop-color* (gl:color r g b 1.0))
      (dotimes (i 3) (draw-dot (+ 11 (* i 5)) (- y 13) 1.7))
      (draw-text font "back to where the loop begins" 28 (- y 22) *dim-text*)
      (decf y 24))
    (let ((profile (visit-profile (current-visit app))))
      (when (and profile (not (profile-notes-calls profile)))
        (draw-text font (format nil "Timings from an earlier version show recursion only in part. ~
                                     C-c p runs them again")
                   12 (+ *bar-height* 62) *warning-color*))
      (when profile (draw-timing-legend app profile (- y 58))))))

(defun bytes-text (bytes)
  (loop for (unit size) in '(("GB" 1e9) ("MB" 1e6) ("KB" 1e3))
        when (>= bytes size) return (format nil "~,1F ~A" (/ bytes size) unit)
        finally (return (format nil "~D bytes" bytes))))

(defun draw-timing-legend (app profile y)
  "What the lines stand for, from no time to the busiest one."
  (when (profile-comparison profile)
    (return-from draw-timing-legend (draw-comparison-legend app profile y)))
  (let ((font (app-font app)))
    (draw-text font (format nil "~:[~;Running, ~]~:[~;last ~]~,1F s, ~A"
                            (profile-live profile) (profile-recent profile)
                            (profile-seconds profile)
                            (if (eq :memory (profile-measure profile))
                                (format nil "~A allocated" (bytes-text (profile-samples profile)))
                                (format nil "~D samples" (profile-samples profile))))
               11 (- y 40) (if (profile-live profile) '(1.0 0.80 0.60) *dim-text*))
    (draw-text font (format nil "~:[CPU time~;Memory allocated~] in each call~@[ beneath ~A~]"
                            (eq :memory (profile-measure profile))
                            (and (profile-scope profile)
                                 (inside-label (current-visit app) (profile-scope profile))))
               11 (- y 20) *text*)
    (loop for part in '(1.0 0.25 0.05)
          for top from y by 18
          do (multiple-value-bind (r g b alpha width) (heat-style (sqrt part))
               (draw-box 11 (+ top 8 (/ width -2)) 40 width (list r g b) alpha)
               (draw-text font (format nil "~,1F%" (* 100 part (profile-highest profile)))
                          60 top *dim-text*)))))

(defun draw-comparison-legend (app profile y)
  (let ((font (app-font app)) (comparison (profile-comparison profile))
        (memory (eq :memory (profile-measure profile))))
    (draw-text font (describe-whole-change profile) 11 (- y 40) *text*)
    (draw-text font (format nil "Changes since ~A, in % of ~:[the ~A~;that run~*~]~@[, beneath ~A~]"
                            (comparison-date comparison) (comparison-per-run comparison)
                            (measure-name profile)
                            (and (profile-scope profile) (node-label (profile-scope profile))))
               11 (- y 20) *dim-text*)
    (loop for (label color width) in (list (list (if memory "more memory" "slower")
                                                 *slower-color* 5)
                                           (list (if memory "less memory" "faster")
                                                 *faster-color* 5)
                                           (list "no clear change" *same-color* 1))
          for top from y by 18
          do (draw-box 11 (+ top 8 (/ width -2)) 40 width color)
             (draw-text font label 60 top *dim-text*))))

(defun draw-matches (app mini)
  "The candidates, above the minibuffer."
  (let* ((font (app-font app))
         (matches (minibuffer-matches mini))
         (index (minibuffer-index mini))
         (first (max 0 (min (- (or index 0) (floor *rows* 2)) (- (length matches) *rows*))))
         (shown (subseq matches first (min (length matches) (+ first *rows*))))
         (height (* *line-height* (length shown)))
         (top (- (app-height app) 26 height)))
    (draw-box 0 (- top 4) (app-width app) (+ height 4) '(0.09 0.10 0.15) 0.97)
    (loop for match in shown
          for number from first
          for y from top by *line-height*
          do (let ((number number))
               (when (or (eql number index)
                         (mouse-in-p app 0 y (app-width app) (1- *line-height*)))
                 (draw-box 0 y (app-width app) *line-height* '(0.20 0.26 0.42)))
               (draw-text font match 12 (+ y 1) *text*)
               (add-region app 0 y (app-width app) (1- *line-height*)
                           (lambda (app) (accept-match app number)))))))

(defun draw-search-list (app list)
  "The window in which the user chooses the projects to search."
  (let* ((font (app-font app)) (mini (search-list-minibuffer list))
         (matches (minibuffer-matches mini)) (index (minibuffer-index mini))
         (width (min 760 (- (app-width app) 20)))
         (height (max 160 (- (app-height app) *bar-height* 60)))
         (x (floor (- (app-width app) width) 2)) (y (+ *bar-height* 12))
         (rows (max 1 (floor (- height 104) *line-height*)))
         (first (max 0 (min (- (or index 0) (floor rows 2)) (- (length matches) rows))))
         (path-p (path-designator-p (minibuffer-text mini))))
    (draw-box (1- x) (1- y) (+ width 2) (+ height 2) '(0.28 0.32 0.46) 0.9)
    (draw-box x y width height '(0.09 0.10 0.16) 0.98)
    (add-region app x y width height #'identity)
    (draw-text font (format nil "Projects to search: ~D chosen"
                            (length (search-list-projects list)))
               (+ x 14) (+ y 10) *text*)
    (draw-text font "Projects that you open are searched, too." (+ x 14) (+ y 30) *dim-text*)
    (loop for name in (nthcdr first matches)
          for number from first
          repeat rows
          for top from (+ y 58) by *line-height*
          for origin = (cdr (assoc name (search-list-choices list) :test #'string=))
          do (let ((name name) (number number) (listed (listed-p list name)))
               (when (or (eql number index)
                         (mouse-in-p app x top width (1- *line-height*)))
                 (draw-box (+ x 6) top (- width 12) *line-height* '(0.20 0.26 0.42)))
               (unless path-p
                 (draw-box (+ x 14) (+ top 4) 11 11 (if listed '(0.40 1.0 0.45) '(0.30 0.33 0.45)))
                 (unless listed (draw-box (+ x 16) (+ top 6) 7 7 '(0.09 0.10 0.16))))
               (draw-text font (clip name 60) (+ x 34) (+ top 1) (if listed *text* *dim-text*))
               (when origin
                 (draw-text font origin (- (+ x width) 14 (text-width font origin)) (+ top 1)
                            *dim-text*))
               (add-region app x top width (1- *line-height*)
                           (lambda (app)
                             (handler-case
                                 (if path-p
                                     (replace-text app name)
                                     (toggle-listed app list name))
                               (error (condition) (say app "~A" condition)))
                             (setf (minibuffer-index mini) (and (not path-p) number))))))
    (when (null matches)
      (draw-text font "RET adds what you have typed" (+ x 34) (+ y 59) *dim-text*))
    (let ((left (+ x 10)) (top (- (+ y height) 36)))
      (loop for (label key) in '(("Add or remove  RET" "RET") ("Add all shown  M-a" "M-a")
                                 ("Remove all shown  M-d" "M-d") ("Close  C-g" "C-g"))
            do (let ((key key))
                 (setf left (draw-button app label left top 26
                                         (lambda (app) (handle-key app key)))))))
    (let ((message (app-message app)))
      (draw-text font (clip message 80) (+ x 330) (+ y 10) '(1.0 0.92 0.55)))))


(defun draw-echo-area (app)
  (let* ((font (app-font app)) (mini (app-minibuffer app))
         (top (- (app-height app) *echo-height*)))
    (cond ((and mini (minibuffer-panel mini)) (funcall (minibuffer-panel mini) app))
          ((and mini (minibuffer-matches mini)) (draw-matches app mini)))
    (draw-box 0 top (app-width app) *echo-height* '(0.08 0.09 0.13) 0.97)
    (add-region app 0 top (app-width app) *echo-height* #'identity)
    (let* ((voice (app-voice app)) (start (if voice (draw-voice-state app voice top) 8))
           (end (cond (mini
                       (let ((x (+ start (text-width font (minibuffer-prompt mini)))))
                         (draw-text font (minibuffer-prompt mini) start (+ top 4) '(0.45 0.75 1.0))
                         (draw-box (+ x 1 (text-width font (subseq (minibuffer-text mini) 0
                                                                   (minibuffer-point mini))))
                                   (+ top 4) 2 17 *text*)
                         (draw-text font (minibuffer-text mini) x (+ top 4) *text*)
                         (+ x (text-width font (minibuffer-text mini)))))
                      (t (draw-text font (app-message app) start (+ top 4) *text*)
                         (+ start (text-width font (app-message app)))))))
      (when voice (draw-ticker app voice start end top)))))

(defun draw-help (app)
  (let* ((font (app-font app))
         (width (min (- (app-width app) 40) 860))
         (rows (append (mapcar (lambda (command)
                                 (list (format nil "~{~A~^, ~}" (command-keys command))
                                       (command-documentation command)))
                               *commands*)
                       '(("" "")
                         ("click" "Open a definition in Emacs, or a cube here")
                         ("" "With timings on screen, first show the time beneath it")
                         ("C-click" "Show the value of a variable in a running Lisp")
                         ("right click" "Select without opening")
                         ("drag, wheel" "Rotate or move a node, zoom. Drag with the right button to pan"))))
         (row-height (min *line-height* (floor (- (app-height app) 120) (length rows))))
         (height (+ 16 (* row-height (length rows))))
         (x (floor (- (app-width app) width) 2))
         (y (max 40 (floor (- (app-height app) height) 2))))
    (draw-box x y width height '(0.09 0.10 0.16) 0.97)
    (add-region app x y width height (lambda (app) (setf (app-help-p app) nil)))
    (loop for (keys documentation) in rows
          for top from (+ y 8) by row-height
          do (draw-text font keys (+ x 14) top (kind-color :trail))
             (draw-text font documentation (+ x 330) top *text*))))

(defparameter *loading-delay* 0.3 "Seconds before the loading bar shows.")

(defun draw-loading (app loading)
  "The loading bar. Quick loads come and go without it."
  (when (> (- (get-internal-real-time) (loading-start loading))
           (* *loading-delay* internal-time-units-per-second))
    (let* ((font (app-font app)) (done (loading-done loading))
           (percent (format nil "~D%" (floor (* 100 done))))
           (width (min 460 (- (app-width app) 20))) (height 82)
           (x (floor (- (app-width app) width) 2))
           (y (floor (- (app-height app) height) 2))
           (inside (- width 28))
           (title (clip (format nil "Loading ~A" (loading-name loading))
                        (max 10 (- (floor inside (font-advance font)) 6)))))
      (draw-box (1- x) (1- y) (+ width 2) (+ height 2) '(0.28 0.32 0.46) 0.9)
      (draw-box x y width height '(0.09 0.10 0.16) 0.97)
      (draw-text font title (+ x 14) (+ y 10) *text*)
      (draw-text font percent (- (+ x width) 14 (text-width font percent)) (+ y 10) *text*)
      (draw-box (+ x 14) (+ y 36) inside 10 '(0.18 0.20 0.30))
      (draw-box (+ x 14) (+ y 36) (* inside done) 10 '(0.25 0.62 1.0))
      (draw-text font (loading-stage loading) (+ x 14) (+ y 54) *dim-text*))))

(defun draw-check (app)
  "Whether the view is known to be what ASDF would load: a warning while it may not be."
  (let* ((visit (current-visit app)) (project (and visit (visit-project visit)))
         (font (app-font app)) (doubts (doubt-text app)))
    (cond
      (doubts
       (let* ((room (max 20 (floor (- (app-width app) 60) (font-advance font))))
              (lines (list (cond ((app-checking app) "CHECKING THIS VIEW...  C-g stops it")
                                 (t "THIS VIEW MAY DIFFER FROM WHAT ASDF LOADS.  C-c e checks it"))
                           (clip (format nil "~A: ~A~@[, and ~D more~]"
                                         (project-name project) (first doubts)
                                         (and (rest doubts) (length (rest doubts))))
                                 (min room 90))))
              (width (+ 28 (reduce #'max lines :key (lambda (line) (text-width font line)))))
              (x (max 4 (floor (- (app-width app) width) 2)))
              (y (+ *bar-height* 36)))
         (draw-box x y width 48 '(1.0 0.72 0.10) (if (mouse-in-p app x y width 48) 1.0 0.94))
         (loop for line in lines
               for top from (+ y 5) by *line-height*
               do (draw-text font line (+ x 14) top '(0.08 0.06 0.0)))
         (add-region app x y width 48
                     (lambda (app)
                       (unless (or (app-checking app) (app-minibuffer app))
                         (run-command app (gethash "C-c e" *keymap*)))))))
      ((and project (project-checked project))
       (let ((text (clip (format nil "Checked in ~A: ~:[no differences~;~:*~A~]"
                                 (project-checked project) (project-changes project))
                         110)))
         (draw-text font text (- (app-width app) (text-width font text) 12)
                    (+ *bar-height* 11) '(0.45 0.85 0.55)))))))

(defun draw-popup (app popup)
  (if (microphone-panel-p popup) (draw-microphone-panel app popup) (draw-text-popup app popup)))

(defun draw-text-popup (app popup)
  "The value of a variable near where it was clicked, or the source of a definition."
  (let* ((font (app-font app)) (lines (popup-lines popup))
         (header (popup-header popup))
         (menu (if (app-minibuffer app) ; the matches at the bottom stay in sight
                   (* *line-height* (min *rows* (length (minibuffer-matches (app-minibuffer app)))))
                   0))
         (above (1+ (length header)))      ; lines above the value
         (rows (max 1 (min (length lines) *popup-rows*
                           (- (floor (- (app-height app) 120 menu) *line-height*) above))))
         (more (> (length lines) rows))
         (width (min (- (app-width app) 8)
                     (+ 24 (reduce #'max (list* (popup-title popup) (append header lines))
                                   :key (lambda (line) (text-width font line))))))
         (height (+ 22 (* *line-height* (+ above (if lines rows 0) (if more 1 0)))))
         (x (max 4 (min (popup-x popup) (- (app-width app) width 4))))
         (y (max (+ *bar-height* 4) (min (popup-y popup) (- (app-height app) height menu 36)))))
    (setf (popup-box popup) (list x y width height)
          (popup-shown popup) rows)
    (scroll-popup popup 0)
    (draw-box (1- x) (1- y) (+ width 2) (+ height 2) (popup-color popup) 0.8)
    (draw-box x y width height '(0.09 0.10 0.16) 1.0)
    (add-region app x y width height #'identity)
    (draw-text font (popup-title popup) (+ x 10) (+ y 6) (popup-color popup))
    (loop for line in header
          for top from (+ y 6 *line-height*) by *line-height*
          do (draw-text font line (+ x 10) top *dim-text*))
    (let ((top (+ y 14 (* above *line-height*))) (first (popup-first popup)))
      (loop for line in (nthcdr first lines)
            repeat rows
            do (draw-text font line (+ x 10) top *text*)
               (incf top *line-height*))
      (when more
        (draw-text font (format nil "lines ~D to ~D of ~D, the wheel or C-v shows more"
                                (1+ first) (+ first rows) (length lines))
                   (+ x 10) top *dim-text*)))))

(defun draw-calls (app tracing)
  "The panel with the calls of the function that is traced, the latest on top."
  (let* ((font (app-font app)) (calls (tracing-calls tracing)) (first (tracing-first tracing))
         (width (min 620 (- (app-width app) 20)))
         (rows (max 1 (min *trace-rows* (length calls))))
         (height (+ 54 (* rows *line-height*)))
         (x (- (app-width app) width 10)) (y (- (app-height app) height 38))
         (columns (floor (- width 100) (max 1 (text-width font "m")))))
    (setf (tracing-box tracing) (list x y width height))
    (draw-box (1- x) (1- y) (+ width 2) (+ height 2) '(1.0 0.75 0.2) 0.8)
    (draw-box x y width height '(0.09 0.10 0.16) 0.96)
    (add-region app x y width height #'identity)
    (draw-text font (clip (format nil "Tracing ~A in ~A: ~:D call~:P" (tracing-label tracing)
                                  (describe-place (tracing-place tracing))
                                  (tracing-count tracing))
                          (floor (- width 20) (max 1 (text-width font "m"))))
               (+ x 10) (+ y 6) '(1.0 0.75 0.2))
    (loop for call in (nthcdr first calls)
          repeat rows
          for top from (+ y 28) by *line-height*
          do (let ((call call) (top top)
                   (time (and (traced-call-seconds call)
                              (duration-text (traced-call-seconds call)))))
               (when (mouse-in-p app x top width (1- *line-height*))
                 (draw-box (+ x 4) top (- width 8) *line-height* '(0.20 0.26 0.42)))
               (draw-text font (clip (call-line tracing call) columns) (+ x 10) (+ top 1)
                          (ecase (traced-call-state call)
                            (:running *dim-text*) (:returned *text*) (:left '(1.0 0.5 0.4))))
               (when time
                 (draw-text font time (- (+ x width) 10 (text-width font time)) (+ top 1)
                            *dim-text*))
               (add-region app x top width (1- *line-height*)
                           (lambda (app) (open-call app tracing call x (- top 120))))))
    (draw-text font (if (zerop (tracing-count tracing))
                        "No calls yet. t stops"
                        (format nil "t stops, a click shows a whole call~@[, ~A~]"
                                (and (> (tracing-count tracing) (length calls))
                                     (format nil "~D of them kept" (length calls)))))
               (+ x 10) (+ y height -20) *dim-text*)))

(defun draw-overlay (app)
  (gl:matrix-mode :projection)
  (gl:load-identity)
  (gl:ortho 0 (app-width app) (app-height app) 0 -1 1)
  (gl:matrix-mode :modelview)
  (gl:load-identity)
  (setf (app-regions app) '())
  (when (current-graph app)
    (draw-loops app)
    (draw-labels app)
    (when (visit-marks (current-visit app))
      (loop for node being the hash-keys of (marks-warnings (visit-marks (current-visit app)))
            do (draw-ring app node *warning-color* 3)))
    (when (selected app) (draw-ring app (selected app)))
    (draw-legend app))
  (unless *for-image*
    (draw-toolbar app)
    (draw-levels app)
    (draw-check app))
  (draw-trail app)
  (draw-marks-bar app (draw-circle-bar app))
  (draw-hidden-notice app)
  (unless (or (current-graph app) (app-loading app) (app-minibuffer app))
    (let ((text "Press C-x C-f or click Open project to choose what to view"))
      (draw-text (app-font app) text
                 (floor (- (app-width app) (text-width (app-font app) text)) 2)
                 (floor (app-height app) 2) *dim-text*)))
  (when (and (app-hover app) (not *for-image*) (not (app-help-p app)) (not (app-drag app)))
    (draw-node-box app (app-hover app)))
  (draw-playback app)
  (when (app-tracing app) (draw-calls app (app-tracing app)))
  (when (app-popup app) (draw-popup app (app-popup app)))
  (unless *for-image*
    (draw-remote-notice app)
    (when (app-loading app) (draw-loading app (app-loading app)))
    (when (app-help-p app) (draw-help app))
    (draw-echo-area app)))

(defun draw-frame (app)
  (gl:viewport 0 0 (app-width app) (app-height app))
  (gl:clear-color 0.04 0.04 0.07 1.0)
  (gl:clear :color-buffer :depth-buffer)
  (when (current-graph app)
    (draw-cloud app))
  (draw-overlay app))
