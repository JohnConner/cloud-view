(in-package :ast-graph)

;;; Keeping the cloud of a project as the user left it: moving nodes with the mouse, and
;;; a file for each project with where everything was. The files are the viewer's own, not
;;; in the projects, and are read as data.

;;; Moving nodes

(defun hangs-from (graph node)
  "NODE and what hangs from it, like the definitions of a file. The project itself is
only moved alone, because moving everything changes nothing."
  (let ((found (make-hash-table :test 'eq)) (below (make-hash-table :test 'eq)) (nodes '()))
    (unless (or (eq :project (node-kind node)) (cube-p node))
      (loop for edge across (graph-edges graph)
            when (member (edge-kind edge) '(:syntax :method))
              do (push (edge-to edge) (gethash (edge-from edge) below))))
    (let ((work (list node)))
      (loop while work
            do (let ((one (pop work)))
                 (unless (gethash one found)
                   (setf (gethash one found) t)
                   (push one nodes)
                   (setf work (append (gethash one below) work))))))
    nodes))

(defstruct grip
  "Nodes that the mouse holds."
  nodes depth x y (moved nil))

(defun grip-at (app x y)
  "The GRIP for the node at X, Y, or NIL."
  (setf (app-mouse-x app) x (app-mouse-y app) y)
  (let ((node (and (current-graph app) (node-under-mouse app))))
    (when node
      (make-grip :nodes (hangs-from (current-graph app) node) :x x :y y
                 :depth (nth-value 2 (funcall (make-projector app)
                                              (node-x node) (node-y node) (node-z node)))))))

(defun drag-nodes (app grip x y)
  "Move what GRIP holds along with the mouse, as far away as it is."
  (let* ((depth (grip-depth grip))
         (way (mapcar #'- (point-at app x y depth)
                      (point-at app (grip-x grip) (grip-y grip) depth))))
    ;; What the user arranges should not drift away again.
    (setf (graph-arranged (current-graph app)) t
          (grip-x grip) x (grip-y grip) y (grip-moved grip) t)
    (dolist (node (grip-nodes grip))
      (move-node node (mapcar #'+ way (node-position node))))))

(defun let-go (app grip)
  "Call when the mouse button is up again."
  (when (grip-moved grip)
    (let ((visit (current-visit app)))
      (cond ((or (visit-circle visit) (visit-busy visit))
             (say app "Moved in this view only. Moving things in the whole project is kept"))
            (t (handler-case (progn (save-layout visit)
                                    (say app "Moved ~A. o arranges everything anew"
                                         (if (rest (grip-nodes grip))
                                             (format nil "~D nodes" (length (grip-nodes grip)))
                                             (node-label (first (grip-nodes grip))))))
                 (error (condition)
                   (say app "Moved, but this can't be saved: ~A" condition))))))))

;;; The files

(defun layout-file (designator)
  (let ((name (substitute-if #\_ (lambda (char)
                                   (not (or (alphanumericp char) (find char "-+"))))
                             (subseq designator (max 0 (- (length designator) 60))))))
    (merge-pathnames
     ;; Two paths can end alike. This number is the same in every Lisp.
     (uiop:parse-native-namestring
      (format nil "layouts/~A-~36R.sexp" name
              (let ((sum 7))
                (loop for char across designator
                      do (setf sum (mod (+ (* sum 31) (char-code char)) (expt 2 40))))
                sum)))
     (saved-profile-directory))))

(defun node-places (visit)
  "Where the nodes of the whole project in VISIT are: a list like ((KEY...) X Y Z)."
  (let ((places (cond ((visit-circle visit) (circle-places (visit-circle visit)))
                      ((visit-busy visit) (busy-places (visit-busy visit)))))
        (found '()))
    (map-node-keys (lambda (node key)
                     (push (cons key (or (and places (gethash node places)) (node-position node)))
                           found))
                   (visit-graph visit))
    (nreverse found)))

(defun save-layout (visit)
  "Write where everything in VISIT is, unless there is a file that isn't understood."
  (let* ((designator (project-designator (visit-project visit)))
         (file (layout-file designator)))
    (read-layout designator)
    (write-data-file
     file
     (list :cloud-view-layout 1 :designator designator
           :arranged (graph-arranged (visit-graph visit))
           :nodes (loop for (key . place) in (node-places visit)
                        collect (append key (mapcar (lambda (part)
                                                      (/ (round (* 1000 part)) 1000.0))
                                                    place)))))))

(defun read-layout (designator)
  "The table from keys to places that was saved for DESIGNATOR, or NIL. The second value
is true if the user has moved something."
  (let ((file (layout-file designator)))
    (when (probe-file file)
      (handler-case
          (let ((data (read-result file)) (places (make-hash-table :test 'equal)))
            (unless (eql 1 (getf data :cloud-view-layout)) (error "Not a layout"))
            (loop for entry in (getf data :nodes)
                  do (destructuring-bind (count kind label file x y z) entry
                       (flet ((place-p (part) (typep part '(single-float -1e6 1e6))))
                         (unless (and (place-p x) (place-p y) (place-p z)) (error "No place")))
                       (setf (gethash (list count kind label file) places) (list x y z))))
            (values places (and (getf data :arranged) t)))
        (error () (error "~A has no layout that this version can read"
                         (uiop:native-namestring file)))))))

(defun lay-out (graph places arranged)
  "Put the nodes of GRAPH where PLACES has them, and new ones near what they hang from."
  (let ((new '()) (placed (make-hash-table :test 'eq)) (farthest 3.0))
    (map-node-keys (lambda (node key)
                     (let ((place (gethash key places)))
                       (cond (place (move-node node place)
                                    (setf (gethash node placed) t
                                          farthest (max farthest
                                                        (sqrt (reduce #'+ place :key (lambda (part)
                                                                                       (* part part)))))))
                             (t (push node new)))))
                   graph)
    (dolist (node (reverse new))
      (let ((near (if (cube-p node)
                      nil
                      (loop for edge across (graph-edges graph)
                            when (and (eq node (edge-to edge)) (gethash (edge-from edge) placed)
                                      (member (edge-kind edge) '(:syntax :method)))
                              return (edge-from edge)))))
        (move-node node
                   (if near
                       (mapcar (lambda (part) (jitter part 1.0)) (node-position near))
                       ;; A cube goes to the edge.
                       (let ((angle (random (* 2.0 (coerce pi 'single-float))))
                             (out (* 1.05 farthest)))
                         (list (* out (cos angle)) (* out (sin angle)) (jitter 0.0 2.0)))))
        (setf (gethash node placed) t)))
    (setf (graph-heat graph) 0.0
          (graph-arranged graph) arranged)))

(defun lay-out-as-saved (project graph)
  "Restore what was saved for PROJECT. Returns true if there was anything."
  (multiple-value-bind (places arranged)
      ;; Without its layout a project can still be shown.
      (ignore-errors (read-layout (project-designator project)))
    (when places
      (lay-out graph places arranged)
      t)))

(defun save-layouts (app)
  "Keep how all projects look that were opened. Call when the viewer closes."
  (let ((visits '()))
    (loop for opened being the hash-values of (app-opened app)
          do (pushnew (opened-visit opened) visits))
    (dolist (visit (append (app-visits app) (app-forward app)))
      (let ((designator (project-designator (visit-project visit))))
        ;; What is on the trail is newer than what was kept when the project was opened.
        (setf visits (cons visit (remove designator visits :test #'string=
                                                           :key (lambda (other)
                                                                  (project-designator
                                                                   (visit-project other))))))))
    (dolist (visit visits) (ignore-errors (save-layout visit)))))

;;; The command

(defun arrange-anew (app visit)
  (let ((file (layout-file (project-designator (visit-project visit)))))
    (when (probe-file file) (delete-file file)))
  (leave-circle visit)
  (clrhash (visit-busy-places visit))
  (clrhash (visit-level-places visit))
  (let ((graph (visit-graph visit)))
    (contract-all graph)
    (setf (graph-arranged graph) nil
          (graph-heat graph) 1.0)
    (settle graph))
  (reset-view app)
  (say app "Arranged ~A anew" (project-name (visit-project visit))))

(setf *command-group* "Moving within a project")

(defcommand arrange ("o") (app)
  "Arrange the cloud anew, and forget where you have moved things"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (if (graph-arranged (visit-graph visit))
        (read-from-minibuffer app "Forget where you have moved things? (y or n) "
                              (lambda (answer)
                                (if (string-equal "y" (string-trim " " answer))
                                    (arrange-anew app visit)
                                    (say app "Left as it is"))))
        (arrange-anew app visit))))
