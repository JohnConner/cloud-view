(in-package :ast-graph)

;;; The top level of a project while timings are on screen: only the code that took time,
;;; with the files that it is in. The nodes are those of the whole project. They move
;;; closer together here, and back to their places when the rest is there again.
;;;
;;; The levels with more or less detail are shown in the same way, see levels.lisp.
;;;
;;; This is not a CIRCLE: those are for looking at one thing, and this is where the user is
;;; after going out of them.

(defstruct busy
  graph
  profile                                 ; the one it was drawn for
  shows                                   ; what it shows: measure, recent time, comparison
  seen                                    ; the BUSY-PATHS that MEASURED is up to date with
  selected                                ; the selection then, which is always there
  (level 3)                               ; the VISIT-LEVEL that it shows
  all                                     ; true if it shows also what took no time
  known                                   ; the table to note in where the nodes were last
  (part #'identity)                       ; function: the node that stands for a node, or NIL
  (weights nil)                           ; edge -> how many uses it stands for, or NIL
  (others 0)                              ; how many nodes of its level are left out
  (cut nil)                               ; see EXPAND-FORMS
  (measured (make-hash-table :test 'eq))  ; node -> true, for all that took time
  (places (make-hash-table :test 'eq)))   ; node -> where it is in the whole project

(defun busy-paths (profile)
  (let ((comparison (profile-comparison profile)))
    (if comparison
        (list (profile-paths profile) (comparison-paths comparison))
        (list (profile-paths profile)))))

(defun note-measured (measured profile &optional (part #'identity))
  "Add to the table MEASURED the nodes with enough time in PROFILE, whatever its scope. PART
is a function to the node that stands for a node, or NIL."
  (dolist (paths (busy-paths profile) measured)
    (let ((counts (make-hash-table :test 'eq)) (total 0))
      (loop for (count . path) in paths
            do (incf total count)
               (dolist (node (remove-duplicates (remove nil (mapcar part path))))
                 (incf (gethash node counts 0) count)))
      (loop for node being the hash-keys of counts using (hash-value count)
            when (> count (* *inside-least* total)) do (setf (gethash node measured) t)))))

(defun measured-calls (profile)
  "A table from (CALLER . CALLEE) to true, for the calls with enough time in PROFILE."
  (let ((calls (make-hash-table :test 'equal)) (numbers (make-hash-table :test 'eq)))
    ;; All nodes have the same hash, so numbers stand for them.
    (flet ((key (caller callee)
             (flet ((number (node)
                      (or (gethash node numbers)
                          (setf (gethash node numbers) (hash-table-count numbers)))))
               (cons (number caller) (number callee)))))
      (dolist (paths (busy-paths profile))
        (let ((counts (make-hash-table :test 'equal)) (total 0))
          (loop for (count . path) in paths
                do (incf total count)
                   (dolist (call (remove-duplicates
                                  (loop for (caller callee) on path
                                        while callee collect (key caller callee))
                                  :test #'equal))
                     (incf (gethash call counts 0) count)))
          (loop for call being the hash-keys of counts using (hash-value count)
                when (> count (* *inside-least* total)) do (setf (gethash call calls) t))))
      (lambda (edge) (gethash (key (edge-from edge) (edge-to edge)) calls)))))

(defun busy-room (count)
  "How far apart to put COUNT nodes."
  (cond ((< count 60) 7.0) ((< count 200) 4.0) (t 2.0)))

(defun settle-soon (graph)
  "Untangle GRAPH, but don't keep the user waiting."
  (loop with end = (+ (get-internal-real-time) (* 1/4 internal-time-units-per-second))
        repeat 500
        while (< (get-internal-real-time) end) do (step-physics graph)))

(defun busy-graph-of (whole nodes profile)
  "A graph of NODES, a list of nodes in the graph WHOLE, with what they hang from."
  (let ((shown (make-hash-table :test 'eq)) (above (make-hash-table :test 'eq))
        (graph (make-graph :heat 1.0 :room (busy-room (length nodes)))) (called-p (measured-calls profile)))
    (loop for edge across (graph-edges whole)
          when (and (member (edge-kind edge) '(:syntax :method))
                    (not (eq :project (node-kind (edge-from edge)))))
            do (push (edge-from edge) (gethash (edge-to edge) above)))
    (labels ((show (node)
               (unless (gethash node shown)
                 (setf (gethash node shown) t)
                 (vector-push-extend node (graph-nodes graph))
                 (unless (hub-p node)
                   ;; The package only if nothing says more.
                   (let ((parents (gethash node above)))
                     (mapc #'show (or (remove :package parents :key #'node-kind) parents)))))))
      (mapc #'show nodes))
    (loop for edge across (graph-edges whole)
          when (and (gethash (edge-from edge) shown) (gethash (edge-to edge) shown)
                    (or (member (edge-kind edge) '(:syntax :method)) (funcall called-p edge)))
            do (vector-push-extend edge (graph-edges graph)))
    graph))

(defun top-level-p (visit)
  "True if VISIT shows its project and not a part of it that the user chose."
  (null (visit-circle visit)))

(defun only-measured-p (visit)
  "True if the top level of VISIT should show only what took time."
  (and (visit-profile visit) (not (visit-all visit)) (profile-paths (visit-profile visit)) t))

(defun busy-wanted-p (visit)
  (and (top-level-p visit)
       ;; Marks can be on any code.
       (null (visit-marks visit))
       (or (/= 3 (visit-level visit)) (only-measured-p visit))))

(defun leave-busy (visit)
  "Put all nodes of VISIT back where they are in the whole project."
  (let ((busy (shiftf (visit-busy visit) nil)))
    (when busy
      (contract-all (busy-graph busy))
      ;; Next time it should look the same.
      (loop for node across (graph-nodes (busy-graph busy))
            do (setf (gethash node (busy-known busy)) (node-position node)))
      (when (busy-weights busy) (stop-adding-up visit busy))
      (maphash #'move-node (busy-places busy))
      (let ((selected (visit-selected visit)))
        (when (and selected (node-owner selected))
          (setf (visit-selected visit) (node-owner selected)))))
    busy))

(defun busy-of (visit measured selected part)
  "A BUSY for the level of VISIT with only the nodes in the table MEASURED and SELECTED, or
with all if MEASURED is NIL."
  (let* ((profile (visit-profile visit)) (whole (visit-graph visit)) (level (visit-level visit))
         (nodes (loop for node across (graph-nodes whole)
                      when (or (null measured) (gethash node measured) (eq node selected))
                        collect node))
         (busy (make-busy :profile profile :shows (and profile (busy-view profile))
                          :seen (and profile (busy-paths profile)) :selected selected
                          :measured measured :all (null measured) :level level :part part
                          :known (level-places visit level (null measured)))))
    (cond ((< level 3) (add-up busy visit nodes))
          (measured (setf (busy-graph busy) (busy-graph-of whole nodes profile)))
          (t (setf (busy-graph busy) (same-graph whole))))
    busy))

(defun show-busy (visit measured selected &optional (part #'identity))
  "Show in VISIT what BUSY-OF makes, if there is anything."
  (let* ((old (leave-busy visit)) (level (visit-level visit)))
    (contract-all (visit-graph visit))
    (when (or (null measured) (plusp (hash-table-count measured)))
      (let* ((busy (busy-of visit measured selected part)) (graph (busy-graph busy))
             (known (busy-known busy)) (new 0)
             (known-p (plusp (hash-table-count known))))
        ;; What another level looked like says nothing about this one.
        (when (and old (/= level (busy-level old))) (setf old nil))
        (loop for node across (graph-nodes graph)
              do (setf (gethash node (busy-places busy)) (node-position node)))
        (loop for node across (graph-nodes graph)
              for place = (gethash node known)
              do (cond (place (move-node node place))
                       (t (incf new)
                          ;; Not far from what is there already
                          (let ((near (and known-p (find-if (lambda (edge)
                                                 (and (eq node (edge-to edge))
                                                      (gethash (edge-from edge) known)))
                                               (graph-edges graph)))))
                            (when near
                              (move-node node (mapcar (lambda (part) (jitter part 1.0))
                                                      (gethash (edge-from near) known))))))))
        (cond ((or (zerop new) (and (> level 3) (null measured)))
               (setf (graph-heat graph) 0.0))
              ;; The user has arranged it.
              ((and old (graph-arranged (busy-graph old))))
              (old (setf (graph-heat graph) 0.6))
              (t (settle-soon graph)))
        (when old (setf (graph-arranged graph) (graph-arranged (busy-graph old))))
        (when (> level 3) (show-forms busy selected))
        (setf (visit-busy visit) busy)
        (when (busy-weights busy) (start-adding-up visit busy))
        busy))))

(defun busy-view (profile)
  "What PROFILE shows. When that changes, other code is busy."
  (list (profile-measure profile) (profile-recent profile) (profile-comparison profile)))

(defun refresh-busy (visit)
  "Show only what took time at the top level of VISIT, only its level of detail, or everything
again, as it should be now. Call once a frame. Returns true if that has changed what the
window should fit."
  (let ((selected (and (visit-selected visit) (definition-of (visit-selected visit)))))
    ;; What was found or gone to must be there.
    (when (and selected (top-level-p visit) (< (visit-level visit) (level-of selected)))
      (setf (visit-level visit) (level-of selected)))
    (let* ((busy (visit-busy visit)) (profile (visit-profile visit)) (level (visit-level visit))
           (all (not (only-measured-p visit))))
      (cond ((not (busy-wanted-p visit)) (and (leave-busy visit) t))
            ((or (null busy) (/= level (busy-level busy)) (not (eq all (busy-all busy)))
                 (not (eq profile (busy-profile busy)))
                 (and profile (not (equal (busy-view profile) (busy-shows busy)))))
             (let ((part (if (< level 3) (part-finder visit level) #'identity)))
               (show-busy visit
                          (and (not all)
                               (note-measured (make-hash-table :test 'eq) profile part))
                          selected part))
             (and (visit-busy visit) (not (shiftf (visit-away visit) nil))))
            (all nil)
            (t
             (let ((count (hash-table-count (busy-measured busy))) (part (busy-part busy)))
               (unless (every #'eq (busy-paths profile) (busy-seen busy))
                 (setf (busy-seen busy) (busy-paths profile))
                 ;; What took time once stays, or it would come and go during a run.
                 (note-measured (busy-measured busy) profile part))
               (when (or (< count (hash-table-count (busy-measured busy)))
                         (and selected (not (eq selected (busy-selected busy)))
                              (not (find selected (graph-nodes (busy-graph busy))))))
                 (show-busy visit (busy-measured busy) selected part))
               nil))))))

(defun refresh-shown (app)
  "Have what is on screen follow the timings. Call once a frame."
  (let ((visit (current-visit app)))
    (when visit
      (refresh-inside visit)
      ;; New timings can leave out what the camera was looking at.
      (when (and (app-focus app) (current-inside visit)
                 (not (find (app-focus app) (graph-nodes (shown-graph visit)))))
        (setf (app-focus app) nil))
      ;; What the mouse holds must stay under it.
      (when (and (null (app-drag app)) (refresh-busy visit))
        (reset-view app)))))
