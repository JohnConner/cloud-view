(in-package :ast-graph)

;;; Comparing two profiles: the one on screen with an earlier one of the same project.
;;; The lines then show what got faster or slower instead of what takes time.

(defstruct comparison
  "The earlier profile. Values are parts of the time that the earlier run took in the
project it was of, so 1.0 means as much time as that whole run."
  time memory      ; traces of the earlier profile, as in PROFILE
  (unit 1.0)       ; of memory, how many bytes a sample stands for
  traces paths     ; those that are shown
  samples          ; how many of them were in the project
  runs work date
  (per-run nil)    ; true if both say how often the work ran, so that times compare
  (ratio 1.0)      ; what a sample of now is worth in samples of then
  (edges (make-hash-table :test 'eq))   ; EDGE -> CHANGE
  (nodes (make-hash-table :test 'eq))   ; NODE -> CHANGE
  (highest 0.0))   ; the largest change of an edge

(defstruct (change (:constructor make-change (before now clear)))
  before now
  clear) ; true if it is too large to come from the sampling alone

(defparameter *faster-color* '(0.25 0.72 1.0))
(defparameter *slower-color* '(1.0 0.42 0.12))
(defparameter *same-color* '(0.55 0.55 0.60))

(defun change-size (change) (- (change-now change) (change-before change)))

(defun change-color (change)
  (cond ((not (change-clear change)) *same-color*)
        ((plusp (change-size change)) *slower-color*)
        (t *faster-color*)))

(defun weigh-comparison (profile)
  "Work out what the samples of the two profiles are worth. For the project itself; a
dependency opened from it goes by the same numbers."
  (let* ((comparison (profile-comparison profile))
         (before (reduce #'+ (comparison-paths comparison) :key #'car))
         (now (reduce #'+ (profile-paths profile) :key #'car))
         (per-run (and (profile-runs profile) (comparison-runs comparison)
                       (null (profile-start profile)) (not (profile-recent profile))
                       (string= (profile-work profile) (comparison-work comparison)))))
    (setf (comparison-samples comparison) (max 1 before)
          (comparison-per-run comparison) (and per-run t)
          (comparison-ratio comparison)
          (if per-run
              (/ (float (comparison-runs comparison) 1.0) (profile-runs profile))
              ;; Only the parts of the whole can be compared.
              (/ (float (max 1 before) 1.0) (max 1 now))))))

(defun find-change (comparison before now)
  "The CHANGE from BEFORE samples to NOW samples."
  (let* ((base (float (comparison-samples comparison) 1.0))
         (ratio (comparison-ratio comparison))
         (size (abs (- (* now ratio) before)))
         ;; Numbers of samples vary by about their square root.
         (unit (comparison-unit comparison))
         (chance (sqrt (* unit (+ before unit (* ratio ratio (+ now unit)))))))
    (make-change (/ before base) (/ (* now ratio) base)
                 (and (> size (* 2.5 chance)) (> (/ size base) 0.002)))))

(defun measure-comparison (graph profile edges nodes)
  "Compare the counts of samples in the tables EDGES and NODES with those before."
  (let ((comparison (profile-comparison profile)))
    (multiple-value-bind (edges-before nodes-before)
        (count-samples graph profile (comparison-paths comparison))
      (flet ((compare (before now changes)
               (clrhash changes)
               (dolist (table (list before now))
                 (loop for key being the hash-keys of table
                       do (setf (gethash key changes)
                                (find-change comparison (gethash key before 0)
                                             (gethash key now 0)))))))
        (compare edges-before edges (comparison-edges comparison))
        (compare nodes-before nodes (comparison-nodes comparison))))
    (setf (comparison-highest comparison)
          (loop for change being the hash-values of (comparison-edges comparison)
                when (change-clear change) maximize (abs (change-size change)) into highest
                finally (return (or highest 0.0))))))

(defun compare-profile (graph project profile saved)
  "Compare PROFILE with SAVED, which READ-SAVED-PROFILE returned."
  (setf (profile-comparison profile)
        (make-comparison :time (getf saved :traces) :memory (getf saved :memory)
                         :runs (getf saved :runs)
                         :work (getf saved :work) :date (getf saved :date)))
  (choose-comparison profile)
  (show-counts graph project profile))

(defun choose-comparison (profile)
  "Compare what PROFILE shows, which is time or memory, with the same of before."
  (let ((comparison (profile-comparison profile)))
    (clrhash (profile-shown profile))
    (when comparison
      (let ((memory (eq :memory (profile-measure profile))))
        (setf (comparison-paths comparison) nil
              (comparison-traces comparison) (if memory
                                                 (comparison-memory comparison)
                                                 (comparison-time comparison))
              (comparison-unit comparison)
              (if memory
                  (/ (float (reduce #'+ (profile-all-memory profile) :key #'car) 1.0)
                     (max 1 (profile-memory-samples profile)))
                  1.0))))))

(defun inherit-comparison (profile from)
  "PROFILE shows what the project of FROM spent in a dependency. Compare that too."
  (let ((comparison (profile-comparison from)))
    (setf (profile-comparison profile)
          (and comparison
               (make-comparison
                :traces (traces-beneath (profile-finder from) (comparison-traces comparison))
                :unit (comparison-unit comparison)
                :samples (comparison-samples comparison) :ratio (comparison-ratio comparison)
                :per-run (comparison-per-run comparison) :runs (comparison-runs comparison)
                :work (comparison-work comparison) :date (comparison-date comparison))))))

(defun change-heat (comparison edge)
  "How strongly to draw EDGE, from 0 to 1."
  (let ((change (gethash edge (comparison-edges comparison))))
    (cond ((null change) 0.0)
          ((change-clear change)
           (max 0.1 (sqrt (/ (abs (change-size change)) (comparison-highest comparison)))))
          (t 0.05))))

(defun change-style (change heat)
  "Red, green, blue, opacity and thickness of a line."
  (destructuring-bind (r g b) (if change (change-color change) *same-color*)
    (if (and change (change-clear change))
        (values r g b (+ 0.35 (* 0.65 heat)) (+ 1.0 (* 7.0 heat)))
        (values r g b 0.35 1.0))))

(defun describe-factor (before now)
  "How much faster or slower NOW is, in words."
  (cond ((and (zerop before) (zerop now)) "nothing in either")
        ((zerop before) "new")
        ((zerop now) "nothing any more")
        ((< (abs (- now before)) (* 0.02 before)) "about the same")
        ((< now before) (format nil "~,1Fx less" (/ before now)))
        (t (format nil "~,1Fx more" (/ now before)))))

(defun describe-change (comparison node)
  "The time in NODE before and now, or NIL if there was none."
  (let ((change (gethash node (comparison-nodes comparison))))
    (and change
         (format nil "~,1F% before, ~,1F% now: ~A"
                 (* 100 (change-before change)) (* 100 (change-now change))
                 (if (change-clear change)
                     (describe-factor (change-before change) (change-now change))
                     "no clear change")))))

(defun describe-whole-change (profile)
  "How the run as a whole changed, or why that can't be said."
  (let ((comparison (profile-comparison profile))
        (memory (eq :memory (profile-measure profile))))
    (if (comparison-per-run comparison)
        (let ((change (find-change comparison (comparison-samples comparison)
                                   (reduce #'+ (profile-paths profile) :key #'car))))
          (cond ((not (change-clear change))
                 (format nil "No clear change in the ~:[time~;memory~] of a whole run" memory))
                ((< (change-now change) (change-before change))
                 (format nil "A whole run ~:[is ~,1Fx faster~;allocates ~,1Fx less~]" memory
                         (/ (change-before change) (max 0.001 (change-now change)))))
                (t (format nil "A whole run ~:[is ~,1Fx slower~;allocates ~,1Fx more~]" memory
                           (/ (change-now change) (change-before change))))))
        (format nil "These compare parts of each run, not how ~:[long it took~;much it allocated~]"
                memory))))

(defun largest-changes (comparison count)
  "The definitions with the largest clear changes, as a list of (NODE . CHANGE)."
  (let ((changes (loop for node being the hash-keys of (comparison-nodes comparison)
                         using (hash-value change)
                       when (and (change-clear change) (not (cube-p node)))
                         collect (cons node change))))
    (setf changes (sort changes #'> :key (lambda (pair) (abs (change-size (cdr pair))))))
    (subseq changes 0 (min count (length changes)))))
