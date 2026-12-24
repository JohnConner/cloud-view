(in-package :ast-graph)

;;; When a project is opened that has nothing to do with the one on screen or its trail, those
;;; are closed. What has to do with what comes from the dependencies as VISIT-DESIGNATOR reads
;;; them, so nothing is evaluated.

;;; Which projects belong together

(defun needs-system-p (names primary)
  "True if one of the systems called NAMES, or something that they need, has the PRIMARY name."
  (let ((seen (make-hash-table :test 'equal)))
    (labels ((leads-p (name)
               (cond ((string= primary (primary-name name)) t)
                     ((gethash name seen) nil)
                     (t (setf (gethash name seen) t)
                        (let ((system (find-system name)))
                          (and system
                               (some #'leads-p (nth-value 1 (split-dependencies system)))))))))
      (and (some #'leads-p names) t))))

(defun project-primary (project)
  "The primary name of the system that PROJECT is, or NIL if it is files without one."
  (let ((designator (project-designator project)))
    (and (not (path-designator-p designator)) (primary-name designator))))

(defun project-needs-p (project other)
  (let ((primary (project-primary other)))
    (and primary
         (needs-system-p (append (project-declared project)
                                 (mapcar #'dependency-name (project-dependencies project)))
                         primary))))

(defun related-p (project other)
  "True if one of the two needs the other, directly or not, or is a part of it."
  (or (let ((primary (project-primary project)))
        (and primary (equal primary (project-primary other))))
      (and (intersection (project-files project) (project-files other) :test #'equal) t)
      (project-needs-p project other)
      (project-needs-p other project)))

(defun chosen-projects (trail)
  "The projects that TRAIL, a list of visits, is about: the first one and what the user opened by
itself since, without those that another of them needs. Two projects that use the same library are
not related by that."
  (let ((chosen (remove-if #'project-live-p
                           (mapcar #'visit-project
                                   (append (remove-if-not #'visit-named (butlast trail))
                                           (last trail))))))
    (or (remove-if (lambda (project)
                     (some (lambda (other)
                             (and (not (eq other project))
                                  (project-needs-p other project)
                                  (not (project-needs-p project other))))
                           chosen))
                   chosen)
        chosen)))

(defun goes-with-trail-p (project trail)
  "True if PROJECT is related to what TRAIL, a list of visits, is about. Everything needs SBCL, so
its own source goes with all, but doesn't keep others together."
  (let ((others (chosen-projects trail)))
    (or (project-live-p project)
        (null others)
        (progn
          ;; A dependency may be in a place that hasn't been looked at yet.
          (when (eq :unknown *projects*) (scan-projects))
          (some (lambda (other) (related-p project other)) others)))))

;;; What would be lost

(defun open-visits (app) (append (app-visits app) (app-forward app)))

(defun unsaved-timings (app)
  "The visits with timings that are in no file, each with its PROFILE: a list of (VISIT . PROFILE)."
  (loop for visit in (open-visits app)
        for profile = (or (visit-profile visit) (visit-hidden visit))
        when (and profile (null (profile-entry profile)) (profile-all-traces profile)
                  (not (eql (profile-saved profile) (profile-all-seconds profile))))
          collect (cons visit profile)))

(defun what-would-be-lost (app)
  "What closing all projects would end or lose, as texts."
  (flet ((name (visit) (project-name (visit-project visit))))
    (append
     (when (app-job app) (list (format nil "~A is being profiled" (name (job-visit (app-job app))))))
     (when (app-checking app) (list "another Lisp is at work for it"))
     (when (app-tracing app)
       (list (format nil "~A is being traced" (tracing-label (app-tracing app)))))
     (loop for (visit) in (unsaved-timings app)
           collect (format nil "the timings of ~A aren't saved" (name visit)))
     (loop for visit in (open-visits app)
           when (visit-coverage visit)
             collect (format nil "what a run of ~A reached would be gone" (name visit))))))

;;; Closing

(defun save-unsaved-timings (app)
  "Save them under the names that C-x C-s suggests."
  (loop for (visit . profile) in (unsaved-timings app)
        do (save-profile profile (visit-project visit) (saved-profile-file (timings-name visit)))))

(defun close-projects (app)
  "Close all projects, and forget what was read of them. Their layouts are saved. Returns the
names of those that were on the trail."
  (save-layouts app)
  (stop-job app)
  (stop-check app)
  (attach app nil)                      ; which ends a trace too
  (loop for project in (append (mapcar #'visit-project (open-visits app))
                               (loop for opened being the hash-values of (app-opened app)
                                     collect (visit-project (opened-visit opened))))
        for designator = (project-designator project)
        do (remhash designator (app-search-index app))
           (remhash designator (app-use-index app))
           (pushnew (cons (project-name project) designator) (app-closed app) :test #'equal))
  (clrhash (app-opened app))
  (prog1 (mapcar (lambda (visit) (project-name (visit-project visit))) (app-visits app))
    (setf (app-visits app) '() (app-forward app) '()
          (app-popup app) nil (app-hover app) nil (app-focus app) nil (app-drag app) nil)))

(defun close-unrelated (app project then)
  "Close all projects, because PROJECT has nothing to do with them, and call THEN with their
names. If something would be lost, the user decides first, and THEN is called only if they agree."
  (let ((lost (what-would-be-lost app))
        (here (project-name (visit-project (current-visit app)))))
    (flet ((close-them () (funcall then (close-projects app))))
      (if (null lost)
          (close-them)
          (choose app (format nil "~A has nothing to do with ~A, which closes, but ~{~A~^, ~}: "
                              (project-name project) here lost)
                  (append
                   (list (cons (format nil "stay in ~A" here)
                               (lambda () (say app "~A was not opened" (project-name project)))))
                   (when (unsaved-timings app)
                     (list (cons "save the timings first" ; without "close", so that typing that isn't this
                                 (lambda ()
                                   (stop-job app)
                                   (save-unsaved-timings app)
                                   (close-them)))))
                   (list (cons (format nil "close ~A" here) #'close-them))))))))
