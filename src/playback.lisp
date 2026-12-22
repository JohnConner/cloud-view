(in-package :ast-graph)

;;; Playing back a profile run: the lines show the CPU time of a short stretch that moves
;;; along, like a film of what was busy when. The runner says which stacks it saw in each
;;; step of 20 ms. Within the half second or so between two of its reports that is worked
;;; out from the order of the samples.

(defparameter *speeds* (loop for power from -6 to 8 collect (expt 2 power)))

(defstruct playback
  (at 0.0)        ; seconds from the start of the run, or from the last reset
  (speed 1)
  (running t)
  (clock nil)     ; when AT was moved last
  (shown nil)     ; the last step that was shown
  length          ; seconds
  (columns nil)   ; how much ran in each part, for the bar
  (box nil))      ; where the bar is: (x y width height)

(defun playback-start (profile)
  "Where in the run the user last reset the counters, in seconds."
  (if (profile-start profile) (counts-seconds (profile-start profile)) 0.0))

(defun playback-window (playback)
  "How much time is shown at once, in seconds: about half a second on the clock."
  (max (* 2 *timeline-step*) (* 0.5 (playback-speed playback))))

(defun stretch-traces (profile from to)
  "The traces seen between the times FROM and TO of the run, with their counts there."
  (let ((counts (make-hash-table)) (traces (profile-trace-vector profile)))
    (loop for step from (max 0 (floor from *timeline-step*)) below (ceiling to *timeline-step*)
          do (loop for (index . count) in (gethash step (profile-timeline profile))
                   do (incf (gethash index counts 0) count)))
    (loop for index being the hash-keys of counts using (hash-value count)
          when (< -1 index (length traces))
            collect (cons count (rest (aref traces index))))))

(defun profile-trace-vector (profile)
  (let ((known (profile-trace-cache profile)))
    (if (and known (eq (first known) (profile-all-traces profile)))
        (rest known)
        (rest (setf (profile-trace-cache profile)
                    (cons (profile-all-traces profile)
                          (coerce (profile-all-traces profile) 'vector)))))))

(defun playback-traces (profile)
  "What to show now."
  (let* ((playback (profile-playback profile))
         (at (+ (playback-start profile) (playback-at playback))))
    (stretch-traces profile (max (playback-start profile) (- at (playback-window playback))) at)))

(defparameter *playback-columns* 240 "Most columns in the bar.")

(defun find-columns (profile playback)
  "How many samples in this project each part of the run has, from 0 to 1."
  (let* ((size (max 1 (min *playback-columns*
                           ;; With as many steps in each, or some would stand out.
                           (floor (playback-length playback)
                                  (* *timeline-step*
                                     (ceiling (playback-length playback)
                                              (* *playback-columns* *timeline-step*)))))))
         (counts (make-array size :initial-element 0))
         (traces (profile-trace-vector profile)) (start (playback-start profile))
         (inside (map 'vector (lambda (trace)
                                (some (lambda (frame)
                                        (let ((node (funcall (profile-finder profile) frame)))
                                          (and node (not (cube-p node)))))
                                      (rest trace)))
                      traces)))
    (loop for step being the hash-keys of (profile-timeline profile) using (hash-value entries)
          for place = (floor (* size
                                (/ (- (* (+ step 0.5) *timeline-step*) start)
                                   (playback-length playback))))
          when (< -1 place size)
            do (loop for (index . count) in entries
                     when (and (< -1 index (length inside)) (aref inside index))
                       do (incf (aref counts place) count)))
    (let ((most (max 1 (reduce #'max counts))))
      (setf (playback-columns playback)
            (map 'vector (lambda (count) (/ count (float most 1.0))) counts)))))

(defun change-speed (playback faster)
  (let ((place (position (playback-speed playback) *speeds*)))
    (setf (playback-speed playback)
          (nth (max 0 (min (1- (length *speeds*)) (+ place (if faster 1 -1)))) *speeds*)
          (playback-shown playback) nil)))

(defun speed-text (playback)
  (let ((speed (playback-speed playback)))
    (if (< speed 1) (format nil "~Dx slower" (/ speed)) (format nil "~Dx" speed))))

(defun current-playback (app)
  "The PLAYBACK that is going on, or NIL, and the visit that it is in."
  (let ((visit (ignore-errors (measured-visit app))))
    (and visit (profile-playback (visit-profile visit))
         (values (profile-playback (visit-profile visit)) visit))))

(defun start-playback (app visit)
  (let ((profile (visit-profile visit)))
    (when (profile-comparison profile)
      (error "Two runs are being compared. C-c c ends that, and then m can play this one"))
    (when (zerop (hash-table-count (profile-timeline profile)))
      (error "~:[These timings were saved without the order in time that playback needs. ~
              C-c p makes new ones~;Nothing has been measured yet~]"
             (profile-live profile)))
    (let* ((length (max *timeline-step* (- (profile-all-seconds profile) (playback-start profile))))
           (playback (make-playback
                      :length length
                      ;; Slow enough to follow, and not longer than half a minute.
                      :speed (or (find-if (lambda (speed) (<= (/ length speed) 30)) *speeds*)
                                 (first (last *speeds*))))))
      ;; Memory is only known in total.
      (setf (profile-measure profile) :time
            (profile-recent profile) nil
            (profile-playback profile) playback)
      (find-columns profile playback)
      ;; The lines of a flat view are not those of the calls.
      (when (flat-view visit) (leave-circle visit) (reset-view app))
      (setf (visit-marks visit) nil)
      (update-counts app visit)
      (say app "Playing back ~,1F s at ~A. SPC pauses, < and > change the speed, a click on the ~
                bar goes there, m ends it" length (speed-text playback)))))

(defun end-playback (app visit)
  (setf (profile-playback (visit-profile visit)) nil)
  (update-counts app visit)
  (say app "Showing the whole run again"))

(defun go-to-time (app playback time)
  (setf (playback-at playback) (max 0.0 (min (playback-length playback) time))
        (playback-clock playback) nil
        (playback-shown playback) nil)
  (advance-playback app))

(defun advance-playback (app)
  "Move on by the time that has passed. Call once a frame."
  (multiple-value-bind (playback visit) (current-playback app)
    (when playback
      (let ((now (get-internal-real-time)) (profile (visit-profile visit)))
        ;; A program that is still running makes it longer.
        (when (> (- (profile-all-seconds profile) (playback-start profile))
                 (+ 0.01 (playback-length playback)))
          (setf (playback-length playback)
                (- (profile-all-seconds profile) (playback-start profile)))
          (find-columns profile playback))
        (when (and (playback-running playback) (playback-clock playback))
          (incf (playback-at playback)
                (* (float (playback-speed playback) 1.0)
                   (/ (- now (playback-clock playback)) internal-time-units-per-second 1.0)))
          (when (>= (playback-at playback) (playback-length playback))
            (setf (playback-at playback) (playback-length playback)
                  (playback-running playback) (profile-live profile))))
        (setf (playback-clock playback) now)
        (let ((step (floor (playback-at playback) *timeline-step*)))
          (unless (eql step (playback-shown playback))
            (setf (playback-shown playback) step)
            (update-counts app visit)))))))

(defun pause-playback (app playback)
  (cond ((playback-running playback)
         (setf (playback-running playback) nil)
         (say app "Paused at ~,2F s. SPC goes on" (playback-at playback)))
        (t
         (when (>= (playback-at playback) (playback-length playback))
           (setf (playback-at playback) 0.0))
         (setf (playback-running playback) t
               (playback-clock playback) nil)
         (say app ""))))

(defun busiest-now (app)
  "The definitions in whose own code most of the time is spent now, as text."
  (let* ((profile (visit-profile (current-visit app))) (total 0)
         (own (make-hash-table :test 'eq)))
    (loop for (count . path) in (profile-paths profile)
          do (incf total count)
             (incf (gethash (first (last path)) own 0) count))
    (if (zerop total)
        "Nothing here is running"
        (let ((list (sort (loop for node being the hash-keys of own using (hash-value count)
                                collect (cons count node))
                          #'> :key #'car)))
          (format nil "~{~A~^, ~}"
                  (loop for (count . node) in list
                        repeat 3
                        collect (format nil "~A ~D%" (clip (node-label node) 30)
                                        (round (* 100 count) total))))))))

(defun seek (app x)
  "Go to the time that is at X on the bar."
  (let ((playback (current-playback app)))
    (when (and playback (playback-box playback))
      (destructuring-bind (left top width height) (playback-box playback)
        (declare (ignore top height))
        (go-to-time app playback (* (playback-length playback) (/ (- x left) (float width 1.0))))))))

(defun on-playback-bar-p (app x y)
  (let ((playback (current-playback app)))
    (and playback (playback-box playback)
         (destructuring-bind (left top width height) (playback-box playback)
           (and (<= left x (+ left width)) (<= top y (+ top height)))))))

(defun draw-playback (app)
  "The bar with the whole run, above the echo area."
  (let ((playback (current-playback app)) (font (app-font app)))
    (when playback
      (let* ((left 300) (width (max 100 (- (app-width app) left 20))) (height 44)
             (top (- (app-height app) 26 height 12)) (columns (playback-columns playback))
             (step (/ width (float (length columns) 1.0)))
             (place (/ (playback-at playback) (playback-length playback))))
        (setf (playback-box playback) (list left top width height))
        (draw-box (- left 8) (- top 28) (+ width 16) (+ height 36) '(0.09 0.10 0.16) 0.92)
        (loop for share across columns
              for index from 0
              do (when (plusp share)
                   (let ((tall (max 2.0 (* share (- height 2)))))
                     (draw-box (+ left (* index step)) (- (+ top height) tall) (max 1.0 (- step 0.5))
                               tall
                               (if (<= (/ index (length columns)) place)
                                   '(1.0 0.55 0.25) '(0.42 0.34 0.36))))))
        (draw-box left (+ top height) width 1 *dim-text*)
        (draw-box (+ left (* place width) -1) (- top 2) 2 (+ height 4) '(1.0 1.0 1.0))
        (draw-text font (format nil "~:[Paused~;Playing~] ~A  ~,2F of ~,1F s"
                                (playback-running playback) (speed-text playback)
                                (playback-at playback) (playback-length playback))
                   left (- top 24) *text*)
        (draw-text font (clip (busiest-now app) (max 10 (floor (- width 340) 8)))
                   (+ left 330) (- top 24) '(1.0 0.80 0.60))
        (add-region app (- left 8) (- top 28) (+ width 16) (+ height 36)
                    (lambda (app)
                      (when (on-playback-bar-p app (app-mouse-x app) (app-mouse-y app))
                        (seek app (app-mouse-x app)))))))))

(setf *command-group* "Profiling")

(defcommand play-back ("m") (app)
  "Play back the profile run, to see what was busy when, or end that"
  (let ((visit (measured-visit app)))
    (if (profile-playback (visit-profile visit))
        (end-playback app visit)
        (start-playback app visit))))

(defun change-playback-speed (app faster)
  (let ((playback (or (current-playback app) (error "Nothing is being played back. m starts that"))))
    (change-speed playback faster)
    (say app "Playing at ~A" (speed-text playback))))

(defcommand play-slower ("<") (app)
  "Play back more slowly"
  (change-playback-speed app nil))

(defcommand play-faster (">") (app)
  "Play back faster"
  (change-playback-speed app t))
