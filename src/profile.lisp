(in-package :ast-graph)

;;; Profiling: where the time goes when the code on screen runs.
;;;
;;; The code runs in another Lisp, either one started for the purpose or one
;;; that is running already. profile-runner.lisp does the work there. The two
;;; sides talk through files, so the other Lisp must be on this machine.

(defstruct profile
  "Shares are of the CPU time spent in the project and what it calls, from 0 to 1, or of
the memory that was allocated there.
With a SCOPE they are of the time spent beneath that definition."
  ;; What the profiler saw since it started, and what of that to show.
  (all-traces '())                     ; (COUNT . FRAMES), innermost frame first
  (all-memory '())                     ; the same with bytes allocated as COUNT
  (memory-samples 0)                   ; how many samples those come from
  (measure :time)                      ; or :MEMORY: which of the two to show
  (all-seconds 0.0)
  (start nil)                          ; COUNTS when the user reset them, or NIL
  (history '())                        ; COUNTS from the last few seconds, latest first
  (recent nil)                         ; true to show only the last few seconds
  (work "")                            ; what ran, as the user typed it
  (saved nil)                          ; ALL-SECONDS of what a file has, or NIL
  (runs nil)                           ; how often it ran, once that is known
  (timeline (make-hash-table))         ; step of the run -> list of (INDEX . COUNT) of traces
  (playback nil)                       ; the PLAYBACK that is going on, or NIL
  (trace-cache nil)                    ; for PROFILE-TRACE-VECTOR
  (comparison nil)                     ; the COMPARISON with an earlier profile
  ;; What is shown
  (traces '())
  (paths '())                          ; the same as nodes: (COUNT . NODES), outermost first
  (repeated '())                       ; for PROFILE-RECURSIONS: list of (NODE . COUNT)
  (notes-calls t)                      ; false for timings from before REPEATED was noted
  (recursions-cache nil)               ; for PROFILE-RECURSIONS
  (scope nil)                          ; a definition's NODE, or NIL for the whole project
  (view nil)                           ; function to use instead of COUNT-SAMPLES, or NIL
  (entry nil)                          ; the cube the time comes from, in a dependency
  (edges (make-hash-table :test 'eq))  ; EDGE -> share of the time inside that call
  (nodes (make-hash-table :test 'eq))  ; NODE -> share of the time inside that node
  (own (make-hash-table :test 'eq))    ; NODE -> the part of that in its own code
  (shown (make-hash-table :test 'eq))  ; EDGE -> heat on screen, which eases to EDGE-HEAT
  (added '())                          ; edges for calls that reading the source didn't show
  (index nil)                          ; for FIND-EDGE
  (finder nil)                         ; for TRACE-PATHS
  (highest 0.0)                        ; the largest share of an edge
  (samples 0)                          ; in the project, whatever the scope
  (seconds 0.0)
  (live nil))                          ; true while the code is still running

(defparameter *profile-seconds* 3 "How long to repeat an expression.")

(defparameter *profile-runner*
  (asdf:system-relative-pathname "cloud-view" "src/profile-runner.lisp"))

(defparameter *facts-file*
  (asdf:system-relative-pathname "cloud-view" "src/asdf-facts.lisp"))

;;; Making sense of the samples

(defun project-node-finder (graph project)
  "A function from a frame, as DESCRIBE-FRAME makes them, to the node it runs in:
a definition of PROJECT, the cube of a dependency, or NIL for anything else."
  (let ((nodes (make-hash-table :test 'eq))
        (cubes (make-hash-table :test 'equal))
        (methods (make-hash-table :test 'equal))
        (cache (make-hash-table :test 'equal))
        (resolver (make-project-resolver (project-packages project)
                                         (project-definitions project)
                                         (project-live-p project))))
    (loop for node across (graph-nodes graph)
          do (cond ((node-dependency node)
                    (setf (gethash (dependency-name (node-dependency node)) cubes) node))
                   ((and (node-definition node) (null (node-owner node)))
                    (setf (gethash (node-definition node) nodes) node))))
    (dolist (definition (project-definitions project))
      (when (eq :method (definition-kind definition))
        (push definition (gethash (definition-name definition) methods))))
    (labels ((method-definition (name specializers)
               (find-if (lambda (definition)
                          (let ((form (cst-form (definition-cst definition))))
                            (specializers-match-p (method-specializers form) specializers)))
                        (gethash name methods)))
             (find-node (package name kind specializers)
               (or (and (eq kind :method)
                        (gethash (method-definition name specializers) nodes))
                   (and (project-live-p project)
                        (gethash (gethash (cons package name) (resolver-definitions resolver))
                                 nodes))
                   (let ((pkg (gethash package (resolver-packages resolver))))
                     (and pkg
                          (gethash (gethash (cons (pkg-name pkg) name)
                                            (resolver-definitions resolver))
                                   nodes)))
                   (let ((pkg (gethash package *package-index*)))
                     (and pkg
                          (null (gethash package (resolver-packages resolver)))
                          (gethash (pkg-system pkg) cubes))))))
      (lambda (frame)
        (multiple-value-bind (node known) (gethash frame cache)
          (if known
              node
              (setf (gethash frame cache)
                    (destructuring-bind (package name &optional kind &rest specializers) frame
                      (find-node package name kind specializers)))))))))

(defun specializers-match-p (written running)
  "Compare specializers from source with those of a running method.
An EQL specializer is written \"=...\" and matches any other."
  (and (= (length written) (length running))
       (every (lambda (a b)
                (or (string-equal a b)
                    (and (plusp (length a)) (plusp (length b))
                         (char= #\= (char a 0) (char b 0)))))
              written running)))

;;; Finding the edge for a call. An EQUAL table with pairs of nodes as keys would
;;; be slow, because SBCL gives all nodes the same hash.

(defun index-edges (graph)
  "NODE -> list of (NODE . EDGE) for the edges that start there."
  (let ((index (make-hash-table :test 'eq)))
    (loop for edge across (graph-edges graph)
          do (push (cons (edge-to edge) edge) (gethash (edge-from edge) index)))
    index))

(defun find-edge (profile from to)
  (cdr (assoc to (gethash from (profile-index profile)))))

(defun call-edge (graph profile caller callee)
  "The edge that stands for CALLER calling CALLEE, added if there is none."
  (or (find-edge profile caller callee)
      ;; A dependency calling back shares the line of the call into it.
      (and (cube-p caller) (find-edge profile callee caller))
      (let ((edge (add-edge graph caller callee
                            (if (or (cube-p caller) (cube-p callee)) :boundary :semantic))))
        (push edge (profile-added profile))
        (push (cons callee edge) (gethash caller (profile-index profile)))
        edge)))

(defun entry-edge (graph profile node)
  "The line that shows time entering at NODE from outside: from the cube of the
project that called it, or else from its file or generic function."
  (if (profile-entry profile)
      (call-edge graph profile (profile-entry profile) node)
      (loop for edge across (graph-edges graph)
              thereis (and (eq node (edge-to edge))
                            (member (edge-kind edge) '(:syntax :method))
                            edge))))

(defun trace-paths (find-node traces)
  "TRACES, a list of (COUNT . FRAMES) with the innermost frame first, as a list of
(COUNT . NODES) with the outermost node first. Traces without code of the project
that FIND-NODE is for are left out. The second value says in how many samples nodes were
called again before they returned, as a list of (NODE . COUNT): they are twice in a row in
TRACES."
  (let ((repeated (make-hash-table :test 'eq)) (root (list nil 0)))  ; a tree of (NODE COUNT . BRANCHES), to merge equal paths
    (loop for (count . frames) in traces
          do (let ((path '()) (again '()))
               (loop for (frame caller) on frames
                     for node = (funcall find-node frame)
                     do (when node
                          (when (and caller (equal frame caller)) (pushnew node again))
                          (unless (eq node (first path)) (push node path))))
               (dolist (node again) (incf (gethash node repeated 0) count))
               ;; Time in a dependency counts only when the project called it.
               (let ((branch root))
                 (dolist (node (member-if-not #'cube-p path))
                   (setf branch (or (assoc node (cddr branch))
                                    (first (push (list node 0) (cddr branch))))))
                 (incf (second branch) count))))
    (let ((paths '()))
      (labels ((walk (branch above)
                 (let ((above (cons (first branch) above)))
                   (when (plusp (second branch))
                     (push (cons (second branch) (reverse above)) paths))
                   (dolist (next (cddr branch)) (walk next above)))))
        (dolist (branch (cddr root)) (walk branch '())))
      (values paths (loop for node being the hash-keys of repeated using (hash-value count)
                          unless (cube-p node) collect (cons node count))))))

(defun count-samples (graph profile paths)
  "How many samples of PATHS are in each edge and in each node, as two tables, how many
there are, and how many are in each node's own code, all within the scope of PROFILE."
  (when (profile-view profile)
    (return-from count-samples (funcall (profile-view profile) paths)))
  (let ((edges (make-hash-table :test 'eq)) (nodes (make-hash-table :test 'eq))
        (scope (profile-scope profile))
        (entries (make-hash-table :test 'eq)) (own (make-hash-table :test 'eq))
        (total 0))
    (unless (profile-index profile)
      (setf (profile-index profile) (index-edges graph)))
    (loop for (count . whole) in paths
          for path = (if scope (member scope whole) whole)
          when path
            do (let ((seen-edges '()))
                 (incf total count)
                 (incf (gethash (first (last path)) own 0) count)
                 (unless scope
                   (let ((first (first path)))
                     (multiple-value-bind (entry known) (gethash first entries)
                       (unless known
                         (setf entry (entry-edge graph profile first)
                               (gethash first entries) entry))
                       (when entry (push entry seen-edges)))))
                 ;; In a recursive function a call is on the stack many times, but
                 ;; the time is spent only once.
                 (loop for (caller callee) on path
                       while callee
                       do (pushnew (call-edge graph profile caller callee) seen-edges))
                 (dolist (node (remove-duplicates path))
                   (incf (gethash node nodes 0) count))
                 (dolist (edge seen-edges)
                   (incf (gethash edge edges 0) count))))
    (values edges nodes total own)))

(defun measure (graph profile)
  "Work out the shares of PROFILE from its paths, for its scope."
  (multiple-value-bind (edges nodes total own)
      (count-samples graph profile (profile-paths profile))
    (when (profile-comparison profile) (measure-comparison graph profile edges nodes))
    (flet ((shares (counts table)
             (clrhash table)
             (loop for key being the hash-keys of counts using (hash-value count)
                   do (setf (gethash key table) (/ (float count 1.0) total)))))
      (shares nodes (profile-nodes profile))
      (shares own (profile-own profile))
      (shares edges (profile-edges profile)))
    (setf (profile-samples profile) (reduce #'+ (profile-paths profile) :key #'car)
          (profile-highest profile) (loop for share being the hash-values
                                            of (profile-edges profile)
                                          maximize share into highest
                                          finally (return (or highest 0.0))))
    profile))

(defun show-traces (graph project profile traces)
  "Make PROFILE show TRACES."
  (unless (profile-finder profile)
    (setf (profile-finder profile) (project-node-finder graph project)))
  (setf (profile-traces profile) traces
        (values (profile-paths profile) (profile-repeated profile))
        (trace-paths (profile-finder profile) traces))
  (let ((comparison (profile-comparison profile)))
    (when comparison
      (unless (comparison-paths comparison)
        (setf (comparison-paths comparison)
              (trace-paths (profile-finder profile) (comparison-traces comparison))))
      (unless (profile-entry profile) (weigh-comparison profile))))
  (measure graph profile))

(defun apply-samples (graph project traces)
  "A PROFILE of GRAPH from TRACES, or NIL if none of them ran code of PROJECT."
  (let ((profile (show-traces graph project (make-profile) traces)))
    (and (profile-paths profile) profile)))

;;; Counting from a later start: since a reset, or for the last few seconds

(defparameter *recent-seconds* 5 "How far back the view of recent time goes.")

(defstruct (counts (:constructor make-counts (seconds time memory)))
  "How far the profiler was at some time."
  seconds
  time      ; a vector with the count of each trace, in the order of the traces
  memory)   ; the same for memory

(defun current-counts (profile)
  (make-counts (profile-all-seconds profile)
               (map 'vector #'car (profile-all-traces profile))
               (map 'vector #'car (profile-all-memory profile))))

(defun traces-since (counts traces measure)
  "TRACES without what COUNTS had already."
  (loop with numbers = (if (eq measure :memory) (counts-memory counts) (counts-time counts))
        for (count . frames) in traces
        for index from 0
        for new = (- count (if (< index (length numbers)) (aref numbers index) 0))
        when (plusp new) collect (cons new frames)))

(defparameter *timeline-step* 0.02 "Seconds in a step of the timeline, as in the runner.")
(defparameter *timeline-steps* 30000 "How many steps to keep, as in the runner.")

(defun valid-timeline-p (timeline)
  "Whether TIMELINE is a list like ((STEP (INDEX . COUNT)...)...)."
  (flet ((count-p (item) (typep item '(integer 0 #.(expt 2 60)))))
    (ignore-errors
     (loop for (step . entries) in timeline
           always (and (count-p step)
                       (loop for (index . count) in entries
                             always (and (count-p index) (count-p count))))))))

(defun add-timeline (profile timeline)
  "Take in TIMELINE. Steps that were there already are replaced."
  (when (valid-timeline-p timeline)
    (let ((table (profile-timeline profile)) (last 0))
      (loop for (step . entries) in timeline
            do (setf (gethash step table) entries
                     last (max last step)))
      (when (> (hash-table-count table) *timeline-steps*)
        (loop for step being the hash-keys of table
              when (<= step (- last *timeline-steps*)) do (remhash step table))))))

(defun timeline-to-save (profile)
  "The timeline since the last reset, for the traces that SAVE-PROFILE writes."
  (let* ((start (profile-start profile)) (places (make-hash-table)) (next 0)
         (first (if start (ceiling (counts-seconds start) *timeline-step*) 0)))
    ;; TRACES-SINCE leaves some out.
    (loop for (count) in (profile-all-traces profile)
          for index from 0
          for before = (if (and start (< index (length (counts-time start))))
                           (aref (counts-time start) index)
                           0)
          when (or (null start) (plusp (- count before)))
            do (setf (gethash index places) next)
               (incf next))
    (sort (loop for step being the hash-keys of (profile-timeline profile)
                  using (hash-value entries)
                when (>= step first)
                  collect (cons (- step first)
                                (loop for (index . count) in entries
                                      for place = (gethash index places)
                                      when place collect (cons place count))))
          #'< :key #'car)))

(defun add-samples (profile seconds traces &optional memory (memory-samples 0) timeline)
  "Take in a newer result of the same run."
  (add-timeline profile timeline)
  (setf (profile-all-seconds profile) seconds
        (profile-all-traces profile) traces
        (profile-all-memory profile) memory
        (profile-memory-samples profile) memory-samples)
  (push (current-counts profile) (profile-history profile))
  ;; Keep one that is old enough, and all the later ones.
  (let ((old (member-if (lambda (counts)
                          (<= (counts-seconds counts) (- seconds *recent-seconds*)))
                        (profile-history profile))))
    (when old (setf (rest old) '()))))

(defun show-counts (graph project profile)
  "Show the time since the start or the last reset, or only the recent part of it."
  (let ((since (or (and (profile-recent profile)
                        (find-if (lambda (counts)
                                   (<= (counts-seconds counts)
                                       (- (profile-all-seconds profile) *recent-seconds*)))
                                 (profile-history profile)))
                   (profile-start profile)))
        (traces (if (eq :memory (profile-measure profile))
                    (profile-all-memory profile)
                    (profile-all-traces profile)))
        (seconds (profile-all-seconds profile)))
    (when (profile-playback profile)
      (setf (profile-seconds profile) (playback-window (profile-playback profile)))
      (return-from show-counts
        (show-traces graph project profile (playback-traces profile))))
    (setf (profile-seconds profile) (if since (- seconds (counts-seconds since)) seconds))
    (show-traces graph project profile
                 (if since (traces-since since traces (profile-measure profile)) traces))))

(defun reset-counts (graph project profile)
  "Start counting again from here."
  (setf (profile-playback profile) nil
        (profile-start profile) (current-counts profile)
        (profile-history profile) '())
  (show-counts graph project profile))

(defun time-at (profile node)
  "How much of the project's time was spent in NODE with all it called, and in its
own code, as shares."
  (let ((all 0) (own 0) (total (max 1 (profile-samples profile))))
    (loop for (count . path) in (profile-paths profile)
          do (when (member node path)
               (incf all count)
               (when (eq node (first (last path))) (incf own count))))
    (values (/ (float all 1.0) total) (/ (float own 1.0) total))))

(defun time-in-file (profile file)
  "TIME-WHERE for the definitions in FILE."
  (time-where profile (lambda (node) (equal file (node-file node)))))

(defun time-where (profile test)
  "How much of the project's time was spent in the definitions that pass TEST with all they
called, as a share, and a list of (NODE . SHARE) for each of them, the busiest first. The
third value is the share of the time in their own code."
  (let ((all 0) (own 0) (counts (make-hash-table :test 'eq)) (total (max 1 (profile-samples profile))))
    (flet ((share (count) (/ (float count 1.0) total)))
      (loop for (count . path) in (profile-paths profile)
            for here = (remove-if-not (lambda (node)
                                        (and (node-definition node)
                                             (funcall test node)))
                                      (remove-duplicates path))
            do (when here
                 (incf all count)
                 (when (member (first (last path)) here) (incf own count)))
               (dolist (node here) (incf (gethash node counts 0) count)))
      (values (share all)
              (sort (loop for node being the hash-keys of counts using (hash-value count)
                          collect (cons node (share count)))
                    #'> :key #'cdr)
              (share own)))))

(defun set-scope (graph profile node)
  "Scale the lines to the time spent beneath the definition NODE. When there was none
since the start, or NODE is not a definition, show the whole project."
  (let ((scope (and node (node-definition node) (or (node-owner node) node))))
    ;; In the view of recent time it may be busy again in a moment.
    (when (and scope (not (profile-recent profile)) (zerop (time-at profile scope))
               (not (and (profile-comparison profile)
                         (find scope (comparison-paths (profile-comparison profile))
                               :test #'member))))
      (setf scope nil))
    (unless (eq scope (profile-scope profile))
      (setf (profile-scope profile) scope)
      (measure graph profile))))

(defun traces-beneath (find-node traces)
  "TRACES without the frames outside the outermost one in the project that FIND-NODE
is for, to look at the time that this project spent in a dependency."
  (loop for (count . frames) in traces
        for place = (position-if (lambda (frame)
                                   (let ((node (funcall find-node frame)))
                                     (and node (not (cube-p node)))))
                                 frames :from-end t)
        when place
          collect (cons count (subseq frames 0 (1+ place)))))

(defun edge-heat (profile edge)
  "How strongly to draw EDGE, from 0 for no time to 1 for the busiest line."
  (when (profile-comparison profile)
    (return-from edge-heat (change-heat (profile-comparison profile) edge)))
  (let ((share (gethash edge (profile-edges profile) 0.0)))
    (if (plusp share) (sqrt (/ share (profile-highest profile))) 0.0)))

(defun ease-heat (profile)
  "Move the heat on screen some of the way to what was measured. Call once a frame."
  (let ((shown (profile-shown profile)))
    (loop for edge being the hash-keys of (if (profile-comparison profile)
                                              (comparison-edges (profile-comparison profile))
                                              (profile-edges profile))
          unless (gethash edge shown) do (setf (gethash edge shown) 0.0))
    (loop for edge being the hash-keys of shown using (hash-value heat)
          for goal = (edge-heat profile edge)
          do (if (and (zerop goal) (< heat 0.02))
                 (remhash edge shown)
                 (setf (gethash edge shown) (+ heat (* 0.15 (- goal heat))))))))

(defun line-style (profile edge heat)
  "Red, green, blue, opacity and thickness of the line for EDGE."
  (if (profile-comparison profile)
      (change-style (gethash edge (comparison-edges (profile-comparison profile))) heat)
      (heat-style heat)))

(defun ran-p (profile node)
  "True if any time was spent in NODE, now or in the profile it is compared with."
  (or (gethash node (profile-nodes profile))
      (and (profile-comparison profile)
           (gethash node (comparison-nodes (profile-comparison profile))))))

(defun forget-nodes (profile)
  "Keep only the samples of PROFILE, to show them on another graph or once more."
  (setf (profile-finder profile) nil (profile-index profile) nil (profile-added profile) '()
        (profile-scope profile) nil (profile-view profile) nil (profile-paths profile) '()
        (profile-nodes profile) (make-hash-table :test 'eq)
        (profile-edges profile) (make-hash-table :test 'eq)
        (profile-shown profile) (make-hash-table :test 'eq)))

(defun remove-profile (visit)
  "Show the plain cloud again."
  (let ((profile (visit-profile visit)) (graph (visit-graph visit)))
    (when profile
      (let ((added (profile-added profile)))
        (dolist (edge added)
          (decf (node-degree (edge-from edge)))
          (decf (node-degree (edge-to edge))))
        (let ((kept (remove-if (lambda (edge) (member edge added)) (graph-edges graph))))
          (setf (graph-edges graph)
                (make-array (length kept) :adjustable t :fill-pointer t
                                          :initial-contents kept))))
      (setf (visit-profile visit) nil))))

;;; Reaching a Lisp that is running already

(defun print-form (form)
  "FORM as text that any package can read."
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*package* (find-package :keyword)))
      (prin1-to-string form))))

(defun remote-call (file package function &rest arguments)
  "Text that loads FILE, calls FUNCTION of PACKAGE, and gives back \"ok\" or what
went wrong. It never enters a debugger."
  (print-form
   `(handler-case
        (handler-bind ((warning #'muffle-warning)) ; about loading it again
          (load ,(uiop:native-namestring file))
          (funcall (intern ,function ,package) ,@arguments)
          "ok")
      (error (condition) (princ-to-string condition)))))

(defun runner-call (function &rest arguments)
  (apply #'remote-call *profile-runner* "CLOUD-VIEW-RUNNER" function arguments))

(defun evaluate-through-emacs (text)
  "Evaluate TEXT in the Lisp that Emacs is connected to with SLIME or Sly."
  (flet ((elisp (string)
           (with-output-to-string (out)
             (write-char #\" out)
             (loop for char across string
                   do (when (find char "\"\\") (write-char #\\ out))
                      (write-char char out))
             (write-char #\" out))))
    (multiple-value-bind (output errors code)
        (uiop:run-program
         (list "emacsclient" "--eval"
               (format nil "(cond ((and (fboundp 'slime-connected-p) (slime-connected-p)) ~
                                   (cadr (slime-eval '(swank:eval-and-grab-output ~A)))) ~
                                  ((and (fboundp 'sly-connected-p) (sly-connected-p)) ~
                                   (cadr (sly-eval '(slynk:eval-and-grab-output ~A)))) ~
                                  (t \"Emacs is not connected to a Lisp. Start one with M-x slime.\"))"
                       (elisp text) (elisp text)))
         :ignore-error-status t :output '(:string :stripped t)
         :error-output '(:string :stripped t))
      (if (eql code 0)
          output
          (error "Emacs did not answer: ~A" (if (string= errors "") output errors))))))

(defun evaluate-through-swank (port text)
  "Evaluate TEXT in a Lisp on this machine that has a Swank server on PORT."
  (let ((socket (handler-case
                    (usocket:socket-connect "127.0.0.1" port
                                            :element-type '(unsigned-byte 8) :timeout 5)
                  (error ()
                    (error "No Lisp answers on port ~D. Evaluate ~
                            (swank:create-server :port ~:*~D :dont-close t) in it first."
                           port)))))
    (unwind-protect
         (let* ((stream (usocket:socket-stream socket))
                (message (babel:string-to-octets
                          (format nil "(:emacs-rex (swank:eval-and-grab-output ~S) ~
                                       \"COMMON-LISP-USER\" t 1)" text)
                          :encoding :utf-8)))
           (write-sequence (babel:string-to-octets (format nil "~6,'0X" (length message)))
                           stream)
           (write-sequence message stream)
           (finish-output stream)
           ;; Other messages may come before the answer.
           (loop
             (let* ((header (make-array 6 :element-type '(unsigned-byte 8)))
                    (length (progn
                              (unless (and (usocket:wait-for-input socket :timeout 30
                                                                          :ready-only t)
                                           (= 6 (read-sequence header stream)))
                                (error "The Lisp on port ~D did not answer." port))
                              (parse-integer (babel:octets-to-string header) :radix 16)))
                    (body (make-array length :element-type '(unsigned-byte 8))))
               (read-sequence body stream)
               (let ((answer (babel:octets-to-string body :encoding :utf-8 :errorp nil)))
                 (when (uiop:string-prefix-p "(:return" answer) (return answer))))))
      (usocket:socket-close socket))))

(defun evaluate-in (place text)
  "Evaluate TEXT in PLACE, which is :EMACS or a port. Signals an error if it fails."
  (let ((answer (if (eq place :emacs)
                    (evaluate-through-emacs text)
                    (evaluate-through-swank place text))))
    ;; The answer has been printed and quoted once or twice on its way here.
    (unless (search "\"ok" (remove #\\ answer))
      (error "~A" (string-trim "\\\"() " answer)))))

;;; Doing a job

(defun profile-directory ()
  (uiop:ensure-directory-pathname
   (uiop:xdg-cache-home "cloud-view" (uiop:implementation-identifier))))

(defun main-package-name (project)
  "The package with the most definitions, to read expressions in."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (definition (project-definitions project))
      (incf (gethash (definition-package definition) counts 0)))
    (or (first (sort (loop for name being the hash-keys of counts collect name)
                     #'> :key (lambda (name) (gethash name counts))))
        "COMMON-LISP-USER")))

(defun system-directories (system)
  "The directories of the .asd files of SYSTEM and all it depends on, as far as they
can be found."
  (let ((seen (make-hash-table :test 'equal)) (directories '()))
    (labels ((visit (system)
               (unless (gethash (system-name system) seen)
                 (setf (gethash (system-name system) seen) t)
                 (pushnew (uiop:native-namestring
                           (uiop:pathname-directory-pathname (system-asd system)))
                          directories :test #'string=)
                 (dolist (name (system-dependencies system))
                   (let ((next (find-system name)))
                     (when next (visit next)))))))
      (visit system))
    (nreverse directories)))

(defun profile-job (project work place output live user)
  "The property list that tells the runner what to do."
  (let ((system (and (not (path-designator-p (project-designator project)))
                     (find-system (project-designator project)))))
    (append
     (list :output (uiop:native-namestring output)
           :live (uiop:native-namestring live)
           :package (main-package-name project)
           :seconds *profile-seconds*
           :attached (and (not (eq place :new)) t)
           ;; This works with the garbage collector, so not in someone's running program.
           :memory (eq place :new)
           :user user)
     (etypecase work
       (null '())
       ((eql :check) (list :check t))
       ((eql :test) (list :test t))
       ((cons (eql :coverage)) ; and an expression, or NIL for the tests
        (list :coverage t :expression (second work)))
       (integer (list :watch work))
       ((eql :watch) (list :watch t))
       (string (list :expression work)))
     (if system
         (let ((asd (system-asd system))
               (setup (and (find-package :ql)
                           (probe-file (merge-pathnames
                                        "setup.lisp"
                                        (symbol-value (find-symbol "*QUICKLISP-HOME*" :ql)))))))
           (list :system (system-name system)
                 :asd (and asd (uiop:native-namestring asd))
                 :quicklisp (and setup (uiop:native-namestring setup))
                 :dependencies (nth-value 1 (split-dependencies system))
                 ;; Another account doesn't know where this one keeps its
                 ;; systems, and a new Lisp not where the user opened one.
                 :registry (and (eq place :new) (system-directories system))
                 ;; Another account has a home of its own for these.
                 :cache (let ((name (format nil "~A~:[~;-coverage~]/"
                                            (substitute #\- #\/ (system-name system))
                                            (consp work))))
                          (if user
                              name
                              (uiop:native-namestring
                               (merge-pathnames name (profile-directory)))))))
         (list :files (mapcar #'uiop:native-namestring (project-files project)))))))

(defun last-lines (file)
  (let ((lines (remove "" (ignore-errors (uiop:read-file-lines file)) :test #'string=)))
    (format nil "~{~A~^ ~}" (last lines 2))))

(defparameter *data-readtable*
  (let ((table (copy-readtable nil)))
    (set-macro-character #\# (lambda (stream char)
                               (declare (ignore stream char))
                               (error "This file has more than plain data in it."))
                         t table)
    table)
  "Reads lists, strings, numbers and symbols. Without # nothing can be run or made.")

(defun read-data (source)
  "What is in SOURCE, a stream or string, as data."
  (with-standard-io-syntax
    (let ((*read-eval* nil) (*readtable* *data-readtable*))
      (if (stringp source) (read-from-string source) (read source)))))

(defun read-result (file)
  (with-open-file (in file :external-format :utf-8) (read-data in)))

(defun write-data-file (file list)
  "Write the property list LIST, for READ-RESULT. The items of lists in it get lines of
their own. This writes to another file first, so that nothing is lost if that fails."
  (let ((partial (uiop:parse-native-namestring
                  (format nil "~A.partial" (uiop:native-namestring file)))))
    (ensure-directories-exist file)
    (with-open-file (out partial :direction :output :if-exists :supersede
                                 :external-format :utf-8)
      (with-standard-io-syntax
        ;; Plain strings, so that nothing needs a # to be read again.
        (let ((*print-readably* nil))
          (format out "(~{~S ~:[~S~;(~:*~{~S~^~%  ~})~]~^~% ~})~%"
                  (loop for (key value) on list by #'cddr
                        collect key
                        collect (and (consp value) value)
                        unless (consp value) collect value)))))
    (uiop:rename-file-overwriting-target partial file)))

;;; Settings of a project, in CAST.sexp in its directory. The file may have come with
;;; the project, so what it says is checked like anything else that is read.

(defparameter *settings-name* "CAST.sexp")

(defun project-directory (project)
  "Where the .asd file of PROJECT is, or else its files."
  (let* ((designator (project-designator project))
         (system (and (not (path-designator-p designator)) (find-system designator))))
    (uiop:pathname-directory-pathname
     (if system (system-asd system) (uiop:parse-native-namestring designator)))))

(defun settings-file (project)
  (merge-pathnames *settings-name* (project-directory project)))

(defun read-settings (project)
  "The property list in CAST.sexp. Signals an error when it can't be read, because it
may say not to run the project under the user's own account."
  (let ((file (settings-file project)))
    (when (probe-file file)
      (let ((settings (handler-case (read-result file) (error () :unreadable))))
        (unless (and (listp settings) (ignore-errors (evenp (length settings)))
                     (loop for key in settings by #'cddr always (keywordp key)))
          (error "~A is not a list of settings like (:PROFILE-USER \"name\")"
                 (uiop:native-namestring file)))
        settings))))

(defun write-settings (project settings)
  (let ((file (settings-file project)))
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (format out ";;; Settings of Cloud View for this project. Read as data, never evaluated.~%")
      (write-string (print-form settings) out)
      (terpri out))
    (ignore-in-git file)))

(defun git-root (directory)
  (loop for place = directory then (uiop:pathname-parent-directory-pathname place)
        when (or (uiop:directory-exists-p (uiop:subpathname place ".git/"))
                 (uiop:file-exists-p (uiop:subpathname place ".git"))) ; in a worktree
          return place
        until (equal place (uiop:pathname-parent-directory-pathname place))))

(defun ignore-in-git (file)
  "Have the .gitignore of the repository that FILE is in, if any, list its name."
  (let* ((root (git-root (uiop:pathname-directory-pathname file)))
         (list (and root (uiop:subpathname root ".gitignore")))
         (name (file-namestring file)))
    (when list
      (let ((text (if (probe-file list) (file-text list) "")))
        (unless (member name (uiop:split-string text :separator '(#\Newline #\Return #\/))
                        :test #'string=)
          (with-open-file (out list :direction :output :if-exists :append
                                    :if-does-not-exist :create :external-format :utf-8)
            (when (and (plusp (length text))
                       (char/= #\Newline (char text (1- (length text)))))
              (terpri out))
            (write-line name out)))))))

;;; The account that a new Lisp runs under

(defun check-user (name)
  "NAME, if it is an account to run code under. It becomes an argument of sudo."
  (unless (and (stringp name) (ppcre:scan "\\A[A-Za-z_][A-Za-z0-9_.-]*\\z" name))
    (error "~S is not the name of a user account" name))
  (let ((account (ignore-errors (sb-posix:getpwnam name))))
    (cond ((null account) (error "This computer has no user account called ~A. C-c u sets one ~
                                         up or chooses another" name))
          ((zerop (sb-posix:passwd-uid account))
           (error "~A could do anything here. Choose an account that can do less" name))))
  name)

(defun profile-user (project)
  "The account to compile and run PROJECT under, or NIL for the user's own."
  (let ((user (getf (read-settings project) :profile-user)))
    (and user (check-user user))))

(defun set-profile-user (project name)
  "NAME is an account, or NIL for the user's own."
  (when name (check-user name))
  (let ((settings (copy-list (read-settings project))))
    (remf settings :profile-user)
    (when name (setf settings (list* :profile-user name settings)))
    (when (or settings (probe-file (settings-file project)))
      (write-settings project settings))))

(defun open-to-others-p (directory)
  "Whether other accounts can pass through DIRECTORY and all above it, and can't take
away what is in them."
  (loop for path = (truename directory) then (uiop:pathname-parent-directory-pathname path)
        for stat = (sb-posix:stat (uiop:native-namestring path))
        for mode = (sb-posix:stat-mode stat)
        always (and (logtest #o001 mode)
                    (or (not (logtest #o002 mode)) (logtest #o1000 mode)))
        until (equal path (uiop:pathname-parent-directory-pathname path))))

(defun shared-directory ()
  "A new directory where another account can find a file if it knows its name, but not
see what there is. It is in the directory for temporary files that TMPDIR names."
  (let* ((parent (uiop:temporary-directory))
         (path (format nil "~Acloud-view-~36R/" (uiop:native-namestring parent)
                       (random (expt 36 20) (make-random-state t)))))
    (unless (open-to-others-p parent)
      (error "Another account can't get to ~A. Start the viewer with TMPDIR set to a ~
              directory that it can get to" (uiop:native-namestring parent)))
    (sb-posix:mkdir path #o700) ; signals an error if it exists
    (sb-posix:chmod path #o711)
    (uiop:parse-native-namestring path)))

(defun share-files (directory)
  "Prepare DIRECTORY from SHARED-DIRECTORY. Returns the runner's copy there, because
the original may be out of reach of the other account."
  (let ((runner (merge-pathnames "profile-runner.lisp" directory))
        (results (uiop:native-namestring (merge-pathnames "results/" directory))))
    (dolist (file (list *profile-runner* *facts-file*))
      (let ((copy (merge-pathnames (file-namestring file) directory)))
        (uiop:copy-file file copy)
        (sb-posix:chmod (uiop:native-namestring copy) #o644)))
    ;; Whoever owns the directory can delete what others put there.
    (sb-posix:mkdir results #o700)
    (sb-posix:chmod results #o1733)
    runner))

(defun lisp-program ()
  "The program of the running SBCL. The rule for sudo names it in just this way."
  (uiop:native-namestring (or #+sbcl sb-ext:*runtime-pathname* "sbcl")))

(defun new-lisp-command (runner job user)
  (append (and user (list "sudo" "-n" "-H" "-u" user "--"))
          (list (lisp-program)
                "--noinform" "--disable-debugger"
                "--load" (uiop:native-namestring runner)
                "--eval" (print-form `(funcall (intern "RUN" "CLOUD-VIEW-RUNNER")
                                               ,(uiop:native-namestring job)))
                "--eval" "(sb-ext:exit :code 0 :abort t)")))

(defun run-job (project work place on-start &optional (on-progress #'identity))
  "Profile PROJECT and return the runner's result. WORK is NIL for the test suite,
a string to evaluate, :TEST to run the test suite without measuring, :CHECK to only evaluate the .asd file, (:COVERAGE STRING-OR-NIL) to
find out what that evaluation or the test suite reaches, a number of seconds to watch what
the Lisp does by itself, or :WATCH to do that until stopped. PLACE is :NEW, :EMACS or a port. Calls ON-START with
a function that stops the job, and ON-PROGRESS with each result so far."
  (let* ((user (and (eq place :new) (profile-user project)))
         (directory (if user
                        (shared-directory)
                        (merge-pathnames (format nil "job-~36R/" (random (expt 36 8)
                                                                         (make-random-state t)))
                                         (profile-directory))))
         (runner (if user (share-files directory) *profile-runner*))
         (results (if user (merge-pathnames "results/" directory) directory))
         (job (merge-pathnames "job.lisp" directory))
         (output (merge-pathnames "result.lisp" results))
         (live (merge-pathnames "live.lisp" results))
         (log (merge-pathnames "log.txt" directory))
         (process nil))
    (ensure-directories-exist job)
    (unwind-protect
         (progn
           (with-open-file (out job :direction :output :external-format :utf-8)
             (write-string (print-form (profile-job project work place output live user)) out))
           (cond
             ((eq place :new)
              (when user (sb-posix:chmod (uiop:native-namestring job) #o644))
              (setf process
                    (uiop:launch-program (new-lisp-command runner job user)
                                         :input (and user :stream)
                                         :output log :error-output :output))
              (funcall on-start
                       (if user
                           ;; We may not send signals to another account's process,
                           ;; but it stops when its input ends.
                           (lambda () (close (uiop:process-info-input process) :abort t))
                           (lambda () (uiop:terminate-process process :urgent t)))))
             (t
              (evaluate-in place (runner-call "START" (uiop:native-namestring job)))
              (funcall on-start
                       (lambda ()
                         (evaluate-in place (runner-call "CANCEL"))
                         (ignore-errors
                          (with-open-file (out output :direction :output)
                            (print '(:failure "Stopped") out)))))))
           (loop until (probe-file output)
                 do (when (probe-file live)
                      (let ((result (read-result live)))
                        (delete-file live)
                        (funcall on-progress result)))
                    (when (and process (not (uiop:process-alive-p process))
                               (not (probe-file output)))
                      (let ((lines (last-lines log)))
                        (when (search "sudo: " lines)
                          (error "~A was not run: can't switch to ~A. C-c u shows how to ~
                                  allow it. ~A"
                                 (project-name project) user lines))
                        (error "The Lisp being profiled~@[ as ~A~] stopped: ~A" user lines)))
                    (sleep 0.2))
           (read-result output))
      (when process
        (when user (ignore-errors (close (uiop:process-info-input process) :abort t)))
        (uiop:wait-process process))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

;;; Saved timings

(defparameter *saved-profile-type* "timings")

(defvar *data-directory* nil "Another place for what is saved, or NIL for the usual one.")

(defun saved-profile-directory ()
  (or *data-directory* (uiop:ensure-directory-pathname (uiop:xdg-data-home "cloud-view"))))

(defun saved-profile-file (name)
  "The file for NAME, which the user typed: a path, or a name in the usual directory."
  (let ((name (if (uiop:string-suffix-p name (format nil ".~A" *saved-profile-type*))
                  name
                  (format nil "~A.~A" name *saved-profile-type*))))
    (uiop:parse-native-namestring
     (if (or (find #\/ name) (uiop:string-prefix-p "~" name))
         (expand-path name)
         (concatenate 'string (uiop:native-namestring (saved-profile-directory)) name)))))

(defun saved-profile-names ()
  "Latest first."
  (let ((files (remove *saved-profile-type*
                       (uiop:directory-files (saved-profile-directory))
                       :key #'pathname-type :test-not #'equal)))
    (mapcar (lambda (file)
              (let ((name (file-namestring (uiop:native-namestring file))))
                (subseq name 0 (- (length name) 1 (length *saved-profile-type*)))))
            (sort files #'> :key (lambda (file) (or (file-write-date file) 0))))))

(defun date-text ()
  (multiple-value-bind (second minute hour day month year) (get-decoded-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D" year month day hour minute second)))

(defun save-profile (profile project file)
  "Write the counts of PROFILE since its start or last reset to FILE."
  (when (probe-file file)
    (error "~A exists already. Choose another name." (uiop:native-namestring file)))
  (let* ((start (profile-start profile)) (traces (profile-all-traces profile))
         (seconds (profile-all-seconds profile))
         (all-memory (profile-all-memory profile))
         (memory (if start (traces-since start all-memory :memory) all-memory)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil))
          (prin1 (list :cloud-view-timings 1
                       :notes-calls (profile-notes-calls profile)
                       :project (project-designator project)
                       :date (date-text)
                       :work (profile-work profile)
                       :runs (and (null start) (profile-runs profile))
                       :seconds (if start (- seconds (counts-seconds start)) seconds)
                       :traces (if start (traces-since start traces :time) traces)
                       :timeline (timeline-to-save profile)
                       :memory memory
                       :memory-samples (round (* (profile-memory-samples profile)
                                                 (reduce #'+ memory :key #'car))
                                              (max 1 (reduce #'+ all-memory :key #'car))))
                 out)
          (terpri out))))
    (setf (profile-saved profile) seconds)))

(defun notes-calls-p (saved)
  "True if SAVED, from READ-SAVED-PROFILE, says which definitions were called again before
they returned. The first versions didn't note that."
  (or (getf saved :notes-calls)
      (loop for (nil . frames) in (getf saved :traces)
              thereis (loop for (frame caller) on frames
                              thereis (and caller (equal frame caller))))))

(defun read-saved-profile (file)
  (unless (probe-file file)
    (error "There is no file ~A" (uiop:native-namestring file)))
  (let ((saved (ignore-errors (read-result file))))
    (unless (and (consp saved) (eql 1 (ignore-errors (getf saved :cloud-view-timings))))
      (error "~A has no timings that this version can read" (uiop:native-namestring file)))
    saved))
