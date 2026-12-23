;;; The part of the profiler that runs in the Lisp being profiled. profile.lisp
;;; loads it into a new Lisp, or into one that is already running. It compiles
;;; a project with debug information, samples it while it works, and writes the
;;; stacks it saw to a file, also from time to time while the work goes on. The job is a property list, read from another file.
;;;
;;; This may be loaded into a Lisp that someone is working in, so everything it
;;; changes there apart from the project itself is put back.

(require :asdf)
;; A program made with save-lisp-and-die often can't find what comes with SBCL.
(handler-case (require :sb-sprof)
  (error ()
    (error "This Lisp can't load sb-sprof, SBCL's profiler. If it is a saved program, ~
            evaluate (require :sb-sprof) before saving it")))

(load (merge-pathnames "asdf-facts.lisp" *load-truename*))

(defpackage :cloud-view-runner (:use :cl))
(in-package :cloud-view-runner)

(defvar *job* '())
(defun job (key) (getf *job* key))

(defvar *traces* (make-hash-table :test 'equal)
  "Stack -> (COUNT . STACK), where COUNT is how often it was seen.")
(defvar *trace-list* '() "The values of *TRACES*, latest first.")
(defvar *places* (make-hash-table :test 'eq) "Value of *TRACES* -> its place in the result.")
(defvar *timeline* (make-hash-table) "Step of 20 ms -> list of (PLACE . COUNT) of the traces in it.")
(defvar *unsent* '() "Steps that the viewer may not know as they are now.")
(defvar *resumed* 0 "When sampling was started last, in seconds of the run.")
(defparameter *step-seconds* 0.02)
(defparameter *most-steps* 30000 "Ten minutes. Of longer runs, the timeline has the end.")
(defvar *memory* (make-hash-table :test 'equal)
  "The same for memory, where COUNT is how many bytes were allocated.")
(defvar *memory-list* '())
(defvar *memory-notes* 0 "How many samples that comes from.")
(defvar *coverage* '())
(defvar *samples* 0)
(defvar *seconds* 0)
(defvar *facts* '() "What ASDF knows about the project.")
(defvar *thread* nil "The thread of a job started with START.")

(defun describe-frame (name)
  "A debug name as (PACKAGE SYMBOL . SPECIALIZERS), or NIL if it isn't a definition.
Local functions and lambdas count as the definition they are in."
  (cond ((null name) nil)
        ((symbolp name)
         (and (symbol-package name)
              (list (package-name (symbol-package name)) (symbol-name name))))
        ((atom name) nil)
        ((ignore-errors (member :in name))
         (describe-frame (second (member :in name))))
        ((eq (first name) 'setf) (describe-frame (second name)))
        ((member (symbol-name* (first name)) '("FAST-METHOD" "SLOW-METHOD" "METHOD")
                 :test #'equal)
         (let ((base (describe-frame (second name)))
               (specializers (car (last name))))
           (and base
                (append base (list :method)
                        (mapcar #'describe-specializer
                                (if (listp specializers) specializers '()))))))
        ((member (symbol-name* (first name)) '("MACRO-FUNCTION" "COMPILER-MACRO-FUNCTION")
                 :test #'equal)
         (describe-frame (second name)))))

(defun add-frame (name frame frames seen &optional doubtful)
  "FRAMES with FRAME, which describes the call of NAME by the first of FRAMES. A definition
that calls itself is there twice in a row, also when it does so through code that isn't
known, and it is there only once when it calls another function that is part of it. SEEN is
a table of the names so far. DOUBTFUL is true for the two innermost calls in a sample:
while a call is only just starting, the stack can show its caller twice."
  (let* ((again (gethash name seen)) (frame (or (method-around name frame frames) frame))
         (same (equal frame (first frames))))
    ;; Local functions can be there twice because something calls them back.
    (unless (and (consp name) (member (first name) '(lambda flet labels)))
      (setf (gethash name seen) t))
    (cond ((and same (or doubtful (not again) (equal frame (second frames)))) frames)
          ((and again (not same)) (list* frame frame frames))
          (t (cons frame frames)))))

(defun method-around (name frame frames)
  "The one of FRAMES for the method that the local function NAME is in. Its name only says
the generic function, which FRAME describes, so its time would seem to be spent there."
  (and (consp name) (null (cddr frame)) (ignore-errors (member :in name))
       (find-if (lambda (other)
                  (and (cddr other) (equal (first other) (first frame))
                       (equal (second other) (second frame))))
                frames)))

(defun symbol-name* (thing) (and (symbolp thing) (symbol-name thing)))

(defun describe-specializer (specializer)
  (cond ((symbolp specializer) (string-downcase specializer))
        ((consp specializer) "=") ; (eql x)
        (t "t")))

(defun note-samples ()
  "Add what the profiler has recorded since it was last started to *TRACES*."
  (sb-sprof:report :type nil) ; collects the raw data into *SAMPLES*
  (when sb-sprof::*samples*
    (let ((by-thread (make-hash-table :test 'eq))) ; thread -> its traces in order
      (sb-sprof:map-traces
       (lambda (thread trace)
         (incf *samples*)
         (let ((names '()) (frames '()) (seen (make-hash-table :test 'equal)) (noting nil))
           ;; Outermost first, so NAMES ends up with the innermost first.
           (sb-sprof::map-trace-pc-locs
            (lambda (info pc)
              (declare (ignore pc))
              (when (typep info 'sb-di::compiled-debug-fun)
                (push (sb-di:debug-fun-name info) names)))
            trace)
           (loop for (name . more) on (nreverse names)
                 for frame = (describe-frame name)
                 do (when (equal frame '("CLOUD-VIEW-RUNNER" "NOTE-ALLOCATION")) (setf noting t))
                    (when frame
                      (setf frames (add-frame name frame frames seen (null (rest more))))))
           ;; The time that watching the memory takes is not the project's.
           (unless noting
             (let ((trace (or (gethash frames *traces*)
                              (let ((new (cons 0 frames)))
                                (setf (gethash new *places*) (hash-table-count *traces*)
                                      (gethash frames *traces*) new)
                                (push new *trace-list*)
                                new))))
               ;; SB-SPROF gives the latest sample first.
               (push trace (gethash thread by-thread))
               (incf (car trace))))))
       sb-sprof::*samples*)
      (note-order by-thread))
    (sb-sprof:reset)))

(defun note-order (by-thread)
  "Spread the samples of each thread evenly over the time since sampling was resumed.
They have no times, but they come in order."
  (let ((passed (max 0 (- *seconds* *resumed*))) (changed '()) (last 0))
    (loop for traces being the hash-values of by-thread
          for count = (length traces)
          do (loop for trace in traces
                   for index from 0
                   for step = (floor (+ *resumed* (* passed (/ (+ index 0.5) count)))
                                     *step-seconds*)
                   for place = (gethash trace *places*)
                   for known = (assoc place (gethash step *timeline*))
                   do (if known
                          (incf (cdr known))
                          (push (cons place 1) (gethash step *timeline*)))
                      (setf last (max last step))
                      (pushnew step changed)))
    (setf *unsent* (union changed *unsent*))
    (when (> (hash-table-count *timeline*) *most-steps*)
      (loop for step being the hash-keys of *timeline*
            when (<= step (- last *most-steps*)) do (remhash step *timeline*)))))

(defun timeline (steps)
  (loop for step in (sort (copy-list steps) #'<)
        for entries = (gethash step *timeline*)
        when entries collect (cons step entries)))

;;; Memory. SBCL's own allocation profiler leaves out the function that allocates and
;;; counts large arrays like small ones. But whenever so many bytes have been allocated,
;;; SBCL interrupts the thread that allocates to collect garbage. Here it is made to do
;;; that more often. Each time we note who it was, and mostly let the garbage be.
;;;
;;; The places of the samples are at random on the line of all bytes ever allocated, so
;;; an allocation is hit in proportion to its size. This works with the inside of SBCL,
;;; so it is only done in a Lisp that was started for the purpose.

(defvar *watching* nil "True while memory is watched, in all threads.")
(sb-ext:defglobal *step* 0)       ; bytes between two samples, on average
(sb-ext:defglobal *collect-at* 0) ; bytes in use at which garbage is really collected
(sb-ext:defglobal *between* 0)    ; what BYTES-CONSED-BETWEEN-GCS was
(sb-ext:defglobal *noting* 0)     ; time it took to note samples, and since when
(sb-ext:defglobal *since* 0)
(sb-ext:defglobal *shared* (vector 0 '())) ; where the next sample is, and the new ones
(declaim (type (simple-array sb-ext:word (1)) *random*))
(sb-ext:defglobal *random* (make-array 1 :element-type 'sb-ext:word :initial-element 0))
(defvar *asked* nil "True in a thread that has called GC.")
(defvar *in-note* nil "True in a thread that is noting a sample.")

(defun memory-watchable-p ()
  (and (member :x86-64 *features*) (member :gencgc *features*) (member :linux *features*)
       (not (member :sb-safepoint *features*)) (not (member :mark-region-gc *features*))
       (sb-sys:find-foreign-symbol-address "auto_gc_trigger")
       (sb-sys:find-foreign-symbol-address "bytes_allocated")
       (sb-sys:find-foreign-symbol-address "bytes_consed_between_gcs")
       (fboundp 'sb-kernel::sub-gc) (boundp 'sb-kernel::*n-bytes-freed-or-purified*)
       t))

(defmacro in-use () '(sb-alien:extern-alien "bytes_allocated" sb-alien:unsigned-long))
(defmacro gc-trigger () '(sb-alien:extern-alien "auto_gc_trigger" sb-alien:unsigned-long))
(defmacro gc-between ()
  '(sb-alien:extern-alien "bytes_consed_between_gcs" sb-alien:unsigned-long))

(defun ever-allocated ()
  (+ (in-use) (symbol-value 'sb-kernel::*n-bytes-freed-or-purified*)))

(defun random-fraction ()
  "Above 0, and up to 1. RANDOM is not made for several threads at once; this is splitmix64."
  (flet ((mix (number shift factor)
           (ldb (byte 64 0) (* (logxor number (ash number (- shift))) factor))))
    (let* ((next (sb-ext:atomic-incf (aref *random* 0)
                     (- #x9E3779B97F4A7C15 (expt 2 64)))) ; signed, for ATOMIC-INCF
           (mixed (mix (mix next 30 #xBF58476D1CE4E5B9) 27 #x94D049BB133111EB)))
      (/ (1+ (ldb (byte 53 11) (logxor mixed (ash mixed -31)))) (expt 2d0 53)))))

(defun gap ()
  "Random, so that the samples fall evenly on all bytes."
  (max 16 (round (* *step* (- (log (random-fraction)))))))

(defun set-gc-trigger ()
  "Have SBCL call SUB-GC at the next sample, or when it is time to collect garbage."
  (setf (gc-trigger)
        (min *collect-at*
             (max 0 (- (svref *shared* 0)
                       (symbol-value 'sb-kernel::*n-bytes-freed-or-purified*))))))

(defun adjust-step (now)
  "Look less often when that takes more than 4% of the time, and more often again when it
takes much less."
  (let ((passed (- now *since*)))
    (when (> passed (/ internal-time-units-per-second 10))
      (cond ((> (* 25 *noting*) passed) (setf *step* (min (* 2 *step*) (* 32 1024 1024))))
            ((< (* 100 *noting*) passed) (setf *step* (max (floor *step* 2) (* 512 1024)))))
      (setf *noting* 0 *since* now))))

(defun note-allocation ()
  "Note the stack, for each sample that lies in what was allocated since the last one."
  (let* ((now (ever-allocated)) (bytes 0) (names '()) (start (get-internal-real-time))
         (step *step*)) ; the next place was chosen with this
    (adjust-step start)
    (loop for place = (svref *shared* 0)
          while (<= place now)
          do (when (eql place (sb-ext:compare-and-swap (svref *shared* 0) place (+ place (gap))))
               (incf bytes step)
               (setf step *step*)))
    (when (plusp bytes)
      (let ((sb-kernel:*handler-clusters* nil))
        ;; Also when the stack is nearly full.
        (handler-case
            (loop for frame = (sb-di:top-frame) then (sb-di:frame-down frame)
                  repeat 200 while frame
                  do (push (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)) names))
          (serious-condition () nil)))
      (sb-ext:atomic-push (cons bytes (nreverse names)) (svref *shared* 1))
      (incf *noting* (- (get-internal-real-time) start)))))

(defun collect-garbage-and-go-on (sub-gc generation)
  (prog1 (funcall sub-gc generation)
    (let ((used (in-use)))
      (setf *collect-at* (+ used (min *between*
                                      (floor (- (sb-ext:dynamic-space-size) used) 2)))))
    (set-gc-trigger)))

(defun watch-memory (sub-gc generation)
  "Called instead of SBCL's SUB-GC. Its value 0 means that nothing is left to do."
  (cond ((or (not *watching*) sb-kernel::*gc-inhibit*) (funcall sub-gc generation))
        (*asked* (collect-garbage-and-go-on sub-gc generation))
        (t
         ;; Not in WITHOUT-GCING: looking at the stack takes locks, and another thread may
         ;; hold one while it is stopped for a collection.
         (sb-sys:without-interrupts
           (unless *in-note*
             (let ((*in-note* t))
               (note-allocation)))
           (cond ((>= (in-use) *collect-at*) (collect-garbage-and-go-on sub-gc generation))
                 (t (set-gc-trigger)
                    (setf sb-kernel::*gc-pending* nil)
                    0))))))

(defun watch-gc (gc &rest arguments)
  (let ((*asked* t)) (apply gc arguments)))

(defun start-watching-memory ()
  (when (and (job :memory) (memory-watchable-p))
    (setf (aref *random* 0) (random (expt 2 64) (make-random-state t))
          *step* (* 512 1024)
          *noting* 0 *since* (get-internal-real-time)
          *between* (gc-between)
          *collect-at* (gc-trigger)
          *shared* (vector (+ (ever-allocated) (gap)) '())
          ;; SBCL looks ahead only at allocations that are larger than this.
          (gc-between) 65536
          *watching* t)
    (sb-int:encapsulate 'sb-ext:gc 'cloud-view #'watch-gc)
    (sb-int:encapsulate 'sb-kernel::sub-gc 'cloud-view #'watch-memory)
    (set-gc-trigger)))

(defun stop-watching-memory ()
  (when *watching*
    (setf *watching* nil)
    (sb-int:unencapsulate 'sb-kernel::sub-gc 'cloud-view)
    (sb-int:unencapsulate 'sb-ext:gc 'cloud-view)
    (setf (gc-between) *between*
          (gc-trigger) *collect-at*)
    (merge-memory-notes)))

(defun merge-memory-notes ()
  "Add the new samples to *MEMORY*."
  (loop for (bytes . names) in (loop for new = (svref *shared* 1)
                                     when (eq new (sb-ext:compare-and-swap
                                                   (svref *shared* 1) new '()))
                                       return (reverse new))
        do (let ((frames '()) (seen (make-hash-table :test 'equal)))
             (dolist (name names)
               (let ((frame (describe-frame name)))
                 (when (and frame (string/= (first frame) "CLOUD-VIEW-RUNNER"))
                   (setf frames (add-frame name frame frames seen)))))
             (setf frames (nreverse frames))
             (incf *memory-notes*)
             (incf (car (or (gethash frames *memory*)
                            (first (push (setf (gethash frames *memory*) (cons 0 frames))
                                         *memory-list*))))
                   bytes))))

(defun start-sampling ()
  (sb-sprof:start-profiling :mode :cpu :sample-interval 0.002 :max-samples 100000))

(defun report-while-running (finished note-time)
  "Until the semaphore FINISHED is signaled, write the samples so far twice a second,
or less often if there are so many that it takes long. Sampling pauses meanwhile."
  (loop with pause = 0.5
        until (sb-thread:wait-on-semaphore finished :timeout pause)
        do (let ((start (get-internal-real-time)))
             (sb-sprof:stop-profiling)
             (unwind-protect
                  (ignore-errors
                   (funcall note-time)
                   ;; The viewer deletes what it has read.
                   (unless (probe-file (job :live)) (setf *unsent* '()))
                   (note-samples)
                   (merge-memory-notes)
                   (write-result (result) (job :live)))
               (funcall note-time)
               (setf *resumed* *seconds*)
               (start-sampling))
             (setf pause (max 0.5 (* 5.0 (/ (- (get-internal-real-time) start)
                                            internal-time-units-per-second)))))))

(defun call-sampled (function)
  (let ((start (get-internal-real-time)) (before *seconds*)
        (finished (sb-thread:make-semaphore)))
    (flet ((note-time ()
             (setf *seconds* (+ before (/ (- (get-internal-real-time) start)
                                          internal-time-units-per-second)))))
      (setf *resumed* before)
      (start-watching-memory)
      (start-sampling)
      (let ((reporter (sb-thread:make-thread #'report-while-running
                                             :arguments (list finished #'note-time)
                                             :name "cloud-view reporter")))
        (unwind-protect (funcall function)
          (sb-thread:signal-semaphore finished)
          (sb-thread:join-thread reporter :default nil)
          (sb-sprof:stop-profiling)
          (stop-watching-memory)
          (note-time)
          (note-samples))))))

;;; Compiling with debug information

(defun debug-restriction ()
  (or (cdr (assoc 'debug (sb-ext:restrict-compiler-policy))) 0))

(defun call-with-debug-information (function)
  "Compile files in FUNCTION with DEBUG at 2, which records names and keeps tail
calls on the stack. DEBUG 3 would slow the code down and distort the timings."
  (let ((before (debug-restriction)))
    (sb-ext:restrict-compiler-policy 'debug 2)
    (unwind-protect (funcall function)
      (sb-ext:restrict-compiler-policy 'debug before))))

(defun own-cache ()
  "The directory for compiled files of the project. It is named after this SBCL, which may
be of another version than the viewer's and can't load what that has compiled."
  (uiop:subpathname (uiop:ensure-directory-pathname (job :cache))
                    (concatenate 'string (lisp-implementation-version) "/")))

(defun call-with-own-cache (system function)
  "Keep compiled files of SYSTEM made in FUNCTION out of the usual cache. All others stay
where they were. ASDF:INITIALIZE-OUTPUT-TRANSLATIONS might move them: a newer UIOP that was
loaded as a library names the usual cache in another way. ASDF would then compile and load
every library again, which fails for some."
  (asdf:ensure-output-translations)
  ;; This variable is a list of one list of translations, and the first that matches counts.
  (let ((asdf/output-translations:*output-translations*
          (list (cons (list (merge-pathnames "**/*.*" (asdf:system-source-directory system))
                            (merge-pathnames "**/*.*" (own-cache)))
                      (first asdf/output-translations:*output-translations*)))))
    (funcall function)))

(defun continue-if-constant-changed (condition)
  "Loading a file again redefines its constants."
  (when (typep condition 'sb-ext:defconstant-uneql)
    (let ((restart (find-restart 'continue condition)))
      (when restart (invoke-restart restart)))))

(defun check-access ()
  "Say what is wrong when this account can't get at the project."
  (dolist (file (append (and (job :asd) (list (job :asd))) (job :files)))
    (handler-case (with-open-file (in file) (read-char in nil))
      (error () (error "The account ~A can't read ~A" (job :user) file)))))

(defun note-facts ()
  (when (job :system) (setf *facts* (cloud-view-facts::facts (job :system)))))

(defun find-everything ()
  "Prepare to load the project. Another account needs to be told where things are."
  (when (job :user)
    (check-access)
    (setf (getf *job* :quicklisp) (and (job :quicklisp) (ignore-errors (probe-file (job :quicklisp)))))
    (when (job :cache)
      (setf (getf *job* :cache)
            (uiop:native-namestring (uiop:xdg-cache-home "cloud-view" (uiop:implementation-identifier)
                                                         (job :cache))))))
  (setf asdf:*central-registry*
        (append asdf:*central-registry*
                (mapcar #'uiop:ensure-directory-pathname (job :registry))))
  (when (and (job :quicklisp) (not (find-package :ql)))
    (load (job :quicklisp)))
  (when (and (job :system) (job :asd) (null (asdf:find-system (job :system) nil)))
    (asdf:load-asd (job :asd))))

(defun check-project ()
  "Only evaluate the .asd file, to see what it says."
  (find-everything)
  (cloud-view-facts::define (job :system))
  (note-facts))

(defun call-to-compile (function)
  (if (job :coverage)
      (call-with-coverage function)
      (call-with-debug-information function)))

;;; What the compiler said, because the error that ASDF signals names only the file.

(defvar *compiler-output* nil "A stream with what was printed while loading, or NIL.")

(defun call-noting-output (function)
  (setf *compiler-output* (make-string-output-stream))
  (let ((*error-output* (make-broadcast-stream *error-output* *compiler-output*)))
    (funcall function)))

(defun complaint-in (text)
  "The last error or warning of the compiler in TEXT, without its margin, or NIL. After a
file that didn't compile nothing else is compiled, so it is the one that counts."
  (let ((found nil) (open nil))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil)
            while line
            do (cond ((member line '("; caught ERROR:" "; caught WARNING:") :test #'string=)
                      (setf found '() open t))
                     ((not open))
                     ;; What belongs to it is indented.
                     ((and (uiop:string-prefix-p ";" line)
                           (or (uiop:string-prefix-p ";   " line)
                               (string= "" (string-trim "; " line)))
                           (not (search "See also:" line)))
                      (push (subseq line (min 4 (length line))) found))
                     (t (setf open nil)))))
    (when found
      (let ((text (string-trim '(#\Space #\Newline) (format nil "~{~A~^~%~}" (reverse found)))))
        (subseq text 0 (min 4000 (length text)))))))

(defun complaint-behind (condition)
  "What the compiler said if CONDITION is that a file didn't compile, or NIL."
  (and *compiler-output* (typep condition 'uiop:compile-condition)
       (complaint-in (get-output-stream-string *compiler-output*))))

(defun load-project ()
  (call-noting-output #'find-and-load-project))

(defun find-and-load-project ()
  (find-everything)
  (handler-bind ((error #'continue-if-constant-changed))
    (if (job :system)
        (let ((system (job :system)))
          ;; Dependencies are compiled as usual.
          (mapc #'asdf:load-system (job :dependencies))
          (call-with-own-cache
           system
           (lambda ()
             (call-to-compile
              ;; A running Lisp may have the project loaded already, compiled
              ;; without debug information.
              (lambda () (asdf:load-system system :force (and (job :attached)
                                                              (list system))))))))
        (call-to-compile (lambda ()
                           (mapc (if (job :coverage) #'compile-and-load #'load)
                                 (job :files))))))
  (note-facts)
  (write-result (result) (job :live)))

;;; Work to sample

(defun test-system ()
  "With the same cache as before. Otherwise ASDF would think that the project is not
compiled yet, and load it once more, compiled as usual."
  (call-with-own-cache (job :system)
                       (lambda ()
                         (call-noting-output
                          (lambda () (asdf:test-system (job :system)))))))

(defun run-tests ()
  "Run the test suite, sampling only the tests and not compiling and loading them."
  (let* ((testing nil)
         (method (eval '(defmethod asdf:perform :around ((operation asdf:test-op) (component t))
                         (funcall (get 'asdf:test-op 'around) #'call-next-method)))))
    (setf (get 'asdf:test-op 'around)
          (lambda (next)
            (if testing
                (funcall next)
                (progn (setf testing t)
                       (unwind-protect (call-sampled next)
                         (setf testing nil))))))
    (unwind-protect (progn (test-system) 1)
      (remove-method #'asdf:perform method)
      (remprop 'asdf:test-op 'around))))

(defun run-expression ()
  "Evaluate the expression over and over for a few seconds. Returns how many times."
  (let* ((*package* (or (find-package (job :package)) (find-package :cl-user)))
         (form (handler-case (read-from-string (job :expression))
                 (end-of-file () (error "The expression to run is not complete."))))
         (function (compile nil `(lambda () ,form)))
         (runs 0)
         (end (+ (get-internal-real-time)
                 (* (job :seconds) internal-time-units-per-second))))
    (call-sampled (lambda ()
                    (loop do (funcall function)
                             (incf runs)
                          while (< (get-internal-real-time) end))))
    runs))

;;; Test coverage. SB-COVER has the compiler mark each expression when it runs.

(defun call-with-coverage (function)
  "Have files that are compiled in FUNCTION keep track of what runs."
  (require :sb-cover)
  (let ((quality (find-symbol "STORE-COVERAGE-DATA" "SB-COVER")))
    (proclaim `(optimize (,quality 3)))
    (unwind-protect (funcall function)
      (proclaim `(optimize (,quality 0))))))

(defun compile-and-load (file)
  (load (compile-file file :output-file (merge-pathnames "compiled.fasl" (job :output)))))

(defparameter *path-depth* 6 "How deep a definition can be inside other forms.")

(defun coverage ()
  "What has run since the last reset: ((FILE (PATH ALL RAN)...)...). A PATH like (4 2) is
the second subform, from 0, of toplevel form 4. ALL and RAN count the expressions in it."
  (loop for (file . records) in (funcall (find-symbol "SAVE-COVERAGE" "SB-COVER"))
        for counts = (make-hash-table :test 'equal)
        do (flet ((note (path ran)
                    ;; Innermost first. :THEN and :ELSE say which way a test went.
                    (unless (keywordp (first path))
                      (let* ((path (reverse path))
                             (path (subseq path 0 (min *path-depth* (length path))))
                             (count (or (gethash path counts)
                                        (setf (gethash path counts) (list 0 0)))))
                        (incf (first count))
                        (when ran (incf (second count)))))))
             (if (vectorp (first records)) ; newer versions: paths, and a bit for each
                 (map nil (lambda (path bit) (note path (eql bit 1)))
                      (first records) (rest records))
                 (loop for (path . mark) in records do (note path (eq mark t)))))
        collect (cons (uiop:native-namestring (or (probe-file file) file))
                      (loop for path being the hash-keys of counts using (hash-value count)
                            collect (cons path count)))))

(defun find-coverage ()
  "Run the tests or the expression, and note what they reach."
  (let ((finished nil))
    ;; Some test suites end the Lisp when they are done.
    (push (lambda ()
            (unless finished
              (write-result (list* :coverage (coverage) (result)) (job :output))))
          sb-ext:*exit-hooks*)
    ;; Loading the project ran code, too.
    (funcall (find-symbol "RESET-COVERAGE" "SB-COVER"))
    (unwind-protect
         (if (job :expression)
             (let ((*package* (or (find-package (job :package)) (find-package :cl-user))))
               (eval (read-from-string (job :expression))))
             (test-system))
      (setf *coverage* (coverage)))
    (setf finished t)))

(defun run-work ()
  (cond ((job :coverage) (find-coverage) 1)
        ((job :test) (just-test) 1)
        ((job :watch)
         (call-sampled (lambda ()
                         (if (eq t (job :watch)) (loop (sleep 60)) (sleep (job :watch)))))
         1)
        ((job :expression) (run-expression))
        (t (run-tests))))

;;; Only the test suite, with what it says

(defvar *output-kept* 20000 "How many characters of the end of the output to pass on.")
(defvar *said* nil "A stream with what the tests have printed.")

(defun said ()
  (and *said*
       (let ((text (get-output-stream-string *said*)))
         (subseq text (max 0 (- (length text) *output-kept*))))))

(defun just-test ()
  (setf *said* (make-string-output-stream))
  (let ((finished nil))
    ;; Some test suites end the Lisp when they are done.
    (push (lambda () (unless finished (write-result (result :ended t) (job :output))))
          sb-ext:*exit-hooks*)
    (unwind-protect
         (let ((*standard-output* (make-broadcast-stream *standard-output* *said*))
               (*error-output* (make-broadcast-stream *error-output* *said*)))
           (test-system))
      (setf finished t))))

;;; Entry points

(defun result (&key failure details uncompiled ended (runs 0) (steps *unsent*))
  "What to write. Later results have the same traces in the same places, and more. Only the
timeline has just the STEPS that are new, because it is long."
  (list :facts *facts* :failure failure :details details :uncompiled uncompiled
        :runs runs :seconds (float *seconds* 1.0) :samples *samples*
        :traces (reverse *trace-list*) :timeline (timeline steps)
        :memory (reverse *memory-list*) :memory-samples *memory-notes*
        :coverage *coverage* :said (said) :ended ended))

(defun write-result (result file)
  "Write to another file first, so that the viewer never sees half a result."
  (let ((partial (concatenate 'string file ".partial")))
    (with-open-file (out partial :direction :output :if-exists :supersede
                                 :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*print-readably* nil)) (prin1 result out))))
    (rename-file partial file)))

(defun stop-with-input ()
  "Exit when standard input ends. The viewer can't stop another account's process, but
it can close this. That also happens when the viewer itself is gone."
  (let ((input sb-sys:*stdin*))
    (setf sb-sys:*stdin* (make-concatenated-stream)) ; the project gets none
    (sb-thread:make-thread (lambda ()
                             (loop while (ignore-errors (read-char input nil)))
                             (sb-ext:exit :code 1 :abort t))
                           :name "cloud-view stop")))

(defun run (job-file)
  "Do the job and write its result."
  (setf *job* (with-open-file (in job-file :external-format :utf-8)
                (with-standard-io-syntax (read in)))
        *samples* 0 *seconds* 0 *trace-list* '() *facts* '()
        *memory-list* '() *memory-notes* 0 *coverage* '() *unsent* '() *resumed* 0)
  (clrhash *places*)
  (clrhash *timeline*)
  (clrhash *traces*)
  (clrhash *memory*)
  (when (job :user) (stop-with-input))
  (setf *compiler-output* nil *said* nil)
  (let* ((runs 0) (details nil) (uncompiled nil)
         (failure (handler-case
                      (progn
                        (when sb-sprof::*profiling* (error "This Lisp is being profiled already."))
                        (cond ((job :check) (check-project))
                              (t (load-project)
                                 (setf runs (run-work))))
                        nil)
                    (error (condition)
                      (setf details (complaint-behind condition)
                            uncompiled (typep condition 'uiop:compile-condition))
                      (substitute #\Space #\Newline (princ-to-string condition))))))
    (write-result (result :failure failure :runs runs
                          :details details :uncompiled uncompiled
                          :steps (loop for step being the hash-keys of *timeline* collect step))
                  (job :output))))

(defun start (job-file)
  "Do the job in a thread of its own. For a Lisp that has other things to do."
  (when (and *thread* (sb-thread:thread-alive-p *thread*))
    (error "This Lisp is being profiled already."))
  (setf *thread* (sb-thread:make-thread
                  (lambda ()
                    (let* ((quiet (make-broadcast-stream))
                           (*standard-output* quiet) (*error-output* quiet)
                           (*trace-output* quiet))
                      (run job-file)))
                  :name "cloud-view profiler"))
  t)

(defun cancel ()
  (when (and *thread* (sb-thread:thread-alive-p *thread*))
    (sb-thread:terminate-thread *thread*))
  t)
