(in-package :ast-graph)

;;; What could break when a definition is edited: whatever uses it, and what uses that,
;;; here and in other projects, with the tests that get there. It is drawn as rings
;;; around the definition, one for each step away from it.
;;;
;;; Only names in the source count, so a call by a name that is made at run time is
;;; missing, and not everything that is shown must break.

(defparameter *center-color* '(1.0 0.76 0.20))
(defparameter *affected-color* '(1.0 0.36 0.30))
(defparameter *test-color* '(0.40 1.0 0.45))
(defparameter *outside-color* '(0.32 0.55 1.0))
(defparameter *warning-color* '(1.0 0.92 0.30))

;;; What the definitions of a project use, by name
;;;
;;; Projects are read separately, so their definitions can't refer to each other. What
;;; links them is the home package and the name of a symbol, here called a key.

(defstruct user
  "A definition that may use something from elsewhere."
  definition
  (defines '())  ; keys
  (uses '()))    ; keys

(defstruct (used-names (:conc-name used-))
  "The USERs in a project, as they were at the time SINCE."
  name designator files since users)

(defun package-home (project name)
  "The proper name of the package NAME, which may be a nickname."
  (let ((pkg (find-if (lambda (pkg)
                        (or (string= name (pkg-name pkg))
                            (member name (pkg-nicknames pkg) :test #'string=)))
                      (project-packages project))))
    (if pkg (pkg-name pkg) name)))

(defun defined-keys (project definition)
  "The keys of all that DEFINITION defines, accessors included."
  (when (definition-name definition)
    (let ((home (package-home project (definition-package definition))))
      (mapcar (lambda (name) (cons home name))
              (remove nil
                      (cons (definition-name definition)
                            (and (eq :class (definition-kind definition))
                                 (accessor-names (head-name (definition-cst definition))
                                                 (cst-form (definition-cst definition))))))))))

(defun users-in (project &optional (definitions (project-definitions project)))
  "The USERs among DEFINITIONS of PROJECT."
  (let ((resolver (make-project-resolver (project-packages project) (project-definitions project)
                                         (project-live-p project))))
    (loop for definition in definitions
          collect
          (let ((uses (make-hash-table :test 'equal)))
            (map-uses (lambda (ref target)
                        (declare (ignore target))
                        (let ((home (symbol-place resolver ref (definition-package definition))))
                          (when home
                            (setf (gethash (cons (if (stringp home) home (pkg-name home))
                                                 (ref-name ref))
                                           uses)
                                  t))))
                      definition resolver)
            (make-user :definition definition
                       :defines (defined-keys project definition)
                       :uses (loop for key being the hash-keys of uses collect key))))))

;;; Which projects to look at

(defun systems-between (from name seen)
  "The systems that lead from the system FROM to the one called NAME: FROM itself, if it
needs that directly or not, and those it needs which do. SEEN has the answers so far."
  (labels ((leads-p (one)
             (multiple-value-bind (answer known) (gethash one seen)
               (if known
                   answer
                   (let ((system (progn (setf (gethash one seen) nil) ; going around
                                        (find-system one))))
                     (when system
                       (let ((leads nil))
                         (dolist (next (nth-value 1 (split-dependencies system)))
                           (when (or (string= next name) (leads-p next)) (setf leads t)))
                         (setf (gethash one seen) leads))))))))
    (when (leads-p from)
      (let ((found '()))
        (labels ((collect (one)
                   (unless (or (member one found :test #'string=) (not (gethash one seen)))
                     (push one found)
                     (mapc #'collect (nth-value 1 (split-dependencies (find-system one)))))))
          (collect from))
        (nreverse found)))))

(defun tested-with (project)
  "The names of the systems that have the tests of PROJECT."
  (let ((system (and (not (path-designator-p (project-designator project)))
                     (find-system (project-designator project)))))
    (when system
      (let* ((name (system-name system)) (asd (asd-at (system-asd system)))
             (options (gethash name (asd-forms asd)))
             (stated '()))
        ;; :IN-ORDER-TO ((TEST-OP (TEST-OP "NAME/TESTS")))
        (labels ((walk (form)
                   (when (and (consp form) (listp (cdr (last form))))
                     (cond ((and (member (designator-name (first form)) '("TEST-OP" "LOAD-OP")
                                         :test #'equal)
                                 (data-name (second form)))
                            (dolist (name (rest form))
                              (when (data-name name) (push (data-name name) stated))))
                           (t (mapc #'walk form))))))
          (ignore-errors (walk (option options :in-order-to))))
        (remove-if-not
         (lambda (other) (and (string/= other name) (find-system other)))
         (remove-duplicates
          (append stated
                  (loop for other in (asd-names asd)
                        when (search "test" other) collect other)
                  (loop for ending in '("/tests" "/test" "-tests" "-test" ".tests" ".test")
                        collect (concatenate 'string name ending)))
          :test #'string= :from-end t))))))

(defun projects-using (project designators)
  "Those of DESIGNATORS that need PROJECT, with the systems that lead there."
  (let ((name (project-designator project)) (seen (make-hash-table :test 'equal)))
    (unless (or (project-live-p project) (path-designator-p name))
      (remove name
              (remove-duplicates
               (loop for designator in designators
                     append (if (path-designator-p designator)
                                (multiple-value-bind (found known) (ignore-errors
                                                                    (find-source designator))
                                  (declare (ignore found))
                                  (cond ((null known) '())
                                        ((path-designator-p known) (list known))
                                        (t (systems-between known name seen))))
                                (systems-between designator name seen)))
               :test #'string= :from-end t)
              :test #'string=))))

(defun read-users (index project designator)
  "The USED-NAMES of the project DESIGNATOR, from the table INDEX if nothing has changed.
What its names mean depends on the packages of PROJECT."
  (let* ((since (get-universal-time))
         (files (nth-value 2 (find-source designator)))
         (packages (remove-duplicates (mapcar #'pkg-file (project-packages project))
                                      :test #'equal))
         (known (gethash designator index)))
    (flet ((unchanged-p (file)
             (let ((date (ignore-errors (file-write-date file))))
               (and date (< date (used-since known))))))
      (if (and known (equal files (used-files known))
               (every #'unchanged-p files) (every #'unchanged-p packages))
          known
          (let ((other (load-project designator)))
            (setf (gethash designator index)
                  (make-used-names :name (project-name other) :designator designator
                                   :files files :since since :users (users-in other))))))))

;;; Tests

(defun test-definition-p (definition)
  (member (head-name (definition-cst definition)) *test-heads* :test #'equal))

(defun tests-among (definitions)
  "The tests in DEFINITIONS, from a test system. Without a test library those are functions."
  (or (remove-if-not #'test-definition-p definitions)
      (remove-if-not (lambda (definition) (eq :function (definition-kind definition)))
                     definitions)))

;;; Finding what is affected

(defstruct impact
  center                   ; the node it is about
  (others '())             ; USED-NAMES of other projects
  (tests '())              ; those of the systems with the project's tests
  (reading 0)              ; how many projects are still to be read
  (unread '())             ; names of those that could not be
  (done nil))              ; true when all of them have been looked at

(defun local-steps (graph center)
  "A table from CENTER and each node that uses it, directly or not, to how many steps away
that is, and a list of the edges that lead a step closer."
  (let ((users (make-hash-table :test 'eq)) (steps (make-hash-table :test 'eq))
        (ring (list center)) (edges '()))
    (loop for edge across (graph-edges graph)
          when (use-edge-p edge) do (push edge (gethash (edge-to edge) users)))
    (setf (gethash center steps) 0)
    (loop for step from 1
          while ring
          do (let ((next '()))
               (dolist (node ring)
                 (dolist (edge (reverse (gethash node users)))
                   (let ((user (edge-from edge)))
                     (unless (nth-value 1 (gethash user steps))
                       (setf (gethash user steps) step)
                       (push user next))
                     (when (= step (gethash user steps)) (push edge edges)))))
               (setf ring (nreverse next))))
    (values steps edges)))

(defstruct (hit (:constructor make-hit (user names steps source)))
  "A definition in another project that is affected."
  user names steps
  source)   ; the node or HIT that it uses

(defun outside-steps (project steps impact)
  "The HITs in the other projects, given the STEPS from LOCAL-STEPS, closest first."
  (let ((using (make-hash-table :test 'equal)) ; key -> list of (USER . USED-NAMES)
        (seen (make-hash-table :test 'eq)) (hits '())
        (own (project-files project))
        (rings (make-hash-table)))             ; steps -> list of (KEY . source)
    (dolist (names (append (impact-tests impact) (impact-others impact)))
      (dolist (user (used-users names))
        ;; A system like NAME/TESTS has the files of NAME in it as well.
        (unless (member (definition-file (user-definition user)) own :test #'equal)
          (dolist (key (user-uses user)) (push (cons user names) (gethash key using))))))
    (loop for node being the hash-keys of steps using (hash-value step)
          when (node-definition node)
            do (dolist (key (defined-keys project (node-definition node)))
                 (push (cons key node) (gethash step rings))))
    (loop with last = (loop for step being the hash-keys of rings maximize step)
          for step from 0
          while (and last (<= step last))
          do (loop for (key . source) in (gethash step rings)
                   do (loop for (user . names) in (gethash key using)
                            unless (gethash user seen)
                              do (let ((hit (make-hit user names (1+ step) source)))
                                   (setf (gethash user seen) t
                                         last (max last (1+ step)))
                                   (push hit hits)
                                   (dolist (key (user-defines user))
                                     (push (cons key hit) (gethash (1+ step) rings)))))))
    ;; Two listed projects can have a file in common, or be the same.
    (remove-duplicates (nreverse hits) :from-end t :test #'equal
                                       :key (lambda (hit)
                                              (let ((it (user-definition (hit-user hit))))
                                                (list (namestring (definition-file it))
                                                      (definition-start it)))))))

(defun source-node (hit wanted)
  "Go from HIT toward the center, to the first thing in the table WANTED or in this project."
  (loop for source = (hit-source hit) then (hit-source source)
        when (node-p source) return source
        when (gethash source wanted) return (gethash source wanted)))

;;; Drawing it

(defun ring-places (rings source)
  "Places for the nodes in RINGS, a list of lists from the center out, as a list of lists
like (NODE X Y). Those in one ring take as many rows as they need, and go around in the
order of what they are tied to, which the function SOURCE says."
  (let ((places '()) (radius 0.0) (angles (make-hash-table :test 'eq)) (turn (* 2 pi)))
    (flet ((source-angle (node) (gethash (funcall source node) angles 0.0)))
      (dolist (ring rings (nreverse places))
        (when ring (incf radius 3.2))
        (let ((ring (stable-sort (copy-list ring) #'< :key #'source-angle))
              (gap (if (< (length ring) 60) 1.5 0.8)))
          (loop while ring
                do (let* ((room (max 3 (floor (* turn radius) gap)))
                          (row (subseq ring 0 (min room (length ring)))))
                     (setf ring (nthcdr room ring))
                     (loop with start = (source-angle (first row))
                           for node in row
                           for index from 0
                           for angle = (mod (+ start 0.3 (* turn (/ index (length row)))) turn)
                           do (setf (gethash node angles) angle)
                              (push (list node (* radius (cos angle)) (* radius (sin angle)))
                                    places))
                     (when ring (incf radius 1.1)))))))))

(defun outside-cube (name count hits center)
  "A cube for the project NAME, where COUNT definitions are affected."
  (make-node :label (format nil "~A: ~D use~:P" name count)
             :kind :dependency :color *outside-color*
             :dependency (make-dependency :name name :status :openable)
             :opens (lambda (app)
                      (visit-designator
                       app (used-designator (hit-names (first hits))) :from-graph t
                       :then (lambda (visit) (show-hits app visit hits center))))))

(defun step-color (steps)
  "Red for what uses the center directly, and dimmer with each step."
  (let ((light (max 0.42 (expt 0.80 (1- steps)))))
    (mapcar (lambda (part) (* light part)) *affected-color*)))

(defun describe-steps (steps center)
  (cond ((null steps) nil)
        ((zerop steps) "the definition to change")
        ((= 1 steps) (format nil "uses ~A directly" (node-label center)))
        (t (format nil "~D steps from ~A" steps (node-label center)))))

(defun test-table (project impact)
  "The definitions that are tests in the systems with the tests of PROJECT, in a table."
  (let ((table (make-hash-table :test 'eq)) (own (project-files project)))
    (dolist (names (impact-tests impact) table)
      (dolist (test (tests-among
                     (loop for user in (used-users names)
                           for definition = (user-definition user)
                           unless (member (definition-file definition) own :test #'equal)
                             collect definition)))
        (setf (gethash test table) t)))))

(defun test-node (hit)
  (let ((definition (user-definition (hit-user hit))))
    (make-node :label (definition-label definition) :kind (definition-kind definition)
               :color *test-color* :definition definition :file (definition-file definition)
               :line (definition-line definition) :column (definition-column definition))))

(defun group-hits (hits)
  "An alist from the USED-NAMES of each project to its HITS."
  (let ((groups '()))
    (dolist (hit hits)
      (let ((group (assoc (hit-names hit) groups)))
        (if group (push hit (cdr group)) (push (list (hit-names hit) hit) groups))))
    (loop for (names . hits) in (nreverse groups) collect (cons names (reverse hits)))))

(defun impact-title (impact direct indirect others tests)
  (format nil "Changing ~A could affect ~D direct, ~D indirect, ~D other project~:P, ~
               ~D test~:P~[~:;~:*, still reading ~D~]~@[ (can't read ~A)~]"
          (clip (node-label (impact-center impact)) 40) direct indirect others tests
          (impact-reading impact)
          (and (impact-unread impact)
               (clip (format nil "~{~A~^, ~}" (impact-unread impact)) 50))))

(defun draw-impact (visit impact)
  "Show IMPACT in VISIT."
  (leave-circle visit)
  (contract-all (visit-graph visit))
  (let* ((project (visit-project visit)) (graph (visit-graph visit))
         (selected (visit-selected visit))
         (center (or (find-same-node (impact-center impact) graph)
                     (error "~A is not there any more" (node-label (impact-center impact)))))
         (marks (make-marks :key "a"))
         (reach (and (visit-coverage visit) (reach-of-nodes (visit-coverage visit) graph)))
         (rings (make-hash-table)) (order '()) (edges '())
         (step-of (make-hash-table :test 'eq))
         (sources (make-hash-table :test 'eq)) ; node -> what it is tied to, nearest the center
         (direct 0) (indirect 0) (tests 0) (warned 0) (groups '()))
    (setf (impact-center impact) center)
    (labels ((put (node step color)
               (push node (gethash step rings))
               (setf (gethash node step-of) step
                     (gethash node (marks-sizes marks)) (max 0.55 (- 1.75 (* 0.35 step))))
               (mark-nodes marks (list node) color nil))
             (tie (edge step color)
               (push edge edges)
               (setf (gethash (edge-from edge) sources) (edge-to edge)
                     (gethash edge (marks-styles marks))
                     (if (= 1 step)
                         (list color 0.9 3.5)
                         (list color (max 0.35 (- 0.9 (* 0.12 step))) 1.5))))
             (tie-new (from to step color)
               (tie (make-edge :from from :to to :kind :semantic) step color)))
      (put center 0 *center-color*)
      (multiple-value-bind (steps ties) (local-steps graph center)
        (loop for node being the hash-keys of steps using (hash-value step)
              for definition = (node-definition node)
              for test = (and definition (test-definition-p definition))
              unless (eq node center)
                do (put node step (if test *test-color* (step-color step)))
                   (cond (test (incf tests))
                         ((null definition))
                         (t (if (= 1 step) (incf direct) (incf indirect))
                            (when (and reach (eql 0 (gethash node reach)))
                              (incf warned)
                              (setf (gethash node (marks-warnings marks)) t)))))
        (dolist (edge ties)
          (tie edge (gethash (edge-from edge) steps) (step-color (gethash (edge-from edge) steps))))
        (let* ((hits (outside-steps project steps impact)) (nodes (make-hash-table :test 'eq))
               (real (test-table project impact))
               (last (loop for step being the hash-keys of rings maximize step)))
          (flet ((test-system-p (hit) (member (hit-names hit) (impact-tests impact))))
            (dolist (hit hits)
              (when (and (test-system-p hit) (gethash (user-definition (hit-user hit)) real))
                (let ((node (test-node hit)) (step (min (hit-steps hit) (1+ last))))
                  (incf tests)
                  (setf (gethash hit nodes) node)
                  (put node step *test-color*)
                  (tie-new node (source-node hit nodes) step *test-color*))))
            (setf groups (group-hits (remove-if #'test-system-p hits)))
            (let ((edge-ring (1+ (loop for step being the hash-keys of rings maximize step))))
              (loop for (names . hits) in groups
                    for cube = (outside-cube (used-name names) (length hits) hits center)
                    do (dolist (hit hits) (setf (gethash hit nodes) cube))
                       (put cube edge-ring *outside-color*))
              (loop for (nil . hits) in groups
                    do (let ((tied '()))
                         (dolist (hit hits)
                           (let ((cube (gethash hit nodes)) (source (source-node hit nodes)))
                             (unless (or (eq cube source) (member source tied))
                               (push source tied)
                               ;; What it uses directly gets the thick line.
                               (tie-new cube source (hit-steps hit) *outside-color*))))))))))
      (setf order (loop for step from 1 to (loop for step being the hash-keys of rings
                                                 maximize step)
                        append (remove-if #'cube-p (reverse (gethash step rings))))
            (marks-order marks) (cons center order)
            (marks-edges marks) edges
            (marks-title marks) (impact-title impact direct indirect (length groups) tests)
            (marks-legend marks)
            (remove nil
                    (list (list *affected-color* "direct") (list (step-color 3) "indirect")
                          (list *test-color* "tests")
                          (cond (reach (list *warning-color*
                                             (format nil "~D never tested" warned)))
                                ((plusp (+ direct indirect))
                                 (list *dim-text* "r finds what is never tested")))))
            (marks-describe marks)
            (lambda (node)
              (let ((said (describe-steps (gethash node step-of) center)))
                (if (gethash node (marks-warnings marks))
                    (format nil "~A, and no test reaches it" said)
                    (and (not (cube-p node)) said)))))
      (show-view visit "a"
                 (cons (list center 0.0 0.0)
                       (ring-places (loop for step from 1 to (length order)
                                          for ring = (gethash step rings)
                                          while ring collect (reverse ring))
                                    (lambda (node) (gethash node sources))))
                 edges
                 :again (lambda (visit) (draw-impact visit impact)))
      (setf (visit-marks visit) marks
            (circle-about (visit-circle visit)) impact
            (visit-selected visit)
            (or (and selected (find-same-node selected (circle-graph (visit-circle visit))))
                center)))))

(defun show-hits (app visit hits center)
  "Mark in VISIT, another project than the one CENTER is in, what HITS found."
  (let ((steps (make-hash-table :test 'equal))
        (marks (make-marks :key "a" :title (format nil "What ~A could affect here"
                                                   (node-label center))
                           :legend (list (list *affected-color* "direct")
                                         (list (step-color 3) "indirect")))))
    (flet ((key (definition)
             (append (definition-key definition)
                     (list (namestring (definition-file definition))))))
      (dolist (hit hits)
        (setf (gethash (key (user-definition (hit-user hit))) steps) (hit-steps hit)))
      (let ((found (loop for node across (graph-nodes (visit-graph visit))
                         for step = (and (definition-node-p node)
                                         (gethash (key (node-definition node)) steps))
                         when step collect (cons step node))))
        (loop for (step . node) in (stable-sort found #'< :key #'car)
              do (mark-nodes marks (list node) (step-color step)))
        (setf (marks-describe marks)
              (lambda (node)
                (describe-steps (cdr (assoc node (mapcar (lambda (pair)
                                                           (cons (cdr pair) (car pair)))
                                                         found)))
                                center))
              (marks-again marks) (lambda (visit) (show-hits app visit hits center)
                                    (visit-marks visit)))))
    (show-marks app visit marks)
    (say app "~D definition~:P in ~A could be affected. C-n goes through them, a hides this"
         (length (marks-order marks)) (project-name (visit-project visit)))))

;;; The command

(defun find-impact-outside (app visit impact)
  "Read the projects that may use the one in VISIT, and draw IMPACT again with them."
  (let* ((project (visit-project visit)) (index (app-use-index app))
         (listed (projects-to-search app)))
    (flet ((shown-p ()
             (and (visit-circle visit) (eq impact (circle-about (visit-circle visit))))))
      (bt:make-thread
       (lambda ()
         (let* ((tests (ignore-errors (tested-with project)))
                (others (set-difference (ignore-errors (projects-using project listed)) tests
                                        :test #'string=))
                (all (append tests others))
                (found '()) (found-tests '()) (unread '()))
           (loop for designator in all
                 for left downfrom (length all)
                 while (shown-p)
                 do (let ((left left))
                      (run-in-viewer app (lambda ()
                                           (when (shown-p)
                                             (setf (impact-reading impact) left)
                                             (say app "Looking for uses in ~D other ~
                                                       project~:P..." left)))))
                    (handler-case
                        (let ((names (read-users index project designator)))
                          (if (member designator tests :test #'string=)
                              (push names found-tests)
                              (push names found)))
                      (error () (push designator unread))))
           (run-in-viewer
            app
            (lambda ()
              (when (shown-p)
                (setf (impact-others impact) (nreverse found)
                      (impact-tests impact) (nreverse found-tests)
                      (impact-unread impact) (nreverse unread)
                      (impact-reading impact) 0
                      (impact-done impact) t)
                (draw-impact visit impact)
                (say app "~A" (impact-hint visit)))))))
       :name "cloud-view impact"))))

(defun impact-hint (visit)
  (format nil "~:[C-n steps through what could be affected, closest first~;~
               Nothing found that uses it~]. A call by a name made at run time doesn't show"
          (null (rest (marks-order (visit-marks visit))))))

(setf *command-group* "Moving within a project")

(defcommand show-impact ("a") (app)
  "Show what could be affected by changing the selection, here and in other projects"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (chosen (and (selected app) (definition-of (selected app))))
         ;; Other views have nodes of their own for some definitions.
         (node (or (find chosen (graph-nodes (visit-graph visit)))
                   (find-same-node chosen (visit-graph visit))
                   chosen))
         (shown (and (view-shown-p visit "a") (circle-about (visit-circle visit)))))
    (cond ((and shown (or (null node) (eq node (impact-center shown)))) (show-whole app))
          ((and (null shown) (marks-shown-p visit "a")) (setf (visit-marks visit) nil))
          ((or (null node) (null (node-definition node)))
           (error "Select the definition that you want to change first"))
          ((not (find node (graph-nodes (visit-graph visit))))
           (error "~A is in the tests, not in this project" (node-label node)))
          (t
           (let ((impact (make-impact :center node :reading 1)))
             (draw-impact visit impact)
             (setf (visit-selected visit) node)
             (reset-view app)
             (say app "~A" (impact-hint visit))
             (find-impact-outside app visit impact))))))
