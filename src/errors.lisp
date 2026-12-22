(in-package :ast-graph)

;;; Where conditions are signaled and which handlers could catch them.
;;;
;;; This follows the code from the source alone: what a definition signals goes to those
;;; that use it, unless the use is inside a HANDLER-CASE for it. So it is what could
;;; happen, and what comes from other projects or by way of data is not known.

(defparameter *uncaught-color* '(1.0 0.42 0.25))
(defparameter *caught-color* '(0.40 0.85 1.0))
(defparameter *handler-color* '(0.40 1.0 0.45))
(defparameter *condition-color* '(1.0 0.84 0.40))

(defstruct site
  "A form that signals."
  definition
  type      ; from CONDITION-TYPE
  types     ; all types that the condition is of, as far as that is known
  (handlers '()))

(defstruct handler
  "A HANDLER-CASE, HANDLER-BIND or IGNORE-ERRORS form."
  definition
  types
  stops     ; true if what it catches goes no further
  mask      ; the sites that it would catch if they reached it, as bits
  (caught 0)) ; those that do

(defstruct errors
  (sites (make-array 0 :adjustable t :fill-pointer 0))
  (handlers '()))

;;; Types of conditions: a DEFINITION, a symbol of the standard, or (PACKAGE . NAME)

(defun condition-type (resolver ref package)
  (let ((target (resolve resolver ref package)))
    (if (definition-p target)
        target
        (let ((home (symbol-place resolver ref package)) (name (ref-name ref)))
          (cond (home (cons (if (stringp home) home (pkg-name home)) name))
                ((standard-symbol-p name) (find-symbol name :common-lisp))
                (t (cons "" name)))))))

(defun type-label (type)
  (cond ((definition-p type) (definition-label type))
        ((null type) "not known here")
        ((symbolp type) (string-downcase type))
        (t (string-downcase (cdr type)))))

(defun types-above (resolver type)
  "TYPE and those it inherits from, as far as that is known."
  (let ((found '()))
    (labels ((add (type)
               (unless (member type found :test #'equal)
                 (push type found)
                 (cond ((definition-p type)
                        (let ((refs (superclass-refs type)))
                          (add 'condition)
                          (when (listp refs)
                            (dolist (ref refs)
                              (add (condition-type resolver ref (definition-package type)))))))
                       ((and type (symbolp type) (find-class type nil))
                        ;; Classes of the standard are the same everywhere.
                        (dolist (symbol '(condition serious-condition error warning simple-condition
                                          arithmetic-error cell-error control-error file-error
                                          package-error parse-error print-not-readable
                                          program-error stream-error type-error style-warning
                                          storage-condition))
                          (when (subtypep type symbol) (pushnew symbol found))))))))
      (add type))
    (nreverse found)))

;;; Reading a definition

(defun standard-head (cst resolver package)
  "The name of the operator of CST if it is one of the standard."
  (let ((name (head-name cst)))
    (and name
         (standard-symbol-p name)
         (null (resolve resolver (first (cst-form cst)) package))
         (null (symbol-place resolver (first (cst-form cst)) package))
         name)))

(defun quoted-ref (form)
  (and (consp form) (eq 'quote (first form)) (consp (cdr form)) (ref-p (second form))
       (second form)))

(defun signaled-type (form operator resolver package)
  "The type of the condition that the argument FORM of OPERATOR stands for, or NIL."
  (cond ((quoted-ref form) (condition-type resolver (quoted-ref form) package))
        ((or (stringp form) (operator-p form "FORMATTER"))
         (cond ((string= operator "WARN") 'simple-warning)
               ((string= operator "SIGNAL") 'simple-condition)
               (t 'simple-error)))
        ((and (operator-p form "MAKE-CONDITION") (consp (cdr form)) (quoted-ref (second form)))
         (condition-type resolver (quoted-ref (second form)) package))))

(defun handled-types (form resolver package)
  "The types in a type specifier like (OR A B)."
  (cond ((ref-p form)
         (let ((type (condition-type resolver form package)))
           (list (if (eq type t) 'condition type))))
        ((eq form t) (list 'condition))
        ((and (operator-p form "OR") (listp (cdr (last form))))
         (loop for part in (rest form) append (handled-types part resolver package)))))

(defun calls-back-p (cst)
  "True if CST calls a function that it has been given, or is a macro's place for code."
  (or (member (head-name cst) '("FUNCALL" "APPLY" "MULTIPLE-VALUE-CALL") :test #'equal)
      (and (consp (cst-form cst))
           (member (first (cst-form cst))
                   '(eclector.reader:unquote eclector.reader:unquote-splicing)))
      (some #'calls-back-p (cst-children cst))))

(defun read-flow (definition resolver errors around)
  "What happens in DEFINITION, as a list of (WHAT . HANDLERS): a number for a site, or
another definition that is used, and the HANDLERs around it, innermost first. AROUND is a
table from definitions to the HANDLERs that they put around the code they are given."
  (let ((flow '()) (package (definition-package definition))
        (outside-p (local-names (definition-cst definition))))
    (labels ((site (type operator stack)
               (let* ((sites (errors-sites errors))
                      (types (append (and type (types-above resolver type))
                                     ;; ERROR is for errors, whatever the type is.
                                     (cond ((string= operator "WARN") '(warning condition))
                                           ((string= operator "SIGNAL") '(condition))
                                           (t '(error serious-condition condition))))))
                 (push (cons (length sites) stack) flow)
                 (vector-push-extend (make-site :definition definition :type type :types types)
                                     sites)))
             (handler (types stops)
               (let ((handler (make-handler :definition definition :types types :stops stops)))
                 (push handler (errors-handlers errors))
                 handler))
             (around (handler region)
               (when (some #'calls-back-p region) (push handler (gethash definition around))))
             (walk-all (csts stack) (dolist (cst csts) (walk cst stack)))
             (walk (cst stack)
               (let ((form (cst-form cst)) (children (cst-children cst)))
                 (cond
                   ((ref-p form)
                    (let ((target (resolve resolver form package)))
                      (when (and (definition-p target) (not (eq target definition))
                                 (funcall outside-p (ref-name form)))
                        (push (cons target stack) flow))))
                   ((or (atom form) (null children)))
                   ((standard-head cst resolver package)
                    (walk-standard (head-name cst) form children stack))
                   (t
                    (let* ((head (first form))
                           (target (and (ref-p head) (resolve resolver head package)))
                           (handlers (and (definition-p target) (gethash target around)))
                           (macro (and handlers (eq :macro (definition-kind target)))))
                      (if handlers
                          (dolist (child children)
                            (walk child
                                  (if (or macro
                                          (operator-p (cst-form child) "LAMBDA")
                                          (and (consp (cst-form child))
                                               (eq 'function (first (cst-form child)))))
                                      (append handlers stack)
                                      stack)))
                          (walk-all children stack)))))))
             (walk-standard (head form children stack)
               (flet ((is (&rest names) (member head names :test #'string=)))
                 (cond
                   ((is "ERROR" "SIGNAL" "WARN" "CERROR")
                    (let ((argument (nth (if (is "CERROR") 2 1) form)))
                      (site (signaled-type argument head resolver package) head stack))
                    (walk-all (rest children) stack))
                   ((is "ASSERT")
                    (site (if (fourth form)
                              (signaled-type (fourth form) head resolver package)
                              'simple-error)
                          head stack)
                    (walk-all (rest children) stack))
                   ((is "CHECK-TYPE")
                    (site 'type-error head stack)
                    (walk-all (rest children) stack))
                   ((is "IGNORE-ERRORS")
                    (let ((handler (handler '(error) t)))
                      (around handler (rest children))
                      (walk-all (rest children) (cons handler stack))))
                   ((is "HANDLER-CASE")
                    (let ((types (loop for clause in (cddr children)
                                       for type = (and (consp (cst-form clause))
                                                       (first (cst-form clause)))
                                       unless (eq type :no-error)
                                         append (handled-types type resolver package))))
                      (when (second children)
                        (let ((handler (handler types t)))
                          (around handler (list (second children)))
                          (walk (second children) (cons handler stack))))
                      ;; A clause runs when the form has been left.
                      (dolist (clause (cddr children))
                        (walk-all (rest (cst-children clause)) stack))))
                   ((is "HANDLER-BIND")
                    (let* ((bindings (and (second children) (cst-children (second children))))
                           (types (loop for binding in bindings
                                        when (consp (cst-form binding))
                                          append (handled-types (first (cst-form binding))
                                                                resolver package)))
                           (handler (handler types nil)))
                      (dolist (binding bindings) (walk-all (rest (cst-children binding)) stack))
                      (around handler (cddr children))
                      (walk-all (cddr children) (cons handler stack))))
                   (t (walk-all (rest children) stack))))))
      (unless (member (head-name (definition-cst definition))
                      '("DEFINE-CONDITION" "DEFCLASS" "DEFSTRUCT" "DEFTYPE") :test #'equal)
        (walk-all (rest (cst-children (definition-cst definition))) '())))
    (nreverse flow)))

(defun find-errors (project)
  "The ERRORS in PROJECT, with what each handler could catch."
  (let* ((definitions (project-definitions project))
         (resolver (make-project-resolver (project-packages project) definitions
                                          (project-live-p project)))
         (errors nil) (around (make-hash-table :test 'eq))
         (flows (make-hash-table :test 'eq)) (users (make-hash-table :test 'eq))
         (out (make-hash-table :test 'eq))) ; definition -> the sites that leave it, as bits
    ;; What puts handlers around other code must be known before that code is read. Such a
    ;; macro can use another one, so once more is not always enough, but nearly always.
    (loop repeat 2
          do (setf errors (make-errors))
             (let ((new (make-hash-table :test 'eq)))
               (dolist (definition definitions)
                 (setf (gethash definition flows)
                       (let ((known (gethash definition around)))
                         (remhash definition around)
                         (prog1 (read-flow definition resolver errors around)
                           (when (gethash definition around)
                             (setf (gethash definition new) (gethash definition around)))
                           (when known (setf (gethash definition around) known))))))
               (setf around new)))
    (let ((sites (errors-sites errors)) (work '()) (waiting (make-hash-table :test 'eq))
          (caught (make-hash-table :test 'eq)))
      ;; A generic function does what its methods do.
      (maphash (lambda (method owner)
                 (when (definition-p owner)
                   (push (list method) (gethash owner flows))))
               (group-methods definitions))
      (flet ((note-mask (handler)
               (unless (handler-mask handler)
                 (setf (handler-mask handler)
                       (loop with mask = 0
                             for site across sites
                             for bit from 0
                             when (intersection (handler-types handler) (site-types site)
                                                :test #'equal)
                               do (setf mask (logior mask (ash 1 bit)))
                             finally (return mask))))))
        (loop for flow being the hash-values of flows
              do (loop for (nil . stack) in flow do (mapc #'note-mask stack))))
      (loop for definition being the hash-keys of flows using (hash-value flow)
            do (dolist (item flow)
                 (when (definition-p (car item)) (pushnew definition (gethash (car item) users)))))
      (flet ((later (definition)
               (unless (gethash definition waiting)
                 (setf (gethash definition waiting) t)
                 (push definition work))))
        (mapc #'later definitions)
        (loop while work
              do (let* ((definition (pop work)) (leaving 0))
                   (remhash definition waiting)
                   (loop for (what . stack) in (gethash definition flows)
                         for bits = (if (integerp what) (ash 1 what) (gethash what out 0))
                         do (dolist (handler stack)
                              (when (zerop bits) (return))
                              (let ((mine (logand bits (handler-mask handler))))
                                (setf (gethash handler caught)
                                      (logior mine (gethash handler caught 0)))
                                (when (handler-stops handler)
                                  (setf bits (logandc2 bits mine)))))
                            (setf leaving (logior leaving bits)))
                   (unless (= leaving (gethash definition out 0))
                     (setf (gethash definition out) leaving)
                     (mapc #'later (gethash definition users))))))
      (loop for handler being the hash-keys of caught using (hash-value bits)
            do (setf (handler-caught handler) bits)
               (pushnew handler (errors-handlers errors))
               (loop for bit below (integer-length bits)
                     when (logbitp bit bits)
                       do (push handler (site-handlers (aref sites bit))))))
    (setf (errors-handlers errors) (nreverse (errors-handlers errors)))
    errors))

;;; Drawing it

(defun column-places (columns)
  "Places for the nodes in COLUMNS, from left to right, as a list of lists like (NODE X Y).
A long column takes several."
  (let* ((longest (reduce #'max columns :key #'length))
         (rows (max 12 (min longest (max 34 (ceiling (sqrt (* 6 (reduce #'+ columns :key #'length))))))))
         (gap 1.0) (aside (* 0.42 rows)) (x 0.0) (places '()))
    (dolist (column columns (nreverse places))
      (when column
        (loop while column
              do (let* ((part (subseq column 0 (min rows (length column))))
                        ;; A short column spreads out, so that the lines are easier to follow.
                        (step (* gap (min 4.0 (/ rows (length part))))))
                   (setf column (nthcdr rows column))
                   (loop for node in part
                         for y downfrom (* step 0.5 (1- (length part))) by step
                         do (push (list node x y) places))
                   (when column (incf x (* 0.7 aside)))))
        (incf x aside)))))

(defun list-names (names)
  (clip (format nil "~{~A~^, ~}" (remove-duplicates names :test #'string= :from-end t)) 90))

(defun draw-errors (visit errors)
  "Show ERRORS in VISIT: what signals on the left, the conditions, and the handlers."
  (leave-circle visit)
  (contract-all (visit-graph visit))
  (let* ((sites (coerce (errors-sites errors) 'list)) (handlers (errors-handlers errors))
         (selected (visit-selected visit)) (marks (make-marks :key "e" :directed t))
         (own (make-hash-table :test 'equal)) (types (make-hash-table :test 'equal))
         (signalers (make-hash-table :test 'eq)) (catchers (make-hash-table :test 'eq))
         (type-order '()) (signaler-order '()) (catcher-order '())
         (edges (make-hash-table :test 'equal))
         (about (make-hash-table :test 'eq)))    ; node -> what to say about it
    (when (and (null sites) (null handlers))
      (error "~A signals no conditions and handles none"
             (project-name (visit-project visit))))
    (loop for node across (graph-nodes (visit-graph visit))
          when (node-definition node)
            do (setf (gethash (definition-key (node-definition node)) own) node))
    (labels ((node-of (definition) (gethash (definition-key definition) own))
             (copy (node)
               ;; One that is on both sides, or a condition that is also a handler.
               (let ((new (copy-node node))) (setf (node-degree new) 0) new))
             (type-node (type)
               (or (gethash type types)
                   (let ((node (or (and (definition-p type) (node-of type))
                                   (make-node :label (type-label type) :kind :class
                                              :color *condition-color*))))
                     (push node type-order)
                     (setf (gethash type types) node))))
             (tie (from to color)
               (let ((key (cons from to)))
                 (unless (gethash key edges)
                   (let ((edge (make-edge :from from :to to :kind :semantic)))
                     (setf (gethash edge (marks-styles marks)) (list color 0.6 1.5)
                           (gethash key edges) edge)))))
             (uncaught-p (site) (null (site-handlers site))))
      ;; The conditions first, those signaled most on top.
      (let ((counts (make-hash-table :test 'equal)))
        (dolist (site sites) (incf (gethash (site-type site) counts 0)))
        (dolist (type (sort (loop for type being the hash-keys of counts collect type)
                            (lambda (a b)
                              (let ((m (gethash a counts)) (n (gethash b counts)))
                                (if (= m n) (string< (type-label a) (type-label b)) (> m n))))))
          (type-node type)))
      (setf type-order (nreverse type-order))
      (dolist (type-node type-order)
        (dolist (site sites)
          (when (eq type-node (gethash (site-type site) types))
            (let* ((definition (site-definition site)) (node (node-of definition)))
              (when node
                (unless (gethash definition signalers)
                  (setf (gethash definition signalers) node)
                  (push node signaler-order))
                (tie node type-node (if (uncaught-p site) *uncaught-color* *caught-color*)))))))
      (dolist (handler handlers)
        (let* ((definition (handler-definition handler)) (node (node-of definition)))
          (when (and node (null (gethash definition catchers)))
            (let ((node (if (gethash definition signalers) (copy node) node)))
              (setf (gethash definition catchers) node)
              (push node catcher-order)))))
      (dolist (site sites)
        (dolist (handler (site-handlers site))
          (let ((node (gethash (handler-definition handler) catchers)))
            (when node (tie (type-node (site-type site)) node *handler-color*)))))
      ;; Handlers next to the conditions they get, and those that get none at the end.
      (flet ((height (node)
               (let ((places (loop for edge being the hash-values of edges
                                   when (eq node (edge-to edge))
                                     collect (position (edge-from edge) type-order))))
                 (if places (/ (reduce #'+ places) (length places)) (length type-order)))))
        (setf signaler-order (nreverse signaler-order)
              catcher-order (mapcar #'cdr
                                    (stable-sort (mapcar (lambda (node) (cons (height node) node))
                                                         (reverse catcher-order))
                                                 #'< :key #'car))))
      ;; What to say about each.
      (flet ((labels-of (definitions) (list-names (mapcar #'definition-label definitions))))
        (loop for definition being the hash-keys of signalers using (hash-value node)
              for mine = (remove definition sites :key #'site-definition :test-not #'eq)
              for open = (remove-if-not #'uncaught-p mine)
              for catching = (mapcar #'handler-definition (mapcan (lambda (site)
                                                                    (copy-list (site-handlers site)))
                                                                  mine))
              do (setf (gethash node about)
                       (format nil "signals ~A~@[; could be caught in ~A~]~@[; nothing here ~
                                    catches ~A~]"
                               (list-names (mapcar (lambda (site) (type-label (site-type site)))
                                                   mine))
                               (and catching (labels-of catching))
                               (and open (list-names (mapcar (lambda (site)
                                                               (type-label (site-type site)))
                                                             open)))))
                 (mark-nodes marks (list node) (if open *uncaught-color* *caught-color*) nil))
        (loop for type being the hash-keys of types using (hash-value node)
              for mine = (remove type sites :key #'site-type :test-not #'equal)
              do (setf (gethash node about)
                       (format nil "signaled in ~D place~:P, ~D of which nothing here catches"
                               (length mine) (count-if #'uncaught-p mine)))
                 (mark-nodes marks (list node) *condition-color* nil))
        (loop for definition being the hash-keys of catchers using (hash-value node)
              for mine = (remove definition handlers :key #'handler-definition :test-not #'eq)
              for bits = (reduce #'logior mine :key #'handler-caught)
              for caught = (loop for site in sites
                                 for bit from 0
                                 when (logbitp bit bits) collect site)
              do (setf (gethash node about)
                       (format nil "handles ~A; ~:[nothing signaled here gets there~;~:*could ~
                                    catch what ~A signals~]"
                               (list-names (mapcar #'type-label (mapcan (lambda (handler)
                                                                          (copy-list (handler-types handler)))
                                                                        mine)))
                               (and caught (labels-of (mapcar #'site-definition caught)))))
                 (mark-nodes marks (list node) *handler-color* nil (if caught nil :dim))))
      (dolist (node type-order) (setf (gethash node (marks-sizes marks)) 1.3))
      (let* ((edges (loop for edge being the hash-values of edges collect edge))
             (open (remove-if-not #'uncaught-p sites)))
        (flet ((open-node-p (node)
                 (find-if (lambda (site) (eq node (node-of (site-definition site)))) open)))
          (setf (marks-order marks)
                (append (remove-if-not #'open-node-p signaler-order)
                        (remove-if #'open-node-p signaler-order) type-order catcher-order)))
        (setf (marks-edges marks) edges
              (marks-title marks)
              (format nil "~D place~:P signal~:[~;s~] a condition, ~D of which nothing here ~
                           could catch. ~D definition~:P with handlers"
                      (length sites) (= 1 (length sites)) (length open) (length catcher-order))
              (marks-legend marks)
              (list (list *uncaught-color* "signals, not caught here")
                    (list *caught-color* "signals, could be caught")
                    (list *condition-color* "condition")
                    (list *handler-color* "handles"))
              (marks-describe marks) (lambda (node) (values (gethash node about))))
        (show-view visit "e" (column-places (list signaler-order type-order catcher-order)) edges
                   :again (lambda (visit) (draw-errors visit (find-errors (visit-project visit)))))
        (setf (visit-marks visit) marks)
        (when (and selected (gethash selected about)) (setf (visit-selected visit) selected))))))

(setf *command-group* "Moving within a project")

(defcommand show-errors ("e") (app)
  "Show where conditions are signaled and what could catch them, or everything"
  (let ((visit (or (current-visit app) (error "Open a project first"))))
    (cond ((view-shown-p visit "e") (show-whole app))
          (t
           (flet ((find-them () (find-errors (visit-project visit)))
                  (show (errors)
                    (when (eq visit (current-visit app))
                      (draw-errors visit errors)
                      (reset-view app)
                      (say app "Select anything to see what goes there. Conditions from other ~
                                projects and from the Lisp itself are not known"))))
             (if (> (length (project-definitions (visit-project visit))) *large-graph*)
                 (load-in-background app "the conditions" #'find-them #'show)
                 (show (find-them))))))))
