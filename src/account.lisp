(in-package :ast-graph)

;;; Before code of a project runs: a warning while that would be with the user's own
;;; permissions, and the commands that set up an account of its own for it. The viewer only
;;; shows these commands. Whether to run them is the user's to decide, in a terminal.

(defparameter *usual-account* "cloudview" "The name to suggest for the other account.")

(defvar *driven* nil
  "True while another program drives the viewer, see control.lisp, or :VOICE for a spoken command.")

;;; What the user has said about it. This must not be in CAST.sexp: that file can come with
;;; the project, which could then say of itself that it is trusted.

(defun permissions-file ()
  (merge-pathnames "permissions.sexp" (saved-profile-directory)))

(defun read-permissions ()
  "A property list: :TRUSTED has directories of projects, and :ACCOUNT a list of the name
last used. If the file can't be read it is as if the user had said nothing."
  (let ((settings (ignore-errors (read-result (permissions-file)))))
    (flet ((strings (key)
             (let ((value (ignore-errors (getf settings key))))
               (and (listp value) (ignore-errors (every #'stringp value)) value))))
      (list :trusted (strings :trusted) :account (strings :account)))))

(defun write-permissions (&key (trusted nil trusted-p) account)
  (let ((settings (read-permissions)))
    (write-data-file (permissions-file)
                     (list :trusted (if trusted-p trusted (getf settings :trusted))
                           :account (if account (list account) (getf settings :account))))))

(defun trust-key (project)
  (uiop:native-namestring (truename (project-directory project))))

(defun trusted-p (project)
  "True if the user has said that PROJECT may run under their own account without asking."
  (and (member (trust-key project) (getf (read-permissions) :trusted) :test #'string=) t))

(defun set-trusted (project trusted)
  (unless (eq trusted (trusted-p project))
    (let ((others (remove (trust-key project) (getf (read-permissions) :trusted)
                          :test #'string=)))
      (write-permissions :trusted (if trusted (cons (trust-key project) others) others)))))

(defun known-account ()
  "The account to suggest."
  (or (first (getf (read-permissions) :account)) *usual-account*))

(defun account-exists-p (name)
  (and (ignore-errors (sb-posix:getpwnam name)) t))

;;; A popup with a menu under it

(defparameter *alarm-color* '(1.0 0.70 0.10))
(defparameter *notice-color* '(0.40 0.82 1.0))

(defun show-notice (app title header lines color)
  (setf (app-popup app)
        (make-popup :title title :color color :x 60 :y 60 :header header :lines lines)))

(defun choose (app prompt choices &optional (index 0))
  "Have the user choose one of CHOICES, a list of (LABEL . FUNCTION). The popup that is
open goes away with the menu, unless the function opens another one."
  (let ((popup (app-popup app)))
    (flet ((close-popup ()
             (when (and popup (eq popup (app-popup app))) (setf (app-popup app) nil))))
      (read-from-minibuffer
       app prompt
       (lambda (text)
         (close-popup)
         (funcall (or (cdr (assoc text choices :test #'string=))
                      (error "That is not one of the choices, so nothing was run"))))
       :candidates (lambda (text)
                     (remove-if-not (lambda (label) (search text label :test #'char-equal))
                                    (mapcar #'car choices)))
       :cancel #'close-popup)
      (setf (minibuffer-index (app-minibuffer app)) index))))

;;; The warning

(defun paragraphs (&rest texts)
  "The lines of TEXTS for a popup, with an empty one between them."
  (loop for (text . more) on texts
        append (wrap-words text *popup-columns*)
        when more collect ""))

(defun describe-running (what name)
  (ecase what
    (:profile (format nil "Profiling ~A compiles and runs its code, and that of what it ~
                           depends on." name))
    (:test (format nil "Testing ~A compiles and runs its code, and that of what it depends on."
                   name))
    (:coverage (format nil "Showing what is reached in ~A compiles and runs its code, and that ~
                            of what it depends on." name))
    (:check (format nil "Checking ~A evaluates its .asd file, and those of what it depends on. ~
                         They can contain any code." name))))

(defun ask-permission (app visit what function)
  "Warn that a new Lisp has the user's permissions, and call FUNCTION if that is all right."
  (let* ((project (visit-project visit)) (name (project-name project))
         (account (known-account)))
    (show-notice
     app "THIS CODE WOULD RUN WITH YOUR PERMISSIONS" '()
     (paragraphs
      (format nil "~@[~A ~]~A" (case *driven*
                                 ((nil) nil)
                                 (:voice "This was asked for by voice.")
                                 (t "Another program asks for this, not you."))
              (describe-running what name))
      (format nil "No other user account is set for ~A. So this code could do whatever you can: ~
                   read, change and delete your files, with your keys and other projects among ~
                   them, and send them somewhere." name)
      (format nil "An account of its own keeps it away from your files. Setting one up takes ~
                   some commands that need your password once, and the viewer shows them to you."))
     *alarm-color*)
    (choose app (format nil "Run the code of ~A? " name)
            (remove
             nil
             (list (if (account-exists-p account)
                       (cons (format nil "Run it as the account ~A" account)
                             (lambda () (try-account app visit account function)))
                       (cons "Set up another account for it (shows the commands)"
                             (lambda () (ask-for-account app visit function))))
                   (cons "Run it as me, this once" function)
                   (unless *driven*
                     (cons (format nil "Run it as me from now on: I trust ~A and what it uses" name)
                           (lambda () (set-trusted project t) (funcall function))))
                   (cons "Don't run it" (lambda () (say app "Nothing was run"))))))))

(defun ask-permission-there (app visit place user function)
  "The same for a Lisp that is running already. USER is the account that the project should
have in a new one, or NIL."
  (let* ((project (visit-project visit)) (name (project-name project)))
    (show-notice
     app "THIS CODE WOULD RUN IN A LISP THAT IS RUNNING ALREADY" '()
     (paragraphs
      (format nil "Profiling ~A in ~A loads its code again there, and runs it." name
              (describe-place place))
      (format nil "That Lisp has the permissions of whoever started it, which is most likely ~
                   you. ~:[Setting another account for ~A would change nothing there~;The ~
                   account ~:*~A, which is set for ~A, is not used there~]."
              user name)
      "For code that you don't trust, use a new Lisp instead.")
     *alarm-color*)
    (choose app (format nil "Run the code of ~A there? " name)
            (append (list (cons "Don't run it" (lambda () (say app "Nothing was run")))
                          (cons "Run it there, this once" function))
                    (unless user
                      (list (cons (format nil "Run it as me from now on: I trust ~A and what it ~
                                               uses" name)
                                  (lambda () (set-trusted project t) (funcall function)))))))))

(defun call-with-permission (app visit place what function)
  "Call FUNCTION, which runs code of the project of VISIT at PLACE. If that would be with the
user's own permissions, ask before. WHAT is :PROFILE, :TEST, :COVERAGE or :CHECK. That the user trusts
the project counts only for what they start themselves, not while another program drives, or
for what the microphone heard."
  (let* ((project (visit-project visit)) (user (profile-user project)))
    (cond ((and user (eq place :new)) (funcall function))
          ((and (null user) (trusted-p project) (not *driven*)) (funcall function))
          ((eq place :new) (ask-permission app visit what function))
          (t (ask-permission-there app visit place user function)))))

;;; What another account needs to read

(defun reachable-p (path)
  "Whether any account can read PATH, as far as the permissions of it and all above it say."
  (let ((mode (sb-posix:stat-mode (sb-posix:stat (string-right-trim "/" path)))))
    (and (logtest #o004 mode)
         (or (not (uiop:string-suffix-p path "/")) (logtest #o001 mode))
         (loop for parent in (parents path)
               always (logtest #o001 (sb-posix:stat-mode (sb-posix:stat parent)))))))

(defun parents (path)
  "The directories above PATH, the outermost first. All are strings that end with a slash."
  (loop for slash = (position #\/ path) then (position #\/ path :start (1+ slash))
        while (and slash (< (1+ slash) (length path)))
        collect (subseq path 0 (1+ slash))))

(defun real-path (path)
  (uiop:native-namestring (truename path)))

(defun home-path ()
  (real-path (user-homedir-pathname)))

(defun quicklisp-setup ()
  (and (find-package :ql)
       (probe-file (merge-pathnames "setup.lisp"
                                    (symbol-value (find-symbol "*QUICKLISP-HOME*" :ql))))))

(defun needed-files (project)
  "What a run of PROJECT is known to read, apart from SBCL itself: the .asd files first."
  (let* ((designator (project-designator project))
         (system (and (not (path-designator-p designator)) (find-system designator)))
         (setup (quicklisp-setup)))
    (remove-duplicates
     (append (and setup (list (real-path setup)))
             (and system
                  (loop for directory in (system-directories system)
                        append (mapcar #'real-path
                                       (directory (merge-pathnames
                                                   "*.asd" (uiop:parse-native-namestring
                                                            directory))))))
             (mapcar #'real-path (remove-if-not #'probe-file (project-files project))))
     :test #'string= :from-end t)))

(defun lisp-files ()
  "The program of the running SBCL and what belongs to it."
  (remove-duplicates
   (mapcar #'real-path
           (remove nil (list sb-ext:*runtime-pathname* sb-ext:*core-pathname*
                             (sb-int:sbcl-homedir-pathname))))
   :test #'string=))

(defun needed-places (project)
  "What to open for another account: a list of (PATH . ALL-P), where PATH is a directory or
file. ALL-P is true if files in it are closed to others, so that each needs opening."
  (let* ((home (home-path)) (files (needed-files project)) (setup (quicklisp-setup))
         (places '()))
    (labels ((under-p (path place) (uiop:string-prefix-p place path))
             (add (place)
               (unless (some (lambda (other) (under-p place other)) places)
                 (when (under-p home place)
                   (error "~A has your home directory in it. Move the project to a directory ~
                           of its own first" place))
                 (setf places (cons place (remove-if (lambda (other) (under-p other place))
                                                     places))))))
      (when setup (add (real-path (uiop:pathname-directory-pathname setup))))
      (add (trust-key project))
      (dolist (file files)
        (unless (some (lambda (place) (under-p file place)) places)
          (add (subseq file 0 (1+ (position #\/ file :from-end t))))))
      (append
       (loop for place in (lisp-files)
             unless (and (not (under-p place home)) (reachable-p place))
               collect (cons place nil))
       (loop for place in (reverse places)
             for inside = (remove-if-not (lambda (file) (under-p file place)) files)
             for closed = (notevery (lambda (file) (reachable-below-p file place)) inside)
             unless (and (not closed) (not (under-p place home)) (reachable-p place))
               collect (cons place closed))))))

(defun reachable-below-p (file place)
  "Whether the permissions of FILE and of the directories between PLACE and it let others in."
  (and (logtest #o004 (sb-posix:stat-mode (sb-posix:stat file)))
       (loop for parent in (parents file)
             always (or (<= (length parent) (length place))
                        (logtest #o001 (sb-posix:stat-mode (sb-posix:stat parent)))))))

(defun passed-places (places)
  "The directories that another account must get through to reach PLACES, and can't yet, or
that are in the user's home directory. The outermost first."
  (let ((home (home-path)) (passed '()))
    (loop for (place) in places
          do (dolist (parent (parents place))
               (when (or (uiop:string-prefix-p home parent)
                         (not (logtest #o001 (sb-posix:stat-mode (sb-posix:stat parent)))))
                 (pushnew parent passed :test #'string=))))
    (sort passed #'< :key #'length)))

;;; The commands

(defun shell-quote (text)
  "TEXT as one word for the shell. Names of directories can come with a project, so nothing
in them may do anything in a terminal."
  (unless (every (lambda (char) (and (graphic-char-p char)
                                     (not (<= #x7f (char-code char) #x9f))
                                     (not (<= #x2028 (char-code char) #x202e))
                                     (not (<= #x2066 (char-code char) #x2069))))
                 text)
    (error "The name ~S has unusual characters in it, which are not safe in a command" text))
  (if (ppcre:scan "\\A[A-Za-z0-9_@%+=:,./-]+\\z" text)
      text
      (format nil "'~A'" (ppcre:regex-replace-all "'" text (list "'\\''")))))

(defun user-name ()
  (sb-posix:passwd-name (sb-posix:getpwuid (sb-posix:getuid))))

(defun check-new-account (name)
  "NAME, if an account of that name can be made, or is there and nobody's own."
  (unless (ppcre:scan "\\A[a-z_][a-z0-9_-]{0,30}\\z" name)
    (error "~S can't be the name of an account. Use small letters, digits, - and _" name))
  (when (account-exists-p name)
    (check-user name)
    (let ((account (sb-posix:getpwnam name)))
      (when (or (string= name (user-name))
                (not (ppcre:scan "/(nologin|false)\\z" (sb-posix:passwd-shell account))))
        (error "~A is an account that someone logs in to. Choose a new name" name))))
  name)

(defun sudo-rule (account)
  "What lets the user run this SBCL as ACCOUNT."
  (let ((name (user-name)) (program (lisp-program)))
    (unless (ppcre:scan "\\A[A-Za-z0-9/._+-]+\\z" program)
      (error "The rule for sudo can't name ~A" program))
    (format nil "~A ALL=(~A) NOPASSWD: ~A"
            (if (ppcre:scan "\\A[A-Za-z_][A-Za-z0-9_-]*\\z" name)
                name
                (format nil "#~D" (sb-posix:getuid)))
            account program)))

;; Everything is one command for the shell that it is pasted into. Otherwise sudo would read
;; the lines after it as the password.
(defparameter *setup-commands* "sh /dev/fd/3 3<<'CLOUD_VIEW'
set -e
command -v setfacl > /dev/null || { echo 'First run: sudo apt install acl'; exit 1; }
trap 'test $? = 0 || echo \"STOPPED: the last step failed, and nothing after it was done.\"' EXIT
account=~A

# 1. The account. It has no password, and nobody can log in to it.
id \"$account\" > /dev/null 2>&1 ||
  sudo useradd --system --user-group --create-home \\
       --shell \"$(sudo sh -c 'command -v nologin')\" \"$account\"

# 2. Let you run SBCL as that account without a password, and nothing else.
rule=$(mktemp)
echo ~A > \"$rule\"
sudo visudo -cf \"$rule\" > /dev/null
rules=$(sudo env LC_ALL=C visudo -c | sed -n '1s/: parsed OK$//p').d
test -d \"$rules\"
sudo install -o root -g root -m 440 \"$rule\" \"$rules/cloud-view-$account\"
rm \"$rule\"
sudo visudo -c > /dev/null

# 3. Let it read the project and the libraries, but change nothing.
~{setfacl ~:[~;-R ~]-m \"u:$account:rX\" ~A
~}~@[
# 4. Let it pass through the directories above those without seeing what is in them,
#    and close everything else there.
entry() { getfacl -cpE -- \"$1\" 2> /dev/null | sed -n \"s/^user:$2://p\"; }
pass() {
  case \"$(entry \"$1\" \"$account\")\" in ??x) ;; *) setfacl -m \"u:$account:x\" -- \"$1\" ;; esac
  test \"$(entry \"$1\" \"$account\")\" = --x || return 0
  find \"$1\" -mindepth 1 -maxdepth 1 ! -type l -user \"$(id -u)\" -exec sh -c '
    for path do
      getfacl -cp -- \"$path\" | grep -q \"^user:$0:\" ||
        setfacl -n -m \"u:$0:---\" -- \"$path\" 2> /dev/null || setfacl -m \"u:$0:---\" -- \"$path\"
    done' \"$account\" {} +
}
~{pass ~A
~}~]
echo \"Done. Go back to Cloud View and let it check the account.\"
CLOUD_VIEW
")

(defparameter *undo-commands* "sh /dev/fd/3 3<<'CLOUD_VIEW'
set -e
trap 'test $? = 0 || echo \"STOPPED: the last step failed, and nothing after it was done.\"' EXIT
account=~A

# 1. The rule for sudo
rules=$(sudo env LC_ALL=C visudo -c | sed -n '1s/: parsed OK$//p').d
sudo rm -f \"$rules/cloud-view-$account\"

# 2. What it was allowed to read or kept from reading, in all projects. This takes a while.
for place in ~{~A~^ ~}; do
  getfacl -RPspE -- \"$place\" 2> /dev/null | awk -v account=\"$account\" '
    BEGIN { RS = \"\"; FS = \"\\n\" }
    index($0, \"user:\" account \":\") {
      text = \"\"; mask = \"\"; others = 0
      for (i = 1; i <= NF; i++) {
        if (index($i, \"user:\" account \":\") == 1) continue
        if (index($i, \"default:user:\" account \":\") == 1) continue
        if ($i ~~ /^mask::/) { mask = $i \"\\n\"; continue }
        if ($i ~~ /^(user|group):[^:]+:/) others = 1
        text = text $i \"\\n\"
      }
      print text (others ? mask : \"\")
    }' | setfacl --restore=-
done

# 3. The account, with its home directory and the compiled files there
sudo pkill -KILL -u \"$account\" || true
sudo userdel --remove \"$account\"
echo \"Done. The account $account is gone.\"
CLOUD_VIEW
")

(defun setup-commands (project account)
  "The commands that let ACCOUNT run PROJECT, for this computer. Doing them again, or for
another project, only adds what is missing."
  (check-new-account account)
  (let ((places (needed-places project)))
    (format nil *setup-commands* account (shell-quote (sudo-rule account))
            (loop for (place . all-p) in places
                  collect all-p
                  collect (shell-quote place))
            (let ((passed (passed-places places)))
              (mapcar #'shell-quote passed)))))

(defun undo-commands (project account)
  "The commands that take back what SETUP-COMMANDS did, for all projects."
  (let ((home (home-path)))
    (format nil *undo-commands* account
            (mapcar #'shell-quote
                    (cons home
                          (remove-if (lambda (place) (uiop:string-prefix-p home place))
                                     (let ((places (needed-places project)))
                                       (append (mapcar #'car places) (passed-places places)))))))))

;;; Whether the account works

(defparameter *account-check* "(let ((closed '()) (*print-pretty* nil))
  (dolist (file '~A)
    (handler-case (with-open-file (in (sb-ext:parse-native-namestring file)
                                      :element-type '(unsigned-byte 8))
                    (read-byte in nil))
      (error () (push file closed))))
  (format t \"~~&CLOUD-VIEW ~~S~~%\"
          (list :closed (reverse closed)
                :home (handler-case
                          (let ((file (merge-pathnames \"cloud-view-check\" (user-homedir-pathname))))
                            (with-open-file (out file :direction :output :if-exists :supersede))
                            (delete-file file)
                            t)
                        (error () nil)))))
" "What ACCOUNT-PROBLEM has the other account evaluate. It is no code of the project.")

(defun account-command (account text)
  (append (list "sudo" "-n" "-H" "-u" account "--" (lisp-program))
          (list "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger"
                "--eval" text "--eval" "(sb-ext:exit :code 0 :abort nil)")))

(defun account-problem (project account)
  "Why ACCOUNT can't run PROJECT, in one or more sentences, or NIL if it can."
  (unless (account-exists-p account)
    (return-from account-problem
      (format nil "There is no account called ~A yet." account)))
  (check-user account)
  (let* ((files (loop for file in (needed-files project)
                      sum (length file) into size
                      while (< size 60000) ; what fits in a command
                      collect file))
         (text (format nil *account-check* (print-form files)))
         (output (multiple-value-bind (out error)
                     (uiop:run-program (account-command account text)
                                       :input nil :output :string :error-output :string
                                       :ignore-error-status t)
                   (format nil "~A~%~A" out error)))
         (answer (find "CLOUD-VIEW " (uiop:split-string output :separator '(#\Newline))
                       :test (lambda (prefix line) (uiop:string-prefix-p prefix line))))
         (result (and answer (read-data (subseq answer (length "CLOUD-VIEW "))))))
    (cond ((null answer)
           (let ((text (string-trim '(#\Space #\Newline)
                                    (substitute #\Space #\Newline output))))
             (if (search "sudo" text)
                 (format nil "sudo doesn't let you run SBCL as ~A yet: ~A" account (clip text 200))
                 (format nil "SBCL doesn't run as ~A: ~A" account (clip text 200)))))
          ((getf result :closed)
           (format nil "~A can't read ~A~[~:;, and ~:*~D more file~:P~]." account
                   (first (getf result :closed)) (1- (length (getf result :closed)))))
          ((not (getf result :home))
           (format nil "~A has no home directory that it can write its compiled files to."
                   account)))))

;;; Setting it up

(defun copy-text (text)
  (unless (zerop (sdl2-ffi.functions:sdl-set-clipboard-text text))
    (error "The commands could not be copied: ~A" (sdl2-ffi.functions:sdl-get-error))))

(defun ask-for-account (app visit then)
  "Show how to set up an account. Its name comes first. THEN runs the project after that."
  (let ((name (known-account)))
    (read-from-minibuffer app "Name for the other account (RET takes this one): "
                          (lambda (text)
                            (show-setup app visit (check-new-account text) then))
                          :text name :point (length name))))

(defun show-setup (app visit account then &key problem (copied nil) (index 0))
  "Show the commands that let ACCOUNT run the project of VISIT."
  (let* ((project (visit-project visit)) (commands (setup-commands project account)))
    (show-notice
     app (cond (copied "COPIED. Paste them into a terminal, and come back when they are done")
               (problem (format nil "THE ACCOUNT ~A IS NOT READY" (string-upcase account)))
               (t (format nil "HOW TO SET UP THE ACCOUNT ~A" (string-upcase account))))
     (append (and problem (append (wrap-words problem *popup-columns*) (list "")))
             (paragraphs
              (format nil "The viewer doesn't run these commands. Paste them into a terminal, ~
                           where sudo asks for your password. Doing them again does no harm.")
              (format nil "~A can then read ~A and your Lisp libraries, but change nothing of ~
                           yours. It can still use the network, read what every account here ~
                           can read, and connect to servers on this computer. A Swank server ~
                           that is open would run what it is sent, as you."
                      account (project-name project)))
             (list ""))
     (wrap-lines commands *popup-columns*)
     *notice-color*)
    (choose app "Set up the account: "
            (list (cons "Copy the commands"
                        (lambda ()
                          (copy-text commands)
                          (show-setup app visit account then :copied t :index 1)))
                  (cons (format nil "I have run them: check the account~:[~; and go on~]" then)
                        (lambda () (try-account app visit account then)))
                  (cons "Copy the commands that undo all of this"
                        (lambda () (show-undo app project account)))
                  (cons "Close" (lambda () (say app "Nothing was run"))))
            index)))

(defun show-undo (app project account)
  "Copy the commands that remove ACCOUNT, and show them."
  (let ((commands (undo-commands project account)))
    (copy-text commands)
    (show-notice
     app "COPIED. Paste them into a terminal to remove the account" '()
     (append (paragraphs
              (format nil "They remove ~A, its files, and what it was allowed to read, for all ~
                           projects. A project that is set to run as ~:*~A doesn't run then, ~
                           until you choose something else with C-c u." account))
             (list "")
             (wrap-lines commands *popup-columns*))
     *notice-color*)))

(defun use-account (app visit account)
  (let ((project (visit-project visit)))
    (set-profile-user project account)
    (set-trusted project nil)
    (write-permissions :account account)
    (say app "~A runs as ~A from now on. This is in ~A" (project-name project) account
         (uiop:native-namestring (settings-file project)))))

(defun try-account (app visit account then)
  "Check that ACCOUNT can run the project of VISIT. If so, set it and call THEN, if that is
not NIL. Otherwise show what to do."
  (let ((project (visit-project visit)))
    (show-notice app (format nil "Checking the account ~A..." account) '() '() *notice-color*)
    (let ((popup (app-popup app)))
      (bt:make-thread
       (lambda ()
         (let ((problem (handler-case (account-problem project account)
                          (error (condition) (princ-to-string condition)))))
           (run-in-viewer
            app
            (lambda ()
              ;; Not if the user has gone on to something else.
              (when (and (eq popup (app-popup app)) (null (app-minibuffer app))
                         (eq visit (current-visit app)))
                (setf (app-popup app) nil)
                (handler-case
                    (cond (problem (show-setup app visit account then :problem problem))
                          (t (use-account app visit account)
                             (when then (funcall then))))
                  (error (condition) (say app "~A" condition))))))))
       :name "cloud-view account"))))

(setf *command-group* "Profiling")

(defcommand choose-profile-user ("C-c u") (app)
  "Choose the user account that this project is run under, or see how to set one up"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (project (visit-project visit)) (name (project-name project))
         (user (getf (read-settings project) :profile-user))
         (known (known-account)))
    (when (project-live-p project) (error "SBCL itself is not run to profile it"))
    (show-notice app (format nil "WHO RUNS THE CODE OF ~A" (string-upcase name)) '()
                 (paragraphs
                  (cond (user (format nil "Now: the account ~A." user))
                        ((trusted-p project) "Now: you, without a question before.")
                        (t "Now: you, after a question each time."))
                  (format nil "This is for code that runs in a new Lisp, with C-c p, r and C-c e. ~
                               A Lisp that is running already keeps its own account."))
                 *notice-color*)
    (choose app (format nil "Run ~A as: " name)
            (remove nil
                    (list (and (account-exists-p known)
                               (cons (format nil "The account ~A" known)
                                     (lambda () (try-account app visit known nil))))
                          (cons "Another account (shows how to set it up)"
                                (lambda () (ask-for-account app visit nil)))
                          (and (account-exists-p known)
                               (cons (format nil "Remove the account ~A (shows how)" known)
                                     (lambda () (show-undo app project known))))
                          (cons "Me, but ask each time"
                                (lambda ()
                                  (set-profile-user project nil)
                                  (set-trusted project nil)
                                  (say app "~A runs as you, after a question each time" name)))
                          (cons (format nil "Me, without asking: I trust ~A and what it uses" name)
                                (lambda ()
                                  (set-profile-user project nil)
                                  (set-trusted project t)
                                  (say app "~A runs as you, without a question" name))))))))
