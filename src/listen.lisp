(in-package :ast-graph)

;;; Showing the definition that Emacs asks for.
;;;
;;; Emacs sends a line with a line number, a name and a file. That is only looked up,
;;; never evaluated. It comes through a socket in a directory that only this user can get
;;; into, so other accounts and the network can't reach it.

(defparameter *request-limit* 8192 "Longest request in characters.")

(defun socket-directory ()
  (uiop:ensure-directory-pathname (uiop:xdg-cache-home "cloud-view" "viewer")))

(defun private-directory (directory)
  "Make DIRECTORY, or check that it is a real directory of this user alone. Returns its name."
  (ensure-directories-exist (uiop:pathname-parent-directory-pathname directory))
  (let ((name (string-right-trim "/" (uiop:native-namestring directory))))
    (handler-case (sb-posix:mkdir name #o700)
      (sb-posix:syscall-error ()))
    (let ((stat (sb-posix:lstat name)))
      (unless (and (= (logand (sb-posix:stat-mode stat) sb-posix:s-ifmt) sb-posix:s-ifdir)
                   (= (sb-posix:stat-uid stat) (sb-posix:getuid)))
        (error "~A is not a directory of yours" name))
      (sb-posix:chmod name #o700))
    name))

(defun parse-request (line)
  "The line number, name or NIL, and file in LINE, which came from outside."
  (let ((parts (uiop:split-string line :separator '(#\Tab))))
    (unless (and (= 3 (length parts)) (notany (lambda (char) (< (char-code char) 32))
                                              (remove #\Tab line)))
      (error "That is not a request"))
    (destructuring-bind (number name file) parts
      (unless (and (<= 1 (length number) 9) (every (lambda (char) (char<= #\0 char #\9)) number)
                   (uiop:string-prefix-p "/" file))
        (error "That is not a request"))
      (values (parse-integer number) (and (string/= name "") name) file))))

;;; From a file to its project

(defun same-file-p (a b)
  (uiop:pathname-equal (or (uiop:truename* a) a) (or (uiop:truename* b) b)))

(defun project-with-file-p (project file)
  (find file (project-files project) :test #'same-file-p))

(defun system-with-file (file)
  "The name of a system with FILE from an .asd file beside or above it, or NIL."
  (loop for directory = (uiop:pathname-directory-pathname file)
          then (uiop:pathname-parent-directory-pathname directory)
        for asds = (ignore-errors (uiop:directory-files directory "*.asd"))
        do (dolist (asd asds)
             (let ((before (loop for name being the hash-keys of *opened-asds*
                                   using (hash-value file)
                                 collect (cons name file))))
               (let ((found (ignore-errors
                             (find-if (lambda (name)
                                        (let ((system (find-system name)))
                                          (and system
                                               (find file (split-dependencies system)
                                                     :test #'same-file-p))))
                                      (open-asd asd)))))
                 (when found (return-from system-with-file found))
                 ;; This one has nothing to do with it, so don't prefer it by its name.
                 (clrhash *opened-asds*)
                 (loop for (name . file) in before
                       do (setf (gethash name *opened-asds*) file)))))
        until (equal directory (uiop:pathname-parent-directory-pathname directory))))

(defun project-of-file (file)
  "What to pass to VISIT-DESIGNATOR to see the source in FILE."
  (let ((sbcl (sbcl-source-directory)))
    (cond ((and sbcl (uiop:subpathp file (or (uiop:truename* sbcl) sbcl))) "sbcl")
          ((equal "asd" (pathname-type file)) (uiop:native-namestring file))
          ((system-with-file file))
          ((member (pathname-type file) '("lisp" "cl" "lsp") :test #'equal)
           (uiop:native-namestring file))
          (t (error "~A is not Lisp source" (file-namestring file))))))

(defun node-at (graph file line name)
  "The definition of NAME nearest to LINE in FILE, or else the one that LINE is in."
  (let ((nodes (remove-if-not (lambda (node)
                                (and (node-definition node) (null (node-owner node))
                                     (same-file-p file (node-file node))))
                              (graph-nodes graph))))
    (flet ((nearest (nodes)
             (and (plusp (length nodes))
                  (reduce (lambda (a b)
                            (if (< (abs (- (node-line b) line)) (abs (- (node-line a) line))) b a))
                          nodes))))
      (or (and name
               (nearest (remove-if-not (lambda (node)
                                         (string-equal name (or (definition-name
                                                                 (node-definition node))
                                                                "")))
                                       nodes)))
          (nearest (remove-if (lambda (node) (> (node-line node) line)) nodes))))))

(defun show-place (app file line name answer)
  "Show the code at LINE of FILE, in the project it belongs to. Calls ANSWER with a
message for the user once it is known how that went."
  (labels ((show (visit)
             (let ((node (node-at (visit-graph visit) file line name)))
               (cond (node
                      (let ((circle (visit-circle visit)))
                        (when (and circle (not (gethash node (circle-places circle))))
                          (leave-circle visit)
                          (reset-camera app)))
                      (select app node :focus t)
                      (funcall answer (format nil "Cloud View shows ~A" (node-label node))))
                     (t (say app "There is no definition at line ~D of ~A" line
                             (file-namestring file))
                        (funcall answer (app-message app))))
               (when (app-window app) (sdl2:raise-window (app-window app))))))
    (setf (app-minibuffer app) nil (app-help-p app) nil)
    (let ((visit (find-if (lambda (visit) (project-with-file-p (visit-project visit) file))
                          (app-visits app))))
      (cond (visit
             (unless (eq visit (current-visit app)) (return-to app visit))
             (show visit))
            (t (visit-designator app (project-of-file file) :then #'show))))))

;;; The socket

(defstruct listener socket path inode thread)

(defun answer-request (app stream)
  "Read a request from STREAM, have the event loop carry it out, and say how that went."
  (let ((answer nil) (done (bt:make-semaphore)))
    (flet ((answer (text) (unless answer (setf answer text) (bt:signal-semaphore done))))
      (handler-case
          (let ((line (with-output-to-string (out)
                        (loop for char = (read-char stream)
                              for count from 0
                              until (char= char #\Newline)
                              do (when (> count *request-limit*) (error "That is too long"))
                                 (write-char char out)))))
            (multiple-value-bind (number name file) (parse-request line)
              (let ((path (uiop:probe-file* (uiop:parse-native-namestring file) :truename t)))
                (when (or (null path) (uiop:directory-pathname-p path))
                  (error "There is no file ~A. Save the buffer first" file))
                (run-in-viewer app (lambda ()
                                     (handler-case (show-place app path number name #'answer)
                                       (error (condition)
                                         (say app "~A" condition)
                                         (answer (princ-to-string condition)))))))))
        (end-of-file () (answer "That is not a request"))
        (error (condition) (answer (princ-to-string condition)))))
    (bt:wait-on-semaphore done :timeout 1.5)
    (write-line (substitute #\Space #\Newline (or answer "Cloud View is opening the project"))
                stream)
    (finish-output stream)))

(defun start-listener (app &optional (directory (socket-directory)))
  "Listen for Emacs. A viewer that was listening before no longer gets the requests."
  (let* ((path (format nil "~A/socket" (private-directory directory)))
         (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (handler-case (sb-posix:unlink path) (sb-posix:syscall-error ()))
    (sb-bsd-sockets:socket-bind socket path)
    (sb-posix:chmod path #o600)
    (sb-bsd-sockets:socket-listen socket 5)
    (make-listener
     :socket socket :path path :inode (sb-posix:stat-ino (sb-posix:stat path))
     :thread (bt:make-thread
              (lambda ()
                (loop
                  (let ((client (handler-case (sb-bsd-sockets:socket-accept socket)
                                  (error () (return))))) ; closed
                    (when client
                      (ignore-errors
                       (unwind-protect
                            (answer-request app (sb-bsd-sockets:socket-make-stream
                                                 client :input t :output t :timeout 2
                                                        :external-format :utf-8
                                                        :buffering :full))
                         (sb-bsd-sockets:socket-close client :abort t)))))))
              :name "cloud-view listener"))))

(defun stop-listener (listener)
  (ignore-errors (bt:destroy-thread (listener-thread listener)))
  (ignore-errors (sb-bsd-sockets:socket-close (listener-socket listener)))
  ;; Another viewer may have put its own there.
  (ignore-errors
   (when (= (listener-inode listener) (sb-posix:stat-ino (sb-posix:stat (listener-path listener))))
     (sb-posix:unlink (listener-path listener)))))
