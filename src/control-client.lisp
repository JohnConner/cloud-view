;;; Sends a request to a viewer that can be driven, for `cloud-view --tell'. This runs alone in a
;;; small Lisp, without the viewer's code. See control.lisp.

(require :asdf)
(require :sb-bsd-sockets)

(defun request-line (words)
  "The request for WORDS, a command and its argument, with whole paths."
  (let* ((command (or (first words) "help")) (argument (format nil "~{~A~^ ~}" (rest words)))
         (path-p (or (uiop:string-prefix-p "./" argument) (uiop:string-prefix-p "../" argument)
                     (member argument '("." "..") :test #'string=)
                     (and (string= command "picture") (string/= "" argument)
                          (not (uiop:string-prefix-p "/" argument))))))
    (format nil "~A~C~A~%" command #\Tab
            (if path-p
                (concatenate 'string (uiop:native-namestring (uiop:getcwd)) argument)
                argument))))

(defun send-request (line)
  "The answer of the viewer to LINE as a list of lines, or NIL if there is none that listens."
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (handler-case
        (sb-bsd-sockets:socket-connect
         socket (uiop:native-namestring (uiop:xdg-cache-home "cloud-view" "viewer" "control")))
      (error () (return-from send-request nil)))
    (unwind-protect
         (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                                                 :external-format :utf-8)))
           (write-string line stream)
           (finish-output stream)
           (loop for answer = (read-line stream nil) while answer collect answer))
      (sb-bsd-sockets:socket-close socket))))

(let ((answer (send-request (request-line (rest (member "--tell" sb-ext:*posix-argv*
                                                        :test #'string=)))))
      (out (sb-sys:make-fd-stream 1 :output t :buffering :full :external-format :utf-8)))
  (cond ((null answer)
         (format *error-output* "No viewer lets itself be driven. Start one with ~
                                 cloud-view --control, or press C-c d in it~%")
         (sb-ext:exit :code 2 :abort t))
        (t (format out "~{~A~%~}" (rest answer))
           (finish-output out)
           (sb-ext:exit :code (if (string= "ok" (first answer)) 0 1) :abort t))))
