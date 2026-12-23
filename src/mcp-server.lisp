;;; Gives Claude, or anything else that speaks the Model Context Protocol, the commands of
;;; control.lisp as a tool. `cloud-view --mcp' runs this alone in a small Lisp, and speaks over
;;; standard input and output. CONTROL-CLIENT.LISP loads it and has SEND-REQUEST.

(load (merge-pathnames "json.lisp" *load-truename*))

(defun object (&rest names-and-values)
  (cons :object (loop for (name value) on names-and-values by #'cddr collect (cons name value))))

(defun base64 (bytes)
  (let ((letters "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (out)
      (loop for i from 0 below (length bytes) by 3
            for rest = (- (length bytes) i)
            for bits = (logior (ash (aref bytes i) 16)
                               (if (> rest 1) (ash (aref bytes (+ i 1)) 8) 0)
                               (if (> rest 2) (aref bytes (+ i 2)) 0))
            do (loop for place from 18 downto 0 by 6
                     for number from 0
                     do (write-char (if (<= number rest) (char letters (ldb (byte 6 place) bits)) #\=)
                                    out))))))

(defun file-bytes (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defun ask-viewer-for (command argument)
  "The viewer's answer as text, and whether it went well."
  (let ((answer (if (or (find #\Newline argument) (find #\Tab argument) (find #\Newline command)
                        (find #\Tab command))
                    (list "error" "That is not a request")
                    (send-request (format nil "~A~C~A~%" command #\Tab argument)))))
    (if answer
        (values (format nil "~{~A~^~%~}" (rest answer)) (string= "ok" (first answer)))
        (values "The viewer doesn't let itself be driven any more" nil))))

(defun viewer-tool ()
  (object "name" "viewer"
          "description"
          (format nil "Look at the Cloud View window that the user has open, or drive it. These are ~
                       the commands, with their arguments:~%~A" (ask-viewer-for "help" ""))
          "inputSchema"
          (object "type" "object"
                  "properties" (object "command" (object "type" "string")
                                       "argument" (object "type" "string"))
                  "required" (vector "command"))))

(defun call-viewer (arguments)
  (let* ((command (json-value arguments "command")) (argument (or (json-value arguments "argument") ""))
         (picture-p (equal "picture" command)))
    (multiple-value-bind (text ok)
        (if (and (stringp command) (stringp argument))
            ;; A picture always goes to the viewer's own file, and nowhere else.
            (ask-viewer-for command (if picture-p "" argument))
            (values "Give a command and perhaps an argument, as text" nil))
      (object "content" (vector (if (and ok picture-p)
                                    (object "type" "image" "mimeType" "image/png"
                                            "data" (base64 (file-bytes (uiop:parse-native-namestring
                                                                        text))))
                                    (object "type" "text" "text" text)))
              "isError" (if ok :false :true)))))

(defun answer-message (message)
  "The answer to MESSAGE, or NIL if it needs none."
  (let ((id (json-value message "id")) (method (json-value message "method"))
        (parameters (json-value message "params")))
    (flet ((result (value) (object "jsonrpc" "2.0" "id" id "result" value))
           (problem (code text)
             (object "jsonrpc" "2.0" "id" id "error" (object "code" code "message" text))))
      (cond ((null id) nil)
            ((equal method "initialize")
             (result (object "protocolVersion" (or (json-value parameters "protocolVersion")
                                                   "2025-06-18")
                             "capabilities" (object "tools" (object))
                             "serverInfo" (object "name" "cloud-view" "version" "1"))))
            ((equal method "ping") (result (object)))
            ((equal method "tools/list") (result (object "tools" (vector (viewer-tool)))))
            ((not (equal method "tools/call")) (problem -32601 "There is no such method"))
            ((equal "viewer" (json-value parameters "name"))
             (result (call-viewer (json-value parameters "arguments"))))
            (t (problem -32602 "There is no such tool"))))))

(defun serve ()
  (let ((in (sb-sys:make-fd-stream 0 :input t :buffering :full :external-format :utf-8))
        (out (sb-sys:make-fd-stream 1 :output t :buffering :full :external-format :utf-8)))
    (loop for line = (read-line in nil)
          while line
          do (let ((answer (handler-case (answer-message (parse-json line))
                             (error () (object "jsonrpc" "2.0" "id" :null "error"
                                               (object "code" -32700
                                                       "message" "That could not be read"))))))
               (when answer
                 (write-json answer out)
                 (terpri out)
                 (finish-output out))))))
