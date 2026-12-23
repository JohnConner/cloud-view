(in-package :ast-graph)

;;; The help page: an HTML file with all the keys, made from the commands.

(defparameter *help-file* (asdf:system-relative-pathname "cloud-view" "help.html"))

(defvar *browser-command* (list (if (uiop:os-macosx-p) "open" "xdg-open"))
  "The command that opens a web page. The file name is added.
The environment variable CLOUD_VIEW_BROWSER, split at spaces, takes its place.")

(defun open-in-browser (file report)
  "Open FILE in a web browser. Calls REPORT with a message if that fails."
  (let ((override (uiop:getenvp "CLOUD_VIEW_BROWSER")))
    (run-outside "The browser"
                 (append (if override
                             (remove "" (uiop:split-string override :separator " ")
                                     :test #'string=)
                             *browser-command*)
                         (list (uiop:native-namestring file)))
                 report)))

(defparameter *other-keys*
  '(("Typing a name at the bottom of the window"
     (("RET") "Accept")
     (("TAB") "Complete as far as possible")
     (("C-n" "<down>") "Next match")
     (("C-p" "<up>") "Previous match")
     (("C-v" "M-v") "Ten matches down, up")
     (("C-a" "C-e") "To the start, end of the text")
     (("C-f" "C-b") "A character forward, back")
     (("C-d" "DEL") "Delete the next, previous character")
     (("M-DEL" "C-w") "Delete the previous word")
     (("C-k" "C-u") "Delete to the end, start")
     (("C-y") "Paste")
     (("C-s" "C-r") "While searching: next, previous match")
     (("C-g") "Cancel"))
    ("Mouse"
     (("click") "Open a definition in Emacs, a cube here, or go into a file. While timings are shown, the first click on a definition scales the lines to the time beneath it, and the second opens Emacs. Inside a file or a definition, a click goes on into a definition that calls something that took time, and opens any other in Emacs")
     (("C-click") "Show the value that a variable has in the running Lisp that the viewer is attached to. If there is none yet, it asks for one. A click elsewhere closes the value again")
     (("click on a call") "While a function is traced: show all of its arguments and results")
     (("right click") "Select without opening")
     (("drag") "Rotate, or move the definition, file, package or cube that the drag starts on")
     (("right drag") "Move the view")
     (("wheel") "Zoom, in even steps. What is under the pointer stays there")))
  "Keys that are not commands: (HEADING (KEYS DOCUMENTATION)...)")

(defun escape-html (text)
  (with-output-to-string (out)
    (loop for char across text
          do (case char
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\& (write-string "&amp;" out))
               (#\" (write-string "&quot;" out))
               (t (write-char char out))))))

(defparameter *help-style* "
:root { color-scheme: light dark; --page: #fbfbfd; --text: #1d2130; --dim: #5c6378;
        --line: #dfe2ea; --key: #ffffff; --edge: #c3c8d6; }
@media (prefers-color-scheme: dark) {
  :root { --page: #0f111a; --text: #e3e6f0; --dim: #9aa1b8;
          --line: #262a3a; --key: #1c2030; --edge: #3d4460; } }
body { margin: 2.5rem auto; max-width: 46rem; padding: 0 1.25rem; background: var(--page);
       color: var(--text); font: 1rem/1.5 system-ui, sans-serif; }
h1 { font-size: 1.6rem; margin: 0 0 .5rem; }
h2 { font-size: 1.1rem; margin: 2.25rem 0 .5rem; }
p { color: var(--dim); max-width: 38rem; }
table { border-collapse: collapse; width: 100%; }
td { border-top: 1px solid var(--line); padding: .45rem 0; vertical-align: top; }
td:first-child { width: 17rem; padding-right: 1rem; }
.chord { white-space: nowrap; display: inline-block; margin: 0 .15rem .15rem 0; }
.or { color: var(--dim); font-size: .85rem; margin-right: .15rem; }
kbd { background: var(--key); border: 1px solid var(--edge); border-bottom-width: 2px;
      border-radius: 4px; padding: .05rem .35rem; font: .85rem ui-monospace, monospace; }
@media (max-width: 34rem) {
  td, td:first-child { display: block; width: auto; padding: .45rem 0; }
  td + td { border: 0; padding-top: 0; } }
")

(defun help-groups ()
  "(HEADING (KEYS DOCUMENTATION)...) for everything on the page."
  (let ((groups '()))
    (dolist (command *commands*)
      (let ((group (or (assoc (command-group command) groups :test #'equal)
                       (first (push (list (command-group command)) groups)))))
        (push (list (command-keys command) (command-documentation command)) (rest group))))
    (append (loop for (heading . rows) in (reverse groups)
                  collect (cons heading (reverse rows)))
            *other-keys*)))

(defun help-page ()
  (with-output-to-string (out)
    (format out "<!DOCTYPE html>~%<html lang=\"en\">~%<head>~%<meta charset=\"utf-8\">~%~
                 <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">~%~
                 <title>Cloud View keys</title>~%<style>~A</style>~%</head>~%<body>~%~
                 <h1>Cloud View keys</h1>~%" *help-style*)
    (format out "<p><kbd>C-x</kbd> means hold Control and press x, and <kbd>M-x</kbd> means ~
                 hold Alt and press x, or press Escape first. Press the keys of a chord such as ~
                 <kbd>C-x</kbd> <kbd>C-f</kbd> one after the other. Where a row has ~
                 several chords with \"or\" between them, any one of them will do. <kbd>RET</kbd> is Enter, ~
                 <kbd>DEL</kbd> is Backspace, <kbd>SPC</kbd> is the space bar, <kbd>S-</kbd> ~
                 is Shift, and <kbd>&lt;prior&gt;</kbd> and <kbd>&lt;next&gt;</kbd> are Page Up ~
                 and Page Down.</p>~%")
    (loop for (heading . rows) in (help-groups)
          do (format out "<h2>~A</h2>~%<table>~%" (escape-html heading))
             (loop for (keys documentation) in rows
                   do (format out "<tr><td>~{~A~^ <span class=\"or\">or</span>~%~}</td><td>~A</td></tr>~%"
                              (mapcar #'chord-html keys) (escape-html documentation)))
             (format out "</table>~%"))
    (format out "</body>~%</html>~%")))

(defun chord-html (chord)
  "The mouse has gestures of two words that are not chords."
  (format nil "<span class=\"chord\">~{<kbd>~A</kbd>~^ ~}</span>"
          (mapcar #'escape-html
                  (if (uiop:string-prefix-p "right " chord)
                      (list chord)
                      (uiop:split-string chord :separator " ")))))

(defun write-help-file ()
  "Bring help.html up to date with the commands."
  (with-open-file (out *help-file* :direction :output :if-exists :supersede
                                   :external-format :utf-8)
    (write-string (help-page) out))
  *help-file*)

(defcommand open-help ("C-h r") (app)
  "Open the help page with all the keys in a web browser"
  (say app "Opening the help page in a browser")
  (open-in-browser *help-file*
                   (lambda (message)
                     (run-in-viewer app (lambda () (say app "~A" message))))))
