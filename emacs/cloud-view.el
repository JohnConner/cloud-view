;;; cloud-view.el --- Show the definition at point in Cloud View  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "26.1"))

;;; Commentary:

;; In your init file:
;;
;;   (let ((program (executable-find "cloud-view")))
;;     (when program
;;       (autoload 'cloud-view-show
;;         (expand-file-name "emacs/cloud-view" (file-name-directory (file-truename program)))
;;         nil t)
;;       (define-key lisp-mode-map (kbd "C-c v") #'cloud-view-show)))
;;
;; This finds the repository through a link to its script `cloud-view' in a directory
;; where Emacs looks for programs.

;;; Code:

(require 'xdg)

(defgroup cloud-view nil
  "Show Common Lisp code in Cloud View."
  :group 'lisp)

(defcustom cloud-view-program
  (expand-file-name "../cloud-view"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The script that starts the viewer."
  :type 'file)

(defun cloud-view--socket ()
  "The file of the socket that the viewer listens on."
  (expand-file-name "cloud-view/viewer/socket" (xdg-cache-home)))

(defun cloud-view--name ()
  "The name that the toplevel form at point defines, or an empty string."
  (save-excursion
    (end-of-line)
    (if (and (beginning-of-defun)
             (looking-at "(\\(?:\\s_\\|\\sw\\)+[ \t\n]+\\(?:(+\\(?:setf[ \t\n]+\\)?\\)?\\([^][ \t\n()'\"`,;]+\\)"))
        ;; Without a package in front
        (replace-regexp-in-string "\\`.*:" "" (match-string-no-properties 1))
      "")))

(defun cloud-view--send (line name file)
  "Ask the viewer for the definition NAME at LINE of FILE.
Return its answer, or nil if no viewer is running."
  (let* ((answer "")
         (process (condition-case nil
                      (make-network-process
                       :name "cloud-view" :family 'local :service (cloud-view--socket)
                       :coding 'utf-8 :noquery t :sentinel #'ignore
                       :filter (lambda (_process text) (setq answer (concat answer text))))
                    (file-error nil))))
    (when process
      (unwind-protect
          (progn
            (process-send-string process (format "%d\t%s\t%s\n" line name file))
            (with-timeout (3 nil)
              (while (and (not (string-match-p "\n" answer))
                          (process-live-p process))
                (accept-process-output process 0.1)))
            (string-trim answer))
        (delete-process process)))))

(defun cloud-view--start ()
  "Start a viewer that goes on when Emacs ends."
  (let ((process-environment (copy-sequence process-environment)))
    ;; A daemon may have been started without a display.
    (dolist (variable '("DISPLAY" "WAYLAND_DISPLAY" "XAUTHORITY" "XDG_RUNTIME_DIR"))
      (let ((value (getenv variable (selected-frame))))
        (when value (setenv variable value))))
    (call-process cloud-view-program nil 0 nil)))

(defun cloud-view--send-when-ready (line name file tries)
  "Send the request for LINE, NAME and FILE as soon as the viewer listens.
Give up after TRIES half seconds."
  (let ((answer (cloud-view--send line name file)))
    (cond (answer (message "%s" answer))
          ((> tries 0)
           (run-with-timer 0.5 nil #'cloud-view--send-when-ready line name file (1- tries)))
          (t (message "Cloud View did not start. Try %s in a terminal" cloud-view-program)))))

;;;###autoload
(defun cloud-view-show ()
  "Show the definition at point in Cloud View."
  (interactive)
  (unless buffer-file-name
    (user-error "This buffer has no file"))
  (when (file-remote-p buffer-file-name)
    (user-error "Cloud View only shows files on this computer"))
  (let* ((line (line-number-at-pos (point) t))
         (name (cloud-view--name))
         (file (file-truename buffer-file-name))
         (answer (cloud-view--send line name file)))
    (cond (answer (message "%s" answer))
          ((y-or-n-p "Cloud View is not running.  Start it? ")
           (cloud-view--start)
           (message "Starting Cloud View...")
           (cloud-view--send-when-ready line name file 60)))))

(provide 'cloud-view)
;;; cloud-view.el ends here
