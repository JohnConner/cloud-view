(in-package :ast-graph)

;;; Saving the view as a PNG file.

(defun pictures-directory (file)
  "The directory for pictures that the desktop has noted in FILE, or NIL. The line is
XDG_PICTURES_DIR=\"$HOME/...\", or has an absolute path."
  (dolist (line (and (uiop:file-exists-p file) (uiop:read-file-lines file)))
    (let ((start "XDG_PICTURES_DIR=\"") (home "$HOME/") (line (string-trim " " line)))
      (when (uiop:string-prefix-p start line)
        (let ((value (string-right-trim "\"" (subseq line (length start)))))
          (return
            (cond ((uiop:string-prefix-p home value)
                   (merge-pathnames (uiop:parse-native-namestring
                                     (subseq value (length home)) :ensure-directory t)
                                    (user-homedir-pathname)))
                  ((uiop:string-prefix-p "/" value)
                   (uiop:parse-native-namestring value :ensure-directory t)))))))))

(defun image-directory ()
  "Where the desktop keeps pictures, or else the home directory."
  (let ((pictures (ignore-errors
                   (pictures-directory (uiop:xdg-config-home "user-dirs.dirs")))))
    (if (and pictures (uiop:directory-exists-p pictures)) pictures (user-homedir-pathname))))

(defun image-file (text)
  "The file that the user means with TEXT. Signals an error if there is one already."
  (let* ((text (string-trim " " text))
         (name (if (uiop:string-suffix-p (string-downcase text) ".png")
                   text
                   (concatenate 'string text ".png")))
         (file (uiop:parse-native-namestring (expand-path name))))
    (when (member text '("" ".png") :test #'string=) (error "No name given"))
    (when (probe-file file) (error "~A exists already. Choose another name" name))
    (unless (uiop:directory-exists-p (uiop:pathname-directory-pathname file))
      (error "There is no directory ~A"
             (uiop:native-namestring (uiop:pathname-directory-pathname file))))
    file))

(defun free-image-name (project)
  "A path to suggest for PROJECT, which no file has yet."
  (let ((base (concatenate 'string (uiop:native-namestring (image-directory))
                           (substitute-if #\- (lambda (char) (find char "/: "))
                                          (project-name project)))))
    (loop for number from 1
          for name = (format nil "~A~:[-~D~;~*~].png" base (= number 1) number)
          unless (probe-file (uiop:parse-native-namestring name)) return name)))

(defun upside-down (pixels width height)
  "PIXELS, three bytes each, with the last row first, as OpenGL has them the other way."
  (let ((row (* 3 width))
        (image (make-array (* 3 width height) :element-type '(unsigned-byte 8))))
    (dotimes (y height image)
      (replace image pixels :start1 (* y row) :end1 (* (1+ y) row)
                            :start2 (* (- height 1 y) row)))))

(defun write-image (file pixels width height)
  (zpng:write-png (make-instance 'zpng:png :color-type :truecolor :width width :height height
                                           :image-data (upside-down pixels width height))
                  file :if-exists :error))

(defun save-image (app)
  "Draw the view without what belongs to the window, and write it to the file that the
user has chosen. The caller draws the usual frame over it before anyone sees this one."
  (let* ((file (shiftf (app-image app) nil)) (width (app-width app))
         (height (- (app-height app) *bar-height* *echo-height*))
         (hover (shiftf (app-hover app) nil)))
    (handler-case
        (progn
          (unwind-protect (let ((*for-image* t)) (draw-frame app))
            (setf (app-hover app) hover))
          (gl:pixel-store :pack-alignment 1)
          (let ((pixels (gl:read-pixels 0 *echo-height* width height :rgb :unsigned-byte)))
            ;; Packing it takes a moment.
            (bt:make-thread
             (lambda ()
               (let ((problem (handler-case (progn (write-image file pixels width height) nil)
                                (error (condition) (princ-to-string condition)))))
                 (run-in-viewer app (lambda ()
                                      (say app "~:[Saved~;~:*Not saved: ~A~] ~A"
                                           (and problem (clip problem 100))
                                           (uiop:native-namestring file))))))
             :name "cloud-view image")))
      (error (condition) (say app "Not saved: ~A" condition)))))

(setf *command-group* "The view and everything else")

(defcommand export-image ("i") (app)
  "Save the view as an image, without the buttons and the line at the bottom"
  (let* ((visit (or (current-visit app) (error "Open a project first")))
         (name (free-image-name (visit-project visit))))
    (read-from-minibuffer app "Save image as: "
                          (lambda (text) (setf (app-image app) (image-file text))
                            (say app "Saving..."))
                          :text name :point (length name))))
