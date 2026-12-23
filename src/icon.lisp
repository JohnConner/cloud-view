(in-package :ast-graph)

;;; The icon of the viewer: a gold cube with some code around it, and a hot line. It is drawn
;;; here, so that the window can have it in any size.
;;;
;;; GNOME shows an icon in its dock only for a window that belongs to a desktop entry, which
;;; is a small file among the user's applications. INSTALL-DESKTOP-ENTRY writes that.

(defparameter *app-id* "cloud-view" "What ties the window to the desktop entry.")

(defparameter *icon-shapes*
  ;; In a square from 0 to 1, with Y down. The later ones are on top.
  '((:box 0.03 0.03 0.97 0.97 0.21 (0.055 0.065 0.125))
    ;; Lines
    (:line 0.50 0.52 0.19 0.30 0.022 (0.20 0.62 0.45))
    (:line 0.50 0.52 0.17 0.66 0.022 (0.30 0.42 0.72))
    (:line 0.50 0.52 0.52 0.86 0.022 (0.20 0.62 0.45))
    (:line 0.19 0.30 0.47 0.16 0.022 (0.30 0.42 0.72))
    (:line 0.50 0.52 0.80 0.26 0.060 (1.00 0.55 0.22))
    (:line 0.80 0.26 0.84 0.67 0.034 (0.72 0.36 0.14))
    ;; Nodes
    (:line 0.19 0.30 0.19 0.30 0.115 (0.25 0.90 0.55))
    (:line 0.17 0.66 0.17 0.66 0.115 (0.25 0.62 1.00))
    (:line 0.52 0.86 0.52 0.86 0.095 (0.85 0.45 1.00))
    (:line 0.47 0.16 0.47 0.16 0.095 (0.25 0.62 1.00))
    (:line 0.80 0.26 0.80 0.26 0.150 (1.00 0.72 0.42))
    (:line 0.84 0.67 0.84 0.67 0.115 (0.25 0.62 1.00))
    ;; The cube: top, left and right
    (:polygon ((0.50 0.31) (0.69 0.415) (0.50 0.52) (0.31 0.415)) (1.00 0.90 0.38))
    (:polygon ((0.31 0.415) (0.50 0.52) (0.50 0.74) (0.31 0.635)) (0.70 0.54 0.08))
    (:polygon ((0.50 0.52) (0.69 0.415) (0.69 0.635) (0.50 0.74)) (0.93 0.73 0.15)))
  "Lines have a width. One without a length is a dot.")

(defun shape-distance (shape x y)
  "How far X, Y is outside of SHAPE, or a negative number inside."
  (flet ((length-of (x y) (sqrt (+ (* x x) (* y y)))))
    (ecase (first shape)
      (:box
       (destructuring-bind (left top right bottom radius) (subseq shape 1 6)
         (let ((dx (- (abs (- x (/ (+ left right) 2))) (- (/ (- right left) 2) radius)))
               (dy (- (abs (- y (/ (+ top bottom) 2))) (- (/ (- bottom top) 2) radius))))
           (- (+ (length-of (max dx 0.0) (max dy 0.0)) (min 0.0 (max dx dy))) radius))))
      (:line
       (destructuring-bind (x1 y1 x2 y2 width) (subseq shape 1 6)
         (let* ((dx (- x2 x1)) (dy (- y2 y1)) (square (+ (* dx dx) (* dy dy)))
                (part (if (zerop square)
                          0.0
                          (max 0.0 (min 1.0 (/ (+ (* dx (- x x1)) (* dy (- y y1))) square))))))
           (- (length-of (- x x1 (* part dx)) (- y y1 (* part dy))) (/ width 2)))))
      (:polygon
       ;; The corners go around clockwise, and none points inwards.
       (loop with corners = (second shape)
             for (x1 y1) in corners
             for (x2 y2) in (append (rest corners) (list (first corners)))
             for dx = (- x2 x1) for dy = (- y2 y1)
             maximize (/ (- (* dy (- x x1)) (* dx (- y y1))) (length-of dx dy)))))))

(defun icon-pixels (size)
  "The icon as a vector of SIZE by SIZE pixels with red, green, blue and opacity as bytes."
  (let ((pixels (make-array (* 4 size size) :element-type '(unsigned-byte 8))))
    (dotimes (row size pixels)
      (dotimes (column size)
        (let ((x (/ (+ column 0.5) size)) (y (/ (+ row 0.5) size))
              (color (list 0.0 0.0 0.0)) (opacity 0.0))
          (dolist (shape *icon-shapes*)
            ;; Edges are smooth over the width of a pixel.
            (let ((cover (max 0.0 (min 1.0 (- 0.5 (* size (shape-distance shape x y)))))))
              (when (plusp cover)
                (let ((sum (+ cover (* opacity (- 1.0 cover)))))
                  (setf color (mapcar (lambda (new old)
                                        (/ (+ (* cover new) (* opacity (- 1.0 cover) old)) sum))
                                      (first (last shape)) color)
                        opacity sum)))))
          (loop for part in (append color (list opacity))
                for index from (* 4 (+ column (* row size)))
                do (setf (aref pixels index) (max 0 (min 255 (round (* 255 part)))))))))))

(defun write-icon (file &optional (size 256))
  "Write the icon to FILE as a PNG image."
  (zpng:write-png (make-instance 'zpng:png :width size :height size
                                           :color-type :truecolor-alpha
                                           :image-data (icon-pixels size))
                  file))

(defparameter *icon-file* (asdf:system-relative-pathname "cloud-view" "assets/icon.png"))

;;; The window

(defun set-app-id ()
  "Have the next window say that it is the viewer's, so that the desktop can tell. Returns a
function that ends this."
  ;; Versions of SDL read different ones of these. Programs that are started later should
  ;; not get them.
  (let* ((names '("SDL_APP_ID" "SDL_VIDEO_WAYLAND_WMCLASS" "SDL_VIDEO_X11_WMCLASS"))
         (before (mapcar #'uiop:getenv names)))
    (dolist (name names) (setf (uiop:getenv name) *app-id*))
    (lambda ()
      (loop for name in names
            for value in before
            do (if value
                   (setf (uiop:getenv name) value)
                   #+sbcl (sb-posix:unsetenv name))))))

(defun set-window-icon (window &optional (size 128))
  "Give WINDOW the icon. Wayland takes it from the desktop entry instead."
  (let ((pixels (icon-pixels size)))
    (cffi:with-foreign-object (data :uint8 (length pixels))
      (dotimes (index (length pixels))
        (setf (cffi:mem-aref data :uint8 index) (aref pixels index)))
      ;; The masks are for bytes in the order red, green, blue, opacity.
      (let ((surface (sdl2-ffi.functions:sdl-create-rgb-surface-from
                      data size size 32 (* 4 size)
                      #+little-endian #x000000FF #-little-endian #xFF000000
                      #+little-endian #x0000FF00 #-little-endian #x00FF0000
                      #+little-endian #x00FF0000 #-little-endian #x0000FF00
                      #+little-endian #xFF000000 #-little-endian #x000000FF)))
        (sdl2-ffi.functions:sdl-set-window-icon window surface)
        (sdl2-ffi.functions:sdl-free-surface surface)))))

;;; The desktop entry

(defparameter *entry-mark* "X-Cloud-View=true" "The line that shows that an entry is ours.")

(defun desktop-entry-file ()
  (uiop:xdg-data-home "applications/" (concatenate 'string *app-id* ".desktop")))

(defun entry-string (text)
  "TEXT as the value of a key in a desktop entry."
  (when (find-if (lambda (char) (< (char-code char) 32)) text)
    (error "A desktop entry can't have ~S in it" text))
  (with-output-to-string (out)
    (loop for char across text
          do (when (char= char #\\) (write-char #\\ out))
             (write-char char out))))

(defun entry-argument (text)
  "TEXT as one argument in the command of a desktop entry."
  (entry-string (with-output-to-string (out)
                  (write-char #\" out)
                  (loop for char across text
                        do (cond ((find char "\"`$\\") (write-char #\\ out))
                                 ((char= char #\%) (write-char #\% out)))
                           (write-char char out))
                  (write-char #\" out))))

(defun desktop-entry (script icon sbcl)
  "The text of an entry that runs SCRIPT with the Lisp SBCL."
  (format nil "[Desktop Entry]~%Type=Application~%Name=Cloud View~%~
               Comment=See and profile Common Lisp projects~%~
               Exec=env ~A ~A~%Icon=~A~%StartupWMClass=~A~%Terminal=false~%~
               Categories=Development;~%Keywords=Lisp;Profiler;~%~A~%"
          (entry-argument (format nil "CLOUD_VIEW_SBCL=~A" sbcl)) (entry-argument script)
          (entry-string icon) *app-id* *entry-mark*))

(defun our-entry-p (file)
  (member *entry-mark* (uiop:read-file-lines file) :test #'string=))

(defun install-desktop-entry ()
  "Put the viewer among the user's applications. Returns the file."
  (let ((file (desktop-entry-file)))
    (when (and (probe-file file) (not (our-entry-p file)))
      (error "~A is not from Cloud View, so it was left alone" (uiop:native-namestring file)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string (desktop-entry
                     (uiop:native-namestring (asdf:system-relative-pathname "cloud-view"
                                                                            "cloud-view"))
                     (uiop:native-namestring *icon-file*)
                     #+sbcl sb-ext:*runtime-pathname* #-sbcl "sbcl")
                    out))
    file))

(defun remove-desktop-entry ()
  "Undo INSTALL-DESKTOP-ENTRY. Returns the file, or NIL if there was none."
  (let ((file (desktop-entry-file)))
    (when (and (probe-file file) (our-entry-p file))
      (delete-file file)
      file)))

(defun run-option (option)
  "Do what OPTION of the cloud-view script says, and return true, or NIL if it is none."
  (flet ((tell (control file) (format t "~?~%" control (list (uiop:native-namestring file)))))
    (cond ((equal option "--install")
           (tell "Wrote ~A. Cloud View is among your applications now, with its icon."
                 (install-desktop-entry))
           t)
          ((equal option "--uninstall")
           (let ((file (remove-desktop-entry)))
             (if file (tell "Removed ~A" file) (format t "There was nothing to remove.~%")))
           t))))
