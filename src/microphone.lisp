(in-package :ast-graph)

;;; The panel that chooses the microphone and the input volume. It shows how loud it is while
;;; one speaks, and what Parakeet or Whisper has understood, so that one can see at once whether a choice
;;; works. Nothing that is said while it is open does anything. The volume counts in the viewer
;;; only: other programs that use the microphone don't notice it.

(defparameter *volumes* '(10 15 20 30 40 50 60 80 100 125 150 200 250 300 400 500 650 800)
  "Per cent. 100 leaves the sound as it comes.")

(defparameter *quietest-shown* 10.0 "Where the meter begins, of 32767.")

(defstruct (microphone-panel (:include popup))
  (names '()))       ; NIL for what the system has chosen, and the others by name

(defun microphone-names ()
  "What SDL calls the microphones there are."
  (with-sound
    (loop for i below (sdl2-ffi.functions:sdl-get-num-audio-devices 1)
          for name = (sdl2-ffi.functions:sdl-get-audio-device-name i 1)
          when (stringp name) collect name)))

(defun chosen-microphone (app)
  (if (app-voice app) (voice-microphone (app-voice app)) (getf (voice-settings) :microphone)))

(defun chosen-volume (app)
  (if (app-voice app) (voice-volume (app-voice app)) (getf (voice-settings) :volume)))

(defun choose-microphone (app name)
  "Listen to the microphone called NAME, or with NIL to the one of the system, from now on."
  (save-voice-settings :microphone name)
  (when (app-voice app)
    (setf (voice-level (app-voice app)) nil
          (voice-microphone (app-voice app)) name)))

(defun set-volume (app volume)
  (save-voice-settings :volume volume)
  (when (app-voice app) (setf (voice-volume (app-voice app)) volume)))

(defun change-volume (app direction)
  "One step louder or, with -1 as the DIRECTION, quieter."
  (let ((now (chosen-volume app)))
    (set-volume app (or (if (plusp direction)
                            (find now *volumes* :test #'<)
                            (find now *volumes* :test #'> :from-end t))
                        now))))

(defun move-microphone (app panel step)
  (let* ((names (microphone-panel-names panel))
         (now (or (position (chosen-microphone app) names :test #'equal) 0)))
    (choose-microphone app (nth (max 0 (min (+ now step) (1- (length names)))) names))))

(defun describe-sound (voice)
  "What to do about how loud it is, or NIL, and whether that is a warning."
  (let ((level (voice-level voice)) (time (get-universal-time)))
    (cond ((voice-paused-p voice) "Paused: another window has the keyboard.")
          ((eq :thinking (voice-state voice)) "Writing down what you said...")
          ((null level) "Waiting for sound...")
          ((< (- time (voice-cut-off voice)) 3)
           (values "Too loud for the microphone. Turn it down in the system's sound settings." t))
          ((< (- time (voice-cut-off-here voice)) 3)
           (values "Too loud, the sound is cut off. Turn the volume down with -." t))
          ((> (- time (voice-last-sound voice)) 3)
           (values "Nothing at all comes from it. It may be turned off or muted." t))
          ((eq :hearing (voice-state voice)) "Good, this is loud enough to be heard.")
          (t "Speak now: the bar should pass the white line, and stay below in silence."))))

(defun microphone-panel-key (app panel key)
  "Do what KEY means in the panel. Returns NIL if it means nothing there."
  (flet ((key-p (&rest keys) (member key keys :test #'string=)))
    (cond ((key-p "C-n" "n" "<down>") (move-microphone app panel 1) t)
          ((key-p "C-p" "p" "<up>") (move-microphone app panel -1) t)
          ((key-p "+" "=" "<right>") (change-volume app 1) t)
          ((key-p "-" "<left>") (change-volume app -1) t)
          ((key-p "RET" "q" "ESC") (setf (app-popup app) nil) t))))

;;; Drawing it

(defun meter-place (level)
  "Where LEVEL is between 0 and 1 on the meter, which goes by decibels."
  (let ((all (log (/ 32767 *quietest-shown*))))
    (max 0.0 (min 1.0 (/ (log (/ (max level 1.0) *quietest-shown*)) all)))))

(defun clip-to-width (font text width)
  (loop while (and (plusp (length text)) (> (text-width font text) width))
        do (setf text (subseq text 0 (1- (length text)))))
  text)

(defun draw-microphone-panel (app panel)
  (let* ((font (app-font app)) (voice (app-voice app)) (names (microphone-panel-names panel))
         (chosen (chosen-microphone app)) (volume (chosen-volume app))
         (color (popup-color panel))
         (width (min 640 (- (app-width app) 8)))
         (rows (max 1 (min (length names) (floor (- (app-height app) 324) *line-height*))))
         (first (max 0 (min (- (or (position chosen names :test #'equal) 0) (floor rows 2))
                            (- (length names) rows))))
         (height (+ 214 (* rows *line-height*)))
         (x (max 4 (floor (- (app-width app) width) 2))) (y (+ *bar-height* 40)) (top (+ y 6))
         (left (+ x 90)) (long (- width 170)))
    (setf (popup-box panel) (list x y width height))
    (draw-box (1- x) (1- y) (+ width 2) (+ height 2) color 0.8)
    (draw-box x y width height '(0.09 0.10 0.16) 1.0)
    (add-region app x y width height #'identity)
    (draw-text font (popup-title panel) (+ x 10) top color)
    (incf top (+ 6 *line-height*))
    (loop for name in (nthcdr first names)
          repeat rows
          do (let ((name name) (this (equal name chosen)))
               (cond (this (draw-box (+ x 4) top (- width 8) *line-height* '(0.20 0.27 0.42) 1.0))
                     ((mouse-in-p app x top width (1- *line-height*))
                      (draw-box (+ x 4) top (- width 8) *line-height* '(0.15 0.17 0.26) 1.0)))
               (draw-text font (clip-to-width font (format nil "~:[   ~;>  ~]~A" this
                                                           (or name "What the system uses"))
                                              (- width 24))
                          (+ x 10) top (if this '(1.0 1.0 1.0) *text*))
               (add-region app x top width (1- *line-height*)
                           (lambda (app) (choose-microphone app name)))
               (incf top *line-height*)))
    (incf top 14)
    ;; How loud it is
    (draw-text font "Level" (+ x 10) top *text*)
    (draw-box left (+ top 3) long 14 '(0.20 0.21 0.28) 1.0)
    (when (and voice (voice-level voice))
      (let ((heard (meter-place (voice-level voice))) (needed (meter-place (voice-needed voice))))
        (draw-box left (+ top 3) (* heard long) 14
                  (cond ((>= heard 0.97) '(1.0 0.40 0.32)) ((>= heard needed) '(0.35 0.90 0.55))
                        (t '(0.35 0.55 0.48)))
                  1.0)
        (draw-box (+ left (* needed long)) top 2 20 '(1.0 1.0 1.0) 1.0)))
    (incf top (+ 8 *line-height*))
    ;; The volume
    (draw-text font "Volume" (+ x 10) top *text*)
    (draw-box left (+ top 3) long 14 '(0.20 0.21 0.28) 1.0)
    (let* ((last (1- (length *volumes*)))
           (place (or (position volume *volumes* :test #'<=) last)))
      (draw-box left (+ top 3) (* long (/ place last)) 14 '(0.45 0.62 0.95) 1.0)
      (add-region app left (- top 2) long 24
                  (lambda (app)
                    (set-volume app (nth (max 0 (min last (round (* last (- (app-mouse-x app) left))
                                                                 long)))
                                         *volumes*)))))
    (draw-text font (format nil "~D%" volume) (+ left long 12) top *text*)
    (incf top (+ 10 *line-height*))
    (multiple-value-bind (text warning) (if voice
                                            (describe-sound voice)
                                            "The microphone is off. C-c v turns it on.")
      (draw-text font (clip-to-width font text (- width 20)) (+ x 10) top
                 (if warning '(1.0 0.76 0.30) '(1.0 1.0 1.0)))
      (incf top (+ 4 *line-height*))
      (draw-text font (clip-to-width font (format nil "~@[Heard: ~A~]"
                                                  (and voice (voice-heard voice)))
                                     (- width 20))
                 (+ x 10) top *dim-text*)
      (incf top (+ 4 *line-height*))
      (draw-text font (clip-to-width font (describe-writer voice) (- width 20)) (+ x 10) top
                 *dim-text*)
      (incf top (+ 4 *line-height*))
      (draw-text font "Up and down choose, - and + set the volume, RET closes."
                 (+ x 10) top *dim-text*))))

(setf *command-group* "The view and everything else")

(defcommand choose-input ("C-c i") (app)
  "Choose the microphone and set the input volume"
  (let* ((found (microphone-names)) (chosen (chosen-microphone app))
         ;; What was chosen stays in the list while it is not plugged in.
         (names (append (list nil) found
                        (and chosen (not (member chosen found :test #'string=)) (list chosen)))))
    (setf (app-popup app)
          (make-microphone-panel
           :title "MICROPHONE" :color '(0.45 0.93 0.72) :x 60 :y 60 :names names
           :header (list (format nil "Input volume: ~D%" (chosen-volume app)))
           :lines (loop for name in names
                        collect (format nil "~:[ ~;>~] ~A" (equal name chosen)
                                        (or name "What the system uses")))))))
