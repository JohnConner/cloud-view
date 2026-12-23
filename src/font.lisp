(in-package :ast-graph)

(defparameter *text* '(0.88 0.90 0.95))
(defparameter *dim-text* '(0.60 0.63 0.72))
(defparameter *echo-height* 26)

;;; Text for the overlay: the printable ASCII characters of a monospaced font,
;;; drawn once into a texture.

(defparameter *font-file*
  (asdf:system-relative-pathname "cloud-view" "assets/DejaVuSansMono.ttf"))
(defparameter *font-size* 14)
(defconstant +atlas-columns+ 16)

(defstruct font
  texture
  (cell-width 0) (cell-height 0)  ; size of one atlas cell in pixels
  (advance 0)                     ; distance between characters
  (atlas-width 0) (atlas-height 0))

(defun rasterize-font (size)
  "Returns a FONT without its texture, and the atlas as a vector of alpha bytes."
  (zpb-ttf:with-font-loader (loader *font-file*)
    (let* ((scale (/ size (float (zpb-ttf:units/em loader))))
           (advance (round (* scale (zpb-ttf:advance-width (zpb-ttf:find-glyph #\M loader)))))
           (ascent (ceiling (* scale (zpb-ttf:ascender loader))))
           (cell-width (+ advance 2))
           (cell-height (+ ascent 2 (ceiling (* scale (- (zpb-ttf:descender loader))))))
           (width (* cell-width +atlas-columns+))
           (height (* cell-height 6))
           (pixels (make-array (* width height) :element-type '(unsigned-byte 8)
                                                :initial-element 0)))
      (loop for code from 32 below 127
            for index from 0
            do (multiple-value-bind (row column) (floor index +atlas-columns+)
                 (let ((state (aa:make-state)))
                   (vectors:update-state
                    state
                    (paths-ttf:paths-from-glyph
                     (zpb-ttf:find-glyph (code-char code) loader)
                     :offset (paths:make-point (1+ (* column cell-width))
                                               (+ 1 ascent (* row cell-height)))
                     :scale-x scale :scale-y (- scale)))
                   (aa:cells-sweep
                    state
                    (lambda (x y alpha)
                      (when (and (< -1 x width) (< -1 y height))
                        (setf (aref pixels (+ x (* y width)))
                              (min 255 (abs alpha)))))))))
      (values (make-font :cell-width cell-width :cell-height cell-height :advance advance
                         :atlas-width width :atlas-height height)
              pixels))))

(defun make-gl-font (size)
  (multiple-value-bind (font pixels) (rasterize-font size)
    (let ((texture (gl:gen-texture)))
      (gl:bind-texture :texture-2d texture)
      (gl:pixel-store :unpack-alignment 1)
      (gl:tex-parameter :texture-2d :texture-min-filter :nearest)
      (gl:tex-parameter :texture-2d :texture-mag-filter :nearest)
      (gl:tex-image-2d :texture-2d 0 :alpha (font-atlas-width font) (font-atlas-height font)
                       0 :alpha :unsigned-byte pixels)
      (setf (font-texture font) texture)
      font)))

(defun text-width (font string)
  (* (font-advance font) (length string)))

(defun draw-text (font string x y color &optional (alpha 1.0))
  "Draw STRING with its top left corner at X, Y in window pixels."
  (destructuring-bind (r g b) color
    (gl:enable :texture-2d)
    (gl:bind-texture :texture-2d (font-texture font))
    (gl:color r g b alpha)
    (gl:begin :quads)
    (loop with w = (font-cell-width font)
          with h = (font-cell-height font)
          with du = (/ (float w) (font-atlas-width font))
          with dv = (/ (float h) (font-atlas-height font))
          for char across string
          for left from (round x) by (font-advance font)
          for top = (round y)
          for code = (if (< 31 (char-code char) 127) (char-code char) (char-code #\?))
          do (multiple-value-bind (row column) (floor (- code 32) +atlas-columns+)
               (let ((u (* column du)) (v (* row dv)))
                 (gl:tex-coord u v) (gl:vertex left top)
                 (gl:tex-coord (+ u du) v) (gl:vertex (+ left w) top)
                 (gl:tex-coord (+ u du) (+ v dv)) (gl:vertex (+ left w) (+ top h))
                 (gl:tex-coord u (+ v dv)) (gl:vertex left (+ top h)))))
    (gl:end)
    (gl:disable :texture-2d)))
