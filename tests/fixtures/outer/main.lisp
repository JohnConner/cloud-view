(in-package :outer)

(defvar *count* 0)

(defun helper (x)
  (incf *count* x))

(defun run ()
  (with-thing (thing)
    (helper (i:measure thing))))

(defun broken-syntax () #?"unknown reader macro ${x}")

(defmethod draw ((shape circle) (n (eql 3)) &key) shape)
