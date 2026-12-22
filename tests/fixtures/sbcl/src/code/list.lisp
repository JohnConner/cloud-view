(in-package "SB-IMPL")

(defun mapcar (function list) (map1 function list))
(defun map1 (function list) (car list))
(define-load-time-global *some-table* nil)
