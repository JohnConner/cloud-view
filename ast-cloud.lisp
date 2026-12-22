;;; Loads the viewer. See README.md.

#-quicklisp
(let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
  (when (probe-file setup) (load setup)))

(require :asdf)
(asdf:load-asd (merge-pathnames "cloud-view.asd" (or *load-truename* *default-pathname-defaults*)))
(ql:quickload :cloud-view :silent t)
