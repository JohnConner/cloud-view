;;; Loads the viewer. See README.md.

(require :asdf)
(asdf:load-asd (merge-pathnames "cloud-view.asd" (or *load-truename* *default-pathname-defaults*)))
;; Quicklisp comes from the user's SBCL init file. Without it, ASDF has to find the
;; libraries.
(if (find-package :ql)
    (uiop:symbol-call :ql :quickload :cloud-view :silent t)
    (asdf:load-system :cloud-view))
