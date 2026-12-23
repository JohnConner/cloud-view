(defsystem "cloud-view"
  :description "Navigable 3D view of a Common Lisp project, one package cloud at a time."
  :author "James Price"
  :version "0.2.0"
  :depends-on ("sdl2" "cl-opengl" "eclector" "cl-ppcre" "bordeaux-threads"
               "zpb-ttf" "cl-vectors" "cl-paths-ttf" "zpng"
               "usocket" "babel" (:feature :sbcl (:require "sb-posix"))
               (:feature :sbcl (:require "sb-bsd-sockets")))
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "reader")
               (:file "system")
               (:file "project")
               (:file "graph")
               (:file "emacs")
               (:file "profile")
               (:file "compare")
               (:static-file "profile-runner.lisp")
               (:file "font")
               (:file "app")
               (:file "circle")
               (:file "marks")
               (:file "keys")
               (:static-file "asdf-facts.lisp")
               (:file "check")
               (:static-file "value-printer.lisp")
               (:file "variable")
               (:static-file "tracer.lisp")
               (:file "trace")
               (:file "preview")
               (:file "bookmarks")
               (:file "search")
               (:file "path")
               (:file "classes")
               (:file "unused")
               (:file "coverage")
               (:file "impact")
               (:file "packages")
               (:file "inside")
               (:file "errors")
               (:file "layout")
               (:file "playback")
               (:file "help")
               (:file "listen")
               (:file "changes")
               (:file "render")
               (:file "image")
               (:file "icon")
               (:file "viewer"))
  :in-order-to ((test-op (test-op "cloud-view/tests"))))

(defsystem "cloud-view/tests"
  :depends-on ("cloud-view" "fiveam")
  :pathname "tests/"
  :components ((:file "tests"))
  :perform (test-op (o c)
             (unless (symbol-call :ast-graph/tests :run-suite)
               (error "cloud-view tests failed"))))
