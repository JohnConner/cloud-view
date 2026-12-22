(defsystem "outer"
  :depends-on ("inner" "not-installed-anywhere")
  :serial t
  :components ((:file "package") (:file "main")))
