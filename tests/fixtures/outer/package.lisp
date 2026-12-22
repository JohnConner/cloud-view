(defpackage :outer
  (:use :cl :inner)
  (:local-nicknames (:i :inner))
  (:export #:run))
