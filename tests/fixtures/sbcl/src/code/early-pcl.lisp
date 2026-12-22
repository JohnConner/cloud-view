(in-package "SB-PCL")
(!defgeneric something (x))
(defun user (x) (sb-impl::map1 x (mapcar x x)))
