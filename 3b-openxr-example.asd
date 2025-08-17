
(defsystem 3b-openxr-example
  :description "examples for 3b-openxr"
  :depends-on (cffi glop cl-opengl sb-cga 3b-openxr)
  :serial t
  :license "MIT"
  :author "Bart Botta <00003b at gmail.com>"
  :components ((:file "test-package")
               (:file "math")
               (:file "test")))

#++
(ql:quickload '3b-openxr-example)
