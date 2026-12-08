(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.buffer"
  :version "1.0.0"
  :depends-on ("eikonal.clim"
               "eikonal.clim.esa.utilities")
  :serial t
  :components
  ((:file "packages")
   (:file "buffer")))
