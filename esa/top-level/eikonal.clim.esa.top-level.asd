(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.top-level"
  :version "1.0.0"
  :depends-on ("eikonal.clim"
               "eikonal.clim.esa.utilities"
               "eikonal.clim.esa.command-processing"
               "eikonal.clim.esa.minibuffer"
               "eikonal.clim.esa.frame"
               "eikonal.clim.esa.command-parser")
  :serial t
  :components
  ((:file "packages")
   (:file "top-level")))
