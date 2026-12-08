(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.command-processing"
  :version "1.0.0"
  :depends-on ("eikonal.clim"
               "eikonal.clim.esa.utilities"
               "eikonal.clim.esa.minibuffer")
  :serial t
  :components
  ((:file "packages")
   (:file "command-processing")))

