(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.keyboard-macros"
  :version "1.0.0"
  :depends-on ("eikonal.clim"
               "eikonal.clim.esa.utilities"
               "eikonal.clim.esa.command-table-manipulation"
               "eikonal.clim.esa.command-processing")
  :serial t
  :components
  ((:file "packages")
   (:file "keyboard-macros")))
