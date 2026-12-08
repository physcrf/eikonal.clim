(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.frame"
  :version "1.0.0"
  :depends-on ("eikonal.clim"
               "eikonal.clim.esa.command-processing"
               "eikonal.clim.esa.pane")
  :serial t
  :components
  ((:file "packages")
   (:file "query")
   (:file "frame-mixin")))
