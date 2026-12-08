(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.standard-key-bindings"
  :version "1.0.0"
  :depends-on ("eikonal.clim"
               "eikonal.clim.esa.command-table-manipulation"
               "eikonal.clim.esa.frame"
               "eikonal.clim.esa.minibuffer")
  :serial t
  :components
  ((:file "packages")
   (:file "standard-key-bindings")))
