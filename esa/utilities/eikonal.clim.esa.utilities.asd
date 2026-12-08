(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.utilities"
  :version "1.0.0"
  :depends-on ("eikonal.clim")
  :serial t
  :components
  ((:file "packages")
   (:file "utils")
   (:file "build-menu")
   (:file "define-menu-table")
   (:file "name-mixin")
   (:file "gesture-name")))
