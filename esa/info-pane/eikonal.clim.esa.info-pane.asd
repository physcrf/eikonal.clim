(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa.info-pane"
  :version "1.0.0"
  :depends-on ("eikonal.clim")
  :serial t
  :components
  ((:file "packages")
   (:file "info-pane")))
