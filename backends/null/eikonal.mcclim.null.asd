(in-package #:asdf-user)

(defsystem "eikonal.mcclim.null"
  :depends-on ("eikonal.clim.core")
  :components
  ((:file "package")
   (:file "port" :depends-on ("package"))
   (:file "medium" :depends-on ("port" "package"))
   (:file "graft" :depends-on ("port" "package"))
   (:file "frame-manager" :depends-on ("medium" "port" "package"))))
