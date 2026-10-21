(in-package #:asdf-user)

(defsystem "eikonal.clim.render"
  :description "Support for raster images CLIM."
  :depends-on ("alexandria"
               "cl-vectors"
               "eikonal.clim.core"
               "eikonal.clim.fonts/truetype")
  :serial t
  :components ((:file "package")
               (:file "types")
               (:file "utilities")
               (:file "image")
               (:file "vectors")
               (:module "render"
                :serial t
                :components ((:file "prim-arc")))
               (:module "backend"
                :serial t
                :components ((:file "mirror")
                             (:file "medium")
                             (:file "pixmap")
                             (:file "port")))))
