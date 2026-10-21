(in-package #:asdf-user)

(defsystem "eikonal.mcclim.raster.image"
  :depends-on ("eikonal.clim.core" ; for CLIMB:FILE-DESTINATION, CLIMB:REGISTER-OUTPUT-DESTINATION-TYPE
               "eikonal.mcclim.render")
  :serial t
  :components ((:file "package")
               (:file "sheets")
               (:file "port")
               (:file "output-to-image")
               (:file "output-destination"))
  :in-order-to ((test-op (test-op "eikonal.mcclim.raster.image/test"))))

(defsystem "eikonal.mcclim.raster.image/test"
  :depends-on ("eikonal.mcclim.raster.image"
               "fiveam"
               "eikonal.mcclim/test.util")
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "smoke")
                             (:file "output-to-image")
                             (:file "output-destination"))))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:mcclim-raster-image.test '#:run-tests)))
