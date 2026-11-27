(in-package #:asdf-user)

(defsystem "eikonal.clim.raster-image"
  :depends-on ("eikonal.clim.core" ; for CLIMB:FILE-DESTINATION, CLIMB:REGISTER-OUTPUT-DESTINATION-TYPE
               "eikonal.clim.render")
  :serial t
  :components ((:file "package")
               (:file "sheets")
               (:file "port")
               (:file "output-to-image")
               (:file "output-destination")
               ;; CD1 WP4/WP6: persistent offscreen device with pixel access.
               (:file "device"))
  :in-order-to ((test-op (test-op "eikonal.clim.raster-image/test"))))

(defsystem "eikonal.clim.raster-image/test"
  :depends-on ("eikonal.clim.raster-image"
               ;; Bitmap writers live in the bitmaps extension (opticl);
               ;; OUTPUT-DESTINATION.SMOKE writes a PNG.
               "eikonal.clim.bitmaps"
               "fiveam"
               "eikonal.clim/test.util")
  :components ((:module "test"
                :serial t
                :components ((:file "package")
                             (:file "smoke")
                             (:file "output-to-image")
                             (:file "output-destination")
                             (:file "device"))))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:eikonal.clim.raster-image.test '#:run-tests)))
