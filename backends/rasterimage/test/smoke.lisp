;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2019 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;
;;; ---------------------------------------------------------------------------
;;;

(in-package #:eikonal.clim.raster-image.test)

(in-suite :eikonal.clim-raster-image)

(test smoke
  "Smoke test for the raster image backend."
  (loop for i from 1
        for filename = (format nil "raster-image-test-~D.png" i)
        for page in eikonal.clim.test.util:*all-test-pages*
        do (finishes
             (clime:with-output-to-drawing-stream (stream :raster filename)
               (funcall page stream)))))
