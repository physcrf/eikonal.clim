;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2019 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;
;;; ---------------------------------------------------------------------------
;;;

(defpackage #:eikonal.clim.raster-image.test 
  (:use
   #:cl
   #:alexandria
   #:fiveam)

  (:export
   #:run-tests))

(in-package #:eikonal.clim.raster-image.test)

(def-suite* :eikonal.clim-raster-image)

(defun run-tests ()
  (run! :eikonal.clim-raster-image))
