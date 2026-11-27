;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CD1 WP4/WP6: offscreen raster device and its thin protocol.
(in-package #:eikonal.clim.raster-image.test)

(in-suite :eikonal.clim-raster-image)

(defun device-alpha (device x y)
  (ldb (byte 8 24) (eikonal.clim:device-pixel device x y)))

(defun device-rgb (device x y)
  (logand #xFFFFFF (eikonal.clim:device-pixel device x y)))

(defmacro with-device ((device &rest options) &body body)
  `(let ((,device (eikonal.clim.raster-image:make-raster-device ,@options)))
     (unwind-protect (progn ,@body)
       (unless (eikonal.clim.raster-image:raster-device-finished-p ,device)
         (ignore-errors (eikonal.clim:device-end ,device))))))

(test device.size-and-background
  "A device has a logical size, a scale and a cleared pixel image."
  (with-device (device :width 40 :height 30 :scale 2)
    (is (= 40 (eikonal.clim:device-width device)))
    (is (= 30 (eikonal.clim:device-height device)))
    (is (= 2 (eikonal.clim:device-scale device)))
    (is (= 80 (eikonal.clim:device-pixel-width device)))
    (is (= 60 (eikonal.clim:device-pixel-height device)))
    (is (= 255 (device-alpha device 0 0)))
    (is (= #xFFFFFF (device-rgb device 0 0)))))

(test device.draw-and-pixel-access
  "Drawing on DEVICE-MEDIUM lands in the device pixels; the scale applies."
  (with-device (device :width 40 :height 30 :scale 2)
    (eikonal.clim:draw-rectangle* (eikonal.clim:device-medium device)
                                  5 5 15 15 :filled t :ink eikonal.clim:+black+)
    ;; logical 5..15 at scale 2 covers pixels 10..30
    (is (zerop (device-rgb device 20 20)))
    (is (= #xFFFFFF (device-rgb device 2 2)))
    (is (zerop (device-rgb device 10 10)))
    (is (= #xFFFFFF (device-rgb device 40 40)))))

(test device.setf-pixel
  "DEVICE-PIXEL is a setf-able accessor at physical coordinates."
  (with-device (device :width 8 :height 8)
    (is (equal (setf (eikonal.clim:device-pixel device 3 4) #xFFFF0000)
               #xFFFF0000))
    (is (= #xFFFF0000 (eikonal.clim:device-pixel device 3 4)))))

(test device.clear
  "DEVICE-CLEAR paints the whole surface, optionally with an explicit ink."
  (with-device (device :width 8 :height 8)
    (eikonal.clim:draw-rectangle* (eikonal.clim:device-medium device)
                                  0 0 8 8 :filled t :ink eikonal.clim:+black+)
    (is (zerop (device-rgb device 4 4)))
    (eikonal.clim:device-clear device)
    (is (= #xFFFFFF (device-rgb device 4 4)))
    (eikonal.clim:device-clear device :ink eikonal.clim:+black+)
    (is (zerop (device-rgb device 4 4)))))

(test device.alpha-background
  "A transparent background keeps alpha 0; drawing writes over it."
  (with-device (device :width 8 :height 8 :background eikonal.clim:+transparent-ink+)
    (is (zerop (device-alpha device 0 0)))
    (eikonal.clim:draw-rectangle* (eikonal.clim:device-medium device)
                                  2 2 4 4 :filled t :ink eikonal.clim:+black+)
    (is (= 255 (device-alpha device 3 3)))))

(test device.end-snapshots-pixels
  "DEVICE-END returns a stable image with the same pixels and tears the port down."
  (let* ((device (eikonal.clim.raster-image:make-raster-device :width 10 :height 10))
         (medium (eikonal.clim:device-medium device)))
    (eikonal.clim:draw-rectangle* medium 2 2 8 8 :filled t :ink eikonal.clim:+black+)
    (let ((image (eikonal.clim:device-end device)))
      (is (typep image 'eikonal.clim.extensions:image-pattern))
      (is (= 10 (eikonal.clim:pattern-width image)))
      (is (= 10 (eikonal.clim:pattern-height image)))
      (is (zerop (device-rgb device 5 5)))
      (is (= #xFFFFFF (device-rgb device 0 0)))
      (is (eikonal.clim.raster-image:raster-device-finished-p device))
      ;; stable: a second call returns the same snapshot
      (is (eq image (eikonal.clim:device-end device))))))

(test device.recording-is-optional
  "The protocol reserves recording entry points; unsupported devices signal."
  (with-device (device :width 4 :height 4)
    (is (null (eikonal.clim:device-recording-p device)))
    (is (null (eikonal.clim:device-recorded-operations device)))
    (signals eikonal.clim:device-recording-unsupported
      (eikonal.clim:device-start-recording device))))
