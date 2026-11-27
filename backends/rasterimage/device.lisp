;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; Offscreen raster device (CD1 WP4/WP6).
;;;
;;; A persistent drawing target built on the raster-image backend.  Unlike
;;; WITH-OUTPUT-TO-DRAWING-STREAM it keeps the port/medium alive between
;;; calls, exposes pixel access and can be finished into a stable image.
;;;
;;; Drawing happens on (DEVICE-MEDIUM device) with ordinary CLIM calls.  The
;;; logical size is (DEVICE-WIDTH, DEVICE-HEIGHT); the image is
;;; DEVICE-SCALE times larger in each direction.  Pixels are addressed in
;;; physical coordinates by DEVICE-PIXEL.
(in-package #:eikonal.clim.raster-image)

(defvar *raster-device-counter* 0
  "Makes every device's server path unique so FIND-PORT never shares a port.")

(defvar *raster-device-live-counter* 0
  "Devices created but not yet DEVICE-ENDed.

EX3.2 uses it to prove that repeated SVG exports release their font/record
devices instead of leaking ports; DEVICE-END is idempotent, so this only
decrements on the first end.")

(defclass raster-device (device)
  ((port :initarg :port :reader raster-device-port)
   (sheet :initarg :sheet :reader raster-device-sheet)
   (stream :initarg :stream :reader raster-device-stream)
   (medium :initarg :medium :reader raster-device-medium)
   (image :initform nil :accessor %device-image)
   (finished-p :initform nil :accessor raster-device-finished-p))
  (:documentation
   "An offscreen raster target: a port, a stream and an ARGB image."))

(defun make-raster-device (&key (width 400) (height 400) (scale 1) background)
  "Create an offscreen device WIDTH x HEIGHT logical units.

SCALE multiplies the physical pixel size (a 2 means 2x2 pixels per unit).
BACKGROUND is the ink used by DEVICE-CLEAR (default white).  Drawing uses
logical coordinates; DEVICE-PIXEL uses physical ones."
  (check-type width (real 1))
  (check-type height (real 1))
  (check-type scale (real 1))
  (let* ((pixel-width (ceiling (* width scale)))
         (pixel-height (ceiling (* height scale)))
         (port (find-port :server-path
                          (list :raster
                                :num-pages (incf *raster-device-counter*)
                                :width pixel-width
                                :height pixel-height)))
         (graft (find-graft :port port))
         (sheet (make-raster-top-level-sheet port))
         (stream (make-raster-image-stream port)))
    (sheet-adopt-child sheet stream)
    (sheet-adopt-child graft sheet)
    (change-space-requirements stream :width pixel-width :height pixel-height)
    ;; SHEET-MEDIUM allocates a medium for the dynamic scope of a drawing
    ;; call only; a device needs one for its whole lifetime, so allocate and
    ;; engraft it explicitly and keep it until DEVICE-END.
    (let ((medium (allocate-medium port stream)))
      (engraft-medium medium port stream)
      (setf (medium-background medium) (or background +white+))
      (unless (= scale 1)
        (setf (medium-transformation medium)
              (make-scaling-transformation scale scale)))
      (let ((device (make-instance 'raster-device
                                   :width width :height height :scale scale
                                   :background background
                                   :port port :sheet sheet :stream stream
                                   :medium medium)))
        (setf (%device-image device) (image-mirror-image sheet))
        (device-clear device)
        (incf *raster-device-live-counter*)
        device))))

(defmethod device-medium ((device raster-device))
  "The engrafted medium to draw on; it stays valid until DEVICE-END."
  (raster-device-medium device))

(defmethod device-begin ((device raster-device))
  (device-finish-output device)
  device)

(defmethod device-finish-output ((device raster-device))
  (medium-finish-output (device-medium device))
  (when (null (%device-image device))
    (setf (%device-image device)
          (image-mirror-image (raster-device-sheet device))))
  device)

(defmethod device-image ((device raster-device))
  "The current image pattern; after DEVICE-END this is a stable copy."
  (%device-image device))

(defmethod device-clear ((device raster-device) &key ink)
  (let ((medium (device-medium device)))
    (setf (medium-background medium)
          (or ink (device-background device) +white+))
    ;; MEDIUM-CLEAR-AREA is not one of the transform-coordinates primitives:
    ;; it expects the sheet's device coordinates, so pass physical pixels.
    (medium-clear-area medium 0 0
                       (device-pixel-width device)
                       (device-pixel-height device)))
  (setf (%device-image device)
        (image-mirror-image (raster-device-sheet device)))
  (device-finish-output device))

(defun %copy-pixel-array (array)
  "Copy a two-dimensional pixel array (arrays are not CL sequences)."
  (let* ((dimensions (array-dimensions array))
         (height (first dimensions))
         (width (second dimensions))
         (copy (make-array dimensions :element-type (array-element-type array))))
    (dotimes (y height copy)
      (dotimes (x width)
        (setf (aref copy y x) (aref array y x))))))

(defun %device-array (device)
  (let ((image (device-image device)))
    (unless image
      (error 'device-error :device device :message "device has no image yet"))
    (eikonal.clim.extensions:pattern-array image)))

(defmethod device-pixel ((device raster-device) x y)
  (aref (%device-array device) y x))

(defmethod (setf device-pixel) (value (device raster-device) x y)
  (setf (aref (%device-array device) y x) value))

(defmethod device-end ((device raster-device))
  "Finish the device: flush, snapshot the pixels, tear the port down."
  (unless (raster-device-finished-p device)
    (device-finish-output device)
    (let* ((image (device-image device))
           (raw (and image (eikonal.clim.extensions:pattern-array image)))
           (array (and raw (%copy-pixel-array raw)))
           (snapshot (and array (make-instance 'eikonal.clim.extensions:image-pattern :array array)))
           (graft (find-graft :port (raster-device-port device)))
           (port (raster-device-port device)))
      (let ((medium (raster-device-medium device)))
        (ignore-errors (degraft-medium medium port (raster-device-stream device)))
        (ignore-errors (deallocate-medium port medium)))
      (when (and graft (raster-device-sheet device))
        (ignore-errors
          (sheet-disown-child graft (raster-device-sheet device))))
      (ignore-errors (destroy-port port))
      (setf (%device-image device) snapshot)
      (decf *raster-device-live-counter*)
      (setf (raster-device-finished-p device) t)))
  (device-image device))
