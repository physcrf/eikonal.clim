;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; Device protocol (CD1 WP6).
;;;
;;; A DEVICE is a thin, backend-neutral handle on a drawing target.  The
;;; drawing itself still goes through the ordinary CLIM medium protocol; a
;;; device only adds the pieces an exporter needs and a window does not:
;;;
;;;   - a width/height/scale/background description,
;;;   - begin/end lifecycle,
;;;   - clear,
;;;   - direct pixel access (read and write),
;;;   - the finished image (a pattern),
;;;   - optional draw-operation recording (not implemented for now).
;;;
;;; The protocol deliberately has no page, font-subsetting, link or metadata
;;; concepts: those belong to eikonal.export, not to CLIM.
(in-package #:eikonal.clim.internals)

(define-condition device-error (error)
  ((device :initarg :device :reader device-error-device)
   (message :initarg :message :initform nil :reader device-error-message))
  (:report (lambda (condition stream)
             (format stream "Device error~@[: ~a~]."
                     (device-error-message condition)))))

(define-condition device-recording-unsupported (device-error)
  ()
  (:default-initargs :message "draw-operation recording is not implemented")
  (:documentation
   "Signaled by DEVICE-START-RECORDING on a device without a recorder.

Recording is an optional CD1 feature (WP6); the protocol reserves the entry
points so a future recorder does not change the exported surface."))

(defclass device ()
  ((width :initarg :width :reader device-width)
   (height :initarg :height :reader device-height)
   (scale :initarg :scale :initform 1 :reader device-scale
          :documentation "Device-pixel factor: one logical unit is this many pixels.")
   (background :initarg :background :initform nil :reader device-background
               :documentation "Ink used by DEVICE-CLEAR; NIL means the backend default."))
  (:documentation
   "A drawing target with an explicit size, scale and pixel access (CD1 WP6)."))

;;; Lifecycle and access

(defgeneric device-begin (device)
  (:documentation "Start drawing on DEVICE; idempotent.  Returns DEVICE."))

(defgeneric device-end (device)
  (:documentation
   "Finish drawing on DEVICE and return its final image (a pattern).

After this call the device owns a stable image; further drawing may be refused
by the backend."))

(defgeneric device-medium (device)
  (:documentation "The CLIM medium/stream to draw on for DEVICE."))

(defgeneric device-image (device)
  (:documentation
   "The current pixel image of DEVICE as an image pattern, or NIL before the
backend has allocated it."))

(defgeneric device-clear (device &key ink)
  (:documentation "Clear the whole device to INK (default: its background)."))

(defgeneric device-pixel (device x y)
  (:documentation
   "The 32-bit ARGB pixel at device-pixel coordinates (X, Y).

These are physical pixels: with DEVICE-SCALE 2 a logical coordinate X is at
pixel 2*X."))

(defgeneric (setf device-pixel) (value device x y)
  (:documentation "Write VALUE (a 32-bit ARGB pixel) at device pixel (X, Y)."))

(defgeneric device-finish-output (device)
  (:documentation "Flush pending drawing to the device's pixel image."))

(defgeneric device-pixel-width (device)
  (:documentation "Image width in physical pixels (DEVICE-WIDTH times scale)."))

(defgeneric device-pixel-height (device)
  (:documentation "Image height in physical pixels (DEVICE-HEIGHT times scale)."))

(defmethod device-pixel-width ((device device))
  (ceiling (* (device-width device) (device-scale device))))

(defmethod device-pixel-height ((device device))
  (ceiling (* (device-height device) (device-scale device))))

;;; Recording (optional; the protocol reserves the entry points).

(defgeneric device-recording-p (device)
  (:documentation "Is DEVICE recording draw operations?"))

(defgeneric device-recorded-operations (device)
  (:documentation "The recorded draw operations, oldest first, or NIL."))

(defgeneric device-start-recording (device)
  (:documentation "Start recording draw operations; unsupported devices signal
DEVICE-RECORDING-UNSUPPORTED."))

(defgeneric device-stop-recording (device)
  (:documentation "Stop recording and return the recorded operations."))

(defmethod device-recording-p ((device device))
  (declare (ignore device))
  nil)

(defmethod device-recorded-operations ((device device))
  (declare (ignore device))
  nil)

(defmethod device-start-recording ((device device))
  (error 'device-recording-unsupported :device device))

(defmethod device-stop-recording ((device device))
  (error 'device-recording-unsupported :device device))

;;; Default lifecycle: begin is a no-op, end flushes.

(defmethod device-begin ((device device))
  device)

(defmethod device-finish-output ((device device))
  (declare (ignore device))
  nil)
