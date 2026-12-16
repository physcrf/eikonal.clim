(in-package #:eikonal.clim.sdl3)

(define-sdl3-request sdl3-get-displays ()
  (plus-c:c-with ((n :int))
    (let ((ids (eikonal.clim.sdl3.ffi.functions:sdl-get-displays (n plus-c:&))))
      (unwind-protect
           (loop for index below n
                 collect (cffi:mem-aref (autowrap:ptr ids) :uint32 index))
        (eikonal.clim.sdl3.ffi.functions:sdl-free ids)))))

(define-sdl3-request sdl3-primary-display-id ()
  (eikonal.clim.sdl3.ffi.functions:sdl-get-primary-display))

(define-sdl3-request sdl3-get-display-name (display-id)
  (eikonal.clim.sdl3.ffi.functions:sdl-get-display-name display-id))

;;; SDL3 removed SDL_GetDisplayDPI. The display content scale is a scale
;;; factor (1.0 usually means 96 DPI), not a DPI value, so we convert it and
;;; keep a fallback for drivers which don't provide a plausible scale.
(defparameter *fallback-display-dpi* 96.0
  "The DPI assumed when the video driver doesn't report a plausible value.")

(defparameter *minimum-display-dpi* 24.0
  "The smallest DPI that is still considered plausible. Values below this
threshold are rejected, because a driver may report zero or leave the out
parameter untouched (the value may be a denormal float).")

(defparameter *maximum-display-dpi* 1000.0
  "The largest DPI that is still considered plausible.")

(defun plausible-display-dpi-p (dpi)
  "Return true when DPI is a value that may come from a real display. The
range check rejects a NaN as well (all comparisons with a NaN are false)."
  (and (realp dpi)
       (<= *minimum-display-dpi* dpi *maximum-display-dpi*)))

;;; The DPI used by the ports to compute the layout metrics (i.e the font
;;; scaling). The frame is allocated in window coordinates and scaled to the
;;; drawable when it is presented (by the software and by the hardware
;;; renderer), so the metrics must not depend on the physical DPI of the
;;; display - otherwise the scale factor of the display is applied twice: the
;;; panes are laid out for the physical resolution and then scaled up again.
(defparameter *metrics-dpi* 72.0
  "The DPI used by the ports to compute the layout metrics.")

(define-sdl3-request sdl3-get-display-dpi (display-id)
  (let* ((scale (eikonal.clim.sdl3.ffi.functions:sdl-get-display-content-scale
                 display-id))
         (dpi (and (realp scale) (plusp scale) (* 96.0 scale))))
    (cond ((plausible-display-dpi-p dpi)
           dpi)
          (t
           (log:debug "The display ~s doesn't report a usable content scale ~
                       (~s), assuming ~s DPI."
                      display-id scale *fallback-display-dpi*)
           *fallback-display-dpi*))))

;;; Not useful (usually [always?] returns :UNKNOWN).
(define-sdl3-request sdl3-get-display-orientation (display-id)
  (autowrap:enum-key 'display-orientation
   (eikonal.clim.sdl3.ffi.functions:sdl-get-current-display-orientation
    display-id)))

(define-sdl3-request sdl3-get-display-bounds (display-id)
  (plus-c:c-with ((rect eikonal.clim.sdl3.ffi:sdl-rect))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-get-display-bounds
      display-id (rect plus-c:&)))
    (let ((x (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :x))
          (y (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :y))
          (w (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :w))
          (h (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :h)))
      (list x y w h))))

(defclass sdl3.graft (graft)
  ((dpi :accessor display-dpi :initarg :dpi)))

(defmethod print-object ((self sdl3.graft) stream)
  (print-unreadable-object (self stream :type t :identity nil)
    (format stream ":dpi ~a" (display-dpi self))))

;;; XXX :native-region?
(defmethod climb:make-graft ((port sdl3.port) &key orientation units)
  (let* ((display-id (sdl3-primary-display-id :synchronize t))
         (region (apply #'make-bounding-rectangle
                        (sdl3-get-display-bounds display-id :synchronize t)))
         (density (sdl3-get-display-dpi display-id :synchronize t)))
    (make-instance 'sdl3.graft :port port
                               :region region
                               :orientation orientation
                               :units units
                               :dpi density)))

(defun update-graft-region (graft)
  (let* ((display-id (sdl3-primary-display-id :synchronize t))
         (bounds (sdl3-get-display-bounds display-id :synchronize t)))
    (setf (rectangle-edges* (sheet-region graft)) (values-list bounds))))

(defmethod graft-width ((graft sdl3.graft) &key (units :device))
  (case units
    (:screen-sized 1)
    (:device (bounding-rectangle-width (sheet-region graft)))
    (:inches
     (/ (bounding-rectangle-width (sheet-region graft))
        (display-dpi graft)))
    (:millimeters
     (* 25.4
        (/ (bounding-rectangle-width (sheet-region graft))
           (display-dpi graft))))))

(defmethod graft-height ((graft sdl3.graft) &key (units :device))
  (case units
    (:screen-sized 1)
    (:device (bounding-rectangle-height (sheet-region graft)))
    (:inches
     (/ (bounding-rectangle-height (sheet-region graft))
        (display-dpi graft)))
    (:millimeters
     (* 25.4
        (/ (bounding-rectangle-height (sheet-region graft))
           (display-dpi graft))))))
