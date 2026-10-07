(in-package #:eikonal.mcclim.sdl2)

(define-sdl2-request sdl2-get-num-video-displays ()
  (eikonal.sdl2.ffi.functions:sdl-get-num-video-displays))

(define-sdl2-request sdl2-get-display-name (index)
  (eikonal.sdl2.ffi.functions:sdl-get-display-name index))

;;; The DPI reported by the video driver is used to scale the fonts and to
;;; compute the graft units (i.e graft-width :inches), hence a nonsense value
;;; breaks the frame layout. SDL_GetDisplayDPI is not supported by every
;;; driver (the offscreen and the dummy driver report "That operation is not
;;; supported") and in that case the out parameter is left untouched, so the
;;; value read from the foreign memory is unrelated to the display.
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

(define-sdl2-request sdl2-get-display-dpi (index)
  (cffi:with-foreign-objects ((ddpi :float))
    ;; The last three are set to diag/hori/vert DPI.
    (let ((dpi (if (minusp (eikonal.sdl2.ffi.functions:sdl-get-display-dpi
                           index ddpi nil nil))
                   nil
                   (cffi:mem-ref ddpi :float))))
      (cond ((plausible-display-dpi-p dpi)
             dpi)
            (t
             (log:debug "The display ~s doesn't report a usable DPI (~s), ~
                         assuming ~s."
                        index dpi *fallback-display-dpi*)
             *fallback-display-dpi*)))))

;;; Not useful (usually [always?] returns :UNKNOWN).
(define-sdl2-request sdl2-get-display-orientation (index)
  (autowrap:enum-key 'display-orientation
   (eikonal.sdl2.ffi.functions:sdl-get-display-orientation index)))

(define-sdl2-request sdl2-get-display-bounds (index)
  (plus-c:c-with ((rect eikonal.sdl2.ffi:sdl-rect))
    (eikonal.sdl2.ffi.functions:sdl-get-display-bounds index (rect plus-c:&))
    (let ((x (plus-c:c-ref rect eikonal.sdl2.ffi:sdl-rect :x))
          (y (plus-c:c-ref rect eikonal.sdl2.ffi:sdl-rect :y))
          (w (plus-c:c-ref rect eikonal.sdl2.ffi:sdl-rect :w))
          (h (plus-c:c-ref rect eikonal.sdl2.ffi:sdl-rect :h)))
      (list x y w h))))

(defclass sdl2-graft (graft)
  ((dpi :accessor display-dpi :initarg :dpi)))

(defmethod print-object ((self sdl2-graft) stream)
  (print-unreadable-object (self stream :type t :identity nil)
    (format stream ":dpi ~a" (display-dpi self))))

;;; XXX :native-region?
(defmethod climb:make-graft ((port sdl2-port) &key orientation units)
  (let ((region (apply #'make-bounding-rectangle 
                       (sdl2-get-display-bounds 0 :synchronize t)))
        (density (sdl2-get-display-dpi 0 :synchronize t)))
    (make-instance 'sdl2-graft :port port
                               :region region
                               :orientation orientation
                               :units units
                               :dpi density)))

(defun update-graft-region (graft)
  (let ((bounds (sdl2-get-display-bounds 0 :synchronize t)))
    (setf (rectangle-edges* (sheet-region graft)) (values-list bounds))))

(defmethod graft-width ((graft sdl2-graft) &key (units :device))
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

(defmethod graft-height ((graft sdl2-graft) &key (units :device))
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
