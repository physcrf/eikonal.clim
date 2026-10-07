(in-package #:eikonal.mcclim.sdl2)

;;; A complete sheet should subclass basic-sheet and pick its mixins:
;;;
;;;   Input protocol (xor):
;;;
;;;     standard-sheet-input-mixin
;;;     delegate-sheet-input-mixin
;;;     immediate-sheet-input-mixin
;;;     sheet-mute-input-mixin
;;;
;;;   Output protocol:
;;;
;;;     standard-sheet-output-mixin xor sheet-mute-output-mixin
;;;     sheet-with-medium-mixin
;;;         permanent-medium-sheet-output-mixin
;;;         temporary-medium-sheet-output-mixin
;;;
;;;   Genealogy:
;;;
;;;     sheet-parent-mixin
;;;     sheet-leaf-mixin xor sheet-single-child-mixin xor sheet-multiple-child-mixin
;;;
;;;   Repainting (xor): [clim-repainting-mixin is a default]
;;;
;;;     standard-repainting-mixin
;;;     immediate-repainting-mixin
;;;     sheet-mute-repainting-mixin
;;;
;;;   Geometry (xor):
;;;
;;;     sheet-identity-transformation-mixin
;;;     sheet-translation-mixin
;;;     sheet-y-inverting-transformation-mixin
;;;     sheet-transformation-mixin
;;;
;;;   Windowing (zero or more, may be mixed, the order of mixins is important)
;;;
;;;     top-level-sheet-mixin
;;;     unmanaged-sheet-mixin
;;;     mirrored-sheet-mixin
;;;

(defun %glider-pattern ()
  "The icon displayed by the test sheet.

The asset is borrowed from CLIM-EXAMPLES, so it may be unavailable - the
system may be loaded when only the backend is registered, or the PNG decoder
may not be loaded. Then the sheet is displayed without an icon instead of
failing the whole system."
  (handler-case
      (let ((component (asdf:find-component "clim-examples"
                                            '("images" "glider.png"))))
        (when component
          (make-pattern-from-bitmap-file (asdf:component-pathname component))))
    (error (condition)
      (log:warn "Can't load the glider icon: ~a" condition)
      nil)))

(defvar *glider* (%glider-pattern))

(defclass plain-sheet (;; repainting
                       immediate-repainting-mixin
                       ;; input
                       immediate-sheet-input-mixin
                       ;; output
                       permanent-medium-sheet-output-mixin
                       ;temporary-medium-sheet-output-mixin
                       ;sheet-with-medium-mixin
                       ;sheet-mute-output-mixin
                       ;; geometry
                       sheet-transformation-mixin
                       ;; genealogy
                       sheet-parent-mixin
                       sheet-leaf-mixin
                       ;; windowing
                       top-level-sheet-mixin
                       mirrored-sheet-mixin
                       ;; the base class
                       basic-sheet)
  ()
  (:default-initargs :icon *glider*
                     :pretty-name "McCLIM Test Sheet"
                     :region (make-rectangle* -200 -200 200 200)
                     :transformation (make-scaling-transformation 2 2)))

(defmethod handle-event ((sheet plain-sheet) event)
  (log:info "Unhandled event ~s has arrived." (class-name (class-of event))))

(defvar *title* "McCLIM Test Sheet")
(defvar *extra* nil)

(defun update-title (sheet)
  (setf (sheet-pretty-name sheet)
        (format nil "~a ~{~s~^ ~}" *title* *extra*)))

(defun open-plain-sheet (path args &optional restartp)
  (let ((port (apply #'find-port :server-path path args)))
    (when restartp
      (restart-port port))
    (let ((sheet (make-instance 'plain-sheet))
          (graft (find-graft :port port)))
      (sheet-adopt-child graft sheet)
      (enable-mirror port sheet)
      sheet)))

(defun close-plain-sheet (sheet)
  (sheet-disown-child (graft sheet) sheet)
  nil)

(defmethod handle-event ((sheet plain-sheet) (event window-manager-delete-event))
  (destroy-mirror (port sheet) sheet))

(defmethod handle-event ((sheet plain-sheet) (event window-repaint-event))
  (dispatch-repaint sheet (window-event-region event)))

(defmethod handle-repaint ((sheet plain-sheet) region)
  (log:info "Repainting a sheet ~s on region ~s." sheet  region))

;;; It may be surprising that nobody updates SHEET-MIRROR-GEOMETRY but
;;; HANDLE-SDL2-WINDOW-EVENT gets correct values. This is because of a
;;; HANDLE-EVENT :BEFORE method specialized to MIRRORED-SHEET-MIXIN in core.
;;; Whether that method stays depends on how we resolve the FIXME above.

(defmethod handle-event ((sheet plain-sheet) (event window-configuration-event))
  (with-bounding-rectangle* (x1 y1 x2 y2 :width w :height h)
                            (window-event-native-region event)
    (let ((climi::*configuration-event-p* sheet))
      (let ((new-transformation (make-translation-transformation x1 y1))
            (new-region (make-bounding-rectangle 0 0 w h)))
        ;; This indirectly modifies the native region.
        (climi::%set-sheet-region-and-transformation sheet new-region new-transformation)))
    (log:info "Window configuration [~s ~s ~s ~s] (~s x ~s)" x1 y1 x2 y2 w h)
    (setf (getf *extra* :dims)
          (format nil "[~s ~s ~s ~s] (~s x ~s)" x1 y1 x2 y2 w h))
    (update-title sheet)))

(defmethod handle-event ((sheet plain-sheet) (event window-manager-focus-event))
  (log:info "Changing the keyboard focus to ~s" sheet)
  (setf (port-keyboard-input-focus (port sheet)) sheet))

(defmethod handle-event ((sheet plain-sheet) (event pointer-enter-event))
  (log:info "Pointer enters ~s" sheet)
  (setf (getf *extra* :pointer) "y")
  (update-title sheet))

(defmethod handle-event ((sheet plain-sheet) (event pointer-exit-event))
  (log:info "Pointer leaves ~s" sheet)
  (setf (getf *extra* :pointer) "n")
  (update-title sheet))

(defmethod handle-event ((sheet plain-sheet) (event key-press-event))
  (log:info "Key press ~s" event)
  (setf (getf *extra* :key) (keyboard-event-key-name event))
  (update-title sheet))

(defmethod handle-event ((sheet plain-sheet) (event key-release-event))
  (log:info "Key release ~s" event)
  (setf (getf *extra* :key) nil)
  (update-title sheet))

#+ (or)
(defmethod handle-event ((sheet plain-sheet) (event text-input-event))
  (log:info "Text input ~s" (text-input-event-string event))
  (setf (getf *extra* :str) (text-input-event-string event))
  (when (string= " " (text-input-event-string event))
    (repaint-sheet sheet +everywhere+))
  (update-title sheet))

(defmethod handle-event ((sheet plain-sheet) (event pointer-motion-event))
  (setf (getf *extra* :pointer)
        (format nil "ptr+~s [~s ~s]"
                (event-modifier-state event)
                (pointer-event-x event)
                (pointer-event-y event)))
  (update-title sheet))

(defmethod handle-event ((sheet plain-sheet) (event pointer-scroll-event))
  (setf (getf *extra* :pointer)
        (format nil "scr+~s [~s ~s]"
                (event-modifier-state event)
                (pointer-event-delta-x event)
                (pointer-event-delta-y event)))
  (update-title sheet))

(defparameter *angle* 0)

(defmethod handle-event ((sheet plain-sheet) (event pointer-button-press-event))
  (log:info "Button pressed on ~s" sheet)
  (setf (getf *extra* :pointer)
        (format nil "bdn+~s ~s"
                (event-modifier-state event)
                (pointer-event-button event)))
  (update-title sheet)
  (let ((now (get-internal-real-time))
        (cnt 360))
    (dotimes (i 36)
      (incf *angle* 10)
      (setf *angle* (mod *angle* 360))
      (dispatch-repaint sheet +everywhere+))
    (let ((sec (/ (- (get-internal-real-time) now)
                  internal-time-units-per-second)))
      (log:info "animation fps ~a" (float (/ cnt sec))))))

(defmethod handle-event ((sheet plain-sheet) (event pointer-button-release-event))
  (setf (getf *extra* :pointer)
        (format nil "bup+~s ~s"
                (event-modifier-state event)
                (pointer-event-button event)))
  (update-title sheet))

;;; Repainting protocol
(defmethod handle-repaint ((sheet plain-sheet) region)
  (when (region-equal +nowhere+ (sheet-native-region sheet))
    (log:warn "Repainting a window with no native region"))
  (let ((medium sheet))
    (with-bounding-rectangle* (x1 y1 x2 y2) medium
      (medium-clear-area medium x1 y1 x2 y2)
      (let ((rect (make-rectangle* (+ x1 25) (+ y1 25) (- x2 25) (- y2 25))))
        (draw-design medium rect :ink +light-blue+)
        (draw-design medium rect :filled nil))
      (draw-circle* medium 0 0 50 :ink (alx:random-elt (make-contrasting-inks 8)))
      (loop with hs = (text-style-height (medium-text-style medium) medium)
            with x = 30
            for y from 30 by hs
            for object in (list "[30 30]"
                                "Hello!"
                                medium
                                (port medium)
                                (graft medium))
            do (draw-text* medium (princ-to-string object) x y :align-y :top))))
  (medium-finish-output sheet))

(defun cl-user::start (&optional (*default-server-path* *default-server-path*)
                                 (server-args '())
                       &rest args)
  (log:config :pattern "%p %m%n")
  (apply #'open-plain-sheet *default-server-path* server-args args))
