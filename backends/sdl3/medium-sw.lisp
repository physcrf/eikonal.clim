(in-package #:eikonal.clim.sdl3)

(defclass sdl3.sw.port (sdl3.port eikonal.clim.render:render-port-mixin) ()
  ;; The metrics are computed for the logical DPI - see *METRICS-DPI*.
  (:default-initargs :dpi *metrics-dpi*))

(defclass sdl3.sw.mirror (sdl3.mirror eikonal.clim.render:image-mirror-mixin
                           staging-mirror-mixin)
  ;; The dimensions of the last presented frame. When they change (the window
  ;; has been resized) then the whole surface must be refreshed, because SDL3
  ;; re-allocates the window surface on resize.
  ((uploaded-size :initform nil :accessor mirror-uploaded-size)))

(defmethod mirror-frame-valid-p ((mirror sdl3.sw.mirror) image)
  ;; On a native high-DPI display the frame image and the window surface are
  ;; allocated at the same pixel size. They can still differ when a test scale
  ;; override is active or when the driver reports a different surface size;
  ;; in that case the whole frame is scaled when it is uploaded. The window
  ;; surface is also re-allocated when the window is resized - then its content
  ;; is undefined.
  (let ((size (mirror-uploaded-size mirror)))
    (and size
         (= (car size) (pattern-width image))
         (= (cdr size) (pattern-height image)))))

(defclass sdl3.sw.medium (eikonal.clim.render:render-medium-mixin basic-medium)
  ())

(defmethod find-port-type ((port (eql :sdl3-soft)))
  (values 'sdl3.sw.port 'parse-server-path))

(defmethod find-port-type ((port (eql :sdl3)))
  (values 'sdl3.sw.port 'parse-server-path))

(defmethod realize-mirror ((port sdl3.sw.port) (sheet unmanaged-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title "(CLIM)")
           (flags '(:borderless))
           (mirror (sdl3-create-mirror
                    'sdl3.sw.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      ;; The frame image is allocated as a part of the geometry update, so it
      ;; must be established before the first redisplay - otherwise the output
      ;; is drawn into a medium without an image and it is silently discarded.
      (setf (sheet-direct-mirror sheet) mirror)
      (climi::update-mirror-geometry sheet)
      mirror)))

(defmethod realize-mirror ((port sdl3.sw.port) (sheet top-level-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title (sheet-pretty-name sheet))
           (flags (sdl3-top-level-window-flags))
           (mirror (sdl3-create-mirror
                    'sdl3.sw.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      (setf (sheet-direct-mirror sheet) mirror)
      (climi::update-mirror-geometry sheet)
      (alx:when-let ((icon (sheet-icon sheet)))
        (let ((resource (ensure-resource (port (alx:ensure-car icon))
                          (sdl3-create-rgb-surface-from-image
                           ^clim-object :synchronize t))))
          (change-window-icon mirror resource)))
      mirror)))

;;; This renderer isn't oriented around speed. It is defined to illustrate how
;;; the software renderer may be used in early stages of a backend development.

;;; NOTE The window surface is not necessarily in the ARGB8888 format - it
;;; depends on the display. The pixels are copied verbatim, so the image must
;;; have the same layout as the surface (it has when the surface is 32bpp with
;;; the alpha channel in the most significant byte). Otherwise the colors are
;;; wrong, so we at least report the problem.
(defun check-surface-format (surface)
  (let* ((format (plus-c:c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :format))
         (details (eikonal.clim.sdl3.ffi.functions:sdl-get-pixel-format-details format)))
    (unless (autowrap:wrapper-null-p details)
      (let ((bpp (plus-c:c-ref details
                               eikonal.clim.sdl3.ffi:sdl-pixel-format-details
                               :bits-per-pixel))
            (rmask (plus-c:c-ref details
                                 eikonal.clim.sdl3.ffi:sdl-pixel-format-details
                                 :rmask))
            (gmask (plus-c:c-ref details
                                 eikonal.clim.sdl3.ffi:sdl-pixel-format-details
                                 :gmask))
            (bmask (plus-c:c-ref details
                                 eikonal.clim.sdl3.ffi:sdl-pixel-format-details
                                 :bmask)))
        (unless (and (= bpp 32) (= rmask #x00ff0000)
                     (= gmask #x0000ff00) (= bmask #x000000ff))
          (log:warn "The window surface format ~s is not supported (the colors ~
                     may be wrong)." (format nil "~8,'0x" format)))))
    nil))

(defun update-surface-from-pattern (surface pattern x1 y1 x2 y2)
  (declare (optimize (speed 3) (safety 1)))
  (let* ((pitch (the fixnum (plus-c:c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :pitch)))
         (pointer (plus-c:c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :pixels))
         (array (pattern-array pattern))
         (x1 (max 0 (floor x1)))
         (y1 (max 0 (floor y1)))
         (x2 (min (eikonal.clim.sdl3.bindings:surface-width surface) (pattern-width pattern)
                  (ceiling x2)))
         (y2 (min (eikonal.clim.sdl3.bindings:surface-height surface) (pattern-height pattern)
                  (ceiling y2))))
    (declare (type fixnum pitch x1 y1 x2 y2))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-lock-surface surface))
    (unwind-protect
         (progn
           (copy-pattern-rows array x1 y1 x2 y2
                              (cffi:inc-pointer pointer (+ (* y1 pitch) (* 4 x1)))
                              pitch)
           ;; FIXME the rows below Y2 and to the right of X2 are not touched,
           ;; which is fine for a partial update.
           nil)
      (eikonal.clim.sdl3.ffi.functions:sdl-unlock-surface surface))))

;;; The window surface is allocated in device pixels. The frame image is also
;;; allocated at the mirror's pixel scale, so at native high-DPI the two sizes
;;; match. The SDL3 2D blit remains as a fallback for a mismatching surface
;;; (a forced test scale, or a driver that reports another drawable size).
;;; The masks below describe the ARGB8888 layout of the pattern array.
(defun copy-pattern-to-buffer (array buffer width height)
  (declare (type (simple-array (unsigned-byte 32) (* *)) array)
           (type cffi:foreign-pointer buffer)
           (type fixnum width height)
           (optimize (speed 3) (safety 1)))
  (copy-pattern-rows array 0 0 width height buffer (* 4 width))
  buffer)

(defun scale-pattern-to-surface (surface pattern)
  "Scale the whole PATTERN so it covers the whole SURFACE."
  (let* ((width (pattern-width pattern))
         (height (pattern-height pattern))
         (pitch (* 4 width))
         (buffer (copy-pattern-to-buffer (pattern-array pattern)
                                         (cffi:foreign-alloc :uint32
                                                             :count (* width height))
                                         width height)))
    (unwind-protect
         (let ((source (eikonal.clim.sdl3.ffi.functions:sdl-create-surface-from
                        width height
                        eikonal.clim.sdl3.ffi:+sdl-pixelformat-argb8888+
                        buffer pitch)))
           (when (autowrap:wrapper-null-p source)
             (log:warn "Can't create the SDL3 surface: ~a"
                       (eikonal.clim.sdl3.ffi.functions:sdl-get-error))
             (return-from scale-pattern-to-surface nil))
           (unwind-protect
                (plus-c:c-with ((src eikonal.clim.sdl3.ffi:sdl-rect)
                                (dst eikonal.clim.sdl3.ffi:sdl-rect))
                  (setf (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :x) 0
                        (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :y) 0
                        (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :w) width
                        (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :h) height
                        (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :x) 0
                        (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :y) 0
                        (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :w) (eikonal.clim.sdl3.bindings:surface-width surface)
                        (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :h) (eikonal.clim.sdl3.bindings:surface-height surface))
                  (unless (eikonal.clim.sdl3.bindings:sdl-true-p
                           (eikonal.clim.sdl3.ffi.functions:sdl-blit-surface-scaled
                            source (src plus-c:&) surface (dst plus-c:&)
                            eikonal.clim.sdl3.ffi:+sdl-scalemode-nearest+))
                    (log:warn "Can't scale the frame: ~a"
                              (eikonal.clim.sdl3.ffi.functions:sdl-get-error))))
             (eikonal.clim.sdl3.ffi.functions:sdl-destroy-surface source)))
      (cffi:foreign-free buffer))))

(defun update-surface-from-buffer (surface buffer pitch x1 y1 x2 y2)
  "Copy the rows of BUFFER to SURFACE. BUFFER holds the rectangle X1 Y1 X2 Y2
of the frame and PITCH is the amount of bytes per row."
  (declare (type fixnum pitch x1 y1 x2 y2)
           (optimize (speed 3) (safety 1)))
  (let* ((surface-pitch (plus-c:c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :pitch))
         (pixels (plus-c:c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :pixels))
         (width (- x2 x1)))
    (declare (type fixnum surface-pitch width))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-lock-surface surface))
    (unwind-protect
         ;; One MEMCPY per row.  The pixel-at-a-time loop this replaced called
         ;; CFFI:MEM-REF twice per pixel with full bounds checks, which dominated
         ;; a repaint: a keystroke uploads the text row plus the status panes,
         ;; around 160k pixels.
         (loop for y of-type fixnum from y1 below y2
               for src-row of-type fixnum = (* pitch (- y y1))
               for dst-row of-type fixnum = (+ (* y surface-pitch) (* 4 x1))
               do (cffi:foreign-funcall "memcpy"
                                        :pointer (cffi:inc-pointer pixels dst-row)
                                        :pointer (cffi:inc-pointer buffer src-row)
                                        :size (* 4 width)
                                        :pointer))
      (eikonal.clim.sdl3.ffi.functions:sdl-unlock-surface surface))))

(defun scale-staged-frame-to-surface (mirror surface)
  "Scale the whole staged frame of MIRROR so it covers the whole SURFACE."
  (let* ((size (mirror-staging-frame-size mirror))
         (width (car size))
         (height (cdr size))
         (buffer (mirror-staging-buffer mirror)))
    (when (and buffer (plusp width) (plusp height))
      (let ((source (eikonal.clim.sdl3.ffi.functions:sdl-create-surface-from
                     width height
                     eikonal.clim.sdl3.ffi:+sdl-pixelformat-argb8888+
                     buffer (* 4 width))))
        (when (autowrap:wrapper-null-p source)
          (log:warn "Can't create the SDL3 surface: ~a"
                    (eikonal.clim.sdl3.ffi.functions:sdl-get-error))
          (return-from scale-staged-frame-to-surface nil))
        (unwind-protect
             (plus-c:c-with ((src eikonal.clim.sdl3.ffi:sdl-rect)
                             (dst eikonal.clim.sdl3.ffi:sdl-rect))
               (setf (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :x) 0
                     (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :y) 0
                     (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :w) width
                     (plus-c:c-ref src eikonal.clim.sdl3.ffi:sdl-rect :h) height
                     (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :x) 0
                     (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :y) 0
                     (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :w) (eikonal.clim.sdl3.bindings:surface-width surface)
                     (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-rect :h) (eikonal.clim.sdl3.bindings:surface-height surface))
               (unless (eikonal.clim.sdl3.bindings:sdl-true-p
                        (eikonal.clim.sdl3.ffi.functions:sdl-blit-surface-scaled
                         source (src plus-c:&) surface (dst plus-c:&)
                         eikonal.clim.sdl3.ffi:+sdl-scalemode-nearest+))
                 (log:warn "Can't scale the frame: ~a"
                           (eikonal.clim.sdl3.ffi.functions:sdl-get-error))))
          (eikonal.clim.sdl3.ffi.functions:sdl-destroy-surface source))))))

(defun update-window-surface-region (window x1 y1 x2 y2)
  "Present the rectangle X1 Y1 X2 Y2 of WINDOW and nothing else.

SDL_UpdateWindowSurface asks the driver for the WHOLE window, and the X11
driver then pushes the whole surface (1600x1300 here, ~8 MB) even when a
single line changed.  Measured: 9.5 ms per present, on the SDL3 loop - the
same thread that delivers the key events - so a fast typist's input queues up
behind the uploads.  Presenting the changed rectangle instead costs a fraction
of that."
  (plus-c:c-with ((rect eikonal.clim.sdl3.ffi:sdl-rect))
    (setf (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :x) (max 0 (floor x1))
          (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :y) (max 0 (floor y1))
          (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :w) (max 0 (ceiling (- x2 x1)))
          (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :h) (max 0 (ceiling (- y2 y1))))
    (eikonal.clim.sdl3.ffi.functions:sdl-update-window-surface-rects window (rect plus-c:&) 1)))

(defun uploaded-size (surface)
  (cons (eikonal.clim.sdl3.bindings:surface-width surface) (eikonal.clim.sdl3.bindings:surface-height surface)))

(defun upload-surface-from-image (mirror surface)
  "Upload the whole image of MIRROR to SURFACE. The image is read in the SDL3
thread, so this is used only when the staged frame can't be used (i.e when the
window surface has been reallocated after the frame was captured)."
  (eikonal.clim.render:with-image-locked (mirror)
    (alx:when-let ((image (eikonal.clim.render:image-mirror-image mirror)))
      (if (and (= (eikonal.clim.sdl3.bindings:surface-width surface) (pattern-width image))
               (= (eikonal.clim.sdl3.bindings:surface-height surface) (pattern-height image)))
          (update-surface-from-pattern surface image
                                       0 0 (pattern-width image) (pattern-height image))
          (scale-pattern-to-surface surface image))
      (setf (mirror-uploaded-size mirror) (uploaded-size surface)))))

(defun upload-staged-frame-to-surface (mirror)
  "Upload the frame staged by CAPTURE-MIRROR-FRAME to the window surface and
present it. Returns :UPLOAD-IMAGE when the staged frame can't be used (i.e the
window surface has been reallocated after the frame was captured) - then the
whole image must be uploaded by the caller (outside of the staging lock)."
  (let* ((window (sdl3-mirror-window mirror))
         (surface (eikonal.clim.sdl3.bindings:get-window-surface window))
         (region (mirror-staging-region mirror))
         (size (mirror-staging-frame-size mirror)))
    (cond
      ;; The mirror has no frame (yet) - the surface is presented as it is.
      ((or (null region) (null size)) :present)
      ((or (/= (eikonal.clim.sdl3.bindings:surface-width surface) (car size))
           (/= (eikonal.clim.sdl3.bindings:surface-height surface) (cdr size)))
       (if (staged-whole-frame-p mirror)
           ;; The frame must be scaled to cover the surface (a mismatching
           ;; surface, e.g. a forced test scale).
           (progn
             (scale-staged-frame-to-surface mirror surface)
             (setf (mirror-uploaded-size mirror) (uploaded-size surface))
             (eikonal.clim.sdl3.ffi.functions:sdl-update-window-surface window)
             :present)
           ;; The surface has been re-allocated after the frame was captured,
           ;; so the staged buffer may hold only a part of the frame.
           :upload-image))
      (t
       (unless (region-equal region +nowhere+)
         (with-bounding-rectangle* (x1 y1 x2 y2) region
           (update-surface-from-buffer surface (mirror-staging-buffer mirror)
                                       (mirror-staging-pitch mirror)
                                       (floor x1) (floor y1)
                                       (ceiling x2) (ceiling y2))
           ;; The surface and the staged frame have the same size here, so the
           ;; region is already in surface coordinates.
           (update-window-surface-region window x1 y1 x2 y2))
         (when (null (mirror-uploaded-size mirror))
           ;; The surface format is verified only when it changes.
           (check-surface-format surface)))
       (setf (mirror-uploaded-size mirror) (uploaded-size surface))
       :present))))

;;; TODO Mention in the documentation that we lock the mirror /inside/ the
;;; handler, not over the request. Consider the alternative strategy:
;;;
;;; 1: (with-image-lock (mirror) (%mirror-force-output mirror :synchronize t))
;;;
;;; We lock the mirror (from /any/ thread) and then we push the event into the
;;; queue. Now consider a second function that also locks the image and it is
;;; executed from the main thread in some handler:
;;;
;;; 2: (sdl3-handler () (with-image-lock (mirror) ...))
;;;
;;; Now consider that first we enqueue 2, then we lock in 1 and enqueue it,
;;; then we handle 2 - a classic deadlock.
(define-sdl3-request %mirror-force-output (mirror)
  ;; The frame has been captured by the drawing thread (see
  ;; CAPTURE-MIRROR-FRAME) and the image may have been freed in the meantime
  ;; (i.e the mirror has been destroyed) - then there is nothing to upload.
  ;; Signaling an error here would abort the SDL3 loop (and the whole
  ;; application with it), because the request is handled in that loop.
  ;;
  ;; The image lock is never taken while the staging lock is held, so a thread
  ;; which holds the image lock may take the staging lock.
  (when (eq :upload-image
            (eikonal.clim.sys:with-lock-held ((mirror-staging-lock mirror))
              ;; The staged region has been handed to this request, so any
              ;; damage which arrives from now on must enqueue a new request.
              ;; Clear the flag even when the upload signals (unwind-protect),
              ;; otherwise a transient failure would swallow later presents.
              (let ((result :present))
                (unwind-protect
                     (setf result (upload-staged-frame-to-surface mirror))
                  (setf (mirror-staging-present-pending mirror) nil))
                result)))
    (let* ((window (sdl3-mirror-window mirror))
           (surface (eikonal.clim.sdl3.bindings:get-window-surface window)))
      (upload-surface-from-image mirror surface)
      (eikonal.clim.sdl3.ffi.functions:sdl-update-window-surface window))))

(defmethod port-force-output ((port sdl3.sw.port))
  (flet ((sync (id resource)
           (declare (ignore id))
           (when (and (typep resource 'sdl3.sw.mirror)
                      (not (sdl3-resource-deallocated-p resource)))
             (when (capture-mirror-frame resource)
               (%mirror-force-output resource)))))
    (map-sdl3-resources #'sync port)))

(defmethod make-medium ((port sdl3.sw.port) sheet)
  (make-instance 'sdl3.sw.medium :port port :sheet sheet))

;;; The frame is uploaded and presented by the SDL3 loop, i.e by another
;;; thread, so the request is enqueued instead of waiting for the result.
;;; Waiting would deadlock when the caller holds a lock that the loop needs to
;;; process an incoming event: i.e when a sheet is repainted in a thread then
;;; it holds the repaint lock, and the loop may be blocked on the same lock
;;; when it repaints the sheet in response to a window event. The order of
;;; requests is guaranteed by the event queue, so a frame is always presented
;;; before a request that is submitted later (i.e a pixel read back).
;;;
;;; The frame itself is captured here, i.e by the thread which draws it - see
;;; CAPTURE-MIRROR-FRAME. The loop would otherwise read the image at an
;;; arbitrary moment, i.e when a sheet has been cleared but not redrawn yet,
;;; and the window would flicker.
(defmethod medium-finish-output :before ((medium sdl3.sw.medium))
  (alx:when-let ((mirror (medium-drawable medium)))
    (when (capture-mirror-frame mirror)
      (%mirror-force-output mirror :synchronize nil))))

(defmethod medium-force-output :before ((medium sdl3.sw.medium))
  (alx:when-let ((mirror (medium-drawable medium)))
    (when (capture-mirror-frame mirror)
      (%mirror-force-output mirror :synchronize nil))))

(defmethod free-sdl3-resource :before ((object sdl3.sw.mirror))
  (eikonal.clim.sys:with-lock-held ((mirror-staging-lock object))
    (alx:when-let ((buffer (mirror-staging-buffer object)))
      (cffi:foreign-free buffer))
    (setf (mirror-staging-buffer object) nil
          (mirror-staging-buffer-size object) 0
          (mirror-staging-region object) nil
          (mirror-staging-frame-size object) nil
          (mirror-staging-pitch object) 0
          (mirror-staging-present-pending object) nil)))
