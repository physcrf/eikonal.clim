;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2026 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; SDL3 accelerated renderer.
;;;
;;; This backend uses the SDL3 2D rendering API (SDL_Renderer) to present the
;;; image maintained by CLIM-RENDER. The image is uploaded to a streaming
;;; texture as a dirty region and then copied to the window. At native
;;; high-DPI the texture is allocated at the same pixel size as the renderer
;;; output; scaling remains a fallback for a mismatching output. Unlike the
;;; software renderer we do not touch the window surface,
;;; because the 2D rendering API and the window surface are mutually exclusive
;;; (SDL3 refuses to create a renderer for a window with an associated
;;; surface). That's why ENABLE-MIRROR for this port does not call
;;; PREPARE-SURFACE.
;;;
;;; This renderer does not require OpenGL - SDL3 picks the first available
;;; renderer driver (usually "opengl", "opengles2" or "software"). The driver
;;; may be selected explicitly with the server path:
;;;
;;;    (setf eikonal.clim:*default-server-path* '(:sdl3-hw :renderer "software"))

(in-package #:eikonal.clim.sdl3)

(defclass sdl3.hw.port (sdl3.port eikonal.clim.render:render-port-mixin)
  ((render-driver :initform nil :accessor hw-port-render-driver))
  ;; The renderer presents the frame scaled to the drawable (see
  ;; PRESENT-MIRROR-FRAME), so the layout must use the logical DPI instead of
  ;; the physical DPI of the display, which the graft reports. Otherwise the
  ;; scale factor of the display is applied twice - both to the layout (via
  ;; the font scaling) and to the presented frame. See *METRICS-DPI*.
  (:default-initargs :dpi *metrics-dpi*))

(defclass sdl3.hw.mirror (sdl3.mirror eikonal.clim.render:image-mirror-mixin
                           staging-mirror-mixin)
  ((renderer :initform nil :accessor mirror-renderer)
   (texture :initform nil :accessor mirror-texture)
   (texture-width :initform 0 :accessor mirror-texture-width)
   (texture-height :initform 0 :accessor mirror-texture-height)))

(defclass sdl3.hw.medium (eikonal.clim.render:render-medium-mixin basic-medium) ())

(defmethod find-port-type ((port (eql :sdl3-hw)))
  (values 'sdl3.hw.port 'parse-hw-server-path))

;;; The server path may specify an explicit renderer driver - this is useful
;;; when the default choice is not satisfactory (i.e for debugging).
(defun parse-hw-server-path (server-path)
  (destructuring-bind (type &key (version :alpha) (renderer nil)) server-path
    `(,type :version ,version :renderer ,renderer)))

(defmethod initialize-instance :after ((port sdl3.hw.port) &key)
  (let ((path (port-server-path port)))
    (when (consp path)
      (setf (hw-port-render-driver port) (getf (rest path) :renderer)))))

(defun find-render-driver (name)
  "Return NAME if SDL3 has a render driver called NAME."
  (check-type name string)
  (or (loop with count = (eikonal.clim.sdl3.ffi.functions:sdl-get-num-render-drivers)
            for index from 0 below count
            when (string-equal name
                               (eikonal.clim.sdl3.ffi.functions:sdl-get-render-driver
                                index))
              return name)
      (error "Unknown SDL3 render driver ~s." name)))

;;; The renderer and the texture are managed by the SDL3 thread.

(define-sdl3-request %create-mirror-renderer (mirror driver)
  (let ((renderer (mirror-renderer mirror))
        ;; The texture is owned by the renderer, so it is destroyed with it.
        (texture (mirror-texture mirror)))
    (when renderer
      (eikonal.clim.sdl3.ffi.functions:sdl-destroy-renderer renderer)
      (autowrap:invalidate renderer)
      (setf (mirror-renderer mirror) nil))
    (when texture
      (eikonal.clim.sdl3.ffi.functions:sdl-destroy-texture texture)
      (autowrap:invalidate texture)
      (setf (mirror-texture mirror) nil
            (mirror-texture-width mirror) 0
            (mirror-texture-height mirror) 0)))
  (let* ((window (sdl3-mirror-window mirror))
         (name (and driver (find-render-driver driver)))
         (renderer (eikonal.clim.sdl3.ffi.functions:sdl-create-renderer window name)))
    (when (autowrap:wrapper-null-p renderer)
      (error "Can't create the SDL3 renderer: ~a" (eikonal.clim.sdl3.ffi.functions:sdl-get-error)))
    (setf (mirror-renderer mirror) renderer)))

(define-sdl3-request %destroy-mirror-renderer (mirror)
  (eikonal.clim.sys:with-lock-held ((mirror-staging-lock mirror))
    (let ((renderer (mirror-renderer mirror))
          (texture (mirror-texture mirror))
          (buffer (mirror-staging-buffer mirror)))
      (setf (mirror-renderer mirror) nil
            (mirror-texture mirror) nil
            (mirror-texture-width mirror) 0
            (mirror-texture-height mirror) 0
            (mirror-staging-buffer mirror) nil
            (mirror-staging-buffer-size mirror) 0
            (mirror-staging-region mirror) nil
            (mirror-staging-frame-size mirror) nil
            (mirror-staging-pitch mirror) 0
            (mirror-staging-present-pending mirror) nil)
      (when texture
        (eikonal.clim.sdl3.ffi.functions:sdl-destroy-texture texture)
        (autowrap:invalidate texture))
      (when renderer
        (eikonal.clim.sdl3.ffi.functions:sdl-destroy-renderer renderer)
        (autowrap:invalidate renderer))
      (when buffer
        (cffi:foreign-free buffer))))
  nil)

(defmethod free-sdl3-resource :before ((object sdl3.hw.mirror))
  (%destroy-mirror-renderer object))

;;; Texture management.

(defun ensure-mirror-texture (mirror width height)
  "Return the texture of MIRROR which holds a frame of WIDTH x HEIGHT. The
texture is created (or recreated after a resize) when necessary."
  (let ((renderer (mirror-renderer mirror)))
    (when (texture-size-invalid-p mirror width height)
      (alx:when-let ((texture (mirror-texture mirror)))
        (eikonal.clim.sdl3.ffi.functions:sdl-destroy-texture texture)
        (autowrap:invalidate texture))
      (let ((texture (eikonal.clim.sdl3.ffi.functions:sdl-create-texture
                      renderer eikonal.clim.sdl3.ffi:+sdl-pixelformat-argb8888+
                      eikonal.clim.sdl3.ffi:+sdl-textureaccess-streaming+
                      width height)))
        (when (autowrap:wrapper-null-p texture)
          (error "Can't create the SDL3 texture: ~a" (eikonal.clim.sdl3.ffi.functions:sdl-get-error)))
        ;; The texture holds an already composited frame.
        (eikonal.clim.sdl3.bindings:check-true
         (eikonal.clim.sdl3.ffi.functions:sdl-set-texture-blend-mode
          texture eikonal.clim.sdl3.ffi:+sdl-blendmode-none+))
        (setf (mirror-texture mirror) texture
              (mirror-texture-width mirror) width
              (mirror-texture-height mirror) height)))
    (mirror-texture mirror)))

(defun texture-size-invalid-p (mirror width height)
  "Does the texture of MIRROR hold a frame of another size (or none at all)?"
  (or (null (mirror-texture mirror))
      (/= width (mirror-texture-width mirror))
      (/= height (mirror-texture-height mirror))))

(defmethod mirror-frame-valid-p ((mirror sdl3.hw.mirror) image)
  (not (texture-size-invalid-p mirror (pattern-width image)
                               (pattern-height image))))

(defun update-texture-region (texture x1 y1 x2 y2 buffer pitch)
  "Copy BUFFER to TEXTURE. BUFFER holds the rows of the rectangle X1 Y1 X2 Y2
and PITCH is the amount of bytes per row."
  (plus-c:c-with ((rect eikonal.clim.sdl3.ffi:sdl-rect))
    (setf (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :x) x1
          (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :y) y1
          (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :w) (- x2 x1)
          (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :h) (- y2 y1))
    (unless (eikonal.clim.sdl3.bindings:sdl-true-p
             (eikonal.clim.sdl3.ffi.functions:sdl-update-texture
              texture (rect plus-c:&) buffer pitch))
      (log:warn "Can't update the SDL3 texture: ~a"
                (eikonal.clim.sdl3.ffi.functions:sdl-get-error)))))

(defun upload-image-region (mirror image region)
  "Upload REGION of the frame IMAGE to the texture of MIRROR. The image is read
in the SDL3 thread, so this is used only when the staged frame can't be used
(see PRESENT-STAGED-FRAME)."
  (let ((texture (ensure-mirror-texture mirror (pattern-width image)
                                        (pattern-height image))))
    (multiple-value-bind (x1 y1 x2 y2) (clip-region-to-image image region)
      (when x1
        (let* ((pitch (* 4 (- x2 x1)))
               (buffer (ensure-staging-buffer mirror (* pitch (- y2 y1)))))
          (copy-image-region-to-buffer (pattern-array image) buffer x1 y1 x2 y2)
          (update-texture-region texture x1 y1 x2 y2 buffer pitch))))))

;;; https://wiki.libsdl.org/sdl3/SDL_GetRenderOutputSize
;;;
;;; The output size and the texture are both expressed in device pixels. At
;;; native high-DPI their sizes match; scaling is a fallback for a mismatching
;;; output (e.g. a forced test scale).
(defun renderer-output-size (renderer)
  (plus-c:c-with ((w :int) (h :int))
    (when (eikonal.clim.sdl3.bindings:sdl-true-p
           (eikonal.clim.sdl3.ffi.functions:sdl-get-render-output-size
            renderer (w plus-c:&) (h plus-c:&)))
      (values w h))))

(defun copy-texture-to-output (renderer texture)
  "Copy TEXTURE to the whole output of RENDERER, scaling only if sizes differ."
  (multiple-value-bind (width height) (renderer-output-size renderer)
    (if (and width height (plusp width) (plusp height))
        (plus-c:c-with ((dst eikonal.clim.sdl3.ffi:sdl-f-rect))
          (setf (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-f-rect :x) 0.0
                (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-f-rect :y) 0.0
                (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-f-rect :w) (float width 1.0)
                (plus-c:c-ref dst eikonal.clim.sdl3.ffi:sdl-f-rect :h) (float height 1.0))
          (eikonal.clim.sdl3.ffi.functions:sdl-render-texture
           renderer texture nil (dst plus-c:&)))
        ;; When the output size is unknown (i.e the driver is broken) then we
        ;; fall back to copying the frame without scaling.
        (eikonal.clim.sdl3.ffi.functions:sdl-render-texture
         renderer texture nil nil))))

(defvar *last-downscale-warning* nil
  "Last (frame-width frame-height window-width window-height) warned about.

A frame sheet larger than its window is a layout bug, not a display feature:
COPY-TEXTURE-TO-OUTPUT scales the whole texture down and every 1px line
(caret, block border, rounded corner) is resampled away.  HiDPI only ever
scales *up* (output in device pixels), so a downscale is always unexpected.")

(defun note-unexpected-downscale (mirror)
  "Warn once per geometry when the frame texture is larger than the window.

Compare logical sizes, so a high-density back buffer (where both the texture
and the window are scaled) is not reported as a downscale."
  (let ((tw (mirror-texture-width mirror))
        (th (mirror-texture-height mirror))
        (scale (or (eikonal.clim.render:mirror-image-scale mirror) 1.0)))
    (when (and tw th (plusp tw) (plusp th) (plusp scale))
      (multiple-value-bind (width height) (get-window-size mirror)
        (when (and width height (plusp width) (plusp height))
          (let ((fw (ceiling (/ tw scale)))
                (fh (ceiling (/ th scale))))
            (when (and (or (< width fw) (< height fh))
                       (not (equal (list fw fh width height)
                                   *last-downscale-warning*)))
              (setf *last-downscale-warning* (list fw fh width height))
              (log:warn "Frame sheet ~ax~a is larger than the window ~ax~a: scaling the whole frame down (1px lines will disappear). Fix the layout, not the display."
                        fw fh width height))))))))

(defun present-mirror-frame (mirror)
  (let ((renderer (mirror-renderer mirror))
        (texture (mirror-texture mirror)))
    (when texture
      (ignore-errors (note-unexpected-downscale mirror)))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-render-clear renderer))
    ;; When the mirror has no image yet (the window is shown before the sheet
    ;; geometry is allocated) then there is no texture to copy - presenting an
    ;; empty frame is better than leaving the window uninitialized.
    (when (and texture
               (not (eikonal.clim.sdl3.bindings:sdl-true-p
                     (copy-texture-to-output renderer texture))))
      (log:warn "Can't copy the SDL3 texture: ~a" (eikonal.clim.sdl3.ffi.functions:sdl-get-error)))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-render-present renderer))))

(defun upload-staged-frame-to-texture (mirror)
  "Upload the frame staged by CAPTURE-MIRROR-FRAME to the texture of MIRROR.
Returns :UPLOAD-IMAGE when the staged frame can't be used (i.e the texture has
been recreated after the frame was captured) - then the whole image must be
uploaded by the caller (outside of the staging lock)."
  (let ((region (mirror-staging-region mirror))
        (size (mirror-staging-frame-size mirror)))
    (cond
      ((null region)                    ; no frame - present an empty window
       :present)
      ((and size
            (texture-size-invalid-p mirror (car size) (cdr size))
            (not (staged-whole-frame-p mirror)))
       :upload-image)
      (t
       (when (and size (not (region-equal region +nowhere+)))
         (with-bounding-rectangle* (x1 y1 x2 y2) region
           (update-texture-region
            (ensure-mirror-texture mirror (car size) (cdr size))
            (floor x1) (floor y1) (ceiling x2) (ceiling y2)
            (mirror-staging-buffer mirror) (mirror-staging-pitch mirror))))
       :present))))

;;; The image lock is held inside the handler (not around the request). See the
;;; comment in MEDIUM-SW about the deadlock possibilities.
(define-sdl3-request %hw-mirror-force-output (mirror)
  (when (mirror-renderer mirror)
    ;; The image lock is never taken while the staging lock is held, so a
    ;; thread which holds the image lock may take the staging lock.
    (when (eq :upload-image
              (eikonal.clim.sys:with-lock-held ((mirror-staging-lock mirror))
                ;; The staged region has been handed to this request, so any
                ;; damage which arrives from now on must enqueue a new request.
                ;; Clear the flag even when the upload signals
                ;; (unwind-protect), otherwise a transient failure would
                ;; swallow later presents.
                (let ((result :present))
                  (unwind-protect
                       (setf result (upload-staged-frame-to-texture mirror))
                    (setf (mirror-staging-present-pending mirror) nil))
                  result)))
      ;; The texture has been recreated after the frame was captured, so the
      ;; staged buffer may hold only a part of the frame - upload the image.
      (eikonal.clim.render:with-image-locked (mirror)
        (alx:when-let ((image (eikonal.clim.render:image-mirror-image mirror)))
          (upload-image-region mirror image +everywhere+))))
    ;; The window is shown (and may be repainted by the window manager) before
    ;; the sheet geometry is allocated, so there may be no frame at all. In
    ;; that case we have nothing to upload - only an empty frame is presented
    ;; (see PRESENT-MIRROR-FRAME).
    (present-mirror-frame mirror)))

(defmethod port-force-output ((port sdl3.hw.port))
  (flet ((sync (id resource)
           (declare (ignore id))
           (when (and (typep resource 'sdl3.hw.mirror)
                      (not (sdl3-resource-deallocated-p resource)))
             (when (capture-mirror-frame resource)
               (%hw-mirror-force-output resource)))))
    (map-sdl3-resources #'sync port)))

(defmethod make-medium ((port sdl3.hw.port) sheet)
  (make-instance 'sdl3.hw.medium :port port :sheet sheet))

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
;;; CAPTURE-MIRROR-FRAME. The loop would otherwise upload the image at an
;;; arbitrary moment, i.e when a sheet has been cleared but not redrawn yet,
;;; and the window would flicker.
(defmethod medium-finish-output :before ((medium sdl3.hw.medium))
  (alx:when-let ((mirror (medium-drawable medium)))
    (when (capture-mirror-frame mirror)
      (%hw-mirror-force-output mirror :synchronize nil))))

(defmethod medium-force-output :before ((medium sdl3.hw.medium))
  (alx:when-let ((mirror (medium-drawable medium)))
    (when (capture-mirror-frame mirror)
      (%hw-mirror-force-output mirror :synchronize nil))))

;;; Mirrors.

(defun mirror-framebuffer-scale (mirror)
  "Drawable/window ratio reported by SDL (1.0 when unknown or 1x)."
  (let ((renderer (ignore-errors (mirror-renderer mirror)))
        (window (ignore-errors (sdl3-mirror-window mirror))))
    (when (and renderer window)
      (plus-c:c-with ((ow :int) (oh :int) (ww :int) (wh :int))
        (when (and (eikonal.clim.sdl3.bindings:sdl-true-p
                    (eikonal.clim.sdl3.ffi.functions:sdl-get-render-output-size
                     renderer (ow plus-c:&) (oh plus-c:&)))
                   (eikonal.clim.sdl3.bindings:sdl-true-p
                    (eikonal.clim.sdl3.ffi.functions:sdl-get-window-size
                     window (ww plus-c:&) (wh plus-c:&)))
                   (plusp ww) (plusp wh))
          (coerce (/ (float ow) ww) 'single-float))))))

(defmethod realize-mirror ((port sdl3.hw.port) (sheet unmanaged-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title "(CLIM)")
           (flags '(:borderless))
           (mirror (sdl3-create-mirror
                    'sdl3.hw.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      (%create-mirror-renderer mirror (hw-port-render-driver port) :synchronize t)
      ;; The frame image is allocated as a part of the geometry update, so it
      ;; must be established before the first redisplay - otherwise the output
      ;; is drawn into a medium without an image and it is silently discarded.
      (setf (sheet-direct-mirror sheet) mirror)
      (climi::update-mirror-geometry sheet)
      mirror)))

(defmethod realize-mirror ((port sdl3.hw.port) (sheet top-level-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title (sheet-pretty-name sheet))
           (flags (sdl3-top-level-window-flags))
           (mirror (sdl3-create-mirror
                    'sdl3.hw.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      (%create-mirror-renderer mirror (hw-port-render-driver port) :synchronize t)
      (setf (sheet-direct-mirror sheet) mirror)
      (climi::update-mirror-geometry sheet)
      (alx:when-let ((icon (sheet-icon sheet)))
        (let ((resource (ensure-resource (port (alx:ensure-car icon))
                          (sdl3-create-rgb-surface-from-image
                           ^clim-object :synchronize t))))
          (change-window-icon mirror resource)))
      mirror)))

;;; The window surface and the renderer are mutually exclusive, so we don't
;;; call PREPARE-SURFACE here (unlike the base implementation).
(defmethod enable-mirror ((port sdl3.hw.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((mirror (sheet-direct-mirror sheet)))
    (show-window mirror)))
