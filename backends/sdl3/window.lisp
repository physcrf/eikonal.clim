(in-package #:eikonal.clim.sdl3)

;;; Usually ports start with a software renderer, and then evolve towards faster
;;; drawing. A separate base port with null medium saves us from the refactor in
;;; the future, because medium is often tightly coupled with mirror and port.

(defmethod make-medium ((port sdl3.port) sheet)
  (make-instance 'eikonal.clim.null:null-medium :port port :sheet sheet))

;;; SDL3 window on Wayland is not shown until the surface is created. For our
;;; null mirror to be visible, we need to do a minimal amount of "rendering".
;;; On other platforms if we don't do this, we can have a buffer with garbage,
;;; so overall calling this function is beneficial in all cases.
(define-sdl3-request prepare-surface (mirror)
  (let* ((window (sdl3-mirror-window mirror))
         (surface (eikonal.clim.sdl3.bindings:get-window-surface window))
         (width (eikonal.clim.sdl3.bindings:surface-width surface))
         (height (eikonal.clim.sdl3.bindings:surface-height surface))
         (rectangle (eikonal.clim.sdl3.bindings:make-rect 0 0 width height)))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-lock-surface surface))
    (unwind-protect
         (eikonal.clim.sdl3.bindings:check-true
          (eikonal.clim.sdl3.ffi.functions:sdl-fill-surface-rect
           surface rectangle #x002828))
      (eikonal.clim.sdl3.ffi.functions:sdl-unlock-surface surface))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-update-window-surface window))))

(defmethod realize-mirror ((port sdl3.port) (sheet unmanaged-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title "(CLIM)")
           (flags '(:borderless))
           (mirror (sdl3-create-mirror
                    'sdl3.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      mirror)))

(defmethod realize-mirror ((port sdl3.port) (sheet top-level-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title (sheet-pretty-name sheet))
           (flags '(:hidden :resizable))
           (mirror (sdl3-create-mirror
                    'sdl3.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      (alx:when-let ((icon (sheet-icon sheet)))
        (let ((resource (ensure-resource (port (alx:ensure-car icon))
                          (sdl3-create-rgb-surface-from-image
                           ^clim-object :synchronize t))))
          (change-window-icon mirror resource)))
      mirror)))

#+ (or) ;; SDL3 port does not implement mirrored sub-windows.
(defmethod realize-mirror ((port sdl3.port) (sheet mirrored-sheet-mixin))
  (error "ENOTIMLEMENTED"))

(defmethod destroy-mirror ((port sdl3.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((mirror (sheet-direct-mirror sheet)))
    (destroy-window mirror :synchronize t)
    (deregister-resource port mirror)))

(defmethod set-mirror-geometry
    ((port sdl3.port) (sheet mirrored-sheet-mixin) region)
  (with-bounding-rectangle* (x1 y1 x2 y2 :width w :height h) region
    (change-window-size (sheet-direct-mirror sheet) x1 y1 w h)
    (values x1 y1 x2 y2)))

(defmethod enable-mirror ((port sdl3.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (show-window window)
    (prepare-surface window)))

(defmethod disable-mirror ((port sdl3.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (hide-window window)))

;;; The following functions are specific to top-level sheets.

(defmethod set-mirror-name
    ((port sdl3.port) (sheet top-level-sheet-mixin) name)
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (change-window-title window name)))

(defmethod set-mirror-icon
    ((port sdl3.port) (sheet top-level-sheet-mixin) icon)
  (alx:when-let ((mirror (sheet-direct-mirror sheet)))
    (alx:if-let ((icon (sheet-icon sheet)))
      (let ((resource (ensure-resource (port (alx:ensure-car icon))
                        (sdl3-create-rgb-surface-from-image
                         ^clim-object :synchronize t))))
        (change-window-icon mirror resource))
      (log:warn "Unsupported operation: remove a window icon."))))

(defmethod shrink-mirror ((port sdl3.port) (sheet top-level-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (minimize-window window)))

(defmethod unshrink-mirror ((port sdl3.port) (sheet top-level-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (restore-window window)))

(defmethod raise-mirror ((port sdl3.port) (sheet top-level-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (raise-window window)))

(defmethod bury-mirror ((port sdl3.port) (sheet top-level-sheet-mixin))
  (log:warn "Unsupported operation: BURY-MIRROR."))


;;; Requests
(defun sdl3-top-level-window-flags ()
  (if (sdl3-highdpi-requested-p)
      '(:hidden :resizable :high-pixel-density)
      '(:hidden :resizable)))

(define-sdl3-request create-window (title x y w h flags)
  (setf x (floor x) y (floor y) w (ceiling w) h (ceiling h))
  (let* ((flags (autowrap:mask-apply 'sdl-window-flags flags))
         (window (eikonal.clim.sdl3.ffi.functions:sdl-create-window
                  title w h flags)))
    (when (autowrap:wrapper-null-p window)
      (error "Can't create the SDL3 window: ~a"
             (eikonal.clim.sdl3.ffi.functions:sdl-get-error)))
    (ignore-errors
      (eikonal.clim.sdl3.ffi.functions:sdl-set-window-position window x y))
    (eikonal.clim.sdl3.ffi.functions:sdl-get-window-id window)))

;;; Teardown request: the mirror may be destroyed after the SDL3 library has
;;; been quit (the window is gone with it), see DEFINE-SDL3-TEARDOWN-REQUEST.
(define-sdl3-teardown-request destroy-window (mirror)
  (free-sdl3-resource mirror)
  nil)

(define-sdl3-request change-window-title (mirror title)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-set-window-title window title)))

;;; FIXME SDL3 can't remove the icon(!).
(define-sdl3-request change-window-icon (mirror object)
  (let ((window (sdl3-mirror-window mirror))
        (icon (sdl3-image-surface object)))
    (eikonal.clim.sdl3.ffi.functions:sdl-set-window-icon window icon)))

(define-sdl3-request change-window-size (mirror x y w h)
  (let ((window (sdl3-mirror-window mirror)))
    (setf x (floor x) y (floor y) w (ceiling w) h (ceiling h))
    ;; Position may be unsupported (the offscreen driver); the size is what
    ;; the sheet geometry relies on.
    (ignore-errors
      (eikonal.clim.sdl3.ffi.functions:sdl-set-window-position window x y))
    (eikonal.clim.sdl3.bindings:check-true
     (eikonal.clim.sdl3.ffi.functions:sdl-set-window-size window w h))))

;;; Teardown request: a frame may be disabled after the port has been stopped.
(define-sdl3-teardown-request hide-window (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-hide-window window)))

(define-sdl3-request show-window (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-show-window window)))

(define-sdl3-request minimize-window (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-minimize-window window)))

(define-sdl3-request maximize-window (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-maximize-window window)))

(define-sdl3-request restore-window (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-restore-window window)))

;;; Specified by SDL3 but doesn't seem to work on X11.
(define-sdl3-request raise-window (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-raise-window window)))

;;; SDL3 has no SDL_BuryWindow; BURY-MIRROR is unsupported.

;;; https://wiki.libsdl.org/sdl3/SDL_GetWindowSize
;;;
;;; The window size and position are expressed in window coordinates, i.e the
;;; same coordinate system that is used by the pointer and by the sheet
;;; geometry. The size of the framebuffer (the drawable) is expressed in
;;; pixels and it may be different from the window size when the display has
;;; a scaling factor (i.e a HiDPI screen). The framebuffer size is specific to
;;; the renderer, so it is queried by the medium which presents the frame (see
;;; MEDIUM-SW and MEDIUM-HW).
(define-sdl3-request get-window-size (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (plus-c:c-with ((w :int) (h :int))
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-get-window-size window
                                                     (w plus-c:&)
                                                     (h plus-c:&)))
      (values w h))))

(define-sdl3-request get-window-position (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (plus-c:c-with ((x :int) (y :int))
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-get-window-position window
                                                           (x plus-c:&)
                                                           (y plus-c:&)))
      (values x y))))

(define-sdl3-request get-window-dimensions (mirror)
  (let ((window (sdl3-mirror-window mirror)))
    (plus-c:c-with ((x :int) (y :int) (w :int) (h :int))
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-get-window-position window
                                                           (x plus-c:&)
                                                           (y plus-c:&)))
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-get-window-size window
                                                     (w plus-c:&)
                                                     (h plus-c:&)))
      (values x y w h))))

;;; The region of a window configuration event is the native region of the
;;; sheet: the position of the window on the desktop and its size in window
;;; coordinates. The window manager event doesn't necessarily report the whole
;;; geometry (i.e SDL3 reports the position when the window is moved, but not
;;; its size), so the missing part is queried from the window system. We can't
;;; take it from the sheet, because the sheet geometry is updated as a result
;;; of dispatching this event.
(defun make-window-configuration-event (sheet mirror &key x y width height)
  (multiple-value-bind (wx wy ww wh) (get-window-dimensions mirror :synchronize t)
    (setf x (or x wx) y (or y wy) width (or width ww) height (or height wh))
    (log:debug "Window geometry is [~a ~a] with size [~a ~a]" x y width height)
    (make-instance 'window-configuration-event
                   :sheet sheet
                   :region (make-bounding-rectangle
                            x y (+ x width) (+ y height)))))

(defclass sdl3-scale-change-event (window-configuration-event) ())

(defun note-sdl3-window-pixel-scale (sheet label)
  "Refresh the mirror scale after a window event and return a configuration
event when it changed.  Runs on the SDL3 thread."
  (let* ((mirror (sheet-mirror sheet))
         (old (and mirror (sdl3-mirror-pixel-scale mirror))))
    (when mirror
      (let ((new (handler-case
                     (sdl3-compute-window-pixel-scale (sdl3-mirror-window mirror))
                   (error (condition)
                     (log:debug "Can't query the pixel scale after ~a: ~a"
                                label condition)
                     nil))))
        (when new
          (setf (sdl3-mirror-pixel-scale mirror) new)
          (when (and old (/= old new))
            (log:info "~a: image pixel scale ~a -> ~a" label old new)
            (change-class (make-window-configuration-event sheet mirror)
                          'sdl3-scale-change-event)))))))


;;; Window SDL3 event handlers.

;;; Between pressing quit and the actual close the user may still use the
;;; window for a brief period, so i.e a window event may sneak in. The window
;;; event handler should ignore events to windows that are already destroyed.

(defmacro define-sdl3-window-handler (event-type event-key)
  `(define-sdl3-handler (ev ,event-type) (window-id timestamp data1 data2)
     (with-sdl3-window (mirror port) window-id
       (declare (ignore port))
       (handle-sdl3-window-event ,event-key (sdl3-mirror-sheet mirror)
                                  timestamp data1 data2))))

(define-sdl3-window-handler :window-close-requested :close)
(define-sdl3-window-handler :window-exposed :exposed)
(define-sdl3-window-handler :window-shown :shown)
(define-sdl3-window-handler :window-hidden :hidden)
(define-sdl3-window-handler :window-minimized :minimized)
(define-sdl3-window-handler :window-maximized :maximized)
(define-sdl3-window-handler :window-restored :restored)
(define-sdl3-window-handler :window-resized :resized)
(define-sdl3-window-handler :window-pixel-size-changed :pixel-size-changed)
(define-sdl3-window-handler :window-moved :moved)
(define-sdl3-window-handler :window-focus-gained :focus-gained)
(define-sdl3-window-handler :window-focus-lost :focus-lost)
(define-sdl3-window-handler :window-mouse-enter :enter)
(define-sdl3-window-handler :window-mouse-leave :leave)
(define-sdl3-window-handler :window-hit-test :hit-test)
(define-sdl3-window-handler :window-iccp-changed :iccprof-changed)
(define-sdl3-window-handler :window-display-changed :display-changed)
(define-sdl3-window-handler :window-display-scale-changed :display-scale-changed)
(define-sdl3-window-handler :window-safe-area-changed :safe-area-changed)

(defgeneric handle-sdl3-window-event (event-key sheet timestamp data1 data2)
  (:method (event-key sheet timestamp data1 data2)
    (log:info "Unhandled window event ~s." event-key)))

;;; Close and redraw.

(defmethod handle-sdl3-window-event ((key (eql :close)) sheet stamp d1 d2)
  (make-instance 'window-manager-delete-event :sheet sheet :timestamp stamp))

;;; https://forums.libsdl.org/viewtopic.php?p=34408
;;;
;;; FIXME The :EXPOSED event is signaled when the window is obscured by
;;; another and the part of the content should be redrawn SDL3 does not
;;; include in the event the information about the exposed rectangle. That
;;; forces us to redraw whole window. Kind of gross, but may be mitigated by
;;; using a compositing window manager.
(defmethod handle-sdl3-window-event ((key (eql :exposed)) sheet stamp d1 d2)
  (log:info "Window exposed")
  (make-instance 'window-repaint-event :sheet sheet :region +everywhere+))

;;; The window manager places the window, and the position is reported by the
;;; window configuration event. The sheet must be placed in the window: the
;;; region of a top-level sheet is the interior of its window and the sheet
;;; transformation maps the sheet coordinates to the screen. The standard
;;; TOP-LEVEL-SHEET-PANE does that, but a sheet which implements
;;; TOP-LEVEL-SHEET-MIXIN on its own (i.e the PLAIN-SHEET) would keep
;;; desktop-based coordinates - the mirror geometry (and so the sheet device
;;; region) includes the position of the window on the desktop, hence the
;;; whole output would be clipped away as soon as the window manager places
;;; the window anywhere else than the desktop origin.
;;;
;;; This method is idempotent: when the geometry is already correct then
;;; %SET-SHEET-REGION-AND-TRANSFORMATION does nothing.
(defmethod handle-event :after ((sheet mirrored-sheet-mixin)
                                (event window-configuration-event))
  (when (typep (ignore-errors (port sheet)) 'sdl3.port)
    (with-bounding-rectangle* (x y :width width :height height)
        (window-event-native-region event)
      ;; We change the sheet geometry, not the window geometry, so the window
      ;; must not be moved or resized as a result (see %SET-MIRROR-GEOMETRY).
      (let ((climi::*configuration-event-p* sheet))
        (climi::%set-sheet-region-and-transformation
         sheet
         (make-bounding-rectangle 0 0 width height)
         (make-translation-transformation x y))
        ;; The mirror geometry is updated by the :BEFORE method which
        ;; specializes on MIRRORED-SHEET-MIXIN, and the native geometry of the
        ;; sheet must follow it. The region and the transformation are often
        ;; unchanged (i.e the window is created with the geometry which the
        ;; sheet already has), so the geometry must be recomputed explicitly -
        ;; otherwise the sheet keeps an invalid native geometry and no frame is
        ;; ever drawn (the image of the mirror is allocated as a part of this
        ;; computation).
        (climi::update-mirror-geometry sheet)))))

(defmethod handle-event :after ((sheet mirrored-sheet-mixin)
                                (event sdl3-scale-change-event))
  ;; The default WINDOW-CONFIGURATION-EVENT method above has already
  ;; reallocated the image at the new pixel scale.  A scale change does not
  ;; necessarily change the sheet transformation, so ask for the whole frame
  ;; to be painted again.
  (when (typep (ignore-errors (port sheet)) 'sdl3.port)
    (dispatch-repaint sheet +everywhere+)))

;;; The window manager is not required to deliver a configuration event when
;;; the window is created, so the native transformation and the native region
;;; are set thanks to this event. The whole geometry is queried from the
;;; window system, because a window manager may have adjusted it.
(defmethod handle-sdl3-window-event ((key (eql :shown)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window shown")
  (alx:when-let ((mirror (sheet-mirror sheet)))
    ;; The pixel density may only be known after the window is mapped, so
    ;; refresh it before the first frame is allocated. A changed scale is
    ;; reported through the specialized configuration event.
    (or (note-sdl3-window-pixel-scale sheet "Window shown")
        (make-window-configuration-event sheet mirror))))

(defmethod handle-sdl3-window-event ((key (eql :hidden)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:debug "Window hidden"))

;;; Iconification. CLIM does not define dedicated events for the window
;;; being maximized, but from the perspective of the window manager the window
;;; is mapped in both cases (see also the CLX backend).

(defmethod handle-sdl3-window-event ((key (eql :minimized)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window minimized")
  (make-instance 'window-manager-iconify-event :sheet sheet))

(defmethod handle-sdl3-window-event ((key (eql :maximized)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window maximized")
  (make-instance 'window-manager-deiconify-event :sheet sheet))

(defmethod handle-sdl3-window-event ((key (eql :restored)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window restored")
  (make-instance 'window-manager-deiconify-event :sheet sheet))

;;; SDL_EVENT_WINDOW_RESIZED is reported in window coordinates. The drawable
;;; pixel size is reported separately by SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED;
;;; the sheet geometry must use the former.
(defmethod handle-sdl3-window-event ((key (eql :resized)) sheet stamp d1 d2)
  (declare (ignore stamp))
  (log:info "Window size changed to ~s ~s" d1 d2)
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (make-window-configuration-event sheet mirror :width d1 :height d2)))

(defmethod handle-sdl3-window-event ((key (eql :pixel-size-changed)) sheet stamp d1 d2)
  (declare (ignore stamp))
  (log:debug "Window pixel size changed to ~s ~s" d1 d2)
  (note-sdl3-window-pixel-scale sheet "Window pixel size changed"))

(defmethod handle-sdl3-window-event ((key (eql :display-scale-changed)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (note-sdl3-window-pixel-scale sheet "Window display scale changed"))

(defmethod handle-sdl3-window-event ((key (eql :safe-area-changed)) sheet stamp d1 d2)
  (declare (ignore sheet stamp d1 d2))
  (log:debug "Window safe area changed"))

(defmethod handle-sdl3-window-event ((key (eql :hit-test)) sheet stamp d1 d2)
  (declare (ignore sheet stamp d1 d2))
  (log:debug "Window hit test (ignoring)"))

(defmethod handle-sdl3-window-event ((key (eql :iccprof-changed)) sheet stamp d1 d2)
  (declare (ignore sheet stamp d1 d2))
  (log:debug "Window icc profile changed (ignoring)"))

(defmethod handle-sdl3-window-event ((key (eql :display-changed)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (or (note-sdl3-window-pixel-scale sheet "Window display changed")
      (log:debug "Window display changed (pixel scale unchanged)")))

;;; The position is reported by the event, the size is queried from the window
;;; system (see MAKE-WINDOW-CONFIGURATION-EVENT).
(defmethod handle-sdl3-window-event ((key (eql :moved)) sheet stamp d1 d2)
  (declare (ignore stamp))
  (log:info "Window position changed to ~s ~s" d1 d2)
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (make-window-configuration-event sheet mirror :x d1 :y d2)))

;;; Keyboard focus

(defmethod handle-sdl3-window-event ((key (eql :focus-gained)) sheet stamp d1 d2)
  (make-instance 'window-manager-focus-event :sheet sheet))

(defmethod handle-sdl3-window-event ((key (eql :focus-lost)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:debug "Window keyboard focus lost")
  ;; A composition (the text being composed by the input method) cannot survive
  ;; the window losing the keyboard focus, and SDL3 does not necessarily report
  ;; the end of the composition, so drop it here - otherwise the application
  ;; would keep drawing the abandoned preedit.  See NOTE-TEXT-EDITING.
  (alx:when-let ((port (port sheet)))
    (when (typep port 'sdl3.port)
      (note-text-editing port nil "" 0)))
  (make-instance 'window-manager-focus-lost-event :sheet sheet))

(defmethod handle-sdl3-window-event ((key (eql :take-focus)) sheet stamp d1 d2)
  (log:debug "Window keyboard take focus opportunity (ignoring)"))

;;; Pointer focus

;;; XXX SDL3 specifies both enter and leave events as window events while
;;; CLIM treats them as pointer events. To generate an appropriate boundary
;;; event we need to query the pointer position.

(defmethod handle-sdl3-window-event ((key (eql :enter)) sheet stamp d1 d2)
  (let* ((port *sdl3.port*)
         (pointer (port-pointer port))
         (modifier-state (port-modifier-state port)))
    (multiple-value-bind (x y) (climi::sheet-pointer-position sheet pointer)
      (make-instance 'pointer-enter-event
                     :sheet sheet :modifier-state modifier-state
                     :pointer pointer :x x :y y))))

(defmethod handle-sdl3-window-event ((key (eql :leave)) sheet stamp d1 d2)
  (let* ((port *sdl3.port*)
         (pointer (port-pointer port))
         (modifier-state (port-modifier-state port)))
    (multiple-value-bind (x y) (climi::sheet-pointer-position sheet pointer)
      (make-instance 'pointer-exit-event
                     :sheet sheet :modifier-state modifier-state
                     :pointer pointer :x x :y y))))
