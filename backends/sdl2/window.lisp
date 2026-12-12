(in-package #:eikonal.clim.sdl2)

;;; Usually ports start with a software renderer, and then evolve towards faster
;;; drawing. A separate base port with null medium saves us from the refactor in
;;; the future, because medium is often tightly coupled with mirror and port.

(defmethod make-medium ((port sdl2.port) sheet)
  (make-instance 'eikonal.clim.null:null-medium :port port :sheet sheet))

;;; SDL2 window on Wayland is not shown until the surface is created. For our
;;; null mirror to be visible, we need to do a minimal amount of "rendering".
;;; On other platforms if we don't do this, we can have a buffer with garbage,
;;; so overall calling this function is beneficial in all cases.
(define-sdl2-request prepare-surface (mirror)
  (let* ((window (sdl2-mirror-window mirror))
         (surface (eikonal.sdl2:get-window-surface window))
         (width (eikonal.sdl2:surface-width surface))
         (height (eikonal.sdl2:surface-height surface))
         (rectangle (eikonal.sdl2:make-rect 0 0 width height)))
    (eikonal.sdl2.ffi.functions:sdl-lock-surface surface)
    (unwind-protect
         (eikonal.sdl2.ffi.functions:sdl-fill-rect surface rectangle #x002828)
      (eikonal.sdl2.ffi.functions:sdl-unlock-surface surface))
    (eikonal.sdl2.ffi.functions:sdl-update-window-surface window)))

(defmethod realize-mirror ((port sdl2.port) (sheet unmanaged-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title "(CLIM)")
           (flags '(:borderless))
           (mirror (sdl2-create-mirror
                    'sdl2.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      mirror)))

(defmethod realize-mirror ((port sdl2.port) (sheet top-level-sheet-mixin))
  (with-bounding-rectangle* (x y :width w :height h) sheet
    (let* ((title (sheet-pretty-name sheet))
           (flags '(:hidden :resizable))
           (mirror (sdl2-create-mirror
                    'sdl2.mirror sheet title x y w h flags :synchronize t)))
      (register-resource port mirror)
      (alx:when-let ((icon (sheet-icon sheet)))
        (let ((resource (ensure-resource (port (alx:ensure-car icon))
                          (sdl2-create-rgb-surface-from-image
                           ^clim-object :synchronize t))))
          (change-window-icon mirror resource)))
      mirror)))

#+ (or) ;; SDL2 port does not implement mirrored sub-windows.
(defmethod realize-mirror ((port sdl2.port) (sheet mirrored-sheet-mixin))
  (error "ENOTIMLEMENTED"))

(defmethod destroy-mirror ((port sdl2.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((mirror (sheet-direct-mirror sheet)))
    (destroy-window mirror :synchronize t)
    (deregister-resource port mirror)))

(defmethod set-mirror-geometry
    ((port sdl2.port) (sheet mirrored-sheet-mixin) region)
  (with-bounding-rectangle* (x1 y1 x2 y2 :width w :height h) region
    (change-window-size (sheet-direct-mirror sheet) x1 y1 w h)
    (values x1 y1 x2 y2)))

(defmethod enable-mirror ((port sdl2.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (show-window window)
    (prepare-surface window)))

(defmethod disable-mirror ((port sdl2.port) (sheet mirrored-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (hide-window window)))

;;; The following functions are specific to top-level sheets.

(defmethod set-mirror-name
    ((port sdl2.port) (sheet top-level-sheet-mixin) name)
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (change-window-title window name)))

(defmethod set-mirror-icon
    ((port sdl2.port) (sheet top-level-sheet-mixin) icon)
  (alx:when-let ((mirror (sheet-direct-mirror sheet)))
    (alx:if-let ((icon (sheet-icon sheet)))
      (let ((resource (ensure-resource (port (alx:ensure-car icon))
                        (sdl2-create-rgb-surface-from-image
                         ^clim-object :synchronize t))))
        (change-window-icon mirror resource))
      (log:warn "Unsupported operation: remove a window icon."))))

(defmethod shrink-mirror ((port sdl2.port) (sheet top-level-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (minimize-window window)))

(defmethod unshrink-mirror ((port sdl2.port) (sheet top-level-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (restore-window window)))

(defmethod raise-mirror ((port sdl2.port) (sheet top-level-sheet-mixin))
  (alx:when-let ((window (sheet-direct-mirror sheet)))
    (raise-window window)))

(defmethod bury-mirror ((port sdl2.port) (sheet top-level-sheet-mixin))
  (log:warn "Unsupported operation: BURY-MIRROR."))


;;; Requests
(defun sdl2-highdpi-requested-p ()
  "T3b: opt-in high-DPI framebuffer (EIKONAL_HIDPI=1), default off.

The window keeps logical coordinates; ALLOW_HIGHDPI makes the drawable larger
on a scaled display.  Native rendering (frame/texture at framebuffer size) is a
later slice; on a 1x desktop this flag changes nothing."
  (let ((value (uiop:getenv "EIKONAL_HIDPI")))
    (and value (string= value "1"))))

(defun sdl2-top-level-window-flags ()
  (if (sdl2-highdpi-requested-p)
      '(:hidden :resizable :allow-highdpi)
      '(:hidden :resizable)))

(define-sdl2-request create-window (title x y w h flags)
  (setf x (floor x) y (floor y) w (ceiling w) h (ceiling h))
  (let* ((flags (autowrap:mask-apply 'sdl-window-flags flags))
         (window (eikonal.sdl2.ffi.functions:sdl-create-window
                  title x y w h flags)))
    (eikonal.sdl2.ffi.functions:sdl-get-window-id window)))

;;; Teardown request: the mirror may be destroyed after the SDL2 library has
;;; been quit (the window is gone with it), see DEFINE-SDL2-TEARDOWN-REQUEST.
(define-sdl2-teardown-request destroy-window (mirror)
  (free-sdl2-resource mirror)
  nil)

(define-sdl2-request change-window-title (mirror title)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-set-window-title window title)))

;;; FIXME SDL2 can't remove the icon(!).
(define-sdl2-request change-window-icon (mirror object)
  (let ((window (sdl2-mirror-window mirror))
        (icon (sdl2-image-surface object)))
    (eikonal.sdl2.ffi.functions:sdl-set-window-icon window icon)))

(define-sdl2-request change-window-size (mirror x y w h)
  (let ((window (sdl2-mirror-window mirror)))
    (setf x (floor x) y (floor y) w (ceiling w) h (ceiling h))
    (eikonal.sdl2.ffi.functions:sdl-set-window-position window x y)
    (eikonal.sdl2.ffi.functions:sdl-set-window-size window w h)))

;;; Teardown request: a frame may be disabled after the port has been stopped.
(define-sdl2-teardown-request hide-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-hide-window window)))

(define-sdl2-request show-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-show-window window)))

(define-sdl2-request minimize-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-minimize-window window)))

(define-sdl2-request maximize-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-maximize-window window)))

(define-sdl2-request restore-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-restore-window window)))

;;; Specified by SDL2 but doesn't seem to work on X11.
(define-sdl2-request raise-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-raise-window window)))

#+ (or) ;; Not specified by SDL2.
(define-sdl2-request bury-window (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-bury-window window)))

;;; https://wiki.libsdl.org/sdl2/SDL_GetWindowSize
;;;
;;; The window size and position are expressed in window coordinates, i.e the
;;; same coordinate system that is used by the pointer and by the sheet
;;; geometry. The size of the framebuffer (the drawable) is expressed in
;;; pixels and it may be different from the window size when the display has
;;; a scaling factor (i.e a HiDPI screen). The framebuffer size is specific to
;;; the renderer, so it is queried by the medium which presents the frame (see
;;; MEDIUM-SW and MEDIUM-HW).
(define-sdl2-request get-window-size (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (plus-c:c-with ((w :int) (h :int))
      (eikonal.sdl2.ffi.functions:sdl-get-window-size window
                                              (w plus-c:&)
                                              (h plus-c:&))
      (values w h))))

(define-sdl2-request get-window-position (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (plus-c:c-with ((x :int) (y :int))
      (eikonal.sdl2.ffi.functions:sdl-get-window-position window
                                                  (x plus-c:&)
                                                  (y plus-c:&))
      (values x y))))

(define-sdl2-request get-window-dimensions (mirror)
  (let ((window (sdl2-mirror-window mirror)))
    (plus-c:c-with ((x :int) (y :int) (w :int) (h :int))
      (eikonal.sdl2.ffi.functions:sdl-get-window-position window
                                                  (x plus-c:&)
                                                  (y plus-c:&))
      (eikonal.sdl2.ffi.functions:sdl-get-window-size window
                                              (w plus-c:&)
                                              (h plus-c:&))
      (values x y w h))))

;;; The region of a window configuration event is the native region of the
;;; sheet: the position of the window on the desktop and its size in window
;;; coordinates. The window manager event doesn't necessarily report the whole
;;; geometry (i.e SDL2 reports the position when the window is moved, but not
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


;;; Window SDL2 event handlers.

;;; Between pressing quit and the actual close the user may still use the
;;; window for a brief period, so i.e a window event may sneak in. The window
;;; event handler should ignore events to windows that are already destroyed.

(define-sdl2-handler (ev :windowevent) (event window-id timestamp data1 data2)
  (with-sdl2-window (mirror port) window-id
    (declare (ignore port))
    (let ((sheet (sdl2-mirror-sheet mirror))
          (event-key (autowrap:enum-key '(:enum (windowevent.event)) event)))
      (handle-sdl2-window-event event-key sheet timestamp data1 data2))))

(defgeneric handle-sdl2-window-event (event-key sheet timestamp data1 data2)
  (:method (event-key sheet timestamp data1 data2)
    (log:info "Unhandled window event ~s." event-key)))

;;; Close and redraw.

(defmethod handle-sdl2-window-event ((key (eql :close)) sheet stamp d1 d2)
  (make-instance 'window-manager-delete-event :sheet sheet :timestamp stamp))

;;; https://forums.libsdl.org/viewtopic.php?p=34408
;;;
;;; FIXME The :EXPOSED event is signaled when the window is obscured by
;;; another and the part of the content should be redrawn SDL2 does not
;;; include in the event the information about the exposed rectangle. That
;;; forces us to redraw whole window. Kind of gross, but may be mitigated by
;;; using a compositing window manager.
(defmethod handle-sdl2-window-event ((key (eql :exposed)) sheet stamp d1 d2)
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
  (when (typep (ignore-errors (port sheet)) 'sdl2.port)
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

;;; The window manager is not required to deliver a configuration event when
;;; the window is created, so the native transformation and the native region
;;; are set thanks to this event. The whole geometry is queried from the
;;; window system, because a window manager may have adjusted it.
(defmethod handle-sdl2-window-event ((key (eql :shown)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window shown")
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (make-window-configuration-event sheet mirror)))

(defmethod handle-sdl2-window-event ((key (eql :hidden)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:debug "Window hidden"))

;;; Iconification. CLIM does not define dedicated events for the window
;;; being maximized, but from the perspective of the window manager the window
;;; is mapped in both cases (see also the CLX backend).

(defmethod handle-sdl2-window-event ((key (eql :minimized)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window minimized")
  (make-instance 'window-manager-iconify-event :sheet sheet))

(defmethod handle-sdl2-window-event ((key (eql :maximized)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window maximized")
  (make-instance 'window-manager-deiconify-event :sheet sheet))

(defmethod handle-sdl2-window-event ((key (eql :restored)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:info "Window restored")
  (make-instance 'window-manager-deiconify-event :sheet sheet))

;;; The :SIZE-CHANGED event is signaled always when the window changes its
;;; size (also when it is requested by the application), so this event is only
;;; informative - the mirror geometry is updated by :SIZE-CHANGED.
(defmethod handle-sdl2-window-event ((key (eql :resized)) sheet stamp d1 d2)
  (declare (ignore sheet))
  (log:debug "Window resized to ~s ~s at ~s" d1 d2 stamp))

(defmethod handle-sdl2-window-event ((key (eql :hit-test)) sheet stamp d1 d2)
  (declare (ignore sheet stamp d1 d2))
  (log:debug "Window hit test (ignoring)"))

(defmethod handle-sdl2-window-event ((key (eql :iccprof-changed)) sheet stamp d1 d2)
  (declare (ignore sheet stamp d1 d2))
  (log:debug "Window icc profile changed (ignoring)"))

(defmethod handle-sdl2-window-event ((key (eql :display-changed)) sheet stamp d1 d2)
  (declare (ignore sheet stamp d1 d2))
  (log:debug "Window display changed (ignoring)"))

;;; The position is reported by the event, the size is queried from the window
;;; system (see MAKE-WINDOW-CONFIGURATION-EVENT).
(defmethod handle-sdl2-window-event ((key (eql :moved)) sheet stamp d1 d2)
  (declare (ignore stamp))
  (log:info "Window position changed to ~s ~s" d1 d2)
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (make-window-configuration-event sheet mirror :x d1 :y d2)))

;;; The size is reported by the event, the position is queried from the window
;;; system (see MAKE-WINDOW-CONFIGURATION-EVENT).
(defmethod handle-sdl2-window-event ((key (eql :size-changed)) sheet stamp d1 d2)
  (declare (ignore stamp))
  (log:info "Window size changed to ~s ~s" d1 d2)
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (make-window-configuration-event sheet mirror :width d1 :height d2)))

;;; Keyboard focus

(defmethod handle-sdl2-window-event ((key (eql :focus-gained)) sheet stamp d1 d2)
  (make-instance 'window-manager-focus-event :sheet sheet))

(defmethod handle-sdl2-window-event ((key (eql :focus-lost)) sheet stamp d1 d2)
  (declare (ignore stamp d1 d2))
  (log:debug "Window keyboard focus lost")
  ;; A composition (the text being composed by the input method) cannot survive
  ;; the window losing the keyboard focus, and SDL2 does not necessarily report
  ;; the end of the composition, so drop it here - otherwise the application
  ;; would keep drawing the abandoned preedit.  See NOTE-TEXT-EDITING.
  (alx:when-let ((port (port sheet)))
    (when (typep port 'sdl2.port)
      (note-text-editing port nil "" 0)))
  (make-instance 'window-manager-focus-lost-event :sheet sheet))

(defmethod handle-sdl2-window-event ((key (eql :take-focus)) sheet stamp d1 d2)
  (log:debug "Window keyboard take focus opportunity (ignoring)"))

;;; Pointer focus

;;; XXX SDL2 specifies both enter and leave events as window events while
;;; CLIM treats them as pointer events. To generate an appropriate boundary
;;; event we need to query the pointer position.

(defmethod handle-sdl2-window-event ((key (eql :enter)) sheet stamp d1 d2)
  (let* ((port *sdl2.port*)
         (pointer (port-pointer port))
         (modifier-state (port-modifier-state port)))
    (multiple-value-bind (x y) (climi::sheet-pointer-position sheet pointer)
      (make-instance 'pointer-enter-event
                     :sheet sheet :modifier-state modifier-state
                     :pointer pointer :x x :y y))))

(defmethod handle-sdl2-window-event ((key (eql :leave)) sheet stamp d1 d2)
  (let* ((port *sdl2.port*)
         (pointer (port-pointer port))
         (modifier-state (port-modifier-state port)))
    (multiple-value-bind (x y) (climi::sheet-pointer-position sheet pointer)
      (make-instance 'pointer-exit-event
                     :sheet sheet :modifier-state modifier-state
                     :pointer pointer :x x :y y))))
