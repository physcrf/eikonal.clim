;;; Syntactic sugar for code cariosity.

(in-package #:eikonal.clim.sdl3)


;;; Bitmasks, type accessors etc -- cl-libsdl3 has incomplete definitions, so
;;; we use these only as a reference, while the actual data is curbed from
;;; wiki.libsdl.org and the library source code (via autowrap and manually).

;;; https://wiki.libsdl.org/SDL_Init
(autowrap:define-bitmask-from-constants (sdl-init-flags)
  eikonal.clim.sdl3.ffi:+sdl-init-audio+
  eikonal.clim.sdl3.ffi:+sdl-init-video+
  eikonal.clim.sdl3.ffi:+sdl-init-joystick+
  eikonal.clim.sdl3.ffi:+sdl-init-haptic+
  eikonal.clim.sdl3.ffi:+sdl-init-gamepad+
  eikonal.clim.sdl3.ffi:+sdl-init-events+
  eikonal.clim.sdl3.ffi:+sdl-init-sensor+
  eikonal.clim.sdl3.ffi:+sdl-init-camera+)

(autowrap:define-bitmask-from-constants (sdl3-keymod)
  eikonal.clim.sdl3.ffi:+sdl-kmod-shift+
  eikonal.clim.sdl3.ffi:+sdl-kmod-ctrl+
  eikonal.clim.sdl3.ffi:+sdl-kmod-alt+
  eikonal.clim.sdl3.ffi:+sdl-kmod-gui+
  eikonal.clim.sdl3.ffi:+sdl-kmod-lalt+
  eikonal.clim.sdl3.ffi:+sdl-kmod-ralt+
  eikonal.clim.sdl3.ffi:+sdl-kmod-lgui+
  eikonal.clim.sdl3.ffi:+sdl-kmod-rgui+
  eikonal.clim.sdl3.ffi:+sdl-kmod-lshift+
  eikonal.clim.sdl3.ffi:+sdl-kmod-rshift+
  eikonal.clim.sdl3.ffi:+sdl-kmod-lctrl+
  eikonal.clim.sdl3.ffi:+sdl-kmod-rctrl+
  eikonal.clim.sdl3.ffi:+sdl-kmod-level5+
  eikonal.clim.sdl3.ffi:+sdl-kmod-mode+
  eikonal.clim.sdl3.ffi:+sdl-kmod-scroll+)

(autowrap:define-bitmask-from-enum
    (sdl3-cursor-flags eikonal.clim.sdl3.ffi:sdl-system-cursor))

(defun sdl3.bool (value)
  (if value 1 0))

(defun map-system-cursor (cursor-name)
  (autowrap:mask 'sdl3-cursor-flags
                 (case cursor-name
                   ((nil :default :arrow) :default)
                   ((:prompt :i-beam)     :text)
                   ((:button :hand)       :pointer)
                   ((:busy :wait)         :wait)
                   ((:not-allowed)        :not-allowed)
                   ((:position)           :crosshair)
                   ((:move)               :move)
                   ((:arrow-we)           :ew-resize)
                   ((:arrow-ns)           :ns-resize)
                   ((:grab)               :pointer) ;not perfect
                   ((:help)               :pointer) ;not perfect
                   (otherwise
                    (log:warn "Cursor name ~s is not recognized." cursor-name)
                    :default))))

;; https://wiki.libsdl.org/sdl3/SDL_WindowFlags
(autowrap:define-bitmask-from-constants (sdl-window-flags)
  eikonal.clim.sdl3.ffi:+sdl-window-fullscreen+
  eikonal.clim.sdl3.ffi:+sdl-window-opengl+
  eikonal.clim.sdl3.ffi:+sdl-window-hidden+
  eikonal.clim.sdl3.ffi:+sdl-window-borderless+
  eikonal.clim.sdl3.ffi:+sdl-window-resizable+
  eikonal.clim.sdl3.ffi:+sdl-window-minimized+
  eikonal.clim.sdl3.ffi:+sdl-window-maximized+
  eikonal.clim.sdl3.ffi:+sdl-window-high-pixel-density+
  eikonal.clim.sdl3.ffi:+sdl-window-mouse-grabbed+
  eikonal.clim.sdl3.ffi:+sdl-window-always-on-top+
  eikonal.clim.sdl3.ffi:+sdl-window-utility+
  eikonal.clim.sdl3.ffi:+sdl-window-tooltip+
  eikonal.clim.sdl3.ffi:+sdl-window-popup-menu+
  eikonal.clim.sdl3.ffi:+sdl-window-keyboard-grabbed+
  eikonal.clim.sdl3.ffi:+sdl-window-transparent+
  eikonal.clim.sdl3.ffi:+sdl-window-not-focusable+)

(defvar *sdl3-hidpi-scale-override* nil
  "Testing/debugging override for the SDL3 image pixel scale.

When bound to a positive number, SDL3 mirrors allocate and draw their frame at
that scale even when SDL reports a 1x Display.  The environment variable
EIKONAL_HIDPI_SCALE has the same effect.")

(defun sdl3-hidpi-scale-override ()
  (or *sdl3-hidpi-scale-override*
      (let ((value (uiop:getenv "EIKONAL_HIDPI_SCALE")))
        (when value
          (let ((*read-eval* nil))
            (let ((number (ignore-errors (read-from-string value))))
              (when (and (realp number) (plusp number))
                (coerce number 'single-float))))))))

(defun sdl3-highdpi-requested-p ()
  "Does the caller ask for a high-density SDL3 back buffer?

EIKONAL_HIDPI=1 opt-in keeps the previous behavior; EIKONAL_HIDPI_SCALE > 1
also implies it so a 1x desktop can simulate a scaled device in tests."
  (or (string= (or (uiop:getenv "EIKONAL_HIDPI") "") "1")
      (let ((scale (sdl3-hidpi-scale-override)))
        (and scale (> scale 1.0)))))

(defun sdl3-compute-window-pixel-scale (window)
  "Return the pixel scale for WINDOW.  Must be called on the SDL3 thread.

The override wins (for tests and for a 1x machine simulating a 2x screen);
otherwise the SDL3 window pixel density is used when high-DPI is requested.
Unknown or unusable values fall back to 1.0."
  (or (sdl3-hidpi-scale-override)
      (when (sdl3-highdpi-requested-p)
        (let ((density (eikonal.clim.sdl3.ffi.functions:sdl-get-window-pixel-density
                        window)))
          (when (and (realp density) (> density 0))
            (coerce density 'single-float))))
      1.0))

;;; https://wiki.libsdl.org/SDL_Event - describes the event data structure.
;;; CL-SDL3 provides an abstraction that allows referring to SDL3 constants as
;;; keywords (via autowrap) - for example SDL_QuitEvent becomes :QUIT. Event
;;; types will be used to specialize the function HANDLE-SDL3-EVENT.

;;; https://wiki.libsdl.org/SDL_Event
(defvar *event-type-accessors*
  '(((:quit) :quit)
    ((:window-shown :window-hidden :window-exposed :window-moved
      :window-resized :window-pixel-size-changed :window-metal-view-resized
      :window-minimized :window-maximized :window-restored
      :window-mouse-enter :window-mouse-leave
      :window-focus-gained :window-focus-lost
      :window-close-requested :window-hit-test
      :window-iccprof-changed :window-display-changed
      :window-display-scale-changed :window-safe-area-changed
      :window-occluded :window-enter-fullscreen :window-leave-fullscreen
      :window-destroyed :window-hdr-state-changed) :window)
    ((:display-orientation :display-added :display-removed :display-moved
      :display-desktop-mode-changed :display-current-mode-changed
      :display-content-scale-changed :display-usable-bounds-changed) :display)
    ((:key-down :key-up) :key)
    ;; SDL_EVENT_KEYMAP_CHANGED carries no data, so the reference is only used
    ;; to classify the event as a core event.
    ((:keymap-changed) :type)
    ((:text-editing) :edit)
    ((:text-editing-candidates) :edit-candidates)
    ((:text-input) :text)
    ((:mouse-motion) :motion)
    ((:mouse-button-down :mouse-button-up) :button)
    ((:mouse-wheel) :wheel)
    ((:mouse-added :mouse-removed) :mdevice)
    ((:keyboard-added :keyboard-removed) :kdevice)
    ((:finger-down :finger-up :finger-motion :finger-canceled) :tfinger)
    ((:clipboard-update) :clipboard)
    ((:drop-file :drop-text :drop-begin :drop-complete :drop-position) :drop)
    ((:user) :user)))

(autowrap:define-enum-from-constants (display-orientation)
  eikonal.clim.sdl3.ffi:+sdl-orientation-unknown+
  eikonal.clim.sdl3.ffi:+sdl-orientation-landscape+
  eikonal.clim.sdl3.ffi:+sdl-orientation-landscape-flipped+
  eikonal.clim.sdl3.ffi:+sdl-orientation-portrait+
  eikonal.clim.sdl3.ffi:+sdl-orientation-portrait-flipped+)


;;; SDL3 is expected to run in the main thread.

(defparameter *multiprocessing-p* eikonal.clim.sys:*multiprocessing-p*)

;;; ---------------------------------------------------------------------------
;;; X11 protocol errors must not kill the process.
;;;
;;; Xlib reports errors through a process-global handler and the default handler
;;; prints the error and calls exit(1). SDL3 installs its own handler while the
;;; video subsystem is initialized, but it restores the previous handler when
;;; the subsystem is quit. An error which the X server reported meanwhile is
;;; read only later (i.e when the connection is closed) and it is then
;;; delivered to the default handler, which kills the process. This is not a
;;; theoretical concern: serving a selection request whose requestor is already
;;; gone makes libsdl3 send an event to a window which doesn't exist (see the
;;; file CLIPBOARD), and on a desktop with a clipboard manager this happens
;;; within seconds.
;;;
;;; We install a handler which logs such an error instead, so it doesn't kill
;;; the process. The first error is reported with the WARN level and the
;;; following ones with the DEBUG level (a clipboard manager may provoke one
;;; every time the clipboard is updated).

#+unix
(cffi:define-foreign-library eikonal.clim.sdl3-x11
  (:unix (:or "libX11.so.6" "libX11.so" "libX11")))

#+unix
(defvar *x11-error-count* 0)

#+unix
(cffi:defcallback %x11-error-handler :int ((display :pointer) (event :pointer))
  ;; The structure XErrorEvent is { int type; Display *display; XID resourceid;
  ;; unsigned long serial; unsigned char error_code, request_code, minor_code; }
  ;; and the offsets below follow from the ABI of the platform.
  (declare (ignore display))
  (let* ((pointer-size (cffi:foreign-type-size :pointer))
         (long-size (cffi:foreign-type-size :unsigned-long))
         (resource (* 2 pointer-size))
         (serial (+ resource long-size))
         (codes (+ serial long-size)))
    (let ((code (cffi:mem-ref event :unsigned-char codes))
          (request (cffi:mem-ref event :unsigned-char (1+ codes)))
          (minor (cffi:mem-ref event :unsigned-char (+ codes 2)))
          (resource (cffi:mem-ref event :unsigned-long resource))
          (serial (cffi:mem-ref event :unsigned-long serial))
          (count (incf *x11-error-count*)))
      (if (= count 1)
          (log:warn "X11 protocol error ~a (request ~a.~a) on the resource ~
                     #x~x, serial ~a."
                    code request minor resource serial)
          (log:debug "X11 protocol error ~a (request ~a.~a) on the resource ~
                      #x~x, serial ~a (~d errors so far)."
                     code request minor resource serial count))))
  ;; Zero means "the error is ignored" - Xlib's default handler calls EXIT.
  0)

(defvar *x11-error-handler-installed-p* nil)

#+unix
(defun install-x11-error-handler ()
  (when *x11-error-handler-installed-p*
    (return-from install-x11-error-handler t))
  (handler-case
      (let* ((library (cffi:load-foreign-library 'eikonal.clim.sdl3-x11))
             (function (cffi:foreign-symbol-pointer "XSetErrorHandler"
                                                    :library library)))
        (when (null function)
          (return-from install-x11-error-handler nil))
        (flet ((set-error-handler (handler)
                 ;; XErrorHandler XSetErrorHandler(XErrorHandler handler);
                 ;; NOTE the return type is the last argument of the macro.
                 (cffi:foreign-funcall-pointer function ()
                                               :pointer handler :pointer)))
          ;; NOTE We replace a handler installed by someone else (i.e a
          ;; toolkit), because the SDL3 race described above would otherwise
          ;; kill the process. The previous handler is not chained - the
          ;; errors we see are benign races with window destruction.
          (set-error-handler (cffi:callback %x11-error-handler))
          (setf *x11-error-handler-installed-p* t)))
    (error (condition)
      (log:warn "Can't install the X11 error handler: ~a" condition)))
  *x11-error-handler-installed-p*)

#-unix
(defun install-x11-error-handler ()
  nil)

;;; Subsystems that are initialized together with the video. This backend does
;;; not use audio, joysticks, haptics, game controllers nor sensors, and
;;; initializing them may have unwelcome consequences (i.e initializing an
;;; audio device may hang the process when the system has no sound card, and
;;; initializing haptics signals an error when the system has no udev).
;;;
;;; If you need any of them, then add the respective keyword, i.e
;;;
;;;     (pushnew :audio *sdl3.init-flags*)
(defparameter *sdl3.init-flags* '(:video :events))

(defvar *initialized-p* nil)
(defvar *initialized-cv* (eikonal.clim.sys:make-condition-variable))
(defvar *initialized-lock* (eikonal.clim.sys:make-lock "SDL3 init cv lock"))
;;; When the initialization fails we remember the reason so the port may
;;; signal a meaningful error instead of waiting for the initialization that
;;; will never complete.
(defvar *initialized-error* nil)

(defun sdl3.thread-p ()
  (or (and (null *multiprocessing-p*) *initialized-p*)
      (eq (eikonal.clim.sys:current-process) *initialized-p*)))

(defun assert-sdl3-thread ()
  (assert (sdl3.thread-p)))

(defun %init-sdl3 ()
  (unless *initialized-p*
    ;; Install our handler before SDL3 initializes the video subsystem, so the
    ;; handler restored by SDL3 when the subsystem is quit is ours.
    (install-x11-error-handler)
    (let ((rc (eikonal.clim.sdl3.ffi.functions:sdl-init
               (autowrap:mask-apply 'sdl-init-flags *sdl3.init-flags*))))
      (if (eikonal.clim.sdl3.bindings:sdl-true-p rc)
          (setf *initialized-error* nil)
          (setf *initialized-error* (eikonal.clim.sdl3.ffi.functions:sdl-get-error))))
    ;; The notification is performed while the lock is held so a process
    ;; waiting for the initialization can't miss it (see %WAIT-SDL3).
    (eikonal.clim.sys:with-lock-held (*initialized-lock*)
      (setf *initialized-p* (eikonal.clim.sys:current-process))
      (eikonal.clim.sys:condition-notify *initialized-cv*))
    (if *initialized-error*
        (log:error "Can't initialize eikonal.clim.sdl3: ~a" *initialized-error*)
        (log:info "Hello!"))))

;;; Wait until the SDL3 thread initializes the library. The check is performed
;;; while holding the lock - otherwise the notification might be missed.
(defun %wait-sdl3 ()
  (loop until *initialized-p*
        do (eikonal.clim.sys:with-lock-held (*initialized-lock*)
             (unless *initialized-p*
               (eikonal.clim.sys:condition-wait *initialized-cv* *initialized-lock*))))
  (when *initialized-error*
    (error "Can't initialize eikonal.clim.sdl3: ~a" *initialized-error*)))

(defun %quit-sdl3 ()
  (when *initialized-p*
    (log:info "Good bye.")
    (setf *initialized-p* nil
          *initialized-error* nil)
    (eikonal.clim.sdl3.ffi.functions:sdl-quit)))

(defun %read-sdl3 (event timeout)
  (let ((rc (if (null timeout)
                (eikonal.clim.sdl3.ffi.functions:sdl-wait-event event)
                (eikonal.clim.sdl3.ffi.functions:sdl-wait-event-timeout event timeout))))
    (= rc 1)))

(defun %poll-sdl3 (event)
  (= 1 (eikonal.clim.sdl3.ffi.functions:sdl-poll-event event)))

;;; This implements semantics of process-next-event but without distributing
;;; the event - there is no need for the port argument.
(defun %next-sdl3 (wait-function timeout)
  (when (maybe-funcall wait-function)
    (return-from %next-sdl3 (values nil :wait-function)))
  (eikonal.clim.sdl3.bindings:with-sdl-event (event)
    (alx:if-let ((ev (%read-sdl3 event timeout)))
      (let ((event-type (eikonal.clim.sdl3.bindings:get-event-type event)))
        (values (handle-sdl3-event event-type event) event-type))
      (if (maybe-funcall wait-function)
          (values nil :wait-function)
          (values nil :timeout)))))

(defun sdl3.window (window-id)
  (let ((window (eikonal.clim.sdl3.ffi.functions:sdl-get-window-from-id window-id)))
    (if (autowrap:wrapper-null-p window)
        (log:warn "Window ~s doesn't exist." window-id)
        window)))

;;; The function HANDLE-SDL3-EVENT performs libsdl calls and must be called
;;; from the same thread. All methods for that function must be specified with
;;; DEFINE-SDL3-HANDLER, or a macro DEFINE-SDL3-REQUEST that is used to define
;;; also functions that perform safe asynchronous calls with user-specified
;;; events.

(defgeneric handle-sdl3-event (key event)
  (:method (key event)
    (log:debug "Ignoring ~s ~a" key event)))

;;; Requests are submitted in a slightly roundabout way to ensure receiving
;;; results from the requesting thread:
;;;
;;; - the request pushes an sdl event with a queue to read the result
;;; - the main thread reads the event and invokes the event handler
;;; - the event handler sends the return value by a received queue
;;;
;;; When the request is not synchronized (default), then no queue is send and
;;; the return value is ignored.
;;;
;;; FIXME queues should be reused (make a pool).
;;; NIH implement our own "user events" similar to cl-sdl3

;;; The requests and the teardown requests differ only in the behavior when
;;; the SDL3 library is not initialized (see the comment below), so they share
;;; the expansion. The function must be available when the macro is expanded,
;;; hence the explicit EVAL-WHEN.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-sdl3-request-form (name args body teardown-p)
    (assert (null (intersection args lambda-list-keywords)))
    (alx:with-gensyms (sync queue timeout value present values)
      (let ((event-type (intern (format nil "CLIM-~a" name) :keyword))
            (user-data `(list ,@args :synchronize ,queue))
            (user-data-no-sync `(list ,@args)))
        `(progn
           (eikonal.clim.sdl3.bindings:register-user-event-type ,event-type)
           (defun ,name (,@args &key ((:synchronize ,sync) nil))
             (cond
               ((sdl3.thread-p)
                (handle-sdl3-event ,event-type ,user-data-no-sync))
               ((null *initialized-p*)
                ,(if teardown-p
                     `(log:debug "Ignoring the request ~s: SDL3 is not ~
                                  initialized." ',name)
                     `(cerror "Ignore request"
                              "Request ~s called, but SDL3 is not initialized."
                              ',name)))
               ((null ,sync)
                (eikonal.clim.sdl3.bindings:push-user-event ,event-type ,user-data-no-sync)
                nil)
               (t
                ;; The handler returns a list of values (see below), because a
                ;; synchronous request must not lose them.
                (let ((,queue (tch:make-queue))
                      (,timeout (and (numberp ,sync) ,sync))
                      (,values nil))
                  (eikonal.clim.sdl3.bindings:push-user-event ,event-type ,user-data)
                  (setf ,values
                        (if ,timeout
                            (tch:try-pop-queue ,queue :timeout ,timeout)
                            ;; Wait for the result, but don't do it forever:
                            ;; when the event loop is gone then the request will
                            ;; never be processed, and the caller would block
                            ;; indefinitely.
                            (loop (multiple-value-bind (,value ,present)
                                      (tch:try-pop-queue ,queue :timeout 0.5)
                                    (when ,present
                                      (return ,value))
                                    (unless *initialized-p*
                                      ,(if teardown-p
                                           `(progn
                                              ;; The port is already down; there
                                              ;; is nothing left to destroy.  The
                                              ;; teardown request must not signal
                                              ;; from a thread whose unwinding we
                                              ;; do not control.
                                              (log:debug "Ignoring the teardown ~
                                                          request ~s: SDL3 is no ~
                                                          longer initialized."
                                                         ',name)
                                              (return nil))
                                           `(error "The SDL3 event loop is not ~
                                                    running, so the request ~s ~
                                                    can't be processed."
                                                   ',name)))))))
                  (values-list ,values)))))
           (define-sdl3-handler (^event ,event-type) ,args
             (assert-sdl3-thread)
             (block ,name ,@body)))))))

(defmacro define-sdl3-request (name args &body body)
  (expand-sdl3-request-form name args body nil))

;;; Some requests are issued while the port (or the whole application) is
;;; being torn down, i.e destroying a mirror which was created before the
;;; SDL3 library has been quit, or freeing the resources of a port. When the
;;; library is not initialized anymore then there is nothing to do - the
;;; resources it owned are gone with it - so such requests are ignored
;;; instead of signaling an error. Otherwise a delayed teardown would signal
;;; an unhandled error (i.e when the application exits while a frame is
;;; displayed and the order of thread unwinding is not under our control).
(defmacro define-sdl3-teardown-request (name args &body body)
  (expand-sdl3-request-form name args body t))

(defmacro define-sdl3-handler ((event type) args &body body)
  (alx:with-gensyms (event-key)
    `(defmethod handle-sdl3-event ((,event-key (eql ,type)) ,event)
       (declare (ignorable ,event-key ,event))
       ,@(expand-handler-for-event event type args body))))

(defun expand-handler-for-event (event-var event-type args body)
  (alx:if-let ((r-key (second (find event-type *event-type-accessors*
                                    :key #'first :test #'member))))
    (expand-handler-for-core-event event-var r-key args body)
    (expand-handler-for-user-event event-var args body)))

(defun expand-handler-for-core-event (event-var reference args body)
  (when (null args)
    (return-from expand-handler-for-core-event body))
  `((let ,(loop for arg-name in args
                for arg-key = (alx:make-keyword arg-name)
                for arg-val = `(plus-c:c-ref
                                ,event-var eikonal.clim.sdl3.ffi:sdl-event ,reference ,arg-key)
                collect `(,arg-name ,arg-val))
      (declare (ignorable ,@args))
      ,@body)))

(defun expand-user-event-args (event-var)
  ;; When the event-var is a list then we are called "directly" so there is no
  ;; need get user data from the event. Otherwise it is an asynchronous call.
  `(if (listp ,event-var)
       ,event-var
       (let ((code (plus-c:c-ref ,event-var eikonal.clim.sdl3.ffi:sdl-event :user :code)))
         (eikonal.clim.sdl3.bindings::get-user-data code))))

(defun expand-handler-for-user-event (event-var args body)
  (alx:with-gensyms (result condition queue)
    `((destructuring-bind (,@args &key ((:synchronize ,queue) nil))
          ,(expand-user-event-args event-var)
        (declare (ignorable ,@args))
        (if (null ,queue)
            (progn ,@body)
            ;; The result is a list of values, because the requesting process
            ;; receives them with VALUES-LIST.
            (let (,result)
              (unwind-protect
                   (handler-case
                       (setf ,result (multiple-value-list (progn ,@body)))
                     ;; The error is reported to the requesting process as the
                     ;; result of the request. It must not be propagated
                     ;; because that would stop the event loop (and the port
                     ;; with it).
                     (serious-condition (,condition)
                       (log:error "Error while handling the request: ~a"
                                  ,condition)
                       (setf ,result (list ,condition))))
                (tch:push-queue ,result ,queue))
              (values-list ,result)))))))
