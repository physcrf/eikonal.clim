;;; Syntactic sugar for code cariosity.

(in-package #:eikonal.clim.sdl2)


;;; Bitmasks, type accessors etc -- cl-libsdl2 has incomplete definitions, so
;;; we use these only as a reference, while the actual data is curbed from
;;; wiki.libsdl.org and the library source code (via autowrap and manually).

;;; https://wiki.libsdl.org/SDL_Init
(autowrap:define-bitmask-from-constants (sdl-init-flags)
  eikonal.sdl2.ffi:+sdl-init-timer+
  eikonal.sdl2.ffi:+sdl-init-audio+
  eikonal.sdl2.ffi:+sdl-init-video+
  eikonal.sdl2.ffi:+sdl-init-joystick+
  eikonal.sdl2.ffi:+sdl-init-haptic+
  eikonal.sdl2.ffi:+sdl-init-gamecontroller+
  eikonal.sdl2.ffi:+sdl-init-events+
  eikonal.sdl2.ffi:+sdl-init-sensor+
  eikonal.sdl2.ffi:+sdl-init-noparachute+       ; ignored (compatibility)
  eikonal.sdl2.ffi:+sdl-init-everything+)

(autowrap:define-bitmask-from-enum
    (sdl2-keymod eikonal.sdl2.ffi:sdl-keymod))

(autowrap:define-bitmask-from-enum
    (sdl2-cursor-flags eikonal.sdl2.ffi:sdl-system-cursor))

(defun sdl2.bool (value)
  (if value
      (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-bool :true)
      (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-bool :false)))

(defun map-system-cursor (cursor-name)
  (autowrap:mask 'sdl2-cursor-flags
                 (case cursor-name
                   ((nil :default :arrow) :system-cursor-arrow)
                   ((:prompt :i-beam)     :system-cursor-ibeam)
                   ((:button :hand)       :system-cursor-hand)
                   ((:busy :wait)         :system-cursor-wait)
                   ((:not-allowed)        :system-cursor-no)
                   ((:position)           :system-cursor-crosshair)
                   ((:move)               :system-cursor-sizeall)
                   ((:arrow-we)           :system-cursor-sizewe)
                   ((:arrow-ns)           :system-cursor-sizens)
                   ((:grab)               :system-cursor-hand) ;not perfect
                   ((:help)               :system-cursor-hand) ;not perfect
                   (otherwise
                    (log:warn "Cursor name ~s is not recognized." cursor-name)
                    :system-cursor-arrow))))

;; https://wiki.libsdl.org/sdl2/SDL_WindowFlags
(autowrap:define-bitmask-from-enum
    (sdl-window-flags eikonal.sdl2.ffi:sdl-window-flags))

;;; https://wiki.libsdl.org/SDL_Event - describes the event data structure.
;;; CL-SDL2 provides an abstraction that allows referring to SDL2 constants as
;;; keywords (via autowrap) - for example SDL_QuitEvent becomes :QUIT. Event
;;; types will be used to specialize the function HANDLE-SDL2-EVENT.

;;; https://wiki.libsdl.org/SDL_Event
(defvar *event-type-accessors*
  '(((:audiodeviceadded :audiodeviceremoved)                                     :adevice)
    ((:controlleraxismotion)                                                     :caxis)
    ((:controllerbuttondown :controllerbuttonup)                                 :cbutton)
    ((:controllerdeviceadded :controllerdeviceremoved :controllerdeviceremapped) :cdevice)
    ((:dollargesture :dollarrecord)                                              :dgesture)
    ((:dropfile :droptext :dropbegin :dropcomplete)                              :drop)
    ((:fingermotion :fingerdown :fingerup)                                       :tfinger)
    ((:keydown :keyup)                                                           :key)
    ;; SDL_KEYMAPCHANGED carries no data (it has only a type and a timestamp),
    ;; so the reference is not used - the handler takes no arguments. The entry
    ;; is required to tell that the event is a core event: a handler for an
    ;; unknown type is expanded as a handler of a user event, and then it would
    ;; read the user data of the event (which is garbage for a core event) and
    ;; signal an error in the SDL2 loop (i.e abort the whole application).
    ((:keymapchanged)                                                            :type)
    ((:joyaxismotion)                                                            :jaxis)
    ((:joyballmotion)                                                            :jball)
    ((:joyhatmotion)                                                             :jhat)
    ((:joybuttondown :joybuttonup)                                               :jbutton)
    ((:joydeviceadded :joydeviceremoved)                                         :jdevice)
    ((:mousemotion)                                                              :motion)
    ((:mousebuttondown :mousebuttonup)                                           :button)
    ((:mousewheel)                                                               :wheel)
    ((:multigesture)                                                             :mgesture)
    ((:quit)                                                                     :quit)
    ((:syswmevent)                                                               :syswm)
    ((:textediting)                                                              :edit)
    ((:textinput)                                                                :text)
    ((:userevent)                                                                :user)
    ((:windowevent)                                                              :window)))

;;; https://wiki.libsdl.org/SDL_WindowEventID
(autowrap:define-enum-from-constants (windowevent.event)
  eikonal.sdl2.ffi:+sdl-windowevent-none+
  eikonal.sdl2.ffi:+sdl-windowevent-shown+
  eikonal.sdl2.ffi:+sdl-windowevent-hidden+
  eikonal.sdl2.ffi:+sdl-windowevent-exposed+
  eikonal.sdl2.ffi:+sdl-windowevent-moved+
  eikonal.sdl2.ffi:+sdl-windowevent-resized+      ; always preceded by size-changed
  eikonal.sdl2.ffi:+sdl-windowevent-size-changed+ ; use this event to handle all resizes
  eikonal.sdl2.ffi:+sdl-windowevent-minimized+
  eikonal.sdl2.ffi:+sdl-windowevent-maximized+
  eikonal.sdl2.ffi:+sdl-windowevent-restored+
  eikonal.sdl2.ffi:+sdl-windowevent-enter+
  eikonal.sdl2.ffi:+sdl-windowevent-leave+
  eikonal.sdl2.ffi:+sdl-windowevent-focus-gained+
  eikonal.sdl2.ffi:+sdl-windowevent-focus-lost+
  eikonal.sdl2.ffi:+sdl-windowevent-close+
  eikonal.sdl2.ffi:+sdl-windowevent-take-focus+
  eikonal.sdl2.ffi:+sdl-windowevent-hit-test+
  eikonal.sdl2.ffi:+sdl-windowevent-iccprof-changed+   ; sdl 2.0.18
  eikonal.sdl2.ffi:+sdl-windowevent-display-changed+)  ; sdl 2.0.18

(autowrap:define-enum-from-constants (display-orientation)
  eikonal.sdl2.ffi:+sdl-orientation-unknown+
  eikonal.sdl2.ffi:+sdl-orientation-landscape+
  eikonal.sdl2.ffi:+sdl-orientation-landscape-flipped+
  eikonal.sdl2.ffi:+sdl-orientation-portrait+
  eikonal.sdl2.ffi:+sdl-orientation-portrait-flipped+)


;;; SDL2 is expected to run in the main thread.

(defparameter *multiprocessing-p* eikonal.clim.sys:*multiprocessing-p*)

;;; ---------------------------------------------------------------------------
;;; X11 protocol errors must not kill the process.
;;;
;;; Xlib reports errors through a process-global handler and the default handler
;;; prints the error and calls exit(1). SDL2 installs its own handler while the
;;; video subsystem is initialized, but it restores the previous handler when
;;; the subsystem is quit. An error which the X server reported meanwhile is
;;; read only later (i.e when the connection is closed) and it is then
;;; delivered to the default handler, which kills the process. This is not a
;;; theoretical concern: serving a selection request whose requestor is already
;;; gone makes libsdl2 send an event to a window which doesn't exist (see the
;;; file CLIPBOARD), and on a desktop with a clipboard manager this happens
;;; within seconds.
;;;
;;; We install a handler which logs such an error instead, so it doesn't kill
;;; the process. The first error is reported with the WARN level and the
;;; following ones with the DEBUG level (a clipboard manager may provoke one
;;; every time the clipboard is updated).

#+unix
(cffi:define-foreign-library eikonal.clim.sdl2-x11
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
      (let* ((library (cffi:load-foreign-library 'eikonal.clim.sdl2-x11))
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
          ;; toolkit), because the SDL2 race described above would otherwise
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
;;;     (pushnew :audio *sdl2.init-flags*)
(defparameter *sdl2.init-flags* '(:video :events :timer))

(defvar *initialized-p* nil)
(defvar *initialized-cv* (eikonal.clim.sys:make-condition-variable))
(defvar *initialized-lock* (eikonal.clim.sys:make-lock "SDL2 init cv lock"))
;;; When the initialization fails we remember the reason so the port may
;;; signal a meaningful error instead of waiting for the initialization that
;;; will never complete.
(defvar *initialized-error* nil)

(defun sdl2.thread-p ()
  (or (and (null *multiprocessing-p*) *initialized-p*)
      (eq (eikonal.clim.sys:current-process) *initialized-p*)))

(defun assert-sdl2-thread ()
  (assert (sdl2.thread-p)))

(defun %init-sdl2 ()
  (unless *initialized-p*
    ;; Install our handler before SDL2 initializes the video subsystem, so the
    ;; handler restored by SDL2 when the subsystem is quit is ours.
    (install-x11-error-handler)
    (let ((rc (eikonal.sdl2.ffi.functions:sdl-init
               (autowrap:mask-apply 'sdl-init-flags *sdl2.init-flags*))))
      (if (zerop rc)
          (setf *initialized-error* nil)
          (setf *initialized-error* (eikonal.sdl2.ffi.functions:sdl-get-error))))
    ;; The notification is performed while the lock is held so a process
    ;; waiting for the initialization can't miss it (see %WAIT-SDL2).
    (eikonal.clim.sys:with-lock-held (*initialized-lock*)
      (setf *initialized-p* (eikonal.clim.sys:current-process))
      (eikonal.clim.sys:condition-notify *initialized-cv*))
    (if *initialized-error*
        (log:error "Can't initialize eikonal.sdl2: ~a" *initialized-error*)
        (log:info "Hello!"))))

;;; Wait until the SDL2 thread initializes the library. The check is performed
;;; while holding the lock - otherwise the notification might be missed.
(defun %wait-sdl2 ()
  (loop until *initialized-p*
        do (eikonal.clim.sys:with-lock-held (*initialized-lock*)
             (unless *initialized-p*
               (eikonal.clim.sys:condition-wait *initialized-cv* *initialized-lock*))))
  (when *initialized-error*
    (error "Can't initialize eikonal.sdl2: ~a" *initialized-error*)))

(defun %quit-sdl2 ()
  (when *initialized-p*
    (log:info "Good bye.")
    (setf *initialized-p* nil
          *initialized-error* nil)
    (eikonal.sdl2.ffi.functions:sdl-quit)))

(defun %read-sdl2 (event timeout)
  (let ((rc (if (null timeout)
                (eikonal.sdl2.ffi.functions:sdl-wait-event event)
                (eikonal.sdl2.ffi.functions:sdl-wait-event-timeout event timeout))))
    (= rc 1)))

(defun %poll-sdl2 (event)
  (= 1 (eikonal.sdl2.ffi.functions:sdl-poll-event event)))

;;; This implements semantics of process-next-event but without distributing
;;; the event - there is no need for the port argument.
(defun %next-sdl2 (wait-function timeout)
  (when (maybe-funcall wait-function)
    (return-from %next-sdl2 (values nil :wait-function)))
  (eikonal.sdl2:with-sdl-event (event)
    (alx:if-let ((ev (%read-sdl2 event timeout)))
      (let ((event-type (eikonal.sdl2:get-event-type event)))
        (values (handle-sdl2-event event-type event) event-type))
      (if (maybe-funcall wait-function)
          (values nil :wait-function)
          (values nil :timeout)))))

(defun sdl2.window (window-id)
  (let ((window (eikonal.sdl2.ffi.functions:sdl-get-window-from-id window-id)))
    (if (autowrap:wrapper-null-p window)
        (log:warn "Window ~s doesn't exist." window-id)
        window)))

;;; The function HANDLE-SDL2-EVENT performs libsdl calls and must be called
;;; from the same thread. All methods for that function must be specified with
;;; DEFINE-SDL2-HANDLER, or a macro DEFINE-SDL2-REQUEST that is used to define
;;; also functions that perform safe asynchronous calls with user-specified
;;; events.

(defgeneric handle-sdl2-event (key event)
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
;;; NIH implement our own "user events" similar to cl-sdl2

;;; The requests and the teardown requests differ only in the behavior when
;;; the SDL2 library is not initialized (see the comment below), so they share
;;; the expansion. The function must be available when the macro is expanded,
;;; hence the explicit EVAL-WHEN.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun expand-sdl2-request-form (name args body teardown-p)
    (assert (null (intersection args lambda-list-keywords)))
    (alx:with-gensyms (sync queue timeout value present values)
      (let ((event-type (intern (format nil "CLIM-~a" name) :keyword))
            (user-data `(list ,@args :synchronize ,queue))
            (user-data-no-sync `(list ,@args)))
        `(progn
           (eikonal.sdl2:register-user-event-type ,event-type)
           (defun ,name (,@args &key ((:synchronize ,sync) nil))
             (cond
               ((sdl2.thread-p)
                (handle-sdl2-event ,event-type ,user-data-no-sync))
               ((null *initialized-p*)
                ,(if teardown-p
                     `(log:debug "Ignoring the request ~s: SDL2 is not ~
                                  initialized." ',name)
                     `(cerror "Ignore request"
                              "Request ~s called, but SDL2 is not initialized."
                              ',name)))
               ((null ,sync)
                (eikonal.sdl2:push-user-event ,event-type ,user-data-no-sync)
                nil)
               (t
                ;; The handler returns a list of values (see below), because a
                ;; synchronous request must not lose them.
                (let ((,queue (tch:make-queue))
                      (,timeout (and (numberp ,sync) ,sync))
                      (,values nil))
                  (eikonal.sdl2:push-user-event ,event-type ,user-data)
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
                                                          request ~s: SDL2 is no ~
                                                          longer initialized."
                                                         ',name)
                                              (return nil))
                                           `(error "The SDL2 event loop is not ~
                                                    running, so the request ~s ~
                                                    can't be processed."
                                                   ',name)))))))
                  (values-list ,values)))))
           (define-sdl2-handler (^event ,event-type) ,args
             (assert-sdl2-thread)
             (block ,name ,@body)))))))

(defmacro define-sdl2-request (name args &body body)
  (expand-sdl2-request-form name args body nil))

;;; Some requests are issued while the port (or the whole application) is
;;; being torn down, i.e destroying a mirror which was created before the
;;; SDL2 library has been quit, or freeing the resources of a port. When the
;;; library is not initialized anymore then there is nothing to do - the
;;; resources it owned are gone with it - so such requests are ignored
;;; instead of signaling an error. Otherwise a delayed teardown would signal
;;; an unhandled error (i.e when the application exits while a frame is
;;; displayed and the order of thread unwinding is not under our control).
(defmacro define-sdl2-teardown-request (name args &body body)
  (expand-sdl2-request-form name args body t))

(defmacro define-sdl2-handler ((event type) args &body body)
  (alx:with-gensyms (event-key)
    `(defmethod handle-sdl2-event ((,event-key (eql ,type)) ,event)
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
                                ,event-var eikonal.sdl2.ffi:sdl-event ,reference ,arg-key)
                collect `(,arg-name ,arg-val))
      (declare (ignorable ,@args))
      ,@body)))

(defun expand-user-event-args (event-var)
  ;; When the event-var is a list then we are called "directly" so there is no
  ;; need get user data from the event. Otherwise it is an asynchronous call.
  `(if (listp ,event-var)
       ,event-var
       (let ((code (plus-c:c-ref ,event-var eikonal.sdl2.ffi:sdl-event :user :code)))
         (eikonal.sdl2::get-user-data code))))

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
