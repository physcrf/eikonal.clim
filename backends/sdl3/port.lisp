(in-package #:eikonal.clim.sdl3)

;;; This variable is bound in the context of event processing so it is
;;; possible to reference the port making it a requiered argument for
;;; clim-agnostic handlers.
(defvar *sdl3.port*)

;;; SDL3 is always expecting to run in a single thread. Moreover a process may
;;; have only a one context. Ergo SDL3 thread is a synchronized singleton.

(defclass sdl3.port (resource-manager-mixin basic-port)
  ((main-thread
    :allocation :class
    :initform nil
    :accessor main-thread)
   (main-thread-lock
    :allocation :class
    :initform (eikonal.clim.sys:make-lock "CLIM SDL3 lock")
    :reader main-thread-lock)
   (sdl3-clients
    :allocation :class
    :initform '()
    :accessor sdl3-clients)
   ;; Input method (IME) state. The sheet is the one which last reported where
   ;; its text cursor is (NOTE-TEXT-INPUT-POSITION); the composition and its
   ;; internal cursor are what the input method reported last
   ;; (NOTE-TEXT-EDITING). Together they say what to draw, and where to draw it,
   ;; without the backend knowing anything about the application's cursor.
   (text-input-sheet :initform nil)
   (text-input-caret :initform nil)     ; (X Y WIDTH HEIGHT) in sheet coordinates
   (text-editing-text :initform nil)
   (text-editing-caret :initform 0)
   ;; Pointer state last fetched from SDL, as (X Y BUTTON).  Reading the pointer
   ;; is a synchronous request to the SDL3 loop thread (about 2 ms on this
   ;; machine) and CLIM asks for it on every redisplay and every gesture wait,
   ;; so the answer is kept until a pointer event proves it stale (see
   ;; PORT-POINTER-STATE in POINTER.LISP).
   (pointer-state-cache :initform nil :accessor port-pointer-state-cache)
   (pointer-state-stamp :initform nil :accessor port-pointer-state-stamp)))

(defmethod print-object ((port sdl3.port) stream)
  (print-unreadable-object (port stream :type t :identity t)
    (if (member port (sdl3-clients port))
        (format stream "(active)")
        (format stream "(inactive)"))))

;;; We use the key VERSION to allow starting multiple ports.
(defun parse-server-path (server-path)
  (destructuring-bind (type &key (version :alpha)) server-path
    `(,type :version ,version)))

(defmethod find-port-type ((port (eql :sdl3-base)))
  (values 'sdl3.port 'parse-server-path))

(defmethod climi::port-active-p ((port sdl3.port))
  ;; SDL3 is driven by a single thread shared by all ports, so when that
  ;; thread is gone then every port is unusable. In the single-threaded mode
  ;; the loop is run by the user, so the port is always considered active.
  (if *multiprocessing-p*
      (let ((thread (main-thread port)))
        (and thread (bt:thread-alive-p thread)))
      t))

(defun %forget-dead-clients (port)
  "Drop ports whose event loop is gone from the client list. The caller must
hold MAIN-THREAD-LOCK, because the SDL3 loop thread never takes it while it
is unwinding (a port being destroyed is waited for with that lock held)."
  (setf (sdl3-clients port)
        (remove-if-not #'climi::port-active-p (sdl3-clients port))))

(defmethod initialize-instance :after ((port sdl3.port) &key server-path)
  (declare (ignore server-path))
  (eikonal.clim.sys:with-lock-held ((main-thread-lock port))
    (%init-port port)
    (%forget-dead-clients port)
    (push port (sdl3-clients port))))

(defun clim.free-port (port)
  (map-over-grafts (lambda (g)
                     (dolist (child (sheet-children g))
                       (sheet-disown-child g child)))
                   port)
  (sdl3-free-port port :synchronize t))

(defmethod destroy-port ((port sdl3.port))
  ;; Close the SDL3 loop only after the last port is destroyed.
  (when (member port (sdl3-clients port))
    (eikonal.clim.sys:with-lock-held ((main-thread-lock port))
      (%forget-dead-clients port)
      (clim.free-port port)
      (alx:removef (sdl3-clients port) port)
      (when (null (sdl3-clients port))
        (%quit-port port))))
  port)

(defmethod restart-port ((port sdl3.port))
  (eikonal.clim.sys:with-lock-held ((main-thread-lock port))
    (clim.free-port port))
  port)

(define-condition sdl3.clim () ())
(define-condition sdl3.error (sdl3.clim simple-error) ())
(define-condition sdl3.exit-port (sdl3.clim) ())

(defun maybe-funcall (fn)
  (and fn (funcall fn)))

(defmethod process-next-event ((port sdl3.port) &key wait-function timeout)
  (let ((*sdl3.port* port))
    (loop (multiple-value-bind (result reason)
              (%next-sdl3 wait-function timeout)
            (cond ((eventp result)
                   (distribute-event (port (event-sheet result)) result)
                   (return-from process-next-event
                     (values t reason)))
                  ((member reason '(:wait-function :timeout))
                   (return-from process-next-event
                     (values result reason)))
                  ((eq reason :clim-sdl3-exit-port)
                   (return-from process-next-event
                     (values result reason))))))))

;;; SDL is started either in a thread-safe loop or in a single thread. In the
;;; latter case it is the user responsibility to call PROCESS-NEXT-EVENT
;;; (indirectly handled by higher level interfaces).

(defun %init-port (port)
  (log:info "Starting the port ~s." port)
  (if *multiprocessing-p*
      (unless (main-thread port)
        (setf (main-thread port)
              (eikonal.clim.sys:make-process (alx:curry #'%loop-port port)))
        (%wait-sdl3))
      (progn (%init-sdl3) (%wait-sdl3))))

(defun %quit-port (port)
  (log:info "Stopping the port ~s." port)
  (if *multiprocessing-p*
      (%quit-loop port)
      (%quit-sdl3)))

(defun %quit-loop (port)
  (alx:when-let ((main (main-thread port)))
    (when (bt:thread-alive-p main)
      (sdl3.exit-port :synchronize t)
      (unless (eql main (bt:current-thread))
        (bt:join-thread main)))
    (setf (main-thread port) nil)))

(defparameter *loop-poll-timeout* 100
  "How long the event loop waits for an event before it checks whether the port
is being destroyed, in milliseconds (the unit of SDL_WaitEventTimeout). The
loop cannot rely on the exit request waking a blocking wait: some video
drivers (the offscreen one among them) don't, and then DESTROY-PORT would wait
for the loop forever.")

(defvar *ignore-loop-errors* t
  "When true then an error signaled while an event is processed is reported
and the loop continues. The loop is shared by all SDL3 ports, so a single
buggy event handler must not take the whole backend down; set this variable
to NIL when debugging the event loop.")

(defun %loop-port (port)
  (float-features:with-float-traps-masked t
    (%init-sdl3)
    (unwind-protect
         (let ((exit-port nil))
           (handler-bind ((sdl3.exit-port
                            (lambda (c)
                              (declare (ignore c))
                              ;; We don't return from the function eagerly
                              ;; because PROCESS-NEXT-EVENT may still have
                              ;; something to finish.
                              (setf exit-port t)))
                          (error
                            (lambda (c)
                              (when *ignore-loop-errors*
                                (log:error "Ignoring the error ~a" c)
                                (invoke-restart (find-restart 'ignore c))))))
             (log:info "SDL3 loop started.")
             (loop
               (when exit-port
                 (return-from %loop-port))
               (with-simple-restart (ignore "Ignore error and continue.")
                 (process-next-event port :timeout *loop-poll-timeout*)))))
      (setf (main-thread port) nil)
      (log:info "SDL3 loop stopped.")
      (%quit-sdl3))))


;;; User-requested exit - this event is usually signaled when the last window
;;; is closed (in addition to windowevent/close), but may be also prompted by
;;; the window manager or an interrupt. The application may ignore it.
(defvar *quit-stops-the-port-p* nil)
(define-sdl3-handler (event :quit) ()
  (log:info "Quit requested... ~a"
            (if *quit-stops-the-port-p* "signaling" "ignoring"))
  (when *quit-stops-the-port-p*
    (signal 'sdl3.exit-port)))

(define-sdl3-request sdl3.exit-port ()
  (signal 'sdl3.exit-port))

;;; Teardown request: when the library is not initialized anymore then its
;;; resources are gone, so there is nothing to free, see
;;; DEFINE-SDL3-TEARDOWN-REQUEST.
(define-sdl3-teardown-request sdl3-free-port (port)
  (free-resources port))

;;; This function should be called with synchronization as a timeout - it will
;;; return :pong only when the event is processed (so the loop is processing).
#+ (or) (sdl3-ping :synchronize 0.1)
(define-sdl3-request sdl3-ping ()
  :pong)

;;; This function is for testing.
;;; WARNING this will freeze the event loop for requested amount of time.
(define-sdl3-request sdl3-delay (ms)
  (eikonal.clim.sdl3.ffi.functions:sdl-delay ms)
  :done)

;;; This function is for testing.
;;; WARNING this function will signal an error in the event loop.
(define-sdl3-request sdl3.error (message)
  (error message))
