(in-package #:eikonal.clim.sdl3)

(defclass sdl3.pointer (standard-pointer)
  ((applied-cursor
    :initform nil
    :accessor pointer-applied-cursor
    :documentation "The cursor design last passed to the window system.")))

(defmethod port-pointer ((port sdl3.port))
  (or (call-next-method)
      (setf (port-pointer port)
            (make-instance 'sdl3.pointer :port port))))

;;; FIXME: The specification requires us to return only a single button. For now
;;; pick a canonical order after the clx backend: R, M, L, W-UP, W-DN.
(defun sdl3.button-bitmask-to-clim-button (button-state)
  (cond ((logtest (expt 2 2) button-state) +pointer-right-button+)
        ((logtest (expt 2 1) button-state) +pointer-middle-button+)
        ((logtest (expt 2 0) button-state) +pointer-left-button+)
        ((logtest (expt 2 3) button-state) +pointer-wheel-up+)
        ((logtest (expt 2 4) button-state) +pointer-wheel-down+)
        ((zerop button-state)       climi::+pointer-no-button+)))

(defun sdl3.button-to-clim-button (button)
  (cond ((= button eikonal.clim.sdl3.ffi:+sdl-button-left+) +pointer-left-button+)
        ((= button eikonal.clim.sdl3.ffi:+sdl-button-middle+) +pointer-middle-button+)
        ((= button eikonal.clim.sdl3.ffi:+sdl-button-right+) +pointer-right-button+)
        ((= button eikonal.clim.sdl3.ffi:+sdl-button-x1+) +pointer-wheel-down+)
        ((= button eikonal.clim.sdl3.ffi:+sdl-button-x2+) +pointer-wheel-up+)
        (t climi::+pointer-no-button+)))

;;; https://wiki.libsdl.org/sdl3/SDL_GetGlobalMouseState
;;;
;;; SDL3 does not distinguish between different pointers and treats them all
;;; as a "mouse". That's fine for a desktop, but there is a problem that it
;;; does not pick some events from pointers other than a primary one until a
;;; button is pressed, because it queries only the primary pointer.
;;;
;;; The pointer position is queried with the *global* mouse state, because
;;; CLIM expects the port pointer position to be in the graft coordinates
;;; (the graft covers the whole display). SDL_GetMouseState would return
;;; coordinates relative to the window with the mouse focus instead.
(define-sdl3-request sdl3-get-global-mouse-state ()
  (plus-c:c-with ((x :float) (y :float))
    (let ((buttons (eikonal.clim.sdl3.ffi.functions:sdl-get-global-mouse-state
                    (x plus-c:&)
                    (y plus-c:&))))
      (list x y (sdl3.button-bitmask-to-clim-button buttons)))))

(define-sdl3-request sdl3-get-mouse-state ()
  (plus-c:c-with ((x :float) (y :float))
    (let ((buttons (eikonal.clim.sdl3.ffi.functions:sdl-get-mouse-state
                    (x plus-c:&)
                    (y plus-c:&))))
      (list x y (sdl3.button-bitmask-to-clim-button buttons)))))

(defparameter +pointer-state-cache-seconds+ 0.2
  "How long a fetched pointer state may be reused without a pointer event.

Reading the pointer is a synchronous request to the SDL3 loop thread (measured
about 2 ms here) and CLIM asks for the position on every redisplay and every
gesture wait, i.e. tens of times per second while a frame is idle or a turn is
streaming.  The answer therefore lives on the port until a pointer event proves
it stale (DISTRIBUTE-EVENT below); the timeout only bounds how long a movement
that no event reported (the pointer left the window, or events are not being
drained) can keep an old position.")

(defun %fetch-pointer-state (port)
  "Ask the SDL3 loop thread for the pointer state and cache it.
The answer is (X Y BUTTON) in graft coordinates."
  (let ((state (sdl3-get-global-mouse-state :synchronize t)))
    (setf (port-pointer-state-cache port) state
          (port-pointer-state-stamp port) (get-internal-real-time))
    state))

(defun port-pointer-state (port pointer)
  "The pointer state as (VALUES X Y BUTTON), from the cache when still fresh.

Every caller (POINTER-POSITION, POINTER-BUTTON-STATE, and through them the
presentation highlight of every redisplay) reads the same values, so one fetch
per pointer event is enough.  A stale cache is refetched here."
  (declare (ignore pointer))
  (let* ((cached (port-pointer-state-cache port))
         (stamp (port-pointer-state-stamp port))
         (state (if (and cached stamp
                         (< (- (get-internal-real-time) stamp)
                            (* +pointer-state-cache-seconds+
                               internal-time-units-per-second)))
                    cached
                    (%fetch-pointer-state port))))
    (values-list state)))

(defmethod distribute-event :before ((port sdl3.port) (event pointer-event))
  "A pointer event invalidates the cached pointer state."
  (setf (port-pointer-state-cache port) nil))

(defmethod pointer-button-state ((pointer sdl3.pointer))
  (multiple-value-bind (x y button-state)
      (port-pointer-state (port pointer) pointer)
    (declare (ignore x y))
    button-state))

(defmethod pointer-position ((pointer sdl3.pointer))
  (multiple-value-bind (x y button-state)
      (port-pointer-state (port pointer) pointer)
    (declare (ignore button-state))
    (values x y)))

;;; https://wiki.libsdl.org/sdl3/SDL_WarpMouseGlobal
(define-sdl3-request sdl3-warp-mouse-global (x y)
  (eikonal.clim.sdl3.bindings:check-true
   (eikonal.clim.sdl3.ffi.functions:sdl-warp-mouse-global x y))
  nil)

(eikonal.clim.sys:defmethod* (setf pointer-position)
    (x y (pointer sdl3.pointer))
  (sdl3-warp-mouse-global x y :synchronize t))


;;; Global grab
(define-sdl3-request sdl3-capture-mouse (enabled)
  (eikonal.clim.sdl3.bindings:sdl-true-p
   (eikonal.clim.sdl3.ffi.functions:sdl-capture-mouse (sdl3.bool enabled))))

(define-sdl3-request sdl3-set-window-grab (mirror enabled)
  (alx:when-let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-set-window-mouse-grab
     window (sdl3.bool enabled))
    t))

(define-sdl3-request sdl3-get-window-grab (mirror)
  (alx:when-let ((window (sdl3-mirror-window mirror)))
    (eikonal.clim.sdl3.ffi.functions:sdl-get-window-mouse-grab window)))

(define-sdl3-request sdl3-get-grabbed-window ()
  (alx:when-let ((window (eikonal.clim.sdl3.ffi.functions:sdl-get-grabbed-window)))
    (find-sdl3-resource *sdl3.port*
                        (eikonal.clim.sdl3.ffi.functions:sdl-get-window-id window))))

(defmethod port-grab-pointer
    ((port sdl3.port) (pointer sdl3.pointer) sheet &key multiple-window)
  (if multiple-window
      (sdl3-capture-mouse t :synchronize t)
      (alx:when-let ((mirror (sheet-mirror sheet)))
        (sdl3-set-window-grab mirror t :synchronize t))))

(defmethod port-ungrab-pointer ((port sdl3.port) (pointer sdl3.pointer) sheet)
  (declare (ignore port pointer))
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (if (not (sdl3-get-window-grab mirror :synchronize t))
        (sdl3-capture-mouse nil)
        (sdl3-set-window-grab mirror nil))))

;;; The cursor is set for all SDL3 windows.
(define-sdl3-request sdl3-set-cursor (cursor)
  (eikonal.clim.sdl3.ffi.functions:sdl-set-cursor (sdl3-cursor-ptr cursor)))

;;; Returns an object of type eikonal.clim.sdl3.ffi:SDL-CURSOR. It is not "our" resource.
(define-sdl3-request sdl3-get-cursor ()
  (eikonal.clim.sdl3.ffi.functions:sdl-get-cursor))

(define-sdl3-request sdl3-set-pointer-cursor (design)
  (sdl3-set-cursor
   (ensure-resource (*sdl3.port* (list :cursor design))
     (etypecase design
       (symbol (sdl3-create-system-cursor design :synchronize t))
       (design (sdl3-create-color-cursor design :synchronize t))))))

;;; SDL_SetCursor is a synchronizing request: the cursor is created and set on
;;; the event loop thread, so every call costs a thread round-trip. The portable
;;; cursor machinery sets the cursor of the sheet under the pointer, so an
;;; application which tracks the hovered sheet would pay that on every pointer
;;; motion. An unchanged cursor needs no request.
(defun %apply-pointer-cursor (design pointer)
  (unless (eq design (pointer-applied-cursor pointer))
    (sdl3-set-pointer-cursor design :synchronize t)
    (setf (pointer-applied-cursor pointer) design)))

(defmethod (setf pointer-cursor) ((design image-pattern) (pointer sdl3.pointer))
  (%apply-pointer-cursor design pointer))

(defmethod (setf pointer-cursor) ((object symbol) (pointer sdl3.pointer))
  (%apply-pointer-cursor object pointer))


;;; Sheet pointer cursor:

(define-sdl3-request sdl3-get-mouse-focus ()
  (let* ((win (eikonal.clim.sdl3.ffi.functions:sdl-get-mouse-focus))
         (wid (eikonal.clim.sdl3.ffi.functions:sdl-get-window-id win)))
    (find-sdl3-resource *sdl3.port* wid)))

(defmethod set-sheet-pointer-cursor
    ((port sdl3.port) (sheet mirrored-sheet-mixin) cursor)
  (alx:when-let ((mirror (sdl3-get-mouse-focus :synchronize t)))
    (when (eq mirror (sheet-direct-mirror sheet))
      (setf (pointer-cursor (port-pointer (port sheet))) cursor))))

(defmethod distribute-event :before ((port sdl3.port) (event pointer-enter-event))
  (setf (pointer-cursor (pointer-event-pointer event))
        (sheet-pointer-cursor (event-sheet event))))


;;; Mouse SDL3 event handlers.

;;; The variable WHICH contains the mouse ID or eikonal.clim.sdl3.ffi:+SDL-TOUCH-MOUSEID+ for
;;; touch events. If we decide to support finger events, then we should ignore
;;; touch events or accept the fact that we receive duplicated input.
;;;
;;; https://wiki.libsdl.org/sdl3/SDL_MouseMotionEvent
;;; https://wiki.libsdl.org/sdl3/SDL_TouchFingerEvent

(defvar *ignore-touch-events* t)

;;; https://wiki.libsdl.org/sdl3/SDL_MouseWheelEvent
;;;
;;; SDL3 reports the scroll amounts in the "natural" direction, i.e a positive
;;; value means that the content is scrolled down or to the right, while CLIM
;;; reports the deltas of the wheel buttons where the up and left directions
;;; are negative (this is what the CLX backend does). When the direction is
;;; flipped then SDL3 reports the amounts with the opposite sign.
(defun scroll-deltas (x y integer-x integer-y direction)
  "Return scroll deltas from SDL3's float amounts and integer ticks."
  (flet ((delta (amount integer)
           ;; The float amount is zero when the platform doesn't support
           ;; precise scrolling.
           (if (zerop amount) (float integer 1.0) amount)))
    (let ((delta-x (delta x integer-x))
          (delta-y (delta y integer-y)))
      (when (= direction eikonal.clim.sdl3.ffi:+sdl-mousewheel-flipped+)
        (setf delta-x (- delta-x)
              delta-y (- delta-y)))
      ;; SDL3 counts the vertical scroll away from the user, CLIM counts it
      ;; down (i.e the wheel down delta is positive).
      (values delta-x (- delta-y)))))

(defun scroll-button (delta-x delta-y)
  "Return the CLIM wheel button matching the deltas, or NIL when there is none."
  (cond ((and (zerop delta-x) (zerop delta-y))
         nil)
        ((>= (abs delta-y) (abs delta-x))
         (if (minusp delta-y) +pointer-wheel-up+ +pointer-wheel-down+))
        (t (if (minusp delta-x) +pointer-wheel-left+ +pointer-wheel-right+))))

(define-sdl3-handler (ev :mouse-motion)
    (window-id which state x y #|timestamp xrel yrel|#)
  (when (and *ignore-touch-events*
             (= which eikonal.clim.sdl3.ffi:+sdl-touch-mouseid+))
    (return-from handle-sdl3-event))
  (with-sdl3-window (mirror port) window-id
    (let ((sheet (sdl3-resource-clim-object mirror))
          (pointer (port-pointer port))
          (modifier-state (port-modifier-state port)))
      (make-instance 'pointer-motion-event
                     :sheet sheet :modifier-state modifier-state
                     :pointer pointer :x x :y y))))

(define-sdl3-handler (ev :mouse-wheel)
    (window-id which x y direction mouse-x mouse-y integer-x integer-y)
  (when (and *ignore-touch-events*
             (= which eikonal.clim.sdl3.ffi:+sdl-touch-mouseid+))
    (return-from handle-sdl3-event))
  (with-sdl3-window (mirror port) window-id
    (let ((sheet (sdl3-resource-clim-object mirror))
          (pointer (port-pointer port))
          (modifier-state (port-modifier-state port)))
      (multiple-value-bind (delta-x delta-y)
          (scroll-deltas x y integer-x integer-y direction)
        (alx:when-let ((button (scroll-button delta-x delta-y)))
          (make-instance 'pointer-scroll-event
                         :sheet sheet :modifier-state modifier-state
                         :pointer pointer :x mouse-x :y mouse-y
                         :button button
                         :delta-x delta-x :delta-y delta-y))))))

;;; FIXME CLIM does not provide abstraction for multiple clicks.
(defun process-pointer-button-event (window-id which button clicks x y class)
  (declare (ignore clicks))
  (when (and *ignore-touch-events*
             (= which eikonal.clim.sdl3.ffi:+sdl-touch-mouseid+))
    (return-from process-pointer-button-event))
  (with-sdl3-window (mirror port) window-id
    (let ((sheet (sdl3-resource-clim-object mirror))
          (pointer (port-pointer port))
          (modifier-state (port-modifier-state port)))
      ;; 调试用：只有设了 SDL3_POINTER_LOG 才写一行，用来分辨「真实点击有没有到达
      ;; 后端」。默认不写任何东西。
      (let ((log (uiop:getenv "SDL3_POINTER_LOG")))
        (when log
          (ignore-errors
            (with-open-file (out log :direction :output
                                     :if-exists :append
                                     :if-does-not-exist :create)
              (format out "~&~a which=~a button=~a x=~a y=~a sheet=~a~%"
                      class which button x y (type-of sheet))
              (finish-output out)))))
      (make-instance class
                     :sheet sheet
                     :pointer pointer
                     :x x :y y
                     :button (sdl3.button-to-clim-button button)
                     :modifier-state modifier-state))))

;;; FIXME for some reason SDL3 sometimes does not generate a MOUSEBUTTONDOWN
;;; event that is the reason for the focus gain (but the focus gain event is
;;; properly served) and requires to press the button again to have an event.
;;; This behavior is not deterministic and requires further investigation and
;;; confirmation against the newest libsdl3 version (my system has 2.0.0).
(define-sdl3-handler (ev :mouse-button-down)
    (window-id which button down clicks x y)
  (declare (ignore down))
  (process-pointer-button-event
   window-id which button clicks x y 'pointer-button-press-event))

(define-sdl3-handler (ev :mouse-button-up)
    (window-id which button down clicks x y)
  (declare (ignore down))
  (process-pointer-button-event
   window-id which button clicks x y 'pointer-button-release-event))
