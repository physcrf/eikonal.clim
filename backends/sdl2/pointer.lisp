(in-package #:eikonal.clim.sdl2)

(defclass sdl2.pointer (standard-pointer)
  ((applied-cursor
    :initform nil
    :accessor pointer-applied-cursor
    :documentation "The cursor design last passed to the window system.")))

(defmethod port-pointer ((port sdl2.port))
  (or (call-next-method)
      (setf (port-pointer port)
            (make-instance 'sdl2.pointer :port port))))

;;; FIXME: The specification requires us to return only a single button. For now
;;; pick a canonical order after the clx backend: R, M, L, W-UP, W-DN.
(defun sdl2.button-bitmask-to-clim-button (button-state)
  (cond ((logtest (expt 2 2) button-state) +pointer-right-button+)
        ((logtest (expt 2 1) button-state) +pointer-middle-button+)
        ((logtest (expt 2 0) button-state) +pointer-left-button+)
        ((logtest (expt 2 3) button-state) +pointer-wheel-up+)
        ((logtest (expt 2 4) button-state) +pointer-wheel-down+)
        ((zerop button-state)       climi::+pointer-no-button+)))

(defun sdl2.button-to-clim-button (button)
  (cond ((= button eikonal.sdl2.ffi:+sdl-button-left+) +pointer-left-button+)
        ((= button eikonal.sdl2.ffi:+sdl-button-middle+) +pointer-middle-button+)
        ((= button eikonal.sdl2.ffi:+sdl-button-right+) +pointer-right-button+)
        ((= button eikonal.sdl2.ffi:+sdl-button-x1+) +pointer-wheel-down+)
        ((= button eikonal.sdl2.ffi:+sdl-button-x2+) +pointer-wheel-up+)
        (t climi::+pointer-no-button+)))

;;; https://wiki.libsdl.org/sdl2/SDL_GetGlobalMouseState
;;;
;;; SDL2 does not distinguish between different pointers and treats them all
;;; as a "mouse". That's fine for a desktop, but there is a problem that it
;;; does not pick some events from pointers other than a primary one until a
;;; button is pressed, because it queries only the primary pointer.
;;;
;;; The pointer position is queried with the *global* mouse state, because
;;; CLIM expects the port pointer position to be in the graft coordinates
;;; (the graft covers the whole display). SDL_GetMouseState would return
;;; coordinates relative to the window with the mouse focus instead.
(define-sdl2-request sdl2-get-global-mouse-state ()
  (plus-c:c-with ((x :int) (y :int))
    (let ((buttons (eikonal.sdl2.ffi.functions:sdl-get-global-mouse-state
                    (x plus-c:&)
                    (y plus-c:&))))
      (list x y (sdl2.button-bitmask-to-clim-button buttons)))))

(define-sdl2-request sdl2-get-mouse-state ()
  (plus-c:c-with ((x :int) (y :int))
    (let ((buttons (eikonal.sdl2.ffi.functions:sdl-get-mouse-state
                    (x plus-c:&)
                    (y plus-c:&))))
      (list x y (sdl2.button-bitmask-to-clim-button buttons)))))

(defparameter +pointer-state-cache-seconds+ 0.2
  "How long a fetched pointer state may be reused without a pointer event.

Reading the pointer is a synchronous request to the SDL2 loop thread (measured
about 2 ms here) and CLIM asks for the position on every redisplay and every
gesture wait, i.e. tens of times per second while a frame is idle or a turn is
streaming.  The answer therefore lives on the port until a pointer event proves
it stale (DISTRIBUTE-EVENT below); the timeout only bounds how long a movement
that no event reported (the pointer left the window, or events are not being
drained) can keep an old position.")

(defun %fetch-pointer-state (port)
  "Ask the SDL2 loop thread for the pointer state and cache it.
The answer is (X Y BUTTON) in graft coordinates."
  (let ((state (sdl2-get-global-mouse-state :synchronize t)))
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

(defmethod distribute-event :before ((port sdl2.port) (event pointer-event))
  "A pointer event invalidates the cached pointer state."
  (setf (port-pointer-state-cache port) nil))

(defmethod pointer-button-state ((pointer sdl2.pointer))
  (multiple-value-bind (x y button-state)
      (port-pointer-state (port pointer) pointer)
    (declare (ignore x y))
    button-state))

(defmethod pointer-position ((pointer sdl2.pointer))
  (multiple-value-bind (x y button-state)
      (port-pointer-state (port pointer) pointer)
    (declare (ignore button-state))
    (values x y)))

;;; https://wiki.libsdl.org/sdl2/SDL_WarpMouseGlobal
(define-sdl2-request sdl2-warp-mouse-global (x y)
  (eikonal.sdl2.ffi.functions:sdl-warp-mouse-global x y)
  nil)

(eikonal.clim.sys:defmethod* (setf pointer-position)
    (x y (pointer sdl2.pointer))
  (sdl2-warp-mouse-global x y :synchronize t))


;;; Global grab
(define-sdl2-request sdl2-capture-mouse (enabled)
  (zerop (eikonal.sdl2.ffi.functions:sdl-capture-mouse (sdl2.bool enabled))))

(define-sdl2-request sdl2-set-window-grab (mirror enabled)
  (alx:when-let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-set-window-grab window (sdl2.bool enabled))
    t))

(define-sdl2-request sdl2-get-window-grab (mirror)
  (alx:when-let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-get-window-grab window)))

(define-sdl2-request sdl2-get-grabbed-window ()
  (alx:when-let ((window (eikonal.sdl2.ffi.functions:sdl-get-grabbed-window)))
    (find-sdl2-resource *sdl2.port*
                        (eikonal.sdl2.ffi.functions:sdl-get-window-id window))))

(defmethod port-grab-pointer
    ((port sdl2.port) (pointer sdl2.pointer) sheet &key multiple-window)
  (if multiple-window
      (sdl2-capture-mouse t :synchronize t)
      (alx:when-let ((mirror (sheet-mirror sheet)))
        (sdl2-set-window-grab mirror t :synchronize t))))

(defmethod port-ungrab-pointer ((port sdl2.port) (pointer sdl2.pointer) sheet)
  (declare (ignore port pointer))
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (if (not (sdl2-get-window-grab mirror :synchronize t))
        (sdl2-capture-mouse nil)
        (sdl2-set-window-grab mirror nil))))

;;; The cursor is set for all SDL2 windows.
(define-sdl2-request sdl2-set-cursor (cursor)
  (eikonal.sdl2.ffi.functions:sdl-set-cursor (sdl2-cursor-ptr cursor)))

;;; Returns an object of type eikonal.sdl2.ffi:SDL-CURSOR. It is not "our" resource.
(define-sdl2-request sdl2-get-cursor ()
  (eikonal.sdl2.ffi.functions:sdl-get-cursor))

(define-sdl2-request sdl2-set-pointer-cursor (design)
  (sdl2-set-cursor
   (ensure-resource (*sdl2.port* (list :cursor design))
     (etypecase design
       (symbol (sdl2-create-system-cursor design :synchronize t))
       (design (sdl2-create-color-cursor design :synchronize t))))))

;;; SDL_SetCursor is a synchronizing request: the cursor is created and set on
;;; the event loop thread, so every call costs a thread round-trip. The portable
;;; cursor machinery sets the cursor of the sheet under the pointer, so an
;;; application which tracks the hovered sheet would pay that on every pointer
;;; motion. An unchanged cursor needs no request.
(defun %apply-pointer-cursor (design pointer)
  (unless (eq design (pointer-applied-cursor pointer))
    (sdl2-set-pointer-cursor design :synchronize t)
    (setf (pointer-applied-cursor pointer) design)))

(defmethod (setf pointer-cursor) ((design image-pattern) (pointer sdl2.pointer))
  (%apply-pointer-cursor design pointer))

(defmethod (setf pointer-cursor) ((object symbol) (pointer sdl2.pointer))
  (%apply-pointer-cursor object pointer))


;;; Sheet pointer cursor:

(define-sdl2-request sdl2-get-mouse-focus ()
  (let* ((win (eikonal.sdl2.ffi.functions:sdl-get-mouse-focus))
         (wid (eikonal.sdl2.ffi.functions:sdl-get-window-id win)))
    (find-sdl2-resource *sdl2.port* wid)))

(defmethod set-sheet-pointer-cursor
    ((port sdl2.port) (sheet mirrored-sheet-mixin) cursor)
  (alx:when-let ((mirror (sdl2-get-mouse-focus :synchronize t)))
    (when (eq mirror (sheet-direct-mirror sheet))
      (setf (pointer-cursor (port-pointer (port sheet))) cursor))))

(defmethod distribute-event :before ((port sdl2.port) (event pointer-enter-event))
  (setf (pointer-cursor (pointer-event-pointer event))
        (sheet-pointer-cursor (event-sheet event))))


;;; Mouse SDL2 event handlers.

;;; The variable WHICH contains the mouse ID or eikonal.sdl2.ffi:+SDL-TOUCH-MOUSEID+ for
;;; touch events. If we decide to support finger events, then we should ignore
;;; touch events or accept the fact that we receive duplicated input.
;;;
;;; https://wiki.libsdl.org/sdl2/SDL_MouseMotionEvent
;;; https://wiki.libsdl.org/sdl2/SDL_TouchFingerEvent

(defvar *ignore-touch-events* t)

;;; https://wiki.libsdl.org/sdl2/SDL_MouseWheelEvent
;;;
;;; SDL2 reports the scroll amounts in the "natural" direction, i.e a positive
;;; value means that the content is scrolled down or to the right, while CLIM
;;; reports the deltas of the wheel buttons where the up and left directions
;;; are negative (this is what the CLX backend does). When the direction is
;;; flipped then SDL2 reports the amounts with the opposite sign.
(defun scroll-deltas (x y precise-x precise-y direction)
  (flet ((delta (precise integer)
           ;; The precise value is zero when the platform doesn't support
           ;; precise scrolling.
           (if (zerop precise) (float integer 1.0) precise)))
    (let ((delta-x (delta precise-x x))
          (delta-y (delta precise-y y)))
      (when (= direction eikonal.sdl2.ffi:+sdl-mousewheel-flipped+)
        (setf delta-x (- delta-x)
              delta-y (- delta-y)))
      ;; SDL2 counts the vertical scroll away from the user, CLIM counts it
      ;; down (i.e the wheel down delta is positive).
      (values delta-x (- delta-y)))))

(defun scroll-button (delta-x delta-y)
  "Return the CLIM wheel button matching the deltas, or NIL when there is none."
  (cond ((and (zerop delta-x) (zerop delta-y))
         nil)
        ((>= (abs delta-y) (abs delta-x))
         (if (minusp delta-y) +pointer-wheel-up+ +pointer-wheel-down+))
        (t (if (minusp delta-x) +pointer-wheel-left+ +pointer-wheel-right+))))

(define-sdl2-handler (ev :mousemotion)
    (window-id which state x y #|timestamp xrel yrel|#)
  (when (and *ignore-touch-events*
             (= which eikonal.sdl2.ffi:+sdl-touch-mouseid+))
    (return-from handle-sdl2-event))
  (with-sdl2-window (mirror port) window-id
    (let ((sheet (sdl2-resource-clim-object mirror))
          (pointer (port-pointer port))
          (modifier-state (port-modifier-state port)))
      (make-instance 'pointer-motion-event
                     :sheet sheet :modifier-state modifier-state
                     :pointer pointer :x x :y y))))

(define-sdl2-handler (ev :mousewheel)
    (window-id which x y direction precise-x precise-y)
  (when (and *ignore-touch-events*
             (= which eikonal.sdl2.ffi:+sdl-touch-mouseid+))
    (return-from handle-sdl2-event))
  (with-sdl2-window (mirror port) window-id
    (let ((sheet (sdl2-resource-clim-object mirror))
          (pointer (port-pointer port))
          (modifier-state (port-modifier-state port)))
      (multiple-value-bind (delta-x delta-y)
          (scroll-deltas x y precise-x precise-y direction)
        (alx:when-let ((button (scroll-button delta-x delta-y)))
          ;; The event does not report the position of the pointer (the field
          ;; was added in SDL2 2.26, i.e after the bindings were generated), so
          ;; the position is queried. The position is relative to the window
          ;; with the mouse focus, i.e the window of this event.
          (destructuring-bind (px py button-state)
              (sdl2-get-mouse-state)
            (declare (ignore button-state))
            (make-instance 'pointer-scroll-event
                           :sheet sheet :modifier-state modifier-state
                           :pointer pointer :x px :y py
                           :button button
                           :delta-x delta-x :delta-y delta-y)))))))

;;; FIXME CLIM does not provide abstraction for multiple clicks.
(defun process-pointer-button-event (window-id which button clicks x y class)
  (declare (ignore clicks))
  (when (and *ignore-touch-events*
             (= which eikonal.sdl2.ffi:+sdl-touch-mouseid+))
    (return-from process-pointer-button-event))
  (with-sdl2-window (mirror port) window-id
    (let ((sheet (sdl2-resource-clim-object mirror))
          (pointer (port-pointer port))
          (modifier-state (port-modifier-state port)))
      ;; 调试用：只有设了 SDL2_POINTER_LOG 才写一行，用来分辨「真实点击有没有到达
      ;; 后端」。默认不写任何东西。
      (let ((log (uiop:getenv "SDL2_POINTER_LOG")))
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
                     :button (sdl2.button-to-clim-button button)
                     :modifier-state modifier-state))))

;;; FIXME for some reason SDL2 sometimes does not generate a MOUSEBUTTONDOWN
;;; event that is the reason for the focus gain (but the focus gain event is
;;; properly served) and requires to press the button again to have an event.
;;; This behavior is not deterministic and requires further investigation and
;;; confirmation against the newest libsdl2 version (my system has 2.0.0).
(define-sdl2-handler (ev :mousebuttondown)
    (window-id which button state clicks x y)
  (declare (ignore state))
  (process-pointer-button-event
   window-id which button clicks x y 'pointer-button-press-event))

(define-sdl2-handler (ev :mousebuttonup)
    (window-id which button state clicks x y)
  (declare (ignore state))
  (process-pointer-button-event
   window-id which button clicks x y 'pointer-button-release-event))
