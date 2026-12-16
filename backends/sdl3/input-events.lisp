;;;; input-events.lisp --- synthesizing real SDL3 input events
;;;;
;;;; The probes and the agent's self tests need to press keys, type text, click
;;;; and scroll *through the same path a user does*: an SDL event pushed into
;;;; the event queue.  Dispatching a CLIM KEY-PRESS-EVENT directly bypasses
;;;; the backend's own key/text/pointer translation, so it proves nothing
;;;; about what the user experiences.
;;;;
;;;; SDL_PushEvent is documented as callable from any thread, so a worker may
;;;; push while the event loop and the frame thread keep running.  Drawing
;;;; still belongs to the frame thread; these functions only enqueue events.

(in-package #:eikonal.clim.sdl3)

(defun mirror-window-id (mirror)
  "The SDL window id of MIRROR, or NIL when it has no window yet."
  (let ((window (sdl3-mirror-window mirror)))
    (and window
         (eikonal.clim.sdl3.ffi.functions:sdl-get-window-id window))))

(defun %push-key (mirror type keycode scancode modifier down repeat)
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.clim.sdl3.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :type)
            (eikonal.clim.sdl3.bindings::get-event-code type)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :key :window-id) window-id
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :key :key) keycode
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :key :scancode) scancode
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :key :mod) modifier
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :key :down) down
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :key :repeat) repeat)
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-push-event (event plus-c:&))))))

(defun push-key-event (mirror scancode-key &key (modifier 0) (repeat 0))
  "Press and release SCANCODE-KEY (a keyword such as :UP or :A) on MIRROR.

MODIFIER is the SDL_Keymod mask the key event carries (for example #x40 for
left control).  The down and up events are pushed separately, exactly as a
physical key produces them, so key-translation and command matching run."
  (let* ((scancode (eikonal.clim.sdl3.bindings:scancode-key-to-value scancode-key))
         (keycode (eikonal.clim.sdl3.bindings:get-key-from-scancode
                   scancode modifier 1)))
    (%push-key mirror :key-down keycode scancode modifier 1 repeat)
    (%push-key mirror :key-up keycode scancode modifier 0 repeat)
    (values scancode keycode)))

(defvar *synthetic-text-lock*
  (bordeaux-threads:make-lock "eikonal.clim.sdl3 synthetic text"))
(defvar *synthetic-text-buffers* nil
  "Foreign UTF-8 buffers referenced by queued synthetic text events.

SDL3 stores a pointer in SDL_TextInputEvent.text; the pointer must stay valid
until the event is consumed.  Synthetic probes are short-lived, so the buffers
are retained instead of freeing them while an event may still be queued.")

(defun retain-synthetic-text (pointer)
  (bordeaux-threads:with-lock-held (*synthetic-text-lock*)
    (push pointer *synthetic-text-buffers*))
  pointer)

(defun %push-text-chunk (mirror window-id string)
  "Push one SDL text-input event carrying STRING to MIRROR."
  (declare (ignore mirror))
  (let ((pointer (retain-synthetic-text
                  (cffi:foreign-string-alloc string :encoding :utf-8))))
    (plus-c:c-with ((event eikonal.clim.sdl3.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :type)
            (eikonal.clim.sdl3.bindings::get-event-code :text-input)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :text :window-id) window-id
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :text :text) pointer)
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-push-event (event plus-c:&))))))

(defun push-text-event (mirror string)
  "Push an SDL :TEXT-INPUT event carrying STRING to MIRROR.

This is the path a keyboard layout / input method uses for committed text;
printable keys are not delivered as key events by SDL when they produce text."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (%push-text-chunk mirror window-id string)
    (length string)))

(defun push-mouse-motion-event (mirror x y &key (state 0))
  "Move the pointer to (X, Y) on MIRROR."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.clim.sdl3.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :type)
            (eikonal.clim.sdl3.bindings::get-event-code :mouse-motion)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :window-id) window-id
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :which) 0
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :state) state
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :x) (float x 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :y) (float y 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :xrel) 0.0
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :motion :yrel) 0.0)
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-push-event (event plus-c:&))))))

(defun push-mouse-button-event (mirror type x y &key (button 1) (clicks 1))
  "Push a pointer button event of TYPE (:MOUSE-BUTTON-DOWN or :MOUSE-BUTTON-UP)."
  (let ((window-id (mirror-window-id mirror))
        (type (cond ((member type '(:mouse-button-down :mousebuttondown))
                     :mouse-button-down)
                    ((member type '(:mouse-button-up :mousebuttonup))
                     :mouse-button-up)
                    (t (error "Unknown mouse button event type: ~s" type)))))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.clim.sdl3.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :type)
            (eikonal.clim.sdl3.bindings::get-event-code type)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :window-id) window-id
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :which) 0
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :button) button
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :down)
            (if (eq type :mouse-button-down) 1 0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :clicks) clicks
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :x) (float x 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :button :y) (float y 1.0))
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-push-event (event plus-c:&))))))

(defun push-mouse-wheel-event (mirror x y &key (delta-x 0) (delta-y 0))
  "Push one wheel event at (X, Y); positive DELTA-Y scrolls away from the user."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.clim.sdl3.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :type)
            (eikonal.clim.sdl3.bindings::get-event-code :mouse-wheel)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :window-id) window-id
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :which) 0
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :x) (float delta-x 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :y) (float delta-y 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :direction) 0
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :mouse-x) (float x 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :mouse-y) (float y 1.0)
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :integer-x) 0
            (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :wheel :integer-y) 0)
      (eikonal.clim.sdl3.bindings:check-true
       (eikonal.clim.sdl3.ffi.functions:sdl-push-event (event plus-c:&))))))
