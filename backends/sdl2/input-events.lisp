;;;; input-events.lisp --- synthesizing real SDL2 input events
;;;;
;;;; The probes and the agent's self tests need to press keys, type text, click
;;;; and scroll *through the same path a user does*: a SDL event pushed into the
;;;; event queue.  Dispatching a CLIM KEY-PRESS-EVENT directly bypasses the
;;;; backend's own key/text/pointer translation (key-produces-text-p, the
;;;; text-input event, the pointer cache), so it proves nothing about what the
;;;; user experiences.
;;;;
;;;; SDL_PushEvent is the one SDL2 function documented as callable from any
;;;; thread, so a worker may push while the event loop and the frame thread keep
;;;; running.  Drawing still belongs to the frame thread; these functions only
;;;; enqueue events.

(in-package #:eikonal.clim.sdl2)

(defun mirror-window-id (mirror)
  "The SDL window id of MIRROR, or NIL when it has no window yet."
  (let ((window (sdl2-mirror-window mirror)))
    (and window
         (eikonal.sdl2.ffi.functions:sdl-get-window-id window))))

(defun %push-key (mirror type keycode scancode modifier state repeat)
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code type)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :window-id) window-id
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :state) state
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :repeat) repeat
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :keysym :sym) keycode
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :keysym :scancode) scancode
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :keysym :mod) modifier)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defun push-key-event (mirror scancode-key &key (modifier 0) (repeat 0))
  "Press and release SCANCODE-KEY (a keyword such as :UP or :A) on MIRROR.

MODIFIER is the SDL_Keymod mask the key event carries (for example #x40 for
left control).  The down and up events are pushed separately, exactly as a
physical key produces them, so key-translation and command matching run."
  (let* ((scancode (eikonal.sdl2:scancode-key-to-value scancode-key))
         (keycode (eikonal.sdl2:get-key-from-scancode scancode)))
    (%push-key mirror :keydown keycode scancode modifier 1 repeat)
    (%push-key mirror :keyup keycode scancode modifier 0 repeat)
    (values scancode keycode)))

(defparameter +textinput-capacity+ 31
  "Bytes one SDL text-input event can carry (SDL_TEXTINPUTEVENT_TEXT_SIZE - 1).")

(defun %push-text-chunk (mirror window-id octets)
  "Push one chunk of UTF-8 OCTETS (at most +TEXTINPUT-CAPACITY+ bytes)."
  (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
    (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
          (eikonal.sdl2::get-event-code :textinput)
          (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :text :window-id) window-id)
    (let ((destination (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event
                                     :text :text plus-c:&)))
      (dotimes (index (length octets))
        (setf (cffi:mem-aref destination :unsigned-char index)
              (aref octets index)))
      (setf (cffi:mem-aref destination :unsigned-char (length octets)) 0))
    (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&))))

(defun push-text-event (mirror string)
  "Push SDL :TEXTINPUT events carrying STRING to MIRROR.

This is the path a keyboard layout / input method uses for committed text;
printable keys are not delivered as key events by SDL when they produce text.
One event holds at most 31 UTF-8 bytes, so longer strings are split on
character boundaries (never inside a multi-byte sequence)."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (let ((chunk (make-array 0 :element-type '(unsigned-byte 8)
                               :adjustable t :fill-pointer 0)))
      (flet ((flush ()
               (when (plusp (length chunk))
                 (%push-text-chunk mirror window-id (copy-seq chunk))
                 (setf (fill-pointer chunk) 0))))
        (loop for character across string
              for octets = (sb-ext:string-to-octets (string character)
                                                    :external-format :utf-8)
              do (when (> (+ (length chunk) (length octets)) +textinput-capacity+)
                   (flush))
                 (loop for octet across octets
                       do (vector-push-extend octet chunk)))
        (flush))
      (length string))))

(defun push-mouse-motion-event (mirror x y &key (state 0))
  "Move the pointer to (X, Y) on MIRROR."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code :mousemotion)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :window-id) window-id
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :which) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :state) state
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :x) x
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :y) y
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :xrel) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :yrel) 0)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defun push-mouse-button-event (mirror type x y &key (button 1) (clicks 1))
  "Push a pointer button event of TYPE (:MOUSEBUTTONDOWN or :MOUSEBUTTONUP)."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code type)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :window-id) window-id
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :which) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :button) button
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :state)
            (if (eq type :mousebuttondown) 1 0)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :clicks) clicks
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :x) x
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :button :y) y)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defun push-mouse-wheel-event (mirror x y &key (delta-x 0) (delta-y 0))
  "Push one wheel event at (X, Y); positive DELTA-Y scrolls away from the user."
  (let ((window-id (mirror-window-id mirror)))
    (unless window-id
      (error "The mirror has no SDL window yet."))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code :mousewheel)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :window-id) window-id
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :which) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :x) x
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :y) y
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :direction) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :precise-x) delta-x
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :wheel :precise-y) delta-y)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))
