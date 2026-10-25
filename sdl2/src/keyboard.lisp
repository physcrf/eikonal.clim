(in-package #:eikonal.sdl2)

(autowrap:define-bitmask-from-enum (keymod eikonal.sdl2.ffi::sdl-keymod))

(declaim (inline key-down-p key-up-p scancode-value sym-value mod-value))

(defmacro c-keysym ((ks) &body body)
  `(c-let ((,ks eikonal.sdl2.ffi:sdl-keysym :from ,ks))
     ,@body))

(defun keysym-slot-value (keysym slot)
  "Return the value of the SDL_Keysym SLOT named by the keyword SLOT, which
is one of :SCANCODE, :SYM or :MOD."
  (c-keysym (keysym) (keysym slot)))

(defun key-down-p (state)
  (= state eikonal.sdl2.ffi:+sdl-pressed+))

(defun key-up-p (state)
  (= state eikonal.sdl2.ffi:+sdl-released+))

(defun scancode-value (keysym)
  "Converts a keysym to the numerical value of its scancode."
  (c-keysym (keysym) (keysym :scancode)))

(defun scancode (keysym)
  "Converts a keysym to a scancode keyword."
  (autowrap:enum-key 'eikonal.sdl2.ffi:sdl-scancode (scancode-value keysym)))

(defun scancode-symbol (scancode)
  "Converts a scancode number to a scancode keyword."
  (autowrap:enum-key 'eikonal.sdl2.ffi:sdl-scancode scancode))

(defun scancode-key-to-value (scancode-key)
  "Converts a scancode keyword to its numerical value."
  (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-scancode scancode-key))

(defun mod-value (keysym)
  (c-keysym (keysym) (keysym :mod)))

(defun sym-value (keysym)
  (c-keysym (keysym) (keysym :sym)))

(defgeneric scancode= (value scancode-key))

(defmethod scancode= ((scancode integer) scancode-key)
  (= scancode (scancode-key-to-value scancode-key)))

(defmethod scancode= ((keysym eikonal.sdl2.ffi:sdl-keysym) scancode-key)
  (= (scancode-value keysym) (scancode-key-to-value scancode-key)))

(defun mod-keywords (value)
  (autowrap:mask-keywords 'keymod value))

(defun mod-value-p (value &rest keywords)
  (let ((mask (autowrap:mask-apply 'keymod keywords)))
    (/= 0 (logand mask value))))

(defun get-mod-state ()
  (eikonal.sdl2.ffi.functions:sdl-get-mod-state))

(defun mod-key-state-p (key)
  (mod-value-p (get-mod-state) key))

(defun keyboard-state-p (scancode)
  "Whether the key corresponding to the given scancode is currently pressed."
  (let ((state (nth-value 1 (autowrap:inhibit-string-conversion
                              (eikonal.sdl2.ffi.functions:sdl-get-keyboard-state nil))))
        (scancode-num (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-scancode scancode)))
    (c-let ((state :unsigned-char :ptr state))
      (= (state scancode-num) 1))))

(defun get-key-from-scancode (scancode)
  (sdl-get-key-from-scancode scancode))

(defun get-key-name (key)
  (values (sdl-get-key-name key)))

(defun scancode-name (scancode)
  (get-key-name (get-key-from-scancode scancode)))

(defun scancode-key-name (scancode)
  (let ((key (sdl-get-key-from-scancode scancode)))
    (values (sdl-get-key-name key))))

(defun start-text-input ()
  (sdl-start-text-input))

(defun stop-text-input ()
  (sdl-stop-text-input))

(defun set-text-input-rect (x y width height)
  "Tell SDL where the text being edited is on the screen, so an input method
(IME) can place its candidate window next to the caret instead of at the
top-left corner of the window.

X, Y, WIDTH and HEIGHT are expressed in window coordinates (the origin is the
top-left corner of the window, the same coordinate system used by the pointer
and by the window geometry). The rectangle is a hint only: its position is
what matters to the IME, and its width and height indicate the size of the
editing area (a degenerate rectangle - a zero width or height - is understood
as \"there is no active editing area\")."
  (with-rects ((rect x y width height))
    (sdl-set-text-input-rect rect)))
