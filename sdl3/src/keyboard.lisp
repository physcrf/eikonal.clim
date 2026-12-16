(in-package #:eikonal.clim.sdl3.bindings)

(declaim (inline scancode-key-to-value scancode-symbol))

(defun %normalize-scancode-keyword (key)
  "Accept both SDL3 (:UP) and legacy (:SCANCODE-UP) scancode keywords."
  (let ((name (symbol-name key)))
    (if (and (>= (length name) 9)
             (string= name "SCANCODE-" :end1 9 :end2 9))
        (intern (subseq name 9) :keyword)
        key)))

(defun scancode-key-to-value (scancode-key)
  "Convert a scancode keyword to its numeric value."
  (autowrap:enum-value 'eikonal.clim.sdl3.ffi:sdl-scancode
                       (%normalize-scancode-keyword scancode-key)))

(defun scancode-symbol (scancode)
  "Convert a scancode number to a scancode keyword."
  (autowrap:enum-key 'eikonal.clim.sdl3.ffi:sdl-scancode scancode))

(defun scancode (value)
  "Convert a scancode number or keyword to a scancode keyword."
  (if (keywordp value)
      (%normalize-scancode-keyword value)
      (scancode-symbol value)))

(defgeneric scancode= (value scancode-key))

(defmethod scancode= ((value integer) scancode-key)
  (= value (scancode-key-to-value scancode-key)))

(defun get-key-from-scancode (scancode &optional (modstate 0) (key-event 0))
  "Return the keycode for SCANCODE according to the current layout."
  (sdl-get-key-from-scancode scancode modstate key-event))

(defun get-key-name (key)
  "Return the name of the key KEY as a string."
  (sdl-get-key-name key))

(defun set-text-input-rect (window x y width height &optional (cursor 0))
  "Tell SDL where the text being edited is in WINDOW.

X, Y, WIDTH and HEIGHT are in window coordinates; CURSOR is the byte offset
of the text cursor inside the area."
  (c-with ((rect eikonal.clim.sdl3.ffi:sdl-rect))
    (setf (rect :x) (floor x)
          (rect :y) (floor y)
          (rect :w) (ceiling width)
          (rect :h) (ceiling height))
    (check-true (sdl-set-text-input-area window (rect plus-c:&) cursor))))
