;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2026 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Automated tests for the SDL2 backend. The test suite opens windows (and
;;; presents frames) so it requires a video driver that supports the SDL2 2D
;;; rendering API when the hardware renderer is exercised. On a headless
;;; system set the video driver to "offscreen" (SDL2 2.0.22 and later):
;;;
;;;     (asdf:test-system "eikonal.clim.sdl2/test")
;;;
;;; or from the shell:
;;;
;;;     SDL_VIDEODRIVER=offscreen sbcl --eval '(asdf:test-system "eikonal.clim.sdl2/test")'
;;;
;;; When neither DISPLAY nor WAYLAND_DISPLAY is set then the offscreen driver
;;; is selected automatically. Note that the "dummy" driver has no renderer
;;; support, so the hardware renderer test is skipped in that case.

(in-package #:eikonal.clim.sdl2)

;;; ---------------------------------------------------------------------------
;;; Trivial test harness

;;; SDL_PushEvent is the only SDL2 function which may be called from any
;;; thread (see https://wiki.libsdl.org/sdl2/SDL_PushEvent), so the tests may
;;; synthesize the input events and observe what the sheets receive.

(defun push-sdl-key-event (mirror type keycode scancode modifier &key (repeat 0))
  "Push a keyboard event of TYPE (i.e :KEYDOWN) for the window of MIRROR."
  (let ((window-id (eikonal.sdl2.ffi.functions:sdl-get-window-id
                    (sdl2-mirror-window mirror))))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code type)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :window-id) window-id
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :state) modifier
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :repeat) repeat
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :keysym :sym) keycode
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :keysym :scancode) scancode
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :keysym :mod) modifier)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defun push-sdl-text-event (mirror type string)
  "Push a text event of TYPE (i.e :TEXTINPUT) for the window of MIRROR."
  (let* ((window-id (eikonal.sdl2.ffi.functions:sdl-get-window-id
                     (sdl2-mirror-window mirror)))
         (size (* 4 (length string))))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code type)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :text :window-id) window-id)
      (cffi:lisp-string-to-foreign
       string (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :text :text plus-c:&)
       size)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defun push-sdl-mouse-motion-event (mirror x y)
  "Push a mouse motion to (X, Y) for the window of MIRROR.

The pointer state is cached on the port (see PORT-POINTER-STATE); a motion
event dispatched through DISTRIBUTE-EVENT is what tells the cache to refetch."
  (let ((window-id (eikonal.sdl2.ffi.functions:sdl-get-window-id
                    (sdl2-mirror-window mirror))))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type)
            (eikonal.sdl2::get-event-code :mousemotion)
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :window-id) window-id
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :which) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :state) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :x) x
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :y) y
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :xrel) 0
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :motion :yrel) 0)
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defun push-sdl-bare-event (mirror type code &key user-code)
  "Push an event which carries no data (i.e :KEYMAPCHANGED) for MIRROR. When
USER-CODE is supplied then it is planted in the event as SDL2 does: the fields
which the event doesn't use keep the content of the previous event, so a stale
user code may be read by a handler which mistakes a core event for a user
event."
  (let ((window-id (eikonal.sdl2.ffi.functions:sdl-get-window-id
                    (sdl2-mirror-window mirror))))
    (plus-c:c-with ((event eikonal.sdl2.ffi:sdl-event))
      (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :type) code
            (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :key :window-id) window-id)
      (when user-code
        (setf (plus-c:c-ref event eikonal.sdl2.ffi:sdl-event :user :code) user-code))
      (eikonal.sdl2.ffi.functions:sdl-push-event (event plus-c:&)))))

(defvar *test-checks* 0)
(defvar *test-failures* 0)
(defvar *test-output* *standard-output*)

(defun test-check (name expected actual &optional (test #'equalp))
  (incf *test-checks*)
  (let ((ok (funcall test expected actual)))
    (unless ok
      (incf *test-failures*))
    (format *test-output* "~&~a ~a~@[ expected ~s, got ~s~]~%"
            (if ok "[PASS]" "[FAIL]") name
            (unless ok expected) (unless ok actual)))
  nil)

(defun configure-sdl2-for-tests ()
  ;; Select the headless SDL2 video driver when no display is available.
  (when (and (null (uiop:getenv "SDL_VIDEODRIVER"))
             (null (uiop:getenv "DISPLAY"))
             (null (uiop:getenv "WAYLAND_DISPLAY")))
    (setf (uiop:getenv "SDL_VIDEODRIVER") "offscreen"))
  ;; The content of the back buffer of an accelerated renderer is undefined
  ;; after SDL_RenderPresent, so the pixels can't be read back for a window on
  ;; a real display. The software renderer is used in that case - the tested
  ;; code (the frame upload) is the same for all renderers. With the offscreen
  ;; driver the default renderer may be used, because its content is readable.
  (let ((video (uiop:getenv "SDL_VIDEODRIVER")))
    (when (and (null (uiop:getenv "SDL_RENDER_DRIVER"))
               video
               (not (string-equal video "offscreen")))
      (setf (uiop:getenv "SDL_RENDER_DRIVER") "software"))))

(defmacro with-test-port ((port path) &body body)
  `(let ((,port (find-port :server-path ,path)))
     (unwind-protect (progn ,@body)
       (destroy-port ,port))))

;;; ---------------------------------------------------------------------------
;;; A minimal sheet that draws two rectangles and clears the background.

(defclass test-sheet (immediate-repainting-mixin
                      immediate-sheet-input-mixin
                      permanent-medium-sheet-output-mixin
                      sheet-transformation-mixin
                      sheet-parent-mixin
                      sheet-leaf-mixin
                      top-level-sheet-mixin
                      mirrored-sheet-mixin
                      basic-sheet)
  ())

(defvar *test-repaints* 0)

(defmethod handle-repaint ((sheet test-sheet) region)
  (declare (ignore region))
  (incf *test-repaints*)
  (let ((medium sheet))
    (with-bounding-rectangle* (x1 y1 x2 y2) medium
      (medium-clear-area medium x1 y1 x2 y2)
      (draw-rectangle* medium 10 10 110 90 :ink +red+ :filled t)
      (draw-rectangle* medium 120 10 190 90 :ink +blue+ :filled t))
    (medium-finish-output sheet)))

;;; ---------------------------------------------------------------------------
;;; A sheet which records the events it receives, so the injected events may be
;;; observed. The events are handled by the SDL2 loop (the sheet is an
;;; IMMEDIATE-SHEET-INPUT-MIXIN), so the access is synchronized.

(defclass test-input-sheet (test-sheet)
  ((events :initform nil :accessor sheet-events)
   (events-lock :initform (eikonal.clim.sys:make-lock "test sheet events")
                :reader sheet-events-lock)))

(defmethod handle-event ((sheet test-input-sheet) (event event))
  (eikonal.clim.sys:with-lock-held ((sheet-events-lock sheet))
    (push event (sheet-events sheet))))

(defun sheet-events-received (sheet &key class)
  "The events received by SHEET (most recent last). When CLASS is supplied
then only the events of that class are returned."
  (eikonal.clim.sys:with-lock-held ((sheet-events-lock sheet))
    (let ((events (reverse (sheet-events sheet))))
      (if class
          (remove-if-not (lambda (event) (typep event class)) events)
          events))))

(defun wait-for-events (sheet count &key class (timeout 5))
  "Wait until the sheet receives COUNT events. Return the events or NIL."
  (loop repeat (ceiling (* 20 timeout))
        do (let ((events (sheet-events-received sheet :class class)))
             (when (>= (length events) count)
               (return events)))
           (sleep 0.05)
        finally (return nil)))

(defun keyboard-event-description (event)
  (list (class-name (class-of event))
        (keyboard-event-key-name event)
        (keyboard-event-character event)
        (climi::event-modifier-state event)))

(defun interesting-keyboard-events (events &rest names)
  "Return the events which are about one of NAMES. The tests may run on a
display where the user types, and every keyboard event is delivered to the
focused sheet, so the tests inspect only the events they have injected."
  (remove-if-not (lambda (event)
                   (member (keyboard-event-key-name event) names))
                 events))

(defun keyboard-event-with-name (events name)
  (find name events :key #'keyboard-event-key-name :test #'eql))

(defun keyboard-event-with-character (events character)
  (find character events :key #'keyboard-event-character :test #'eql))

;;; ---------------------------------------------------------------------------
;;; Pixel readback

;;; The frame is presented to the whole drawable of the window, which is
;;; allocated in device pixels. On a display with a scaling factor (i.e a
;;; HiDPI screen) the number of pixels is larger than the size of the window
;;; in window coordinates - the points below are specified in the latter.
(defun drawable-scale (mirror drawable-width drawable-height)
  (multiple-value-bind (width height) (get-window-size mirror :synchronize t)
    (values (if (plusp width) (/ drawable-width width) 1)
            (if (plusp height) (/ drawable-height height) 1))))

(defun wait-for-window-size (mirror width height &key (timeout 5))
  "Resizing a window is a request to the window manager, so the size is not
necessarily applied when the request returns (i.e under Wayland). Wait until
the window has the requested size and return the observed dimensions."
  (loop repeat (ceiling (* 20 timeout))
        for dimensions = (multiple-value-list
                          (get-window-dimensions mirror :synchronize t))
        when (equal (cddr dimensions) (list width height))
          return (values-list dimensions)
        do (sleep 0.05)
        finally (return (values-list
                         (multiple-value-list
                          (get-window-dimensions mirror :synchronize t))))))

(defun scale-point (x y scale-x scale-y width height)
  "Return the coordinates of the point [X Y] in device pixels."
  (values (min (1- width) (max 0 (round (* scale-x x))))
          (min (1- height) (max 0 (round (* scale-y y))))))

(define-sdl2-request %tests-renderer-pixels (mirror points)
  "Sample the presented frame with the 2D rendering API."
  (let ((renderer (mirror-renderer mirror)))
    (when renderer
      (plus-c:c-with ((width :int) (height :int))
        ;; The buffer must be large enough for the whole drawable, otherwise
        ;; the read back would write past its end.
        (when (zerop (eikonal.sdl2.ffi.functions:sdl-get-renderer-output-size
                      renderer (width plus-c:&) (height plus-c:&)))
          (multiple-value-bind (scale-x scale-y)
              (drawable-scale mirror width height)
            (let ((buffer (cffi:foreign-alloc :uint32 :count (* width height))))
              (unwind-protect
                   (if (minusp (eikonal.sdl2.ffi.functions:sdl-render-read-pixels
                                renderer nil eikonal.sdl2.ffi:+sdl-pixelformat-argb8888+
                                buffer (* 4 width)))
                       nil
                       (loop for (x . y) in points
                             collect (multiple-value-bind (px py)
                                         (scale-point x y scale-x scale-y
                                                      width height)
                                       (list x y
                                             (format nil "~8,'0x"
                                                     (cffi:mem-aref
                                                      buffer :uint32
                                                      (+ (* py width) px)))))))
                (cffi:foreign-free buffer)))))))))

(define-sdl2-request %tests-surface-pixels (mirror points)
  "Sample the window surface (the software renderer presents frames there)."
  (let* ((window (sdl2-mirror-window mirror))
         (surface (eikonal.sdl2.ffi.functions:sdl-get-window-surface window))
         (width (eikonal.sdl2:surface-width surface))
         (height (eikonal.sdl2:surface-height surface))
         (pitch (plus-c:c-ref surface eikonal.sdl2.ffi:sdl-surface :pitch))
         (pixels (plus-c:c-ref surface eikonal.sdl2.ffi:sdl-surface :pixels)))
    (when (autowrap:wrapper-null-p surface)
      (return-from %tests-surface-pixels nil))
    (multiple-value-bind (scale-x scale-y)
        (drawable-scale mirror width height)
      (eikonal.sdl2.ffi.functions:sdl-lock-surface surface)
      (unwind-protect
           (loop for (x . y) in points
                 collect (multiple-value-bind (px py)
                             (scale-point x y scale-x scale-y width height)
                           (list x y
                                 (format nil "~8,'0x"
                                         (cffi:mem-ref pixels :uint32
                                                       (+ (* py pitch)
                                                          (* 4 px)))))))
        (eikonal.sdl2.ffi.functions:sdl-unlock-surface surface)))))

(define-sdl2-request %tests-video-driver ()
  (eikonal.sdl2.ffi.functions:sdl-get-current-video-driver))

(define-sdl2-request %tests-image-pixel (mirror x y)
  "The ink of the frame image at the point [X Y], or NIL."
  (eikonal.clim.render:with-image-locked (mirror)
    (let* ((image (eikonal.clim.render:image-mirror-image mirror))
           (array (and image (pattern-array image))))
      (when (and array (< x (pattern-width image)) (< y (pattern-height image)))
        (format nil "~8,'0x" (aref array y x))))))

(define-sdl2-request %tests-renderer-name (mirror)
  (let ((renderer (mirror-renderer mirror)))
    (when renderer
      (plus-c:c-with ((info eikonal.sdl2.ffi:sdl-renderer-info))
        (when (zerop (eikonal.sdl2.ffi.functions:sdl-get-renderer-info
                      renderer (info plus-c:&)))
          (plus-c:c-ref info eikonal.sdl2.ffi:sdl-renderer-info :name))))))

(defparameter *test-points* '((50 . 50) (150 . 50) (5 . 5) (150 . 110)))

(defun test-rendering (port reader label &key (require-renderer nil))
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port)))
    (unwind-protect
         (let ((mirror nil))
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (when (and require-renderer (mirror-renderer mirror))
             (format *test-output* "~&~a: renderer driver ~s~%" label
                     (%tests-renderer-name mirror :synchronize t)))
           (if (and require-renderer (null (mirror-renderer mirror)))
               (format *test-output* "~&[SKIP] ~a: no renderer is available.~%"
                       label)
               (progn
                 (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
                 ;; The sheet native region is initialized when the window
                 ;; configuration event is dispatched. Do it eagerly because
                 ;; the event is processed asynchronously.
                 (climi::update-mirror-geometry sheet)
                 (let ((*test-repaints* 0))
                   (dispatch-repaint sheet +everywhere+)
                   (port-force-output port)
                   (let* ((pixels (funcall reader mirror *test-points*
                                           :synchronize t))
                          (pixel (lambda (x y)
                                   (third (find-if
                                           (lambda (p)
                                             (and (= (first p) x)
                                                  (= (second p) y)))
                                           pixels)))))
                     (test-check (format nil "~a: red is painted" label)
                                 "FFFF0000" (funcall pixel 50 50))
                     (test-check (format nil "~a: blue is painted" label)
                                 "FF0000FF" (funcall pixel 150 50))
                     ;; The medium clears the sheet with the background ink
                     ;; before the rectangles are painted.
                     (test-check (format nil "~a: background is painted" label)
                                 "FFFFFFFF" (funcall pixel 5 5))
                     (test-check (format nil "~a: sheet is repainted" label)
                                 t (plusp *test-repaints*)))))))
      (destroy-mirror port sheet))))

;;; ---------------------------------------------------------------------------
;;; Key mapping. SDL2 reports a keycode (the key under the current layout) and
;;; a modifier mask; CLIM expects a key name. Characters are not derived
;;; from the keycode - they are reported by the text input events (see the
;;; section about the text input).

(defun test-key (keycode &optional (modifier 0))
  (multiple-value-list (sdl2.key-to-clim-key 0 keycode modifier)))

(defparameter *test-mod-shift*
  (autowrap:mask-apply 'sdl2-keymod '(:shift)))

(defparameter *test-mod-ctrl*
  (autowrap:mask-apply 'sdl2-keymod '(:ctrl)))

(defparameter *test-mod-lalt*
  (autowrap:mask-apply 'sdl2-keymod '(:lalt)))

(defparameter *test-mod-lgui*
  (autowrap:mask-apply 'sdl2-keymod '(:lgui)))

(defparameter *test-mod-rgui*
  (autowrap:mask-apply 'sdl2-keymod '(:rgui)))

(defun test-key-mappings ()
  (test-check "letter a" (list 0 :a) (test-key eikonal.sdl2.ffi:+sdlk-a+))
  (test-check "letter a with shift" (list +shift-key+ :a)
              (test-key eikonal.sdl2.ffi:+sdlk-a+ *test-mod-shift*))
  (test-check "digit 1" (list 0 :1) (test-key eikonal.sdl2.ffi:+sdlk-1+))
  (test-check "digit 1 with shift" (list +shift-key+ :1)
              (test-key eikonal.sdl2.ffi:+sdlk-1+ *test-mod-shift*))
  (test-check "return" (list 0 :return) (test-key eikonal.sdl2.ffi:+sdlk-return+))
  (test-check "space" (list 0 :space) (test-key eikonal.sdl2.ffi:+sdlk-space+))
  (test-check "tab" (list 0 :tab) (test-key eikonal.sdl2.ffi:+sdlk-tab+))
  (test-check "backspace" (list 0 :backspace)
              (test-key eikonal.sdl2.ffi:+sdlk-backspace+))
  (test-check "delete" (list 0 :delete) (test-key eikonal.sdl2.ffi:+sdlk-delete+))
  (test-check "insert" (list 0 :insert) (test-key eikonal.sdl2.ffi:+sdlk-insert+))
  (test-check "escape" (list 0 :escape) (test-key eikonal.sdl2.ffi:+sdlk-escape+))
  (test-check "f1" (list 0 :f1) (test-key eikonal.sdl2.ffi:+sdlk-f1+))
  (test-check "f12" (list 0 :f12) (test-key eikonal.sdl2.ffi:+sdlk-f12+))
  (test-check "f24" (list 0 :f24) (test-key eikonal.sdl2.ffi:+sdlk-f24+))
  ;; The modifier keys use the standard (CLIM II) names.
  (test-check "left shift" (list 0 :shift-left)
              (test-key eikonal.sdl2.ffi:+sdlk-lshift+))
  (test-check "right shift" (list 0 :shift-right)
              (test-key eikonal.sdl2.ffi:+sdlk-rshift+))
  (test-check "left control" (list 0 :control-left)
              (test-key eikonal.sdl2.ffi:+sdlk-lctrl+))
  (test-check "right control" (list 0 :control-right)
              (test-key eikonal.sdl2.ffi:+sdlk-rctrl+))
  (test-check "left alt" (list 0 :alt-left)
              (test-key eikonal.sdl2.ffi:+sdlk-lalt+))
  (test-check "left gui" (list 0 :super-left)
              (test-key eikonal.sdl2.ffi:+sdlk-lgui+))
  (test-check "caps lock" (list 0 :caps-lock)
              (test-key eikonal.sdl2.ffi:+sdlk-capslock+))
  (test-check "num lock" (list 0 :num-lock)
              (test-key eikonal.sdl2.ffi:+sdlk-numlockclear+))
  (test-check "page up" (list 0 :page-up)
              (test-key eikonal.sdl2.ffi:+sdlk-pageup+))
  (test-check "menu" (list 0 :menu) (test-key eikonal.sdl2.ffi:+sdlk-menu+))
  ;; Modifier state masks.
  (test-check "control modifier" +control-key+
              (sdl2.mod-to-clim-mod *test-mod-ctrl*))
  (test-check "meta modifier" +meta-key+
              (sdl2.mod-to-clim-mod *test-mod-lalt*))
  (test-check "super modifier" +super-key+
              (sdl2.mod-to-clim-mod *test-mod-lgui*))
  (test-check "hyper modifier" +hyper-key+
              (sdl2.mod-to-clim-mod *test-mod-rgui*))
  (test-check "combined modifiers" (logior +shift-key+ +control-key+)
              (sdl2.mod-to-clim-mod (logior *test-mod-shift* *test-mod-ctrl*)))
  ;; The name of a key that is not in the table is provided by SDL2. The name
  ;; is specific to the window system, so we may only check that it is a
  ;; keyword (the whitespace is replaced with a hyphen).
  (let ((unmapped (test-key eikonal.sdl2.ffi:+sdlk-kp-0+)))
    (test-check "unmapped key has a keyword name" t
                (keywordp (second unmapped)))
    (test-check "the name of an unmapped key has no whitespace" nil
                (find #\Space (symbol-name (second unmapped)))))
  (test-check "invalid keycode is handled" t
              (keywordp (second (test-key 999999999)))))

;;; Text is reported separately from the keys (i.e by an input method or by the
;;; keyboard layout), so the key events don't carry characters and the text
;;; input is translated to keyboard events which carry the characters.

(defun test-text-input (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port)))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           ;; The characters are delivered in the order of the string.
           (let ((events (translate-text-input sheet "ab" 0 10 20)))
             (test-check (format nil "~a: the text is translated to events"
                                 label)
                         '(#\a #\b)
                         (mapcar #'keyboard-event-character events)))
           ;; A committed text is not a part of a key sequence.
           (flet ((characters (string modifier-state)
                    (mapcar #'keyboard-event-character
                            (translate-text-input sheet string modifier-state 0 0))))
             (test-check (format nil "~a: shift doesn't inhibit the text" label)
                         '(#\A) (characters "A" +shift-key+))
             (test-check (format nil "~a: control inhibits the text" label)
                         nil (characters "a" +control-key+))
             (test-check (format nil "~a: meta inhibits the text" label)
                         nil (characters "a" +meta-key+)))
           ;; A key event carries the name but no character, so CLIM doesn't
           ;; insert the text twice.
           (let ((event (make-instance 'key-press-event
                                       :sheet sheet :x 0 :y 0
                                       :key-name :a :key-character nil)))
             (test-check (format nil "~a: a key event carries no character"
                                 label)
                         nil (keyboard-event-character event))
             (test-check (format nil "~a: a key event keeps the key name" label)
                         :a (keyboard-event-key-name event))))
      (alx:when-let ((parent (sheet-parent sheet)))
        (sheet-disown-child parent sheet)))))

;;; ---------------------------------------------------------------------------
;;; Requests

;;; ---------------------------------------------------------------------------
;;; The wheel. SDL2 reports the scroll amounts (and the direction), while CLIM
;;; wants the deltas in the wheel button convention, where up and left are
;;; negative (this is what the CLX backend does).

(defun test-scroll (label)
  (flet ((deltas (x y precise-x precise-y &optional (direction 0))
           (multiple-value-list
            (scroll-deltas x y precise-x precise-y direction))))
    (test-check (format nil "~a: an integer wheel" label)
                 '(0.0 -1.0) (deltas 0 1 0.0 0.0))
    (test-check (format nil "~a: the precise value is preferred" label)
                 '(-0.5 0.0) (deltas 0 0 -0.5 0.0))
    (test-check (format nil "~a: the flipped direction is inverted" label)
                 '(0.0 1.0) (deltas 0 1 0.0 0.0 1))
    (test-check (format nil "~a: the wheel up button" label)
                 +pointer-wheel-up+ (scroll-button 0 -1.0))
    (test-check (format nil "~a: the wheel down button" label)
                 +pointer-wheel-down+ (scroll-button 0 1.0))
    (test-check (format nil "~a: the wheel left button" label)
                 +pointer-wheel-left+ (scroll-button -1.0 0))
    (test-check (format nil "~a: the wheel right button" label)
                 +pointer-wheel-right+ (scroll-button 1.0 0))
    (test-check (format nil "~a: no scroll means no button" label)
                 nil (scroll-button 0 0.0))
    ;; The vertical direction dominates when both axes are scrolled.
    (test-check (format nil "~a: the dominant axis is used" label)
                 +pointer-wheel-down+ (scroll-button -0.5 1.0))))

(defun test-requests (port)
  (test-check "synchronized request" :pong (sdl2-ping :synchronize 2))
  (test-check "modifier state request" t
              (integerp (port-modifier-state port)))
  ;; An error signaled in the request handler is reported to the requesting
  ;; process and it doesn't stop the event loop.
  (test-check "error is delivered to the caller" t
              (typep (sdl2.error "expected error" :synchronize t) 'error))
  (test-check "port is alive after an error" :pong
              (sdl2-ping :synchronize 2)))

;;; ---------------------------------------------------------------------------
;;; Window geometry. The region of a window configuration event is the geometry
;;; of the window (and not of the sheet), because the sheet geometry is updated
;;; as a result of dispatching this event. SDL2 reports the position when the
;;; window is moved and the size when it is resized - the missing dimension is
;;; queried from the window system.

(defun test-window-geometry (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port)))
    (flet ((event-region (key &optional d1 d2)
             (window-event-native-region
              (handle-sdl2-window-event key sheet 0 d1 d2))))
      (unwind-protect
           (let ((mirror nil))
             (sheet-adopt-child graft sheet)
             (enable-mirror port sheet)
             (setf mirror (sheet-direct-mirror sheet))
             (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
             (climi::update-mirror-geometry sheet)
             (with-bounding-rectangle* (:width w :height h)
                 (sheet-native-region sheet)
               (test-check (format nil "~a: native region size" label)
                           '(200 120) (list w h)))
             ;; The event reported when the window is shown describes the
             ;; geometry of the window.
             (multiple-value-bind (x y w h) (get-window-dimensions mirror
                                                                   :synchronize t)
               (with-bounding-rectangle* (ex ey ex2 ey2) (event-region :shown)
                 (test-check (format nil "~a: shown event region" label)
                             (list x y (+ x w) (+ y h))
                             (list ex ey ex2 ey2))))
             ;; A window moved by the window manager: the position is reported
             ;; by the event, the size is queried from the window system.
             (multiple-value-bind (wx wy w h) (get-window-dimensions mirror
                                                                      :synchronize t)
               (declare (ignore wx wy))
               (with-bounding-rectangle* (x y x2 y2) (event-region :moved 10 20)
                 (test-check (format nil "~a: moved event position" label)
                             '(10 20) (list x y))
                 (test-check (format nil "~a: moved event size" label)
                             (list w h) (list (- x2 x) (- y2 y)))))
             ;; A window resized by the window manager: the size is reported by
             ;; the event, the position is queried from the window system.
             (multiple-value-bind (x y) (get-window-position mirror :synchronize t)
               (with-bounding-rectangle* (ex ey ex2 ey2)
                   (event-region :size-changed 320 240)
                 (test-check (format nil "~a: resized event position" label)
                             (list x y) (list ex ey))
                 (test-check (format nil "~a: resized event size" label)
                             (list 320 240) (list (- ex2 ex) (- ey2 ey)))))
             ;; A window resized behind the back of CLIM (i.e by the window
             ;; manager): the sheet still holds the old geometry, but the event
             ;; must describe the window.
             (change-window-size mirror 0 0 320 240 :synchronize t)
             (multiple-value-bind (x y w h) (wait-for-window-size mirror 320 240)
               (declare (ignore x y))
               ;; The window manager is not required to honor the request (i.e
               ;; a tiling compositor under Wayland) - then the event can't be
               ;; tested.
               (if (equal (list w h) '(320 240))
                   (progn
                     (test-check (format nil "~a: window is resized" label)
                                 '(320 240) (list w h))
                     (with-bounding-rectangle* (ex ey ex2 ey2)
                         (event-region :moved 0 0)
                       (test-check (format nil "~a: event describes the resized ~
                                              window" label)
                                   (list w h) (list (- ex2 ex) (- ey2 ey)))))
                   (format *test-output*
                           "~&[SKIP] ~a: the window manager did not resize the ~
                            window (~s x ~s).~%" label w h))))
        (destroy-mirror port sheet)))))

;;; ---------------------------------------------------------------------------
;;; The drawable of the window (the framebuffer) is allocated in device pixels
;;; while the frame is allocated in window coordinates - on a display with a
;;; scaling factor the former is larger. The software renderer scales the frame
;;; in that case; this is exercised with a scaled destination surface, because
;;; the test display has a scaling factor of 1.

(define-sdl2-request %tests-scaled-frame-pixels (mirror points scale)
  (eikonal.clim.render:with-image-locked (mirror)
    (let* ((image (eikonal.clim.render:image-mirror-image mirror))
           (width (pattern-width image))
           (height (pattern-height image))
           (surface (eikonal.sdl2.ffi.functions:sdl-create-rgb-surface
                     0 (* scale width) (* scale height) 32
                     #x00ff0000 #x0000ff00 #x000000ff #xff000000)))
      (when (autowrap:wrapper-null-p surface)
        (return-from %tests-scaled-frame-pixels nil))
      (unwind-protect
           (let ((pitch (plus-c:c-ref surface eikonal.sdl2.ffi:sdl-surface :pitch))
                 (pixels (plus-c:c-ref surface eikonal.sdl2.ffi:sdl-surface :pixels)))
             (scale-pattern-to-surface surface image)
             (eikonal.sdl2.ffi.functions:sdl-lock-surface surface)
             (unwind-protect
                  (loop for (x . y) in points
                        collect (list x y
                                      (format nil "~8,'0x"
                                              (cffi:mem-ref
                                               pixels :uint32
                                               (+ (* scale y pitch)
                                                  (* 4 scale x))))))
               (eikonal.sdl2.ffi.functions:sdl-unlock-surface surface)))
        (eikonal.sdl2.ffi.functions:sdl-free-surface surface)))))

(defun test-scaled-frame (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port)))
    (unwind-protect
         (let ((mirror nil))
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
           (climi::update-mirror-geometry sheet)
           (dispatch-repaint sheet +everywhere+)
           (port-force-output port)
           (dolist (scale '(1 2 3))
             (let* ((pixels (%tests-scaled-frame-pixels mirror *test-points*
                                                        scale :synchronize t))
                    (pixel (lambda (x y)
                             (third (find-if (lambda (p)
                                               (and (= (first p) x)
                                                    (= (second p) y)))
                                             pixels)))))
               (test-check (format nil "~a: scale ~a, red is painted" label scale)
                           "FFFF0000" (funcall pixel 50 50))
               (test-check (format nil "~a: scale ~a, blue is painted" label scale)
                           "FF0000FF" (funcall pixel 150 50))
               (test-check (format nil "~a: scale ~a, background is painted"
                                   label scale)
                           "FFFFFFFF" (funcall pixel 5 5)))))
      (destroy-mirror port sheet))))

;;; The frame is scaled when the window surface is larger than the frame - that
;;; is what happens when the display has a scaling factor. The test display
;;; doesn't, so a frame which is smaller than the surface is presented instead:
;;; the solid color must cover the whole window.
(define-sdl2-request %tests-present-scaled-frame (mirror points scale)
  (let* ((image (eikonal.clim.render:image-mirror-image mirror))
         (width (floor (pattern-width image) scale))
         (height (floor (pattern-height image) scale))
         (frame (eikonal.clim.render:make-image width height))
         (array (pattern-array frame)))
    (dotimes (y height)
      (dotimes (x width)
        (setf (aref array y x) #xff0000ff)))
    ;; Present the frame as the drawing thread would: stage it and upload it.
    (stage-frame mirror frame +everywhere+)
    (upload-staged-frame-to-surface mirror)
    (let* ((window (sdl2-mirror-window mirror))
           (surface (eikonal.sdl2.ffi.functions:sdl-get-window-surface window))
           (pitch (plus-c:c-ref surface eikonal.sdl2.ffi:sdl-surface :pitch))
           (pixels (plus-c:c-ref surface eikonal.sdl2.ffi:sdl-surface :pixels)))
      (eikonal.sdl2.ffi.functions:sdl-lock-surface surface)
      (unwind-protect
           (loop for (x . y) in points
                 collect (list x y
                               (format nil "~8,'0x"
                                       (cffi:mem-ref pixels :uint32
                                                     (+ (* y pitch)
                                                        (* 4 x))))))
        (eikonal.sdl2.ffi.functions:sdl-unlock-surface surface)))))

(defun test-scaled-presentation (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port)))
    (unwind-protect
         (let ((mirror nil))
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
           (climi::update-mirror-geometry sheet)
           (dispatch-repaint sheet +everywhere+)
           (port-force-output port)
           (dolist (scale '(2 3))
             (let* ((pixels (%tests-present-scaled-frame mirror *test-points*
                                                         scale :synchronize t))
                    (pixel (lambda (x y)
                             (third (find-if (lambda (p)
                                               (and (= (first p) x)
                                                    (= (second p) y)))
                                             pixels)))))
               (test-check (format nil "~a: ~a× smaller frame fills the window"
                                   label scale)
                           ;; The window surface may have no alpha channel, so
                           ;; only the color channels are compared.
                           "0000FF" (subseq (funcall pixel 150 110) 2)))))
      (destroy-mirror port sheet))))

;;; ---------------------------------------------------------------------------
;;; The clipboard. SDL2 stores the text in the clipboard of the window system,
;;; so this backend implements the store/load flavour of the selection protocol:
;;; publishing copies the text to the clipboard, while requesting loads it back.
;;;
;;; NOTE The test writes to the clipboard of the developer and to the primary
;;; selection; the original text is restored afterwards, but content which is
;;; not text (i.e an image) can't be preserved.

(defun test-clipboard (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (saved (list (cons :clipboard (%selection-text :clipboard :synchronize t))
                      (cons :primary (if (primary-selection-supported-p)
                                         (%selection-text :primary :synchronize t)
                                         :unsupported)))))
    (labels ((text (box) (%selection-text box :synchronize t))
             (store-text (box string) (%set-selection-text box string :synchronize t))
             (check-text (name expected box)
               (test-check (format nil "~a: ~a" label name) expected (text box))))
      (unwind-protect
           (progn
             ;; The text is stored in the clipboard and read back from it.
             (store-text :clipboard "CLIM clipboard")
             (check-text "the text is stored in the clipboard"
                         "CLIM clipboard" :clipboard)
             ;; A sheet must be adopted, because the selection actions are
             ;; bound to the port of the sheet.
             (sheet-adopt-child graft sheet)
             (publish-selection sheet :clipboard "published text" '(string))
             (check-text "publishing copies the text to the clipboard"
                         "published text" :clipboard)
             ;; Requesting the selection reads the text from the clipboard.
             (multiple-value-bind (value format)
                 (request-selection sheet :clipboard 'string :timeout 5)
               (test-check (format nil "~a: the published text is requested"
                                   label)
                           "published text" value)
               (test-check (format nil "~a: the requested format" label)
                           'string format))
             ;; A value which is not a string is materialized to the text.
             (let ((current (publish-selection sheet :clipboard 42 '(string))))
               (check-text "a value is materialized as a text" "42" :clipboard)
               ;; Another application overwrites the clipboard.
               (store-text :clipboard "foreign text")
               (test-check (format nil "~a: a foreign text is requested" label)
                           "foreign text"
                           (request-selection sheet :clipboard 'string
                                              :timeout 5))
             ;; The clipboard transports the text only.
             (test-check (format nil "~a: an unsupported format aborts" label)
                         nil
                         (request-selection sheet :clipboard 'integer
                                            :timeout 5 :errorp nil))
               ;; Releasing the selection terminates the action, but the text
               ;; stays in the clipboard (the window system owns it by now).
               (test-check (format nil "~a: releasing terminates the publish"
                                   label)
                           t (typep (release-selection sheet :clipboard current)
                                    'selection-clear-event))
               (check-text "releasing doesn't clear the clipboard"
                           "foreign text" :clipboard)
               ;; An empty clipboard can't fulfill the request.
               (store-text :clipboard "")
               (test-check (format nil "~a: an empty clipboard aborts" label)
                           nil
                           (request-selection sheet :clipboard 'string
                                              :timeout 5 :errorp nil))
               ;; A value which the clipboard can't transport (the format is
               ;; not STRING) is still transferred in the image, so the panes
               ;; of this application may share it.
               (let ((integer (publish-selection sheet :clipboard 42 '(integer))))
                 (test-check (format nil "~a: an integer is transferred" label)
                             '(42 integer)
                             (multiple-value-list
                              (request-selection sheet :clipboard 'integer
                                                 :timeout 5 :errorp nil)))
                 (release-selection sheet :clipboard integer)))
             ;; The primary selection is a separate clipboard (SDL2 2.26+).
             (when (primary-selection-supported-p)
               (store-text :primary "primary text")
               (check-text "the text is stored in the primary selection"
                           "primary text" :primary)
               (multiple-value-bind (value format)
                   (request-selection sheet :primary 'string :timeout 5)
                 (test-check (format nil "~a: the primary selection is requested"
                                     label)
                             "primary text" value)
                 (test-check (format nil "~a: the primary selection format" label)
                             'string format))))
        ;; Restore the content of the developer's clipboard.
        (dolist (pair saved)
          (unless (eq (cdr pair) :unsupported)
            (ignore-errors
              (%set-selection-text (car pair) (or (cdr pair) "")
                                   :synchronize t))))
        (alx:when-let ((parent (sheet-parent sheet)))
          (sheet-disown-child parent sheet))))))

;;; ---------------------------------------------------------------------------
;;; Window placement. The window manager may place the window anywhere on the
;;; desktop, and then the mirror geometry (and so the device region of the
;;; sheet) includes the position. The sheet must be placed in the window: its
;;; region is the interior of the window and its transformation maps the sheet
;;; coordinates to the desktop. Otherwise the output is clipped away entirely
;;; once the window is placed elsewhere than the desktop origin.

(defun test-window-placement (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (mirror nil))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
           (climi::update-mirror-geometry sheet)
           ;; The window manager places the window somewhere else than [0 0].
           (climi::dispatch-event
            sheet (handle-sdl2-window-event :moved sheet 0 0 138))
           (multiple-value-bind (x y) (bounding-rectangle* (sheet-region sheet))
             (test-check (format nil "~a: the sheet starts in the window" label)
                         '(0 0) (list x y)))
           (multiple-value-bind (x y) (bounding-rectangle* (sheet-native-region sheet))
             (test-check (format nil "~a: the native region starts in the mirror" label)
                         '(0 0) (list x y)))
           (test-check (format nil "~a: the sheet is translated to the window" label)
                       '(0 138)
                       (multiple-value-list
                        (transform-position (sheet-transformation sheet) 0 0)))
           ;; The output must land in the frame image (which is allocated for
           ;; the window, not for the desktop).
           (dispatch-repaint sheet +everywhere+)
           (port-force-output port)
           (dolist (point '((50 50 "FFFF0000") (150 50 "FF0000FF") (5 5 "FFFFFFFF")))
             (destructuring-bind (x y ink) point
               (test-check (format nil "~a: the ink at [~s ~s]" label x y) ink
                           (%tests-image-pixel mirror x y :synchronize t)))))
      (destroy-mirror port sheet))))

;;; ---------------------------------------------------------------------------
;;; The frame image may be freed while a request which uploads the frame is
;;; still in the queue (i.e the mirror is being destroyed). The request is
;;; handled by the SDL2 loop, so an error signaled there aborts the loop and
;;; the whole application with it.

(defun test-force-output-without-image (port label)
  (let* ((sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (mirror nil))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
           (climi::update-mirror-geometry sheet)
           (eikonal.clim.render:with-image-locked (mirror)
             (setf (eikonal.clim.render:image-mirror-image mirror) nil
                   (eikonal.clim.render:image-dirty-region mirror) +everywhere+))
           (port-force-output port)
           (sleep 0.5)
           ;; When the request signals then the loop is gone and the port can't
           ;; answer anymore.
           (test-check (format nil "~a: the loop survives a missing image" label)
                       :pong (handler-case (sdl2-ping :synchronize 2)
                               (error (e) (format nil "signalled ~a" e)))))
      (eikonal.clim.render:with-image-locked (mirror)
        (setf (eikonal.clim.render:image-mirror-image mirror) nil))
      (destroy-mirror port sheet))))

;;; ---------------------------------------------------------------------------
;;; Graft geometry. The DPI of the display is used for the font scaling and for
;;; the graft units, so a nonsense value (i.e the out parameter of
;;; SDL_GetDisplayDPI is left untouched when the driver doesn't support it)
;;; would break the frame layout.

(defun test-display-dpi (port label)
  (let ((dpi (display-dpi (find-graft :port port))))
    (test-check (format nil "~a: the display dpi is plausible" label)
                t (plausible-display-dpi-p dpi))
    ;; The layout must not depend on the physical DPI of the display: the
    ;; frame is scaled to the drawable when it is presented, so the metrics
    ;; use the logical DPI (see *METRICS-DPI*).
    (test-check (format nil "~a: the metrics use the logical dpi" label)
                *metrics-dpi* (eikonal.clim.truetype::font-dpi port)))
  (test-check "a plausible dpi is accepted" t (plausible-display-dpi-p 72.0))
  (test-check "a plausible dpi is accepted (fractional)"
              t (plausible-display-dpi-p 174.64975))
  (test-check "a zero dpi is rejected" nil (plausible-display-dpi-p 0.0))
  (test-check "a denormal dpi is rejected" nil (plausible-display-dpi-p 5.9e-33))
  (test-check "a negative dpi is rejected" nil (plausible-display-dpi-p -96.0))
  (test-check "a huge dpi is rejected" nil (plausible-display-dpi-p 1.0e6)))

;;; ---------------------------------------------------------------------------
;;; Input events. The events are pushed to the SDL2 queue (see the injectors in
;;; the test harness) and the sheets record what they receive, so the whole
;;; path from the window system to the sheet is exercised.

(defun test-keyboard-events (port label)
  (let* ((sheet (make-instance 'test-input-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (mirror nil))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (setf (port-keyboard-input-focus port) sheet)
           ;; Type the letter a: the text input event carries the character
           ;; (which follows the layout and the input method), the keyup carries
           ;; the key name (which follows the layout), and the keydown carries
           ;; neither - it is suppressed so the text is not inserted twice.
           (push-sdl-key-event mirror :keydown eikonal.sdl2.ffi:+sdlk-a+ 4 0)
           (push-sdl-text-event mirror :textinput "a")
           (push-sdl-key-event mirror :keyup eikonal.sdl2.ffi:+sdlk-a+ 4 0)
           (let ((events (wait-for-events sheet 2 :class 'keyboard-event)))
             (let ((typed (find-if (lambda (event) (typep event 'key-press-event))
                                   events))
                   (released (find-if (lambda (event) (typep event 'key-release-event))
                                      events)))
               ;; The keydown of a printable key is NOT delivered as a key
               ;; event: its character arrives with the :TEXTINPUT event, and
               ;; delivering both would insert the text twice (see the :KEYDOWN
               ;; handler in KEYBOARD.LISP).  The text event carries the
               ;; character (and the key name the event class derives from it),
               ;; the keyup carries the name and no character.  Every check
               ;; tolerates a missing event: a timeout is a failed check, not
               ;; an error which aborts the whole suite.
               (test-check (format nil "~a: the text is delivered" label)
                           (list 'key-press-event :a #\a)
                           (list (and typed (class-name (class-of typed)))
                                 (and typed (keyboard-event-key-name typed))
                                 (and typed (keyboard-event-character typed))))
               (test-check (format nil "~a: the key release is delivered" label)
                           (list 'key-release-event :a nil)
                           (list (and released (class-name (class-of released)))
                                 (and released (keyboard-event-key-name released))
                                 (and released (keyboard-event-character released))))
               (test-check (format nil "~a: the modifier state is reported" label)
                           '(0 0)
                           (list (and typed (climi::event-modifier-state typed))
                                 (and released (climi::event-modifier-state released))))))
           ;; An X11 keycode missing from the keymap is delivered by SDL2 as
           ;; key-down with scancode and sym 0.  It is not a gesture; letting
           ;; it through makes the command loop report "<unknown> is not
           ;; bound" on every auto-repeat of a stuck key.
           (push-sdl-key-event mirror :keydown 0 0 0)
           (push-sdl-key-event mirror :keyup 0 0 0)
           (sleep 0.2)
           (test-check (format nil "~a: a key without a keycode is ignored"
                               label)
                       nil
                       (find :unknown
                             (sheet-events-received sheet :class 'keyboard-event)
                             :key #'keyboard-event-key-name)))
      (destroy-mirror port sheet))))

;;; The text input is not the only source of the characters, but for the keys
;;; which are not in the table the backend asks SDL2 for the name.
(defun test-text-input-events (port label)
  (let* ((sheet (make-instance 'test-input-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (mirror nil))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (setf (port-keyboard-input-focus port) sheet)
           ;; A character which is not on a US keyboard - it is reported by the
           ;; input method or by the keyboard layout, so the backend can't
           ;; derive it from the keycode.
           (push-sdl-text-event mirror :textinput "äö")
           (let ((events (wait-for-events sheet 2 :class 'keyboard-event)))
             (let ((a-umlaut (keyboard-event-with-character events #\ä))
                   (o-umlaut (keyboard-event-with-character events #\ö)))
               (test-check (format nil "~a: the text is delivered" label)
                           '(#\ä #\ö)
                           (list (and a-umlaut (keyboard-event-character a-umlaut))
                                 (and o-umlaut (keyboard-event-character o-umlaut))))
               ;; These characters are not the standard keys, so no key name is
               ;; derived from them.
               (test-check (format nil "~a: the text is not a key sequence"
                                   label)
                           '(nil nil)
                           (list (and a-umlaut (keyboard-event-key-name a-umlaut))
                                 (and o-umlaut (keyboard-event-key-name o-umlaut))))))
           ;; A key which is not covered by the key table: the name is
           ;; reported by SDL2 (and the whitespace is replaced).
           (push-sdl-key-event mirror :keydown eikonal.sdl2.ffi:+sdlk-kp-0+ 98 0)
           (let ((events (wait-for-events sheet 3 :class 'keyboard-event)))
             (let ((keypad (keyboard-event-with-name events :keypad-0)))
               (test-check (format nil "~a: an unmapped key is named" label)
                           :keypad-0
                           (and keypad (keyboard-event-key-name keypad)))
               (test-check (format nil "~a: an unmapped key has no character"
                                   label)
                           nil
                           (and keypad (keyboard-event-character keypad))))))
      (destroy-mirror port sheet))))

;;; An event which carries no data must not be mistaken for a user event: the
;;; generated handler of a user event reads the user data of the event (which
;;; is garbage in a core event) and signals an error in the SDL2 loop.

(defun test-bare-events (port label)
  (let* ((sheet (make-instance 'test-input-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (mirror nil))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (setf mirror (sheet-direct-mirror sheet))
           (setf (sheet-pretty-name sheet) "bare events")
           ;; SDL_KEYMAPCHANGED is 0x304 in SDL2 - the constant is not exported
           ;; by the bindings of every version, so the value is spelled out.
           (let* ((code (or (ignore-errors (eikonal.sdl2::get-event-code :keymapchanged))
                            772))
                  ;; user data which doesn't parse as a keyword list, like the
                  ;; stale content of an event field
                  (stale (eikonal.sdl2::add-user-data '(0 :synchronize nil))))
             (push-sdl-bare-event mirror :keymapchanged code :user-code stale))
           (sleep 0.5)
           (test-check (format nil "~a: the loop survives a bare event" label)
                       :pong (handler-case (sdl2-ping :synchronize 2)
                               (error (e) (format nil "signalled ~a" e)))))
      (destroy-mirror port sheet))))

(defun test-pointer-state-cache (port label)
  "The pointer state is fetched once and reused until a pointer event."
  (let ((pointer (port-pointer port)))
    (port-pointer-state port pointer)
    (let ((stamp (port-pointer-state-stamp port)))
      (test-check (format nil "~a: the pointer state is cached" label)
                  t (and stamp (eql (port-pointer-state-stamp port) stamp))))
    (let* ((sheet (make-instance 'test-input-sheet
                                 :region (make-rectangle* 0 0 200 120)))
           (graft (find-graft :port port)))
      (unwind-protect
           (progn
             (sheet-adopt-child graft sheet)
             (enable-mirror port sheet)
             (port-pointer-state port pointer)  ; refill after adoption
             (push-sdl-mouse-motion-event (sheet-direct-mirror sheet) 10 10)
             (sleep 0.3)
             (test-check (format nil "~a: a pointer event drops the cache" label)
                         nil (port-pointer-state-cache port)))
        (destroy-mirror port sheet)))))

;;; ---------------------------------------------------------------------------
;;; Teardown. The application may exit while a frame is displayed - then the
;;; SDL2 library may be quit before the frame is disowned, so the requests
;;; issued by the delayed teardown must be ignored instead of signaling an
;;; error (an unhandled error aborts the exit).

(defun test-stopped-port-teardown (label)
  ;; This test stops the SDL2 library behind the back of the port, so it uses
  ;; its own port and must be the last test in the suite.
  (let* ((port (find-port :server-path '(:sdl2-soft)))
         (sheet (make-instance 'test-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port)))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (let ((mirror (sheet-direct-mirror sheet)))
             (test-check (format nil "~a: the mirror is realized" label)
                         t (not (null mirror)))
             (%quit-port port)
             (test-check (format nil "~a: the library is not initialized" label)
                         t (null *initialized-p*))
             ;; Neither hiding nor destroying the window may signal an error.
             (test-check (format nil "~a: hiding a window is a no-op" label)
                         t (handler-case (progn (hide-window mirror :synchronize t) t)
                             (error (e) (format nil "signalled ~a" e))))
             (test-check (format nil "~a: destroying a mirror is a no-op" label)
                         t (handler-case (progn (destroy-mirror port sheet) t)
                             (error (e) (format nil "signalled ~a" e))))))
      (ignore-errors (destroy-port port)))))

;;; ---------------------------------------------------------------------------
;;; Offscreen device comparison (CD1 WP4): the same scene is drawn on a
;;; window sheet and on a raster device of the same size, then sampled.

(defclass comparison-sheet (immediate-repainting-mixin
                            immediate-sheet-input-mixin
                            permanent-medium-sheet-output-mixin
                            sheet-transformation-mixin
                            sheet-parent-mixin
                            sheet-leaf-mixin
                            top-level-sheet-mixin
                            mirrored-sheet-mixin
                            basic-sheet)
  ())

(defun draw-comparison-scene (medium)
  (medium-clear-area medium 0 0 200 120)
  (draw-rectangle* medium 10 10 60 50 :ink +red+ :filled t)
  (draw-rectangle* medium 70 10 120 50 :ink +blue+ :filled t)
  (draw-line* medium 10 80 190 80 :line-thickness 4 :ink +black+)
  (draw-text* medium "Ag" 130 95 :text-style (make-text-style :sans-serif :roman 16)))

(defmethod handle-repaint ((sheet comparison-sheet) region)
  (declare (ignore region))
  (draw-comparison-scene sheet)
  (medium-finish-output sheet))

(defun parse-argb (hex)
  (let ((value (parse-integer hex :radix 16)))
    (list (ldb (byte 8 16) value)
          (ldb (byte 8 8) value)
          (ldb (byte 8 0) value))))

(defun test-device-comparison (port label &key (reader #'%tests-surface-pixels))
  (let* ((sheet (make-instance 'comparison-sheet
                               :region (make-rectangle* 0 0 200 120)))
         (graft (find-graft :port port))
         (raster (eikonal.clim.raster-image:make-raster-device
                  :width 200 :height 120)))
    (unwind-protect
         (progn
           (sheet-adopt-child graft sheet)
           (enable-mirror port sheet)
           (set-mirror-geometry port sheet (make-rectangle* 0 0 200 120))
           (climi::update-mirror-geometry sheet)
           (dispatch-repaint sheet +everywhere+)
           (port-force-output port)
           (draw-comparison-scene (eikonal.clim:device-medium raster))
           (let* ((points (loop for y from 5 below 120 by 15
                                append (loop for x from 5 below 200 by 15
                                             collect (cons x y))))
                  (window-pixels (funcall reader
                                          (sheet-direct-mirror sheet) points
                                          :synchronize t))
                  (array (eikonal.clim.extensions:pattern-array
                          (eikonal.clim:device-image raster)))
                  (total 0) (sum 0) (close 0))
             (dolist (entry window-pixels)
               (destructuring-bind (x y hex) entry
                 (let* ((window (parse-argb hex))
                        (device (aref array y x))
                        (device-rgb (list (ldb (byte 8 16) device)
                                          (ldb (byte 8 8) device)
                                          (ldb (byte 8 0) device)))
                        (diff (loop for a in window for b in device-rgb
                                    maximize (abs (- a b)))))
                   (incf total)
                   (incf sum diff)
                   (when (<= diff 60) (incf close)))))
             (test-check (format nil "~a: frame matches the offscreen device" label)
                         t (and (plusp total)
                                (< (/ (float sum) total) 20)
                                (>= (/ (float close) total) 0.85)))
             (format *test-output* "~&~a: mean diff ~,2f, ~d/~d within 60~%"
                     label (/ (float sum) (max 1 total)) close total)))
      (ignore-errors (destroy-mirror port sheet))
      (ignore-errors (eikonal.clim:device-end raster)))))

;;; ---------------------------------------------------------------------------
;;; Entry point

(defun run-backend-tests (&key (output *standard-output*))
  "Run the SDL2 backend test suite. Returns the number of failed checks."
  (configure-sdl2-for-tests)
  (let ((*test-output* output)
        (*test-checks* 0)
        (*test-failures* 0))
    (with-test-port (soft-port '(:sdl2-soft))
      (format *test-output* "~&SDL2 video driver: ~s~%"
              (%tests-video-driver :synchronize 2))
      (format *test-output* "~2&=== Request machinery (~s) ===~%" soft-port)
      (test-requests soft-port)
      (format *test-output* "~2&=== Key mappings ===~%")
      (test-key-mappings)
      (test-text-input soft-port "text input")
      (format *test-output* "~2&=== Pointer ===~%")
      (test-scroll "pointer")
      (format *test-output* "~2&=== Graft geometry ===~%")
      (test-display-dpi soft-port "display")
      (format *test-output* "~2&=== Input events ===~%")
      (test-keyboard-events soft-port "keyboard")
      (test-text-input-events soft-port "text input")
      (test-bare-events soft-port "events")
      (test-pointer-state-cache soft-port "pointer cache"))
    (with-test-port (soft-port '(:sdl2-soft))
      (format *test-output* "~2&=== Clipboard ===~%")
      (test-clipboard soft-port "clipboard"))
    (with-test-port (soft-port '(:sdl2-soft))
      (format *test-output* "~2&=== Software renderer ===~%")
      (test-window-geometry soft-port "soft")
      (test-window-placement soft-port "soft")
      (test-force-output-without-image soft-port "soft")
      (test-scaled-frame soft-port "soft")
      (test-scaled-presentation soft-port "soft")
      (test-rendering soft-port #'%tests-surface-pixels "soft")
      (test-device-comparison soft-port "soft"))
    (with-test-port (hw-port '(:sdl2-hw))
      (format *test-output* "~2&=== Hardware renderer ===~%")
      (test-window-geometry hw-port "hard")
      ;; The hardware port doesn't pin the font DPI (unlike the software port,
      ;; whose font DPI is 72), so it scales the fonts with the display DPI.
      (test-display-dpi hw-port "hard")
      (test-rendering hw-port #'%tests-renderer-pixels "hard"
                      :require-renderer t)
      (let ((mirror (find-graft :port hw-port)))
        (declare (ignore mirror))
        (test-device-comparison hw-port "hard"
                                :reader #'%tests-renderer-pixels)))
    ;; This test stops the SDL2 library behind the back of its port, so it
    ;; must be the last one.
    (format *test-output* "~2&=== Teardown ===~%")
    (test-stopped-port-teardown "teardown")
    (format *test-output* "~2&=== ~d checks, ~d failures ===~%"
            *test-checks* *test-failures*)
    (finish-output *test-output*)
    *test-failures*))
