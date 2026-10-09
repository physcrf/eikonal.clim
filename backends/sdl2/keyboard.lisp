(in-package #:eikonal.mcclim.sdl2)

;;; Handling the keyboard with SDL2.

;;; Requests
(define-sdl2-request sdl2-get-keyboard-focus ()
  (let* ((win (eikonal.sdl2.ffi.functions:sdl-get-keyboard-focus))
         (wid (eikonal.sdl2.ffi.functions:sdl-get-window-id win)))
    (find-sdl2-resource *sdl2-port* wid)))

(define-sdl2-request sdl2-grab-keyboard (mirror grabbed)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-set-window-keyboard-grab window grabbed)))

(define-sdl2-request sdl2-get-modifier-state ()
  (sdl2-mod-to-clim-mod (eikonal.sdl2.ffi.functions:sdl-get-mod-state)))

;;; https://wiki.libsdl.org/sdl2/SDL_StartTextInput
;;;
;;; Text input is enabled by default, but SDL2 recommends to enable it
;;; explicitly when the window gains the keyboard focus. Note that the text is
;;; reported separately from the keyboard events and that a key press may
;;; report no text at all (i.e when an input method consumes it).
(define-sdl2-request sdl2-start-text-input ()
  (eikonal.sdl2.ffi.functions:sdl-start-text-input)
  nil)

(define-sdl2-request sdl2-stop-text-input ()
  (eikonal.sdl2.ffi.functions:sdl-stop-text-input)
  nil)

;;; https://wiki.libsdl.org/sdl2/SDL_SetTextInputRect
;;;
;;; The input method places its candidate window relative to the text cursor,
;;; which it learns from SDL_SetTextInputRect. Without a call the rectangle
;;; stays at the window origin, so the candidates show up in the top-left
;;; corner of the window instead of next to the edited text. The rectangle is
;;; expressed in window coordinates (the origin is the top-left corner of the
;;; window, the same coordinate system used by the pointer and the sheet
;;; geometry).
(define-sdl2-request sdl2-set-text-input-rect (mirror x y width height)
  ;; SDL_SetTextInputRect is process-global - it applies to the window with the
  ;; text input focus - so the mirror is not a part of the call itself. It is
  ;; passed nevertheless, so the request stays tied to the SDL2 resource which
  ;; asked for it.
  (eikonal.sdl2:set-text-input-rect x y width height))

(defmethod note-text-input-position ((port sdl2-port) sheet x y width height)
  ;; The sheet coordinates are translated to the window coordinates expected by
  ;; SDL_SetTextInputRect. The native transformation of an ordinary pane is
  ;; exactly the sheet -> window mapping (see SHEET-NATIVE-TRANSFORMATION).
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (multiple-value-bind (wx wy)
        (transform-position (sheet-native-transformation sheet) x y)
      (sdl2-set-text-input-rect mirror
                                (floor wx) (floor wy)
                                (ceiling width) (ceiling height)))))

(defmethod enable-mirror :after
    ((port sdl2-port) (sheet mirrored-sheet-mixin))
  (sdl2-start-text-input :synchronize t))

(defmethod port-modifier-state ((port sdl2-port))
  (sdl2-get-modifier-state :synchronize t))

;;; Keyboard SDL2 event handlers.
;;;
;;; SDL2 reports the keys (with a layout-independent keycode) and the text
;;; separately. The key events are coerced to CLIM keyboard events with the
;;; standard key names, but *no* character - the text is reported with the
;;; text input events (see below). That way the logical layout (including dead
;;; keys and the input methods) is decided by the window system, while the
;;; physical layout is available for the gesture matching (i.e a command may be
;;; defined on a physical key or on a character).
;;;
;;; The editing keys are an exception: SDL2 reports no text input event for
;;; them, so their key events would carry no character at all.  Such an event
;;; can never match a character gesture: a gesture written (#\Return) is
;;; canonicalised to the character #\Return by GESTURE-KEY-NAME-DESIGNATOR,
;;; while the event matches with the key name :RETURN, and the fallback
;;; (STRING-EQUAL :RETURN #\Return) compares "RETURN" with the one-character
;;; string "\r" and fails.  Commands bound to (#\Return) or (#\Backspace)
;;; would therefore be unreachable, so supply the character they produce here.
;;;
;;; :SPACE is deliberately absent - SDL2 DOES report a text input event for it,
;;; and a character supplied here as well would insert the space twice.
;;; (Checked against the running SDL2 port: :RETURN, :BACKSPACE, :TAB and
;;; :DELETE report no text input event; :SPACE does.)
(defparameter *key-name->character*
  '((:return    . #\return)
    (:backspace . #\backspace)
    (:tab       . #\tab)
    (:delete    . #\delete)))

(defun process-keyboard-event (window-id keysym class)
  (with-sdl2-window (mirror port) window-id
    (let ((sheet (sdl2-resource-clim-object mirror))
          (pointer (port-pointer port))
          (scancode (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :scancode))
          (key-code (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :sym))
          (modifier (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :mod)))
      (multiple-value-bind (x y)
          (climi::sheet-pointer-position sheet pointer)
        (multiple-value-bind (mod-state key-name)
            (sdl2-key-to-clim-key scancode key-code modifier)
          (make-instance class
                         :sheet sheet :x x :y y
                         :modifier-state mod-state
                         ;; :scan-code scancode
                         ;; :scan-name scanname
                         :key-code key-code
                         :key-name key-name
                         ;; The character is reported by the text input event,
                         ;; except for the editing keys above.  Passing NIL for
                         ;; the others inhibits the fallback translation in the
                         ;; class KEYBOARD-EVENT, so that the text is not
                         ;; inserted twice.
                         :key-character (cdr (assoc key-name
                                                    *key-name->character*))))))))

(define-sdl2-handler (ev :keydown) (window-id keysym repeat)
  (let ((key-code (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :sym))
        (modifier (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :mod)))
    ;; A printable key without a command modifier reports the character it
    ;; produces with a separate :TEXTINPUT event, so the key event must not be
    ;; delivered as well: it carries no character, but still matches character
    ;; gestures through its *key name* - (STRING-EQUAL :A #\a) holds, and the
    ;; case-insensitive match picks whichever of the two bindings was
    ;; registered first (see INSERT-TABLE in Second-Climacs, which binds both
    ;; #\A and #\a).  Dispatching both events inserts every character twice.
    (unless (key-produces-text-p key-code (sdl2-mod-to-clim-mod modifier))
      (process-keyboard-event window-id keysym 'key-press-event))))

(define-sdl2-handler (ev :keyup) (window-id keysym)
  (process-keyboard-event window-id keysym 'key-release-event))

;;; Text input and input methods.
;;; https://wiki.libsdl.org/sdl2/Tutorials-TextInput
;;;
;;; SDL2 reports the text committed by the input method (or by the key with
;;; the current layout) with a :TEXTINPUT event. The text is translated to
;;; keyboard events carrying the characters, so the input streams insert it as
;;; a text - that is the same thing which the backends do with the character
;;; of a keyboard event.

;;; Text input is not a part of a key sequence when a command modifier is
;;; held. SDL2 sometimes reports a text input event for a modified key (see
;;; https://github.com/libsdl-org/SDL/issues/5977), so we check the modifiers
;;; ourselves.
(defun text-input-modifier-p (modifier-state)
  (plusp (logand modifier-state
                 (logior +control-key+ +meta-key+ +super-key+ +hyper-key+))))

(defun key-produces-text-p (key-code modifier-state)
  "True when SDL2 reports a :TEXTINPUT event for KEY-CODE with MODIFIER-STATE.
Only printable keys produce text, and a command modifier suppresses the text
input event (see TEXT-INPUT-MODIFIER-P).  The printable range covers ASCII and
the Unicode keysyms; the SDL2 special keys (arrows, function keys, keypad
navigation) use codes far above that range and produce no text."
  (and (not (text-input-modifier-p modifier-state))
       (or (<= #x20 key-code #x7e)
           (<= #xa0 key-code #x10ffff))))

(defun translate-text-input (sheet text modifier-state x y)
  "Return keyboard events which insert TEXT (i.e typed with an input method)."
  (unless (text-input-modifier-p modifier-state)
    (loop for character across text
          collect (make-instance 'key-press-event
                                 :sheet sheet :x x :y y
                                 :modifier-state modifier-state
                                 :key-character character))))

(define-sdl2-handler (ev :textinput) (window-id text)
  (with-sdl2-window (mirror port) window-id
    (let ((sheet (sdl2-resource-clim-object mirror))
          (modifier-state (port-modifier-state port))
          (string (cffi:foreign-string-to-lisp
                   (plus-c:c-ref ev eikonal.sdl2.ffi:sdl-event :text :text plus-c:&))))
      (multiple-value-bind (x y)
          (climi::sheet-pointer-position sheet (port-pointer port))
        ;; The committed text may consist of several characters, but the event
        ;; loop distributes only one event returned by a handler, so all of
        ;; them are distributed here (and nothing is returned).
        (dolist (event (translate-text-input sheet string modifier-state x y))
          (distribute-event port event))
        nil))))

;;; NOTE The preedit (the text being composed by the input method) is reported
;;; with a :TEXTEDITING event. We don't display it, because this would require
;;; an interface between the port and the input editor (the input method
;;; usually shows its own window, so the user still sees the composition).
(define-sdl2-handler (ev :textediting) (window-id text start length)
  (declare (ignore window-id start length))
  (log:debug "Text editing: ~s"
             (cffi:foreign-string-to-lisp
              (plus-c:c-ref ev eikonal.sdl2.ffi:sdl-event :edit :text plus-c:&))))

;;; Mentioned, but not documented(!)
(define-sdl2-handler (ev :keymapchanged) ()
  (log:debug "Keymap changed (???)"))
