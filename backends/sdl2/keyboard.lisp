(in-package #:eikonal.clim.sdl2)

;;; Handling the keyboard with SDL2.

;;; Requests
(define-sdl2-request sdl2-get-keyboard-focus ()
  (let* ((win (eikonal.sdl2.ffi.functions:sdl-get-keyboard-focus))
         (wid (eikonal.sdl2.ffi.functions:sdl-get-window-id win)))
    (find-sdl2-resource *sdl2.port* wid)))

(define-sdl2-request sdl2-grab-keyboard (mirror grabbed)
  (let ((window (sdl2-mirror-window mirror)))
    (eikonal.sdl2.ffi.functions:sdl-set-window-keyboard-grab window grabbed)))

(define-sdl2-request sdl2-get-modifier-state ()
  (sdl2.mod-to-clim-mod (eikonal.sdl2.ffi.functions:sdl-get-mod-state)))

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

(defmethod note-text-input-position ((port sdl2.port) sheet x y width height)
  ;; The sheet is remembered as the one the input method is editing, so a
  ;; composition reported later (NOTE-TEXT-EDITING) knows where to show up and
  ;; what to repaint.  See TEXT-EDITING-STATE.
  (setf (slot-value port 'text-input-sheet) sheet
        (slot-value port 'text-input-caret) (list x y width height))
  ;; The sheet coordinates are translated to the window coordinates expected by
  ;; SDL_SetTextInputRect. The native transformation of an ordinary pane is
  ;; exactly the sheet -> window mapping (see SHEET-NATIVE-TRANSFORMATION).
  (alx:when-let ((mirror (sheet-mirror sheet)))
    (multiple-value-bind (wx wy)
        (transform-position (sheet-native-transformation sheet) x y)
      (sdl2-set-text-input-rect mirror
                                (floor wx) (floor wy)
                                (ceiling width) (ceiling height)))))

;;; The composition (the text being composed by the input method) is reported
;;; with a :TEXTEDITING event, which SDL2 does not draw: the backend records it
;;; and lets the application draw it next to its own cursor (see
;;; TEXT-EDITING-STATE). The committed text is reported separately with a
;;; :TEXTINPUT event (see below).
;;;
;;; Recording must happen on the thread which draws: the SDL2 loop runs in its
;;; own thread, so repainting from an event handler would race the frame's
;;; redisplay and the backend's locks.  The work is therefore handed to SHEET's
;;; event queue (a LAMBDA-EVENT), which the command loop handles on the frame
;;; thread.  In the single-threaded mode the loop is driven by that very thread,
;;; so the work may run in place.

(defun text-editing-region (port sheet)
  "The area the composition can cover: the line the text cursor is on, from the
cursor to the right edge of SHEET.  The composition is drawn at the cursor and
extends to the right of it, so repainting this row (rather than the whole pane)
is enough - and a pane full of text is not redrawn on every composed character."
  (if (and (slot-value port 'text-input-caret) (sheetp sheet))
      (destructuring-bind (x y width height) (slot-value port 'text-input-caret)
        (declare (ignore width))
        (multiple-value-bind (left top right bottom)
            (eikonal.clim:bounding-rectangle* (sheet-region sheet))
          (declare (ignore left top bottom))
          (eikonal.clim:make-rectangle* (max 0 (- x 2)) (max 0 (- y 2))
                                        right (+ y height 2))))
      (sheet-region sheet)))

(defun apply-text-editing (port sheet text caret)
  (setf (slot-value port 'text-input-sheet) sheet
        (slot-value port 'text-editing-text) text
        (slot-value port 'text-editing-caret) caret)
  (when (and (sheetp sheet) (eikonal.clim:sheet-viewable-p sheet))
    ;; DISPATCH-REPAINT 只对**镜像** sheet 有效：这棵树上普通 pane 的显示函数一次都不会
    ;; 被调用（实测组合串从 "n" 更新到 "nih"，输入框重画 0 次，拼音因此根本不显示）。
    ;; REDISPLAY-FRAME-PANE 会直接跑窗格的 display function —— 那里才画 preedit。
    (let ((frame (ignore-errors (eikonal.clim:pane-frame sheet))))
      (if (and frame (ignore-errors (eikonal.clim:frame-panes frame)))
          (ignore-errors
           (eikonal.clim:redisplay-frame-pane frame sheet :force-p t))
          (eikonal.clim:dispatch-repaint sheet (text-editing-region port sheet))))))

(defmethod note-text-editing ((port sdl2.port) sheet text caret)
  (let* ((sheet (or sheet (slot-value port 'text-input-sheet)))
         (inline-p (or (null sheet)
                       (not *multiprocessing-p*)
                       (null (main-thread port))
                       (not (eq (bt:current-thread) (main-thread port))))))
    (if inline-p
        (apply-text-editing port sheet text caret)
        ;; Distribute a LAMBDA-EVENT rather than call DISPATCH-REPAINT from the
        ;; SDL2 loop thread (see the note above).  The event reaches the command
        ;; loop through the frame's shared queue.
        ;;
        ;; WITH-SYNCHRONIZATION takes the sheet and the test as two arguments,
        ;; the shape the toolkit itself uses:
        ;;   (with-synchronization (frame-top-level-sheet frame) test body...)
        ;; Writing the pair as one list -- `(sheet nil)' -- binds SHEET to that
        ;; list and the test to the first BODY form, so the expansion evaluated
        ;; `(sheet nil)' as a function: every composition event signaled "The
        ;; function ...:SHEET is undefined", and the repaint that was meant to be
        ;; deferred ran on the loop thread instead.
        (climi::with-synchronization sheet nil
          (apply-text-editing port sheet text caret)))))

(defmethod text-editing-state ((port sdl2.port) sheet)
  (if (eq sheet (slot-value port 'text-input-sheet))
      (values (slot-value port 'text-editing-text)
              (slot-value port 'text-editing-caret))
      (values nil 0)))

(defmethod enable-mirror :after
    ((port sdl2.port) (sheet mirrored-sheet-mixin))
  (sdl2-start-text-input :synchronize t))

(defmethod port-modifier-state ((port sdl2.port))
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

(defun keyboard-event-character-from-key (key-code key-name mod-state)
  "The character a key event should carry, or NIL when SDL2 will report it
through :TEXTINPUT instead.

A printable key with a command modifier produces no :TEXTINPUT event, so its
key event is the only one the application sees; it must carry the logical
character (with shift applied, i.e #\> for Shift+Period) or a gesture on
(#\> :meta) cannot match and M+Shift+. looks like M-."
  (or (cdr (assoc key-name *key-name->character*))
      (and (not (key-produces-text-p key-code mod-state))
           (eikonal.clim.internals::find-keysym-character key-name mod-state))))

(defun queued-key-press-p (sheet key-name modifier-state)
  "TRUE when SHEET's queue already has a key-press for the same key/modifiers.

Used to drop SDL's auto-repeat key-down events while an earlier repeat for the
same key is still waiting to be consumed.  Without this, a slow frame thread
(or any long command) accumulates a burst of repeats; after the user releases
the key the queued moves keep running and the caret visibly coasts.  Key
releases are deliberately not counted: they never move anything."
  (let ((queue (ignore-errors (eikonal.clim:sheet-event-queue sheet))))
    (and queue
         (find-if (lambda (event)
                    (and (typep event 'key-press-event)
                         (eql (keyboard-event-key-name event) key-name)
                         (eql (eikonal.clim:event-modifier-state event) modifier-state)))
                  (ignore-errors (eikonal.clim:queue-head queue))))))

(defun process-keyboard-event (window-id keysym class &key repeat)
  (with-sdl2-window (mirror port) window-id
    (let ((sheet (sdl2-resource-clim-object mirror))
          (pointer (port-pointer port))
          (scancode (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :scancode))
          (key-code (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :sym))
          (modifier (plus-c:c-ref keysym eikonal.sdl2.ffi:sdl-keysym :mod)))
      (multiple-value-bind (x y)
          (climi::sheet-pointer-position sheet pointer)
        (multiple-value-bind (mod-state key-name)
            (sdl2.key-to-clim-key scancode key-code modifier)
          (unless (and repeat
                       (eq class 'key-press-event)
                       (queued-key-press-p sheet key-name mod-state))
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
                           ;; For printable keys with a command modifier no
                           ;; :TEXTINPUT event is produced, so the key event is
                           ;; the only one the application sees.  Supply the
                           ;; character the key would produce (including the
                           ;; shifts: #\> for M-S-Dot), otherwise a gesture on
                           ;; (#\> :meta) can never match and M+Shift+. looks
                           ;; like M-. (user 2026-10-26).
                           :key-character
                           (keyboard-event-character-from-key
                            key-code key-name mod-state))))))))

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
    (unless (key-produces-text-p key-code (sdl2.mod-to-clim-mod modifier))
      (process-keyboard-event window-id keysym 'key-press-event
                              :repeat (plusp repeat)))))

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
      ;; The composition ended (the candidate was accepted or the input method
      ;; was dismissed): drop the preedit so the application stops drawing it.
      ;; Only the composed text is reported, so the sheet is left to the port.
      (note-text-editing port nil "" 0)
      (multiple-value-bind (x y)
          (climi::sheet-pointer-position sheet (port-pointer port))
        ;; The committed text may consist of several characters, but the event
        ;; loop distributes only one event returned by a handler, so all of
        ;; them are distributed here (and nothing is returned).
        (dolist (event (translate-text-input sheet string modifier-state x y))
          (distribute-event port event))
        nil))))

;;; The composition (the text being composed by the input method) is reported
;;; with a :TEXTEDITING event: TEXT is the composition, START is the position of
;;; the input method's own cursor within it (in bytes), and LENGTH is the length
;;; of the selection.  SDL2 does not draw it, so the port remembers it and
;;; repaints the text cursor's sheet - the application draws it there (see
;;; TEXT-EDITING-STATE and NOTE-TEXT-EDITING).  An empty TEXT clears it, which
;;; is what SDL2 sends when the composition ends.
(define-sdl2-handler (ev :textediting) (window-id text start length)
  (with-sdl2-window (mirror port) window-id
    (declare (ignore mirror text length))
    (let ((string (cffi:foreign-string-to-lisp
                   (plus-c:c-ref ev eikonal.sdl2.ffi:sdl-event :edit :text plus-c:&))))
      (eikonal.clim:note-text-editing port nil string (max 0 (or start 0))))))

;;; Mentioned, but not documented(!)
(define-sdl2-handler (ev :keymapchanged) ()
  (log:debug "Keymap changed (???)"))
