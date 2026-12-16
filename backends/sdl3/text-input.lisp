;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2023-2026 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; This file contains the standard key mappings for SDL3. The backend reports
;;; keyboard events as a SCANCODE (the physical key, which does not depend on
;;; the layout), a KEYCODE (the key under the current layout) and a MODIFIER
;;; mask. The table below maps the keycodes of the standard keys to the
;;; standard CLIM II key names, so the names follow the layout (i.e the key
;;; labeled "z" on a QWERTZ keyboard is reported as :Z).
;;;
;;; Characters are *not* derived from the keycode: they depend on the layout,
;;; on the modifiers and on the input method, so they are reported by the
;;; :TEXTINPUT events instead (see KEYBOARD.LISP). This table is only about
;;; the key names, which are used to match the gestures.

(in-package #:eikonal.clim.sdl3)

(defparameter *keysym-from-code* (make-hash-table))
(defparameter *keysym-from-name* (make-hash-table))


(defstruct (keysym (:constructor make-keysym (keycode keyname)))
  keycode keyname)

(defmacro define-keysym (keyname keycode)
  `(let ((keysym (make-keysym ,keycode ,keyname)))
     (setf (gethash ,keyname *keysym-from-name*) keysym
           (gethash ,keycode *keysym-from-code*) keysym)))

(defun find-keysym (code-or-name)
  (etypecase code-or-name
    (integer (gethash code-or-name *keysym-from-code*))
    (symbol  (gethash code-or-name *keysym-from-name*))))

(defun sdl3.mod-to-clim-mod (state)
  (flet ((maybe-mod (mod &rest mask)
           (if (plusp (logand state (autowrap:mask-apply 'sdl3-keymod mask)))
               mod
               0)))
    (logior (maybe-mod +shift-key+ :shift)
            (maybe-mod +control-key+ :ctrl)
            (maybe-mod +meta-key+ :lalt)
            (maybe-mod +super-key+ :lgui)
            (maybe-mod +hyper-key+ :rgui))))

(defun sdl3.key-to-clim-key (scancode keycode modifier)
  "Return the modifier state and the CLIM key name of the key KEYCODE. Note
that no character is returned: the character depends on the layout and on the
input method, so it is reported by the text input events."
  (declare (ignore scancode))
  (let ((mod-state (sdl3.mod-to-clim-mod modifier)))
    (alx:if-let ((keysym (find-keysym keycode)))
      (values mod-state (keysym-keyname keysym))
      ;; The key is not in the table - report the name provided by SDL3. It
      ;; is not necessarily a standard CLIM name, but it is stable for the
      ;; window system and it may be used to match a gesture.
      (let ((key-name (sdl3.key-name keycode)))
        (log:debug "Non-portable key ~s" key-name)
        (values mod-state key-name)))))

(defun sdl3.key-name (keycode)
  "The name of the key KEYCODE as reported by SDL3, interned as a keyword. The
name is specific to the window system, so the whitespace is replaced with a
hyphen (i.e \"Keypad 0\" becomes :KEYPAD-0).

NOTE SDL_GetKeyName does not validate the keycode and it may return a bogus
pointer (or NULL) for a keycode that is not a valid SDL keycode."
  (handler-case
      (let ((name (eikonal.clim.sdl3.ffi.functions:sdl-get-key-name keycode)))
        (if (or (null name) (string= name ""))
            :unknown
            (alx:make-keyword (string-upcase (substitute #\- #\Space name)))))
    (error (condition)
      (log:debug "Can't resolve the name of the key ~s: ~a" keycode condition)
      :unknown)))

;;; Letters
;;;
;;; As it often happens, SDL3 keycodes have a direct correspondence with ASCII
;;; lower-case character codes.
(loop for lower-code from (char-code #\a) upto (char-code #\z)
      for upper-char = (code-char (- lower-code 32))
      for key-code = lower-code
      for key-name = (alx:make-keyword (string upper-char))
      do (let ((sldk-key (alx:format-symbol "EIKONAL.CLIM.SDL3.FFI" "+SDLK-~C+" upper-char)))
           ;; This is a sanity test, can be skipped.
           (assert (eql key-code (symbol-value sldk-key))))
         (define-keysym key-name key-code))

;;; Digits
;;;
;;; Similar story.
(loop for digit across "1234567890"
      for key-code = (char-code digit)
      for key-name = (alx:make-keyword (string digit))
      do (let ((sldk-key (alx:format-symbol "EIKONAL.CLIM.SDL3.FFI" "+SDLK-~C+" digit)))
           ;; This is a sanity test, can be skipped.
           (assert (eql key-code (symbol-value sldk-key))))
      do (define-keysym key-name key-code))

;;; Miscelanous
;;;
;;; The mechanism is the same as above, but constructing +SLDK-*+ names would
;;; be tedious, so we skip the sanity test.
(loop for character across "`-=[]\\;',./"
      for key-code = (char-code character)
      for key-name = (alx:make-keyword (string character))
      do (define-keysym key-name key-code))

;;; Editing keys
;;;
;;; The names are the standard CLIM II names. Note that they don't always
;;; match the name of the character which the key produces (i.e the DELETE key
;;; produces #\RUBOUT in most implementations). The characters themselves are
;;; reported by the text input events.
;;;
;;; NOTE linefeed does not exist in sdl3 keycodes.
(loop for (name code) in `((:backspace ,eikonal.clim.sdl3.ffi:+sdlk-backspace+)
                           (:tab       ,eikonal.clim.sdl3.ffi:+sdlk-tab+)
                           (:return    ,eikonal.clim.sdl3.ffi:+sdlk-return+)
                           (:space     ,eikonal.clim.sdl3.ffi:+sdlk-space+)
                           (:delete    ,eikonal.clim.sdl3.ffi:+sdlk-delete+)
                           (:escape    ,eikonal.clim.sdl3.ffi:+sdlk-escape+))
      do (define-keysym name code))

;;; Modifier keys
;;;
;;; CLIM II defines the standard names for modifier keys (SHIFT-LEFT,
;;; SHIFT-RIGHT, CONTROL-LEFT, CONTROL-RIGHT, META-LEFT, META-RIGHT,
;;; ALT-LEFT, ALT-RIGHT, SUPER-LEFT, SUPER-RIGHT, HYPER-LEFT and
;;; HYPER-RIGHT). Note that SDL3 does not distinguish the meta and the alt
;;; keys nor the super and the hyper keys, so mapping these keys is inherently
;;; lossy.
;;;
;;; SDL3 additionally defines meta and hyper keys:
;;;
;;;   (define-keysym :meta-left  eikonal.clim.sdl3.ffi:+sdlk-lmeta+)
;;;   (define-keysym :meta-right eikonal.clim.sdl3.ffi:+sdlk-rmeta+)
;;;   (define-keysym :hyper-left eikonal.clim.sdl3.ffi:+sdlk-lhyper+)
;;;   (define-keysym :hyper-right eikonal.clim.sdl3.ffi:+sdlk-rhyper+)
;;;
(loop for (name code) on `(:shift-left    ,eikonal.clim.sdl3.ffi:+sdlk-lshift+
                            :shift-right   ,eikonal.clim.sdl3.ffi:+sdlk-rshift+
                            :control-left  ,eikonal.clim.sdl3.ffi:+sdlk-lctrl+
                            :control-right ,eikonal.clim.sdl3.ffi:+sdlk-rctrl+
                            :alt-left      ,eikonal.clim.sdl3.ffi:+sdlk-lalt+
                            :alt-right     ,eikonal.clim.sdl3.ffi:+sdlk-ralt+
                            :super-left    ,eikonal.clim.sdl3.ffi:+sdlk-lgui+
                            :super-right   ,eikonal.clim.sdl3.ffi:+sdlk-rgui+)
      by #'cddr
      do (define-keysym name code))

;;; Lock keys
(loop for (name code) on `(:scroll-lock ,eikonal.clim.sdl3.ffi:+sdlk-scrolllock+
                           ;; SDLK_NUMLOCKCLEAR is the num lock key,
                           ;; SDLK_CLEAR is the keypad clear key.
                           :num-lock    ,eikonal.clim.sdl3.ffi:+sdlk-numlockclear+
                           :mode-switch ,eikonal.clim.sdl3.ffi:+sdlk-mode+
                           :caps-lock   ,eikonal.clim.sdl3.ffi:+sdlk-capslock+)
      by #'cddr
      do (define-keysym name code))

;;; Navigation keys
(loop for (name code) on `(:up        ,eikonal.clim.sdl3.ffi:+sdlk-up+
                           :down      ,eikonal.clim.sdl3.ffi:+sdlk-down+
                           :left      ,eikonal.clim.sdl3.ffi:+sdlk-left+
                           :right     ,eikonal.clim.sdl3.ffi:+sdlk-right+
                           :menu      ,eikonal.clim.sdl3.ffi:+sdlk-menu+
                           :page-up   ,eikonal.clim.sdl3.ffi:+sdlk-pageup+
                           :page-down ,eikonal.clim.sdl3.ffi:+sdlk-pagedown+
                           :home      ,eikonal.clim.sdl3.ffi:+sdlk-home+
                           :end       ,eikonal.clim.sdl3.ffi:+sdlk-end+
                           :insert    ,eikonal.clim.sdl3.ffi:+sdlk-insert+
                           ;; NOTE SDLK_DELETE is listed in the editing keys
                           ;; (where it is bound to the character).
                           :print-screen ,eikonal.clim.sdl3.ffi:+sdlk-printscreen+)
      by #'cddr
      do (define-keysym name code))

;;; Function keys
(loop for i from 1 to 24
      for name = (alx:make-keyword (format nil "F~d" i))
      for sdlk-key = (alx:format-symbol "EIKONAL.CLIM.SDL3.FFI" "+SDLK-F~d+" i)
      do (define-keysym name (symbol-value sdlk-key)))
