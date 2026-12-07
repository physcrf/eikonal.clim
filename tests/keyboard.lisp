(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.keyboard
  :in :eikonal.clim)

;;; Every standard key name must resolve to a keysym, and the printable ones
;;; must know both of their characters: the backends supply the character of a
;;; key event themselves when SDL2 reports no text input (a command modifier is
;;; held), and a keysym without a character makes that event characterless.
;;;
;;; The digits were missing from the standard table although the file documents
;;; them (`: |2| #\@', `: |6| #\^'): Ctrl+Shift+2 then arrived as "key :2, no
;;; character", so a gesture on (#\@ :control) could never match and the
;;; unbound-gesture message named a key the user did not press (2026-12-07).

(defmacro with-keysym ((var name) &body body)
  "Bind VAR to the keysym of the standard key NAME; signal if it is unknown."
  `(let ((,var (eikonal.clim.internals::find-keysym ,name)))
     (is (not (null ,var)) "the key ~s has no keysym" ,name)
     (when ,var ,@body)))

(test keyboard.standard-keys.digits-have-characters
  (loop for name in '(:|0| :|1| :|2| :|3| :|4| :|5| :|6| :|7| :|8| :|9|)
        for character across "0123456789"
        for shifted across ")!@#$%^&*("
        do (with-keysym (keysym name)
             (is (eql character
                     (eikonal.clim.internals::keysym-character keysym)))
             (is (eql shifted
                     (eikonal.clim.internals::keysym-shift-character keysym))))))

(test keyboard.find-keysym-character.digits
  (flet ((character-of (name mods)
           (eikonal.clim.internals::find-keysym-character name mods)))
    (is (eql #\2 (character-of :|2| 0)))
    (is (eql #\@ (character-of :|2| eikonal.clim.internals::+shift-key+)))
    ;; The case that matters: holding a command modifier suppresses SDL2's text
    ;; input event, so this is the only character the event will ever carry.
    (is (eql #\@ (character-of
                 :|2|
                 (logior eikonal.clim.internals::+control-key+
                         eikonal.clim.internals::+shift-key+))))
    (is (eql #\^ (character-of :|6| eikonal.clim.internals::+shift-key+)))
    (is (eql #\) (character-of :|0| eikonal.clim.internals::+shift-key+)))))

(test keyboard.find-keysym-character.letters-and-misc
  ;; The characters of the already-defined keysyms must not have been disturbed.
  (is (eql #\a (eikonal.clim.internals::find-keysym-character :a 0)))
  (is (eql #\A
           (eikonal.clim.internals::find-keysym-character
            :a eikonal.clim.internals::+shift-key+)))
  (is (eql #\> (eikonal.clim.internals::find-keysym-character
                :|.| eikonal.clim.internals::+shift-key+))))
