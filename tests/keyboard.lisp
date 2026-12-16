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

;;; ---------------------------------------------------------------------------
;;; KN1 K1: one table + one formatter, invertible
;;; ---------------------------------------------------------------------------

(test keyboard.key-description.canonical-spelling
  ;; Character spellings.
  (is (string= "SPC" (eikonal.clim:single-key-description #\Space)))
  (is (string= "RET" (eikonal.clim:single-key-description #\Return)))
  (is (string= "TAB" (eikonal.clim:single-key-description #\Tab)))
  (is (string= "ESC" (eikonal.clim:single-key-description #\Escape)))
  (is (string= "BS" (eikonal.clim:single-key-description #\Backspace)))
  (is (string= "DEL" (eikonal.clim:single-key-description (code-char 127))))
  ;; Key-name symbols are <lower-case-name>; a symbol and a character with the
  ;; same physical key stay distinguishable so parse round-trips both.
  (is (string= "<left>" (eikonal.clim:single-key-description :left)))
  (is (string= "<prior>" (eikonal.clim:single-key-description :prior)))
  (is (string= "<page-up>" (eikonal.clim:single-key-description :page-up)))
  (is (string= "<backspace>" (eikonal.clim:single-key-description :backspace)))
  (is (string= "C-<tab>" (eikonal.clim:single-key-description '(:tab :control))))
  ;; Modifier order is C- M- S- s- H-.
  (is (string= "C-M-S-x" (eikonal.clim:single-key-description
                          '(#\x :control :meta :shift))))
  (is (string= "C-s-<left>" (eikonal.clim:single-key-description
                             '(:left :control :super))))
  (is (string= "C-x C-s" (eikonal.clim:key-description
                          '((#\x :control) (#\s :control))))))

(test keyboard.key-description.roundtrip
  (dolist (spec '((#\x :control)
                  (:left)
                  (:prior)
                  (:backspace)
                  (#\@ :control)
                  (#\Backspace :control :shift)
                  (#\Tab :shift)
                  (#\Space)
                  (:tab :control :shift)
                  (:|2| :control :shift)))
    (is (equal spec
               (eikonal.clim:parse-key-description
                (eikonal.clim:single-key-description spec)))
        "~s did not round-trip" spec))
  (dolist (sequence '(((#\x :control) (#\s :control))
                      ((:left) (:right))
                      ((#\Tab) (:tab :control))))
    (is (equal sequence
               (eikonal.clim:parse-key-description
                (eikonal.clim:key-description sequence)))
        "~s did not round-trip" sequence))
  (is (equal '(#\2 :control :shift)
             (eikonal.clim:parse-key-description "C-S-2"))))

(test keyboard.gesture-matching.single-pass
  (flet ((event (name character modifiers)
           (make-instance 'eikonal.clim:key-press-event
                          :sheet nil :x 0 :y 0
                          :key-name name
                          :modifier-state modifiers
                          :key-character character))
         ;; RF1.0.2: the function lives in EIKONAL.CLIM.INTERNALS; `EIKONAL.CLIM::`
         ;; interned a fresh symbol there and the test never ran (2178/1).
         (matches-p (event gestures)
           (eikonal.clim.internals::event-matches-gesture-p event gestures)))
    (let ((control eikonal.clim.internals::+control-key+)
          (shift eikonal.clim.internals::+shift-key+))
      ;; C-S-m only hits the explicit shift binding.
      (is (matches-p (event :|m| #\m (logior control shift))
                     (list (list :keyboard #\m (logior control shift)))))
      (is (not (matches-p (event :|m| #\m (logior control shift))
                          (list (list :keyboard #\m control)))))
      ;; Shift+Tab only hits (#\Tab :shift).
      (is (matches-p (event :tab #\Tab shift)
                     (list (list :keyboard #\Tab shift))))
      (is (not (matches-p (event :tab #\Tab shift)
                          (list (list :keyboard #\Tab 0)))))
      ;; Shift absorbed by the character: (#\@ :control) still matches.
      (is (matches-p (event :|2| #\@ (logior control shift))
                     (list (list :keyboard #\@ control))))
      ;; Backspace keeps Shift as a distinct gesture.
      (is (matches-p (event :backspace #\Backspace shift)
                     (list (list :keyboard #\Backspace shift))))
      (is (not (matches-p (event :backspace #\Backspace 0)
                          (list (list :keyboard #\Backspace shift)))))
      ;; RF1.0.2: the real SDL2 shape for C-S-m is `:key-name :m` with the
      ;; character already shifted to `#\M`; the explicit (#\M :control :shift)
      ;; binding must match (eikonal's C-M / display formula).
      (is (matches-p (event :|m| #\M (logior control shift))
                     (list (list :keyboard #\M (logior control shift)))))
      (is (not (matches-p (event :|m| #\M (logior control shift))
                          (list (list :keyboard #\m control)))))
      ;; Physical-key aliases are decoded through +KEY-DECODE-TABLE+: the
      ;; binding may name either the key name or the canonical character.
      (flet ((alias-matches-p (name character gestures)
               (matches-p (event name character 0) gestures)))
        (is (alias-matches-p :kp-enter #\Return
                             (list (list :keyboard :kp-enter 0))))
        (is (alias-matches-p :kp-enter #\Return
                             (list (list :keyboard #\Return 0))))
        (is (alias-matches-p :linefeed #\Newline
                             (list (list :keyboard :linefeed 0))))
        (is (alias-matches-p :linefeed #\Newline
                             (list (list :keyboard #\Newline 0))))
        (is (alias-matches-p :backtab nil
                             (list (list :keyboard :backtab 0))))
        (is (alias-matches-p :backtab nil
                             (list (list :keyboard #\Tab shift))))))))

(test keyboard.key-description.canonical-key
  (multiple-value-bind (key modifiers)
      (eikonal.clim:canonical-key :kp-enter :control)
    (is (eql key #\Return))
    (is (equal modifiers '(:control))))
  (multiple-value-bind (key modifiers)
      (eikonal.clim:canonical-key :backtab)
    (is (eql key #\Tab))
    (is (equal modifiers '(:shift))))
  (multiple-value-bind (key modifiers)
      (eikonal.clim:canonical-key #\x :meta)
    (is (eql key #\x))
    (is (equal modifiers '(:meta)))))

(test keyboard.key-description.event-normalization
  (flet ((event (name character modifiers)
           (make-instance 'eikonal.clim:key-press-event
                          :sheet nil :x 0 :y 0
                          :key-name name
                          :modifier-state modifiers
                          :key-character character)))
    (let ((control eikonal.clim.internals::+control-key+)
          (shift eikonal.clim.internals::+shift-key+)
          (meta eikonal.clim.internals::+meta-key+))
      ;; Ctrl+Shift+2 carries #\@: Shift is absorbed by the character.
      (is (string= "C-@" (eikonal.clim:single-key-description
                          (event :|2| #\@ (logior control shift)))))
      ;; Shift+Tab has no separate shifted character: S- must be written.
      (is (string= "S-TAB" (eikonal.clim:single-key-description
                            (event :tab #\Tab shift))))
      ;; No character (command modifier suppressed text input): use the name.
      (is (string= "C-S-<backspace>"
                   (eikonal.clim:single-key-description
                    (event :backspace nil (logior control shift)))))
      (is (string= "C-<kp-enter>"
                   (eikonal.clim:single-key-description
                    (event :kp-enter nil control))))
      ;; Meta+Shift+. carries #\>, so the shift is already in the character.
      (is (string= "M->" (eikonal.clim:single-key-description
                          (event :|.| #\> (logior meta shift))))))))

(test keyboard.repeat-coalescing
  (flet ((event (class &rest args)
           (apply #'make-instance class
                  :sheet nil :x 0 :y 0
                  :key-name :down :modifier-state 0
                  args))
         (queue ()
           (make-instance 'eikonal.clim.internals::simple-queue))
         (presses (queue)
           (remove-if-not (lambda (event)
                            (typep event 'eikonal.clim:key-press-event))
                          (eikonal.clim:queue-head queue))))
    (let ((queue (queue)))
      (eikonal.clim.internals::queue-append
       queue (event 'eikonal.clim:key-press-event :auto-repeat-p t))
      (eikonal.clim.internals::queue-append
       queue (event 'eikonal.clim:key-press-event :auto-repeat-p t))
      (let ((press (first (presses queue))))
        (is (= 1 (length (presses queue))))
        (is (= 2 (eikonal.clim:key-press-event-repeat-count press)))
        (is (eq t (eikonal.clim:key-press-event-auto-repeat-p press))))
      (eikonal.clim.internals::queue-append
       queue (event 'eikonal.clim:key-release-event))
      (is (null (presses queue))))
    (let ((queue (queue)))
      (eikonal.clim.internals::queue-append
       queue (event 'eikonal.clim:key-press-event :auto-repeat-p nil))
      (eikonal.clim.internals::queue-append
       queue (event 'eikonal.clim:key-press-event :auto-repeat-p t))
      (eikonal.clim.internals::queue-append
       queue (event 'eikonal.clim:key-release-event))
      (let ((press (first (presses queue))))
        (is (= 1 (length (presses queue))))
        (is (= 1 (eikonal.clim:key-press-event-repeat-count press)))
        (is (null (eikonal.clim:key-press-event-auto-repeat-p press)))))))
