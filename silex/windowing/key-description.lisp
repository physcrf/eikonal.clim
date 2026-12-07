;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; KN1 K1: one canonical spelling for a key, in both directions.
;;;
;;; Five places used to decide what one key "looks like" (the matching layer,
;;; the unbound message, the help page, the M-x short name and the backend
;;; character synthesis).  They could disagree: `C-S-2` was reported as `C-2`,
;;; `C-M-S-x` as `M-C-S-x`, backspace as `C-S-BACKSPACE` / `BS` / `DEL`.
;;;
;;; This file is the table and the three functions:
;;;
;;;   (single-key-description EVENT-OR-SPEC)  => "C-@" "S-TAB" "C-<kp-enter>"
;;;   (key-description SEQUENCE)              => "C-x C-s"
;;;   (parse-key-description "C-S-2")         => (#\2 :control :shift)
;;;
;;; Rules:
;;;   * a gesture spec is (KEY &rest MODIFIERS) where KEY is a character or a
;;;     key-name symbol; a keyboard event is normalized first;
;;;   * modifier order is C- M- S- s- H- (the same order everywhere);
;;;   * Shift already absorbed by the character is not repeated: a `C-S-2`
;;;     event carries #\@, so it prints `C-@`; `Shift+Tab` carries #\Tab and
;;;     the keysym has no separate shifted character, so it prints `S-TAB`;
;;;   * characters use their Emacs spelling ("SPC" "RET" "TAB" "ESC" "BS"
;;;     "DEL"), key-name symbols use <lower-case-name> ("<left>", "<prior>");
;;;     the two spellings are deliberately distinct so parse round-trips a
;;;     character spec and a symbol spec separately;
;;;   * parsing understands modifier prefixes, the character spellings, and
;;;     <key-name> tokens.

(in-package #:eikonal.clim.internals)

;;; ---------------------------------------------------------------------------
;;; Modifier table
;;; ---------------------------------------------------------------------------

(defparameter +key-description-modifier-order+
  (list (cons :control +control-key+)
        (cons :meta +meta-key+)
        (cons :shift +shift-key+)
        (cons :super +super-key+)
        (cons :hyper +hyper-key+))
  "Canonical modifier order and their modifier-state bits.")

(defparameter +key-decode-table+
  '((:kp-enter #\Return)
    (:backtab #\Tab :shift)
    (:iso-left-tab #\Tab :shift)
    (:linefeed #\Newline))
  "Physical key names that have a canonical character form.

Kept separate from the description tables: Emacs still prints a keypad
Enter as `<kp-enter>`, so the description path must not decode it; the
matching path (K3) uses this table to compare a key event with the
gesture a binding names.")

(defun canonical-key (key &rest modifiers)
  "Return (VALUES KEY MODIFIERS) with physical-key aliases decoded.

`:kp-enter` becomes #\Return; `:backtab` becomes #\Tab plus :shift.
Unknown keys are returned unchanged, so this is safe on every gesture."
  (let ((entry (assoc key +key-decode-table+ :test #'eq)))
    (if entry
        (values (second entry)
                (union modifiers (cddr entry) :test #'eq))
        (values key modifiers))))

(defparameter +key-description-modifier-prefixes+
  '((:control . "C-") (:meta . "M-") (:shift . "S-")
    (:super . "s-") (:hyper . "H-"))
  "Modifier prefixes as printed; `s-' (super) is case-sensitive on purpose.")

(defun key-modifier-keywords (modifier-state)
  "MODIFIER-STATE bitset -> modifier keywords in canonical order."
  (loop for (keyword . bit) in +key-description-modifier-order+
        when (and modifier-state (logtest modifier-state bit))
          collect keyword))

;;; ---------------------------------------------------------------------------
;;; Characters, key names, Shift absorption
;;; ---------------------------------------------------------------------------

(defun %shifted-character-p (character)
  "Is CHARACTER the shifted form of some standard key?  (#\\@ from :|2|.)"
  (block found
    (maphash (lambda (name keysym)
               (declare (ignore name))
               (let ((base (keysym-character keysym))
                     (shifted (keysym-shift-character keysym)))
                 (when (and (characterp base)
                            (characterp shifted)
                            (not (eql base shifted))
                            (eql shifted character))
                   (return-from found t))))
             *keysym-from-name*)
    nil))

(defun %event-shift-absorbed-p (character key-name)
  "Does CHARACTER already carry the Shift modifier?"
  (or (and (characterp character)
           (alpha-char-p character)
           (upper-case-p character))
      (and (characterp character)
           key-name
           (let ((base (find-keysym-character key-name 0))
                 (shifted (find-keysym-character key-name +shift-key+)))
             (and (characterp base)
                  (characterp shifted)
                  (not (eql character base))
                  (eql character shifted))))
      (and (characterp character)
           (%shifted-character-p character))))

(defun %event-key-and-modifiers (event)
  "Normalize a keyboard event to (VALUES KEY MODIFIERS).

KEY is the character when the event carries a usable one (the character is
what the backend/user sees), otherwise the key-name symbol.  The Shift bit is
dropped when the character already absorbed it."
  (let* ((key-name (keyboard-event-key-name event))
         (character (keyboard-event-character event))
         (modifiers (key-modifier-keywords (event-modifier-state event)))
         (usable-character
           (and (characterp character)
                (or (graphic-char-p character)
                    (member character
                            (list #\Space #\Return #\Newline #\Tab #\Escape
                                  #\Backspace #\Rubout (code-char 127))
                            :test #'eql)))))
    (when (and usable-character
               (member :shift modifiers)
               (%event-shift-absorbed-p character key-name))
      (setf modifiers (remove :shift modifiers)))
    (values (if usable-character character key-name) modifiers)))

(defun %character-token (character)
  "CHARACTER as the canonical one-gesture text."
  (cond ((eql character #\Space) "SPC")
        ((eql character #\Return) "RET")
        ((eql character #\Newline) "LFD")
        ((eql character #\Tab) "TAB")
        ((eql character #\Escape) "ESC")
        ((eql character #\Backspace) "BS")
        ((eql character (code-char 127)) "DEL")
        ((graphic-char-p character) (string character))
        (t (or (char-name character) (string character)))))

(defun %key-token (key)
  "KEY (character or key-name symbol) as the canonical one-key text.

Key-name symbols always use <lower-case-name> so a symbol spec and a
character spec with the same physical key still round-trip separately.
`<backspace>` therefore stays a key name; `#\\Backspace` prints `BS`."
  (typecase key
    (character (%character-token key))
    (symbol (format nil "<~(~a~)>" key))
    (t (princ-to-string key))))

(defun %single-key-string (key modifiers)
  "Print one normalized key with MODIFIERS in canonical order."
  (with-output-to-string (stream)
    (loop for (keyword . bit) in +key-description-modifier-order+
          when (member keyword modifiers :test #'eq)
            do (princ (cdr (assoc keyword +key-description-modifier-prefixes+
                                  :test #'eq))
                      stream))
    (princ (%key-token key) stream)))

(defun single-key-description (event-or-spec)
  "Canonical text for one key: an event, a gesture spec, a character or a
key-name symbol."
  (cond
    ((typep event-or-spec 'keyboard-event)
     (multiple-value-bind (key modifiers) (%event-key-and-modifiers event-or-spec)
       (%single-key-string key modifiers)))
    ((consp event-or-spec)
     (%single-key-string (first event-or-spec)
                         (remove-if-not #'keywordp (rest event-or-spec))))
    (t
     (%single-key-string event-or-spec '()))))

(defun %gesture-spec-p (object)
  "Is OBJECT one gesture spec: (KEY &rest MODIFIERS) with keyword modifiers?"
  (and (consp object)
       (or (characterp (first object)) (symbolp (first object)))
       (every #'keywordp (rest object))))

(defun %gesture-sequence-p (sequence)
  "Is SEQUENCE a sequence of gestures rather than one gesture spec?"
  (and (consp sequence)
       (not (%gesture-spec-p sequence))
       (or (consp (first sequence))
           (typep (first sequence) 'keyboard-event)
           (characterp (first sequence))
           (symbolp (first sequence)))))

(defun key-description (sequence)
  "Canonical text for a gesture sequence: `C-x C-s`."
  (cond
    ((typep sequence 'keyboard-event)
     (single-key-description sequence))
    ((or (characterp sequence) (symbolp sequence))
     (single-key-description sequence))
    ((null sequence) "")
    ((%gesture-sequence-p sequence)
     (format nil "~{~a~^ ~}" (mapcar #'single-key-description sequence)))
    ((consp sequence)
     (single-key-description sequence))
    (t
     (princ-to-string sequence))))

;;; ---------------------------------------------------------------------------
;;; Parsing (the inverse direction)
;;; ---------------------------------------------------------------------------

(defparameter +key-description-character-tokens+
  (list (cons "SPC" #\Space) (cons "RET" #\Return) (cons "LFD" #\Newline)
        (cons "TAB" #\Tab) (cons "ESC" #\Escape) (cons "BS" #\Backspace)
        (cons "DEL" (code-char 127)))
  "Character spellings produced by `%CHARACTER-TOKEN'.")

(defun %split-space-tokens (string)
  (let ((tokens '())
        (start nil))
    (loop for index from 0 below (length string)
          for character = (char string index)
          do (if (member character '(#\Space #\Tab #\Newline #\Return)
                        :test #'eql)
                 (when start
                   (push (subseq string start index) tokens)
                   (setf start nil))
                 (unless start (setf start index)))
          finally (when start (push (subseq string start) tokens)))
    (nreverse tokens)))

(defun %parse-key-token (token)
  "Parse `C-S-2` / `<page-up>` / `RET` into (KEY &rest MODIFIERS)."
  (let ((modifiers '())
        (start 0)
        (length (length token)))
    (loop
      (let ((prefix
              (loop for (keyword . text) in +key-description-modifier-prefixes+
                    when (and (<= (+ start (length text)) length)
                              (string= text token
                                       :start2 start
                                       :end2 (+ start (length text))))
                      return (cons text keyword))))
        (if prefix
            (progn
              (pushnew (cdr prefix) modifiers)
              (incf start (length (car prefix))))
            (return))))
    (let* ((text (subseq token start))
           (character-token (assoc text +key-description-character-tokens+
                                   :test #'string=))
           (key (cond (character-token (cdr character-token))
                      ((and (> (length text) 2)
                            (char= (char text 0) #\<)
                            (char= (char text (1- (length text))) #\>))
                       (intern (string-upcase (subseq text 1 (1- (length text))))
                               :keyword))
                      ((= (length text) 1) (char text 0))
                      (t
                       (or (name-char text)
                           (intern (string-upcase text) :keyword))))))
      (cons key (nreverse modifiers)))))

(defun parse-key-description (description)
  "Parse `C-S-2` / `C-x C-s` back into gesture specs.

A one-gesture description answers one spec, `(#\\2 :control :shift)`; a
multi-gesture description answers a list of specs."
  (let ((tokens (%split-space-tokens description)))
   (case (length tokens)
     (0 nil)
     (1 (%parse-key-token (first tokens)))
     (t (mapcar #'%parse-key-token tokens)))))
