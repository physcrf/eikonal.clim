;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.2b: a tag/chip input made of a chip strip and a text-field query.
;;;
;;; The model is TAG-INPUT.  A VRACK stacks the chip strip over a normal
;;; TEXT-FIELD-PANE.  Chips are removed with a pointer press on their close
;;; region; separator/Enter commits the query and Backspace on an empty query
;;; removes the last tag.  No eikonal chooser or document is involved.

(in-package #:eikonal.clim.internals)

(defparameter *tag-input-chip-height* 20)
(defparameter *tag-input-chip-padding* 6)
(defparameter *tag-input-chip-spacing* 4)
(defparameter *tag-input-chip-remove-width* 14)
(defparameter *tag-input-chip-band-padding* 3)
(defparameter *tag-input-chip-background* (make-rgb-color 0.92 0.93 0.95))
(defparameter *tag-input-chip-border* (make-rgb-color 0.78 0.80 0.84))
(defparameter *tag-input-chip-muted* (make-rgb-color 0.42 0.42 0.42))

(defclass tag-input-chips-pane (application-pane)
  ((owner :initarg :owner :initform nil
          :accessor tag-input-chips-pane-owner))
  (:default-initargs :background +white+ :foreground +black+)
  (:documentation
   "One or more rows of removable tag chips for a TAG-INPUT-PANE."))

(defclass tag-input-text-pane (text-field-pane)
  ((owner :initarg :owner :initform nil
          :accessor tag-input-text-pane-owner))
  (:default-initargs :nlines 1 :ncolumns 20
                     :allow-line-breaks nil
                     :activation-gestures *standard-activation-gestures*)
  (:documentation
   "The editable query part of a TAG-INPUT-PANE.  It intercepts separators,
Enter and empty-query Backspace."))

(defclass tag-input-pane (vrack-pane)
  ((tag-state :initarg :tag-state :initform nil
              :accessor tag-input-pane-state)
   (chips-pane :initform nil
               :accessor tag-input-pane-chips-pane)
   (text-pane :initform nil
              :accessor tag-input-pane-text-pane)
   (updating-p :initform nil :accessor tag-input-pane-updating-p))
  (:default-initargs :spacing 2)
  (:documentation
   "A vertical composite: removable chips above a single-line query field."))

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defun %tag-input-pane-set-text (pane text)
  (let ((updating (tag-input-pane-updating-p pane)))
    (setf (tag-input-pane-updating-p pane) t)
    (unwind-protect
        (let ((text-pane (tag-input-pane-text-pane pane)))
          (when text-pane
            (setf (gadget-value text-pane) (or text ""))))
      (setf (tag-input-pane-updating-p pane) updating))))

(defun %tag-input-pane-refresh (pane)
  (let ((chips (tag-input-pane-chips-pane pane)))
    (when chips
      (dispatch-repaint chips (sheet-region chips)))))

(defun %tag-input-pane-sync-text (pane)
  (let ((state (tag-input-pane-state pane)))
    (when state
      (%tag-input-pane-set-text pane (tag-input-query state)))))

(defun %tag-input-pane-chip-layout (pane)
  "Compute chip rectangles for the current tags in the chips PANE."
  (let* ((owner (tag-input-chips-pane-owner pane))
         (state (and owner (tag-input-pane-state owner)))
         (tags (and state (tag-input-values state)))
         (width (round (bounding-rectangle-width pane)))
         (height (round (bounding-rectangle-height pane)))
         (x *tag-input-chip-band-padding*)
         (y *tag-input-chip-band-padding*)
         (result nil))
    (dolist (tag tags)
      (multiple-value-bind (text-width)
          (text-size pane tag)
        (let ((chip-width (+ text-width
                             (* 2 *tag-input-chip-padding*)
                             *tag-input-chip-remove-width*)))
          (when (and (> x *tag-input-chip-band-padding*)
                     (> (+ x chip-width) (- width *tag-input-chip-band-padding*)))
            (setf x *tag-input-chip-band-padding*)
            (incf y (+ *tag-input-chip-height* *tag-input-chip-spacing*)))
          (when (<= (+ y *tag-input-chip-height*)
                    (- height *tag-input-chip-band-padding*))
            (push (list tag
                        x y (+ x chip-width) (+ y *tag-input-chip-height*)
                        (- (+ x chip-width)
                           *tag-input-chip-remove-width*)
                        y
                        (+ x chip-width)
                        (+ y *tag-input-chip-height*))
                  result)
            (incf x (+ chip-width *tag-input-chip-spacing*))))))
    (nreverse result)))

;;; ---------------------------------------------------------------------------
;;; Chips pane
;;; ---------------------------------------------------------------------------

(defmethod compose-space ((pane tag-input-chips-pane) &key width height)
  (declare (ignore width height))
  (let ((band (+ *tag-input-chip-height*
                 (* 2 *tag-input-chip-band-padding*))))
    (make-space-requirement
     :width 100 :min-width 40 :max-width +fill+
     :height band :min-height band :max-height band)))

(defmethod handle-repaint ((pane tag-input-chips-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (foreground (pane-foreground pane)))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (dolist (chip (%tag-input-pane-chip-layout pane))
      (destructuring-bind (tag x1 y1 x2 y2 cx1 cy1 cx2 cy2) chip
        (declare (ignore cx1 cy1 cx2 cy2))
        (draw-rectangle* pane x1 y1 x2 y2 :filled t
                         :ink *tag-input-chip-background*)
        (draw-rectangle* pane x1 y1 x2 y2 :filled nil
                         :ink *tag-input-chip-border*)
        (draw-text* pane tag
                    (+ x1 *tag-input-chip-padding*)
                    (round (+ y1 y2) 2)
                    :align-x :left :align-y :center
                    :ink foreground)
        (draw-text* pane "x"
                    (round (+ cx1 cx2) 2)
                    (round (+ cy1 cy2) 2)
                    :align-x :center :align-y :center
                    :ink *tag-input-chip-muted*)))))

(defmethod handle-event ((pane tag-input-chips-pane)
                         (event pointer-button-press-event))
  (let* ((owner (tag-input-chips-pane-owner pane))
         (state (and owner (tag-input-pane-state owner)))
         (x (pointer-event-x event))
         (y (pointer-event-y event)))
    (when state
      (dolist (chip (%tag-input-pane-chip-layout pane) nil)
        (destructuring-bind (tag x1 y1 x2 y2 cx1 cy1 cx2 cy2) chip
          (declare (ignore x1 y1 x2 y2))
          (when (and (<= cx1 x cx2) (<= cy1 y cy2))
            (tag-input-remove state tag)
            (%tag-input-pane-refresh owner)
            (return t)))))
    t))

;;; ---------------------------------------------------------------------------
;;; Query text field
;;; ---------------------------------------------------------------------------

(defmethod note-input-editor-command-executed :after
    ((pane tag-input-text-pane) type)
  (declare (ignore type))
  (let ((owner (tag-input-text-pane-owner pane)))
    (when (and owner (not (tag-input-pane-updating-p owner)))
      (let ((state (tag-input-pane-state owner)))
        (when state
          (tag-input-set-query state (gadget-value pane)))))))

(defun %tag-input-text-commit (owner)
  (let ((state (tag-input-pane-state owner))
        (text-pane (tag-input-pane-text-pane owner)))
    (when state
      (tag-input-set-query state (gadget-value text-pane))
      (tag-input-commit state)
      (%tag-input-pane-sync-text owner)
      (%tag-input-pane-refresh owner)
      t)))

(defmethod handle-event :around
    ((pane tag-input-text-pane) (event key-press-event))
  (let* ((owner (tag-input-text-pane-owner pane))
         (state (and owner (tag-input-pane-state owner)))
         (name (ignore-errors (keyboard-event-key-name event)))
         (character (ignore-errors (keyboard-event-character event))))
    (cond
      ((or (null owner) (null state) (tag-input-disabled-p state))
       (call-next-method))
      ((and character
            (member character (tag-input-separators state)))
       (%tag-input-text-commit owner))
      ((member name '(:return :enter))
       (if (plusp (length (gadget-value pane)))
           (%tag-input-text-commit owner)
           (call-next-method)))
      ((or (eq name :backspace) (eql character #\Backspace))
       (if (and (string= (gadget-value pane) "")
                (tag-input-values state))
           (progn
             (tag-input-remove state (car (last (tag-input-values state))))
             (%tag-input-pane-refresh owner)
             t)
           (call-next-method)))
      (t
       (call-next-method)))))

;;; ---------------------------------------------------------------------------
;;; Tag input pane
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((pane tag-input-pane)
                                       &key tag-state values query
                                         (separators (list #\,) separators-p)
                                         allow-duplicates-p validator
                                         disabled-p on-change ncolumns
                                       &allow-other-keys)
  (let* ((state
           (or tag-state
               (make-instance
                'tag-input
                :values values
                :query (or query "")
                :separators (if separators-p separators (list #\,))
                :allow-duplicates-p allow-duplicates-p
                :validator validator
                :disabled-p disabled-p
                :on-change on-change)))
         (existing-change (tag-input-on-change state))
         (chips (make-instance 'tag-input-chips-pane :owner pane))
         (text (make-instance 'tag-input-text-pane
                              :owner pane
                              :value (tag-input-query state)
                              :ncolumns (or ncolumns 20))))
    (setf (tag-input-pane-state pane) state
          (tag-input-pane-chips-pane pane) chips
          (tag-input-pane-text-pane pane) text
          (tag-input-on-change state)
          (lambda (values)
            (when existing-change
              (funcall existing-change values))
            (%tag-input-pane-refresh pane)
            (%tag-input-pane-sync-text pane)))
    (when (tag-input-disabled-p state)
      (setf (editable-p text) nil))
    (sheet-adopt-child pane chips)
    (sheet-adopt-child pane text)))

(defun tag-input-pane-refresh (pane)
  "Repaint chips and sync the text field after an external model update."
  (check-type pane tag-input-pane)
  (%tag-input-pane-refresh pane)
  (%tag-input-pane-sync-text pane)
  pane)
