;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.2b: an embeddable text-field + candidate-dropdown pane.
;;;
;;; The pane subclasses TEXT-FIELD-PANE so ordinary typing, selection, yank and
;;; cursor movement remain the standard CLIM text-field behaviour.  It owns a
;;; SEARCHABLE-INPUT model and shows candidates through the non-blocking
;;; OVERLAY-SHELL introduced by CL2.1.  Focus stays on the text field; the
;;; candidate list is a separate pointer target.  No eikonal chooser is used.
;;;
;;; Keyboard/status contract:
;;;   typing opens and filters; Up/Down navigate; Enter accepts the selected
;;;   candidate (or the typed custom value); Escape closes and restores the
;;;   committed label; focus loss closes and restores.  A disabled model makes
;;;   the field non-editable.  Loading/empty/error/disabled states are drawn by
;;;   the candidate pane; labels/status beyond that belong to the embedding app.

(in-package #:eikonal.clim.internals)

(defparameter *searchable-input-row-height* 20)
(defparameter *searchable-input-padding* 3)
(defparameter *searchable-input-highlight-ink*
  (make-rgb-color 0.88 0.90 0.94))
(defparameter *searchable-input-muted-ink*
  (make-rgb-color 0.42 0.42 0.42))

(defclass searchable-input-candidates-pane (application-pane)
  ((owner :initarg :owner :initform nil
          :accessor searchable-input-candidates-pane-owner))
  (:default-initargs :background +white+ :foreground +black+)
  (:documentation
   "The dropdown body for a SEARCHABLE-INPUT-PANE.  It draws candidates and
accepts a pointer press; keyboard handling belongs to the text field."))

(defclass searchable-input-pane (text-field-pane)
  ((search-state :initarg :search-state :initform nil
                 :accessor searchable-input-pane-search-state)
   (source :initarg :source :initform nil
           :accessor searchable-input-pane-source)
   (row-height :initarg :row-height :initform *searchable-input-row-height*
               :accessor searchable-input-pane-row-height)
   (max-rows :initarg :max-rows :initform 8
             :accessor searchable-input-pane-max-rows)
   (min-dropdown-width :initarg :min-dropdown-width :initform 240
                       :accessor searchable-input-pane-min-dropdown-width)
   (shell :initform nil :accessor searchable-input-pane-shell)
   (candidates-pane :initform nil
                    :accessor searchable-input-pane-candidates-pane)
   (updating-p :initform nil :accessor searchable-input-pane-updating-p))
  (:documentation
   "A text field that edits a SEARCHABLE-INPUT query and opens a candidate
dropdown below itself.  The dropdown is non-blocking and focus stays on the
field, so typing and cursor editing keep working while it is open."))

;;; ---------------------------------------------------------------------------
;;; Small helpers
;;; ---------------------------------------------------------------------------

(defun %searchable-input-pane-state (pane)
  (searchable-input-pane-search-state pane))

(defun %searchable-input-pane-set-text (pane text)
  "Set the text field without re-entering the query-sync callback."
  (let ((updating (searchable-input-pane-updating-p pane)))
    (setf (searchable-input-pane-updating-p pane) t)
    (unwind-protect
        (setf (gadget-value pane) (or text ""))
      (setf (searchable-input-pane-updating-p pane) updating))))

(defun %searchable-input-pane-host (pane)
  "Find the nearest multiple-child ancestor that can host the overlay."
  (loop for parent = (sheet-parent pane) then (sheet-parent parent)
        while parent
        when (typep parent 'sheet-multiple-child-mixin)
          do (return parent)))

(defun %searchable-input-visible-start (pane)
  "First candidate visible in a bounded dropdown."
  (let* ((state (%searchable-input-pane-state pane))
         (candidates (searchable-input-candidates state))
         (count (length candidates))
         (max-rows (searchable-input-pane-max-rows pane))
         (selected (or (searchable-input-selected-index state) 0)))
    (if (<= count max-rows)
        0
        (max 0 (min (- count max-rows)
                    (- selected (floor max-rows 2)))))))

(defun %searchable-input-pane-dropdown-size (pane state)
  (let* ((pane-width (or (ignore-errors
                           (round (bounding-rectangle-width pane)))
                         0))
         (width (max (searchable-input-pane-min-dropdown-width pane)
                     pane-width))
         (status (searchable-input-status state))
         (count (if (eq status :ready)
                    (length (searchable-input-candidates state))
                    1))
         (rows (max 1 (min (searchable-input-pane-max-rows pane) count)))
         (height (+ (* rows (searchable-input-pane-row-height pane))
                    (* 2 *searchable-input-padding*))))
    (values width height)))

(defun %searchable-input-pane-hide (pane)
  (let ((shell (searchable-input-pane-shell pane)))
    (when shell
      (when (overlay-shell-active-p shell)
        (hide-overlay-shell shell))
      (setf (searchable-input-pane-shell pane) nil
            (searchable-input-pane-candidates-pane pane) nil))))

(defun %searchable-input-pane-ensure-shell (pane)
  (or (searchable-input-pane-shell pane)
      (let* ((content
               (make-instance
                'searchable-input-candidates-pane
                :owner pane
                :background (or (pane-background pane) +white+)
                :foreground (or (pane-foreground pane) +black+)
                :text-style (pane-text-style pane)))
             (shell
               (make-instance
                'overlay-shell
                :contents (list content)
                :anchor pane
                :preferred-direction :below
                :align :start
                :gap 2
                :margin 4
                :close-on-outside-click-p nil
                :blocking-p nil
                :focus-p nil)))
        (setf (searchable-input-pane-shell pane) shell
              (searchable-input-pane-candidates-pane pane) content)
        shell)))

(defun %searchable-input-pane-refresh (pane)
  (let* ((state (%searchable-input-pane-state pane))
         (host (%searchable-input-pane-host pane)))
    (cond
      ((and state
            (searchable-input-open-p state)
            (sheet-grafted-p pane)
            host)
       (let* ((shell (%searchable-input-pane-ensure-shell pane))
              (content (searchable-input-pane-candidates-pane pane)))
         (multiple-value-bind (width height)
             (%searchable-input-pane-dropdown-size pane state)
           (setf (overlay-shell-width shell) width
                 (overlay-shell-height shell) height))
         (when (and (overlay-shell-active-p shell)
                    (not (eq (sheet-parent shell) host)))
           (hide-overlay-shell shell))
         (if (overlay-shell-active-p shell)
             (reposition-overlay-shell shell)
             (show-overlay-shell shell host))
         (when content
           (dispatch-repaint content (sheet-region content)))))
      (t
       (%searchable-input-pane-hide pane)))))

(defun %searchable-input-pane-accept (pane)
  (let ((state (%searchable-input-pane-state pane)))
    (searchable-input-accept state)
    (unless (searchable-input-open-p state)
      (%searchable-input-pane-set-text pane (searchable-input-value-label state))
      (%searchable-input-pane-refresh pane)
      (when (sheet-grafted-p pane)
        (activate-sheet-input-focus pane)))
    (searchable-input-value state)))

(defun %searchable-input-pane-cancel (pane &key (focus t))
  (let ((state (%searchable-input-pane-state pane)))
    (searchable-input-close state :restore t)
    (%searchable-input-pane-set-text pane (searchable-input-query state))
    (%searchable-input-pane-refresh pane)
    (when (and focus (sheet-grafted-p pane))
      (activate-sheet-input-focus pane))))

(defun %searchable-input-pane-sync-query (pane &key open)
  (unless (searchable-input-pane-updating-p pane)
    (let ((state (%searchable-input-pane-state pane)))
      (searchable-input-set-query state (gadget-value pane) :open open)
      (%searchable-input-pane-refresh pane))))

;;; ---------------------------------------------------------------------------
;;; Candidate pane
;;; ---------------------------------------------------------------------------

(defmethod handle-repaint ((pane searchable-input-candidates-pane) region)
  (declare (ignore region))
  (let* ((owner (searchable-input-candidates-pane-owner pane))
         (state (and owner (%searchable-input-pane-state owner)))
         (width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (row-height (if owner
                         (searchable-input-pane-row-height owner)
                         *searchable-input-row-height*)))
    (when state
      (draw-rectangle* pane 0 0 width height :filled t
                       :ink (pane-background pane))
      (let ((status (searchable-input-status state))
            (foreground (pane-foreground pane)))
        (case status
          (:ready
           (let* ((candidates (searchable-input-candidates state))
                  (start (%searchable-input-visible-start owner))
                  (selected (searchable-input-selected-index state))
                  (visible (min (searchable-input-pane-max-rows owner)
                                (max 0 (- (length candidates) start)))))
             (loop for offset below visible
                   for index = (+ start offset)
                   for candidate = (nth index candidates)
                   for y = (+ *searchable-input-padding*
                              (* offset row-height))
                   when (eql index selected)
                     do (draw-rectangle* pane 0 y width (+ y row-height)
                                         :filled t
                                         :ink *searchable-input-highlight-ink*)
                   do (draw-text*
                       pane (candidate-label candidate)
                       *searchable-input-padding*
                       (+ y 2)
                       :align-x :left
                       :align-y :top
                       :ink (if (candidate-disabled-p candidate)
                                *searchable-input-muted-ink*
                                foreground)))))
          (:error
           (let ((message
                   (or (and (searchable-input-error state)
                            (princ-to-string
                             (searchable-input-error state)))
                       (and (searchable-input-search-error state)
                            (princ-to-string
                             (searchable-input-search-error state)))
                       "Error")))
             (draw-text* pane message *searchable-input-padding*
                         *searchable-input-padding*
                         :align-x :left :align-y :top
                         :ink *searchable-input-muted-ink*)))
          (:loading
           (draw-text* pane "Searching..."
                       *searchable-input-padding*
                       *searchable-input-padding*
                       :align-x :left :align-y :top
                       :ink *searchable-input-muted-ink*))
          (:empty
           (draw-text* pane "No matches"
                       *searchable-input-padding*
                       *searchable-input-padding*
                       :align-x :left :align-y :top
                       :ink *searchable-input-muted-ink*))
          (:disabled
           (draw-text* pane "Disabled"
                       *searchable-input-padding*
                       *searchable-input-padding*
                       :align-x :left :align-y :top
                       :ink *searchable-input-muted-ink*))
          (otherwise nil))))))

(defmethod handle-event ((pane searchable-input-candidates-pane)
                         (event pointer-button-press-event))
  (let* ((owner (searchable-input-candidates-pane-owner pane))
         (state (and owner (%searchable-input-pane-state owner)))
         (y (pointer-event-y event))
         (padding *searchable-input-padding*)
         (row-height (if owner
                         (searchable-input-pane-row-height owner)
                         *searchable-input-row-height*)))
    (when (and state (>= y padding))
      (let* ((start (%searchable-input-visible-start owner))
             (row (+ start (floor (- y padding) row-height)))
             (candidate (nth row (searchable-input-candidates state))))
        (when (and candidate
                   (not (candidate-disabled-p candidate)))
          (searchable-input-select-candidate state candidate)
          (%searchable-input-pane-accept owner))))
  t))

;;; ---------------------------------------------------------------------------
;;; Searchable pane
;;; ---------------------------------------------------------------------------

(defmethod initialize-instance :after ((pane searchable-input-pane)
                                       &key search-state source value value-label
                                       &allow-other-keys)
  (let* ((state
           (or search-state
               (make-instance
                'searchable-input
                :source (or source (make-instance 'candidate-source))
                :value value
                :value-label (or value-label
                                 (if value (candidate-label value) "")))))
         (existing-update (searchable-input-on-update state)))
    (setf (searchable-input-pane-search-state pane) state
          (searchable-input-pane-source pane) source
          (searchable-input-on-update state)
          (lambda (state)
            (when existing-update
              (funcall existing-update state))
            (%searchable-input-pane-refresh pane)))
    (let ((label (searchable-input-value-label state)))
      (cond
        ((plusp (length label))
         (%searchable-input-pane-set-text pane label))
        ((plusp (length (gadget-value pane)))
         (searchable-input-set-value state (gadget-value pane)))))
    (when (searchable-input-disabled-p state)
      (setf (editable-p pane) nil))))

(defmethod note-input-editor-command-executed :after
    ((pane searchable-input-pane) type)
  (declare (ignore type))
  (unless (searchable-input-pane-updating-p pane)
    (%searchable-input-pane-sync-query pane :open t)))

(defmethod handle-event :around
    ((pane searchable-input-pane) (event key-press-event))
  (let* ((state (%searchable-input-pane-state pane))
         (name (ignore-errors (keyboard-event-key-name event))))
    (cond
      ((member name '(:up :down))
       (unless (searchable-input-disabled-p state)
         (let ((was-open (searchable-input-open-p state)))
           (unless was-open
             (%searchable-input-pane-sync-query pane :open t))
           (when was-open
             (if (eq name :down)
                 (searchable-input-select-next state)
                 (searchable-input-select-previous state)))
           (%searchable-input-pane-refresh pane)))
       t)
      ((member name '(:return :enter))
       (if (searchable-input-open-p state)
           (progn
             (%searchable-input-pane-accept pane)
             t)
           (call-next-method)))
      ((eq name :escape)
       (if (searchable-input-open-p state)
           (progn
             (%searchable-input-pane-cancel pane)
             t)
           (call-next-method)))
      (t
       (call-next-method)))))

(defmethod handle-event :after
    ((pane searchable-input-pane) (event pointer-button-press-event))
  (declare (ignore event))
  (when (sheet-grafted-p pane)
    (activate-sheet-input-focus pane))
  (unless (searchable-input-pane-updating-p pane)
    (%searchable-input-pane-sync-query pane :open t)))

(defmethod note-input-focus-changed :after ((pane searchable-input-pane) state)
  (unless state
    (let ((search-state (%searchable-input-pane-state pane)))
      (when (and search-state (searchable-input-open-p search-state))
        (%searchable-input-pane-cancel pane :focus nil)))))

(defmethod note-sheet-grafted :after ((pane searchable-input-pane))
  (when (searchable-input-pane-shell pane)
    (%searchable-input-pane-refresh pane)))

(defmethod (setf sheet-region) :after (region (pane searchable-input-pane))
  (declare (ignore region))
  (when (searchable-input-pane-shell pane)
    (%searchable-input-pane-refresh pane)))

;;; ---------------------------------------------------------------------------
;;; Public pane controls
;;; ---------------------------------------------------------------------------

(defun searchable-input-pane-open (pane &key query)
  "Open PANE's candidate dropdown, optionally replacing the editable query."
  (check-type pane searchable-input-pane)
  (when query
    (%searchable-input-pane-set-text pane (string query)))
  (%searchable-input-pane-sync-query pane :open t)
  (when (sheet-grafted-p pane)
    (activate-sheet-input-focus pane))
  pane)

(defun searchable-input-pane-close (pane &key (restore t))
  "Close PANE's dropdown; by default restore the committed value label."
  (check-type pane searchable-input-pane)
  (let ((state (%searchable-input-pane-state pane)))
    (searchable-input-close state :restore restore)
    (when restore
      (%searchable-input-pane-set-text pane (searchable-input-query state)))
    (%searchable-input-pane-refresh pane))
  pane)

(defun searchable-input-pane-refresh (pane)
  "Recompute the dropdown after an external/async state update."
  (check-type pane searchable-input-pane)
  (%searchable-input-pane-refresh pane)
  pane)
