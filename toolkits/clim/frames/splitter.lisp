;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.4b: minimal splitter layout protocol (no responsive/dock layout).
;;;
;;; Keyboard/focus contract:
;;;   - Focus entry: press the divider or call ACTIVATE-SHEET-INPUT-FOCUS.
;;;   - Leave: normal caller focus traversal; Escape cancels an active drag.
;;;   - Left/Right (horizontal) or Up/Down (vertical) move the ratio; Home/End
;;;     clamp to the configured minimums; Enter is a no-op (layout is live).
;;;   - Label/status: SPLITTER-PANE-LABEL and SPLITTER-PANE-RATIO.
;;;   - Disabled: SPLITTER-PANE-DISABLED-P blocks drag and keyboard changes and
;;;     draws the divider muted.

(in-package #:eikonal.clim.internals)

(defclass splitter-pane (overlay-pane)
  ((orientation :initarg :orientation :initform :horizontal
                :accessor splitter-pane-orientation)
   (ratio :initarg :ratio :initform 0.5 :accessor splitter-pane-ratio)
   (divider-width :initarg :divider-width :initform 6
                  :accessor splitter-pane-divider-width)
   (min-first :initarg :min-first :initform 40
              :accessor splitter-pane-min-first)
   (min-second :initarg :min-second :initform 40
               :accessor splitter-pane-min-second)
   (first-pane :initarg :first :initform nil
               :reader splitter-pane-first)
   (second-pane :initarg :second :initform nil
                :reader splitter-pane-second)
   (label :initarg :label :initform nil :accessor splitter-pane-label)
   (disabled-p :initarg :disabled-p :initform nil
               :accessor splitter-pane-disabled-p)
   (dragging-p :initform nil :accessor splitter-pane-dragging-p)
   (drag-start-ratio :initform nil
                     :accessor splitter-pane-drag-start-ratio))
  (:default-initargs :background +white+ :foreground +black+)
  (:documentation
   "Two children split by a draggable divider with ratio-based allocation."))

(defun %splitter-pane-split-length (pane total)
  (let* ((divider (max 0 (splitter-pane-divider-width pane)))
         (available (max 0 (- total divider)))
         (min-first (min available (max 0 (splitter-pane-min-first pane))))
         (min-second (min available (max 0 (splitter-pane-min-second pane))))
         (ratio (max 0 (min 1 (splitter-pane-ratio pane))))
         (first (round (* available ratio))))
    (setf first (min available (max min-first first)))
    (when (> (+ first min-second) available)
      (setf first (max 0 (- available min-second))))
    (values (max 0 first) (max 0 (- available first)))))

(defun %splitter-pane-divider-rectangle (pane)
  (let* ((width (round (bounding-rectangle-width pane)))
         (height (round (bounding-rectangle-height pane)))
         (divider (max 0 (splitter-pane-divider-width pane))))
    (if (eq (splitter-pane-orientation pane) :horizontal)
        (multiple-value-bind (first-length)
            (%splitter-pane-split-length pane width)
          (values first-length 0 (+ first-length divider) height))
        (multiple-value-bind (first-length)
            (%splitter-pane-split-length pane height)
          (values 0 first-length width (+ first-length divider))))))

(defmethod compose-space ((pane splitter-pane) &key width height)
  (declare (ignore width height))
  (let ((first (splitter-pane-first pane))
        (second (splitter-pane-second pane))
        (divider (max 0 (splitter-pane-divider-width pane))))
    (flet ((child-space (child)
             (if child
                 (compose-space child)
                 (make-space-requirement :width 0 :height 0))))
      (cond
        ((and first second)
         (let ((fs (child-space first))
               (ss (child-space second)))
           (if (eq (splitter-pane-orientation pane) :horizontal)
               (let* ((min-width
                        (+ (max (space-requirement-min-width fs)
                                (splitter-pane-min-first pane))
                           divider
                           (max (space-requirement-min-width ss)
                                (splitter-pane-min-second pane))))
                      (min-height
                        (max (space-requirement-min-height fs)
                             (space-requirement-min-height ss)))
                      (width
                        (max min-width
                             (+ (space-requirement-width fs) divider
                                (space-requirement-width ss))))
                      (height
                        (max min-height
                             (max (space-requirement-height fs)
                                  (space-requirement-height ss)))))
                 (make-space-requirement
                  :width width :min-width min-width :max-width +fill+
                  :height height :min-height min-height :max-height +fill+))
               (let* ((min-height
                        (+ (max (space-requirement-min-height fs)
                                (splitter-pane-min-first pane))
                           divider
                           (max (space-requirement-min-height ss)
                                (splitter-pane-min-second pane))))
                      (min-width
                        (max (space-requirement-min-width fs)
                             (space-requirement-min-width ss)))
                      (height
                        (max min-height
                             (+ (space-requirement-height fs) divider
                                (space-requirement-height ss))))
                      (width
                        (max min-width
                             (max (space-requirement-width fs)
                                  (space-requirement-width ss)))))
                 (make-space-requirement
                  :width width :min-width min-width :max-width +fill+
                  :height height :min-height min-height :max-height +fill+)))))
        ((or first second)
         (child-space (or first second)))
        (t
         (make-space-requirement :width 0 :height 0))))))

(defmethod allocate-space ((pane splitter-pane) width height)
  (let ((first (splitter-pane-first pane))
        (second (splitter-pane-second pane))
        (divider (max 0 (splitter-pane-divider-width pane))))
    (cond
      ((and first second)
       (if (eq (splitter-pane-orientation pane) :horizontal)
           (multiple-value-bind (first-length second-length)
               (%splitter-pane-split-length pane width)
             (declare (ignore second-length))
             (move-and-resize-sheet first 0 0 first-length height)
             (move-and-resize-sheet second (+ first-length divider) 0
                                    (max 0 (- width first-length divider))
                                    height))
           (multiple-value-bind (first-length second-length)
               (%splitter-pane-split-length pane height)
             (declare (ignore second-length))
             (move-and-resize-sheet first 0 0 width first-length)
             (move-and-resize-sheet second 0 (+ first-length divider)
                                    width
                                    (max 0 (- height first-length divider))))))
      (first
       (move-and-resize-sheet first 0 0 width height))
      (second
       (move-and-resize-sheet second 0 0 width height)))))

(defun %splitter-pane-relayout (pane)
  (when (sheet-grafted-p pane)
    (allocate-space pane
                    (round (bounding-rectangle-width pane))
                    (round (bounding-rectangle-height pane)))
    (dispatch-repaint pane (sheet-region pane))))

(defun %splitter-pane-focused-p (pane)
  (let ((port (ignore-errors (port pane))))
    (and port (eq (port-keyboard-input-focus port) pane))))

(defmethod handle-repaint ((pane splitter-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (divider (max 0 (splitter-pane-divider-width pane))))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (when (and (splitter-pane-first pane) (splitter-pane-second pane)
               (plusp divider))
      (multiple-value-bind (x1 y1 x2 y2)
          (%splitter-pane-divider-rectangle pane)
        (let* ((disabled (splitter-pane-disabled-p pane))
               (focused (%splitter-pane-focused-p pane))
               (background (if disabled
                               (clim-theme-color
                                pane :surface-pressed
                                (make-gray-color 0.88))
                               (clim-theme-color
                                pane :surface-sunken
                                (make-gray-color 0.94))))
               (line (if disabled
                         (clim-theme-color
                          pane :disabled-text
                          (make-gray-color 0.62))
                         (if focused
                             (clim-theme-color
                              pane :focus-ring
                              (make-rgb-color 0.18 0.45 0.86))
                             (clim-theme-color
                              pane :border
                              (make-gray-color 0.78))))))
          (draw-rectangle* pane x1 y1 x2 y2 :filled t :ink background)
          (if (eq (splitter-pane-orientation pane) :horizontal)
              (let ((cx (round (+ x1 x2) 2))
                    (cy (round (+ y1 y2) 2)))
                (draw-line* pane cx (- cy 8) cx (+ cy 8) :ink line))
              (let ((cx (round (+ x1 x2) 2))
                    (cy (round (+ y1 y2) 2)))
                (draw-line* pane (- cx 8) cy (+ cx 8) cy :ink line))))))))

(defmethod handle-event ((pane splitter-pane)
                         (event pointer-button-press-event))
  (let* ((x (pointer-event-x event))
         (y (pointer-event-y event)))
    (multiple-value-bind (x1 y1 x2 y2)
        (%splitter-pane-divider-rectangle pane)
      (when (and (not (splitter-pane-disabled-p pane))
                 (<= x1 x x2) (<= y1 y y2))
        (setf (splitter-pane-dragging-p pane) t
              (splitter-pane-drag-start-ratio pane)
              (splitter-pane-ratio pane))
        (ignore-errors
          (port-grab-pointer (port pane)
                             (pointer-event-pointer event)
                             pane))
        (when (sheet-grafted-p pane)
          (activate-sheet-input-focus pane))
        (return-from handle-event t))))
  (call-next-method))

(defmethod handle-event ((pane splitter-pane)
                         (event pointer-motion-event))
  (when (and (splitter-pane-dragging-p pane)
             (not (splitter-pane-disabled-p pane)))
    (let* ((divider (max 0 (splitter-pane-divider-width pane)))
           (horizontal (eq (splitter-pane-orientation pane) :horizontal))
           (total (if horizontal
                      (round (bounding-rectangle-width pane))
                      (round (bounding-rectangle-height pane))))
           (available (max 1 (- total divider)))
           (position (if horizontal
                         (pointer-event-x event)
                         (pointer-event-y event)))
           (ratio (/ (- position (/ divider 2)) available)))
      (setf (splitter-pane-ratio pane) ratio)
      (%splitter-pane-relayout pane))
    (return-from handle-event t))
  (call-next-method))

(defmethod handle-event ((pane splitter-pane)
                         (event pointer-button-release-event))
  (when (splitter-pane-dragging-p pane)
    (setf (splitter-pane-dragging-p pane) nil)
    (ignore-errors
      (port-ungrab-pointer (port pane)
                           (pointer-event-pointer event)
                           pane))
    (return-from handle-event t))
  (call-next-method))

(defmethod handle-event ((pane splitter-pane) (event key-press-event))
  (when (splitter-pane-disabled-p pane)
    (return-from handle-event (call-next-method)))
  (let ((name (ignore-errors (keyboard-event-key-name event))))
    (cond
      ((eq name :escape)
       (if (splitter-pane-dragging-p pane)
           (progn
             (setf (splitter-pane-ratio pane)
                   (or (splitter-pane-drag-start-ratio pane)
                       (splitter-pane-ratio pane))
                   (splitter-pane-dragging-p pane) nil)
             (ignore-errors
               (port-ungrab-pointer (port pane)
                                    (port-pointer (port pane))
                                    pane))
             (%splitter-pane-relayout pane)
             t)
           (call-next-method)))
      ((member name '(:left :right :up :down :home :end))
       (let* ((horizontal (eq (splitter-pane-orientation pane) :horizontal))
              (divider (max 0 (splitter-pane-divider-width pane)))
              (total (if horizontal
                         (round (bounding-rectangle-width pane))
                         (round (bounding-rectangle-height pane))))
              (available (max 1 (- total divider)))
              (ratio (max 0 (min 1 (splitter-pane-ratio pane)))))
         (case name
           (:home (setf ratio (/ (min available
                                       (max 0 (splitter-pane-min-first pane)))
                                 available)))
           (:end (setf ratio (- 1 (/ (min available
                                          (max 0 (splitter-pane-min-second pane)))
                                    available))))
           (:left (when horizontal (decf ratio 0.05)))
           (:right (when horizontal (incf ratio 0.05)))
           (:up (unless horizontal (decf ratio 0.05)))
           (:down (unless horizontal (incf ratio 0.05))))
         (setf (splitter-pane-ratio pane) (max 0 (min 1 ratio)))
         (%splitter-pane-relayout pane)
         t))
      (t (call-next-method)))))

(defmethod initialize-instance :after ((pane splitter-pane)
                                       &key first second &allow-other-keys)
  (when first
    (sheet-adopt-child pane first))
  (when second
    (sheet-adopt-child pane second)))

;;; Runtime changes.

(defmethod (setf splitter-pane-ratio) :after (value (pane splitter-pane))
  (declare (ignore value))
  (%splitter-pane-relayout pane))

(defmethod (setf splitter-pane-orientation) :after
    (value (pane splitter-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%splitter-pane-relayout pane))

(defmethod (setf splitter-pane-divider-width) :after
    (value (pane splitter-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%splitter-pane-relayout pane))

(defmethod (setf splitter-pane-min-first) :after
    (value (pane splitter-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%splitter-pane-relayout pane))

(defmethod (setf splitter-pane-min-second) :after
    (value (pane splitter-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%splitter-pane-relayout pane))

(defmethod (setf splitter-pane-disabled-p) :after
    (value (pane splitter-pane))
  (declare (ignore value))
  (when (sheet-grafted-p pane)
    (dispatch-repaint pane (sheet-region pane))))
