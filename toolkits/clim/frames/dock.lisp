;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.4b: minimal dock layout protocol (fixed side sizes, no responsive rules
;;; and no drag-to-dock implementation).
;;;
;;; Focus/keyboard contract:
;;;   - This is a layout container, not a control.  Its child panes own focus;
;;;     the dock itself has no focus path and no keyboard actions.
;;;   - Label/status: DOCK-PANE-LABEL; each child exposes its own state.
;;;   - Disabled state: not applicable to the container.

(in-package #:eikonal.clim.internals)

(defun %dock-empty-space ()
  (make-space-requirement :width 0 :height 0))

(defclass dock-pane (overlay-pane)
  ((center :initarg :center :initform nil :reader dock-pane-center)
   (left :initarg :left :initform nil :reader dock-pane-left)
   (right :initarg :right :initform nil :reader dock-pane-right)
   (top :initarg :top :initform nil :reader dock-pane-top)
   (bottom :initarg :bottom :initform nil :reader dock-pane-bottom)
   (left-width :initarg :left-width :initform 120
               :accessor dock-pane-left-width)
   (right-width :initarg :right-width :initform 120
                :accessor dock-pane-right-width)
   (top-height :initarg :top-height :initform 30
               :accessor dock-pane-top-height)
   (bottom-height :initarg :bottom-height :initform 30
                  :accessor dock-pane-bottom-height)
   (label :initarg :label :initform nil :accessor dock-pane-label))
  (:default-initargs :background +white+ :foreground +black+)
  (:documentation
   "Center content surrounded by optional top/bottom/left/right dock panes."))

(defmethod compose-space ((pane dock-pane) &key width height)
  (declare (ignore width height))
  (let* ((center (dock-pane-center pane))
         (left (dock-pane-left pane))
         (right (dock-pane-right pane))
         (top (dock-pane-top pane))
         (bottom (dock-pane-bottom pane))
         (cs (if center (compose-space center) (%dock-empty-space)))
         (ls (if left (compose-space left) (%dock-empty-space)))
         (rs (if right (compose-space right) (%dock-empty-space)))
         (ts (if top (compose-space top) (%dock-empty-space)))
         (bs (if bottom (compose-space bottom) (%dock-empty-space)))
         (left-size (if left (max (dock-pane-left-width pane)
                                  (space-requirement-min-width ls))
                        0))
         (right-size (if right (max (dock-pane-right-width pane)
                                    (space-requirement-min-width rs))
                         0))
         (top-size (if top (max (dock-pane-top-height pane)
                                (space-requirement-min-height ts))
                       0))
         (bottom-size (if bottom (max (dock-pane-bottom-height pane)
                                      (space-requirement-min-height bs))
                          0))
         (middle-width (+ left-size
                          (space-requirement-width cs)
                          right-size))
         (middle-min-width (+ left-size
                              (space-requirement-min-width cs)
                              right-size))
         (middle-height (max (space-requirement-height cs)
                             (space-requirement-height ls)
                             (space-requirement-height rs)))
         (middle-min-height (max (space-requirement-min-height cs)
                                 (space-requirement-min-height ls)
                                 (space-requirement-min-height rs)))
         (width (if top
                    (max middle-width (space-requirement-width ts))
                    middle-width))
         (min-width (if top
                        (max middle-min-width
                             (space-requirement-min-width ts))
                        middle-min-width))
         (width (if bottom
                    (max width (space-requirement-width bs))
                    width))
         (min-width (if bottom
                        (max min-width
                             (space-requirement-min-width bs))
                        min-width))
         (height (+ top-size middle-height bottom-size))
         (min-height (+ top-size middle-min-height bottom-size)))
    (make-space-requirement
     :width (max width min-width) :min-width min-width :max-width +fill+
     :height (max height min-height) :min-height min-height :max-height +fill+)))

(defun %dock-pane-sizes (pane width height)
  (let* ((top (if (dock-pane-top pane)
                  (min (max 0 (dock-pane-top-height pane)) height)
                  0))
         (bottom (if (dock-pane-bottom pane)
                     (min (max 0 (dock-pane-bottom-height pane))
                          (max 0 (- height top)))
                     0))
         (left (if (dock-pane-left pane)
                   (min (max 0 (dock-pane-left-width pane)) width)
                   0))
         (right (if (dock-pane-right pane)
                    (min (max 0 (dock-pane-right-width pane))
                         (max 0 (- width left)))
                    0))
         (center-width (max 0 (- width left right)))
         (center-height (max 0 (- height top bottom))))
    (values left right top bottom center-width center-height)))

(defmethod allocate-space ((pane dock-pane) width height)
  (multiple-value-bind (left right top bottom center-width center-height)
      (%dock-pane-sizes pane width height)
    (when (dock-pane-top pane)
      (move-and-resize-sheet (dock-pane-top pane) 0 0 width top))
    (when (dock-pane-bottom pane)
      (move-and-resize-sheet (dock-pane-bottom pane)
                             0 (- height bottom) width bottom))
    (when (dock-pane-left pane)
      (move-and-resize-sheet (dock-pane-left pane)
                             0 top left center-height))
    (when (dock-pane-right pane)
      (move-and-resize-sheet (dock-pane-right pane)
                             (- width right) top right center-height))
    (when (dock-pane-center pane)
      (move-and-resize-sheet (dock-pane-center pane)
                             left top center-width center-height))))

(defun %dock-pane-relayout (pane)
  (when (sheet-grafted-p pane)
    (allocate-space pane
                    (round (bounding-rectangle-width pane))
                    (round (bounding-rectangle-height pane)))
    (dispatch-repaint pane (sheet-region pane))))

(defmethod handle-repaint ((pane dock-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (line (clim-theme-color pane :border (make-gray-color 0.78))))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (multiple-value-bind (left right top bottom center-width center-height)
        (%dock-pane-sizes pane width height)
      (declare (ignore center-width center-height))
      (when (dock-pane-top pane)
        (draw-line* pane 0 top width top :ink line))
      (when (dock-pane-bottom pane)
        (draw-line* pane 0 (- height bottom) width (- height bottom)
                    :ink line))
      (when (dock-pane-left pane)
        (draw-line* pane left top left (- height bottom) :ink line))
      (when (dock-pane-right pane)
        (draw-line* pane (- width right) top (- width right)
                    (- height bottom) :ink line)))))

(defmethod initialize-instance :after ((pane dock-pane)
                                       &key center left right top bottom
                                       &allow-other-keys)
  (dolist (child (list top bottom left right center))
    (when child
      (sheet-adopt-child pane child))))

;;; Runtime size changes.

(defmethod (setf dock-pane-left-width) :after
    (value (pane dock-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%dock-pane-relayout pane))

(defmethod (setf dock-pane-right-width) :after
    (value (pane dock-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%dock-pane-relayout pane))

(defmethod (setf dock-pane-top-height) :after
    (value (pane dock-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%dock-pane-relayout pane))

(defmethod (setf dock-pane-bottom-height) :after
    (value (pane dock-pane))
  (declare (ignore value))
  (change-space-requirements pane)
  (%dock-pane-relayout pane))
