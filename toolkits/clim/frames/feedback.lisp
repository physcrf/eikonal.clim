;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.4a: small feedback panes that can live directly in a layout or as the
;;; content of an overlay shell (TOAST-SHELL, POPOVER-SHELL, MODAL-SHELL).
;;;
;;; Keyboard/status contract:
;;;   - BADGE, SPINNER, SKELETON are display-only (no focus path).
;;;   - ALERT: pointer click focuses and dismisses via its close region; while
;;;     focused, Escape/Enter/Space dismiss when dismissible.  A non-dismissible
;;;     alert has no close action.  Title/message are the labels.
;;;   - EMPTY-STATE: pointer click focuses; while focused, Enter/Space activates
;;;     the action when ACTION-ENABLED-P and ON-ACTION are present.  A disabled
;;;     action is drawn muted and ignores both pointer and keyboard.
;;;   - SPINNER/SKELETON animate while grafted and stop when disowned (including
;;;     when an overlay shell hides its content).

(in-package #:eikonal.clim.internals)

(defparameter *feedback-padding* 12)
(defparameter *feedback-line-height* 16)
(defparameter *feedback-close-size* 18)
(defparameter *feedback-action-height* 28)
(defparameter *feedback-action-width* 80)
(defparameter *feedback-bar-width* 4)

;;; ---------------------------------------------------------------------------
;;; Animation lifecycle
;;; ---------------------------------------------------------------------------

(defclass feedback-animation-mixin ()
  ((animated-p :initarg :animated-p :initform t
               :accessor feedback-animated-p)
   (animation-interval :initarg :animation-interval :initform 0.12
                       :accessor feedback-animation-interval)
   (animation-phase :initform 0 :accessor feedback-animation-phase)
   (animation-event :initform nil :accessor feedback-animation-event)))

(defun start-feedback-animation (pane)
  (when (and (feedback-animated-p pane)
             (sheet-grafted-p pane)
             (null (feedback-animation-event pane)))
    (setf (feedback-animation-event pane)
          (schedule-pulse-event pane pane
                                (feedback-animation-interval pane)))))

(defun stop-feedback-animation (pane)
  (let ((event (feedback-animation-event pane)))
    (when event
      (delete-pulse-event event))
    (setf (feedback-animation-event pane) nil)))

(defmethod note-sheet-grafted :after ((pane feedback-animation-mixin))
  (start-feedback-animation pane))

(defmethod note-sheet-degrafted :after ((pane feedback-animation-mixin))
  (stop-feedback-animation pane))

(defmethod note-sheet-disowned :after ((pane feedback-animation-mixin))
  (stop-feedback-animation pane))

(defmethod handle-event ((pane feedback-animation-mixin) (event timer-event))
  (when (eq (timer-event-qualifier event) pane)
    (when (and (feedback-animated-p pane) (sheet-grafted-p pane))
      (incf (feedback-animation-phase pane))
      (dispatch-repaint pane (sheet-region pane)))))

;;; ---------------------------------------------------------------------------
;;; Tone palette and small helpers
;;; ---------------------------------------------------------------------------

(defun %feedback-tone-accent (pane tone)
  (ecase tone
    (:neutral (clim-theme-color pane :border +black+))
    (:info (clim-theme-color pane :accent (make-rgb-color 0.18 0.45 0.86)))
    (:success (make-rgb-color 0.25 0.62 0.38))
    (:warning (make-rgb-color 0.84 0.58 0.12))
    (:error (clim-theme-color pane :danger (make-rgb-color 0.80 0.20 0.20)))))

(defun %feedback-badge-colors (pane tone)
  (if (eq tone :neutral)
      (values (clim-theme-color pane :surface-sunken
                                (make-gray-color 0.90))
              (clim-theme-color pane :text +black+))
      (values (%feedback-tone-accent pane tone) +white+)))

(defun %feedback-lines (string)
  (let ((text (princ-to-string (or string ""))))
    (if (zerop (length text))
        (list "")
        (loop with start = 0
              for end = (position #\Newline text :start start)
              collect (subseq text start (or end (length text)))
              while end
              do (setf start (1+ end))))))

(defun %feedback-line-count (string)
  (let ((text (princ-to-string (or string ""))))
    (if (zerop (length text))
        0
        (1+ (count #\Newline text)))))

(defun %feedback-point-in-rect-p (x y x1 y1 x2 y2)
  (and (<= x1 x x2) (<= y1 y y2)))

(defun %feedback-draw-lines (pane lines x y
                             &key (align-x :left) (ink +black+)
                                   (line-height *feedback-line-height*))
  (loop for line in lines
        for current-y = y then (+ current-y line-height)
        do (draw-text* pane line x current-y
                       :align-x align-x :align-y :top
                       :ink ink)))

;;; ---------------------------------------------------------------------------
;;; Badge
;;; ---------------------------------------------------------------------------

(defclass badge-pane (application-pane)
  ((label :initarg :label :initform "" :accessor badge-pane-label)
   (tone :initarg :tone :initform :neutral :accessor badge-pane-tone))
  (:default-initargs :background +white+ :foreground +black+))

(defmethod compose-space ((pane badge-pane) &key width height)
  (declare (ignore width height))
  (let ((text (princ-to-string (or (badge-pane-label pane) ""))))
    (make-space-requirement
     :width (max 40 (+ 24 (* 8 (length text))))
     :min-width 24 :max-width +fill+
     :height 22 :min-height 22 :max-height 22)))

(defmethod handle-repaint ((pane badge-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (label (princ-to-string (or (badge-pane-label pane) "")))
         (tone (badge-pane-tone pane))
         (radius (max 0 (min 4 (/ height 2)))))
    (multiple-value-bind (background foreground)
        (%feedback-badge-colors pane tone)
      (eikonal.clim.extensions:draw-rounded-rectangle*
       pane 0 0 width height :radius radius :filled t :ink background)
      (eikonal.clim.extensions:draw-rounded-rectangle*
       pane 0 0 width height :radius radius :filled nil
       :ink (%feedback-tone-accent pane tone))
      (draw-text* pane label (round width 2) (round height 2)
                  :align-x :center :align-y :center :ink foreground))))

;;; ---------------------------------------------------------------------------
;;; Alert
;;; ---------------------------------------------------------------------------

(defclass alert-pane (application-pane)
  ((title :initarg :title :initform "" :accessor alert-pane-title)
   (message :initarg :message :initform "" :accessor alert-pane-message)
   (tone :initarg :tone :initform :info :accessor alert-pane-tone)
   (dismissible-p :initarg :dismissible-p :initform t
                  :accessor alert-pane-dismissible-p)
   (on-dismiss :initarg :on-dismiss :initform nil
               :accessor alert-pane-on-dismiss))
  (:default-initargs :background +white+ :foreground +black+))

(defmethod compose-space ((pane alert-pane) &key width height)
  (declare (ignore width height))
  (let* ((title-lines (%feedback-line-count (alert-pane-title pane)))
         (message-lines (%feedback-line-count (alert-pane-message pane)))
         (spacing (if (and (plusp title-lines) (plusp message-lines)) 4 0))
         (content-height (+ (* 2 *feedback-padding*)
                            (* (+ title-lines message-lines)
                               *feedback-line-height*)
                            spacing)))
    (make-space-requirement
     :width 360 :min-width 120 :max-width +fill+
     :height (max 40 content-height)
     :min-height 40 :max-height +fill+)))

(defun %alert-close-rectangle (pane)
  (let* ((width (round (bounding-rectangle-width pane)))
         (x2 (- width *feedback-padding*))
         (x1 (- x2 *feedback-close-size*)))
    (values x1 *feedback-padding*
            x2 (+ *feedback-padding* *feedback-close-size*))))

(defmethod handle-repaint ((pane alert-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (title-lines (%feedback-lines (alert-pane-title pane)))
         (title-count (length title-lines))
         (message-lines (%feedback-lines (alert-pane-message pane)))
         (tone (alert-pane-tone pane))
         (accent (%feedback-tone-accent pane tone))
         (background (clim-theme-color pane :surface-raised +white+))
         (foreground (clim-theme-color pane :text +black+))
         (radius (clim-theme-size pane :radius-surface 8))
         (content-x (+ *feedback-padding* *feedback-bar-width*)))
    (eikonal.clim.extensions:draw-rounded-rectangle*
     pane 0 0 width height :radius radius :filled t :ink background)
    (draw-rectangle* pane 0 0 *feedback-bar-width* height
                     :filled t :ink accent)
    (eikonal.clim.extensions:draw-rounded-rectangle*
     pane 0 0 width height :radius radius :filled nil :ink accent)
    (let ((y *feedback-padding*))
      (when (plusp (length (alert-pane-title pane)))
        (%feedback-draw-lines pane title-lines content-x y
                              :ink foreground)
        (incf y (+ (* title-count *feedback-line-height*) 4)))
      (%feedback-draw-lines pane message-lines content-x y
                            :ink foreground))
    (when (alert-pane-dismissible-p pane)
      (multiple-value-bind (x1 y1 x2 y2)
          (%alert-close-rectangle pane)
        (draw-text* pane "x" (round (+ x1 x2) 2)
                    (round (+ y1 y2) 2)
                    :align-x :center :align-y :center
                    :ink foreground)))))

(defun alert-pane-dismiss (pane)
  (check-type pane alert-pane)
  (let ((callback (alert-pane-on-dismiss pane)))
    (when callback
      (funcall callback pane)))
  pane)

(defmethod handle-event ((pane alert-pane) (event pointer-button-press-event))
  (when (alert-pane-dismissible-p pane)
    (multiple-value-bind (x1 y1 x2 y2)
        (%alert-close-rectangle pane)
      (when (%feedback-point-in-rect-p
             (pointer-event-x event) (pointer-event-y event)
             x1 y1 x2 y2)
        (alert-pane-dismiss pane))))
  (when (sheet-grafted-p pane)
    (activate-sheet-input-focus pane))
  t)

(defmethod handle-event ((pane alert-pane) (event key-press-event))
  (let ((name (ignore-errors (keyboard-event-key-name event))))
    (if (and (alert-pane-dismissible-p pane)
             (member name '(:escape :return :enter :space)))
        (progn
          (alert-pane-dismiss pane)
          t)
        (call-next-method))))

;;; ---------------------------------------------------------------------------
;;; Empty state
;;; ---------------------------------------------------------------------------

(defclass empty-state-pane (application-pane)
  ((title :initarg :title :initform "" :accessor empty-state-pane-title)
   (message :initarg :message :initform "" :accessor empty-state-pane-message)
   (action-label :initarg :action-label :initform nil
                 :accessor empty-state-pane-action-label)
   (action-enabled-p :initarg :action-enabled-p :initform t
                     :accessor empty-state-pane-action-enabled-p)
   (on-action :initarg :on-action :initform nil
              :accessor empty-state-pane-on-action))
  (:default-initargs :background +white+ :foreground +black+))

(defmethod compose-space ((pane empty-state-pane) &key width height)
  (declare (ignore width height))
  (let* ((title-lines (%feedback-line-count (empty-state-pane-title pane)))
         (message-lines (%feedback-line-count
                         (empty-state-pane-message pane)))
         (spacing (if (and (plusp title-lines) (plusp message-lines)) 4 0))
         (action-height (if (empty-state-pane-action-label pane)
                            (+ 8 *feedback-action-height*)
                            0))
         (content-height (+ (* 2 *feedback-padding*)
                            (* (+ title-lines message-lines)
                               *feedback-line-height*)
                            spacing action-height)))
    (make-space-requirement
     :width 320 :min-width 120 :max-width +fill+
     :height (max 80 content-height)
     :min-height 80 :max-height +fill+)))

(defun %empty-state-action-rectangle (pane)
  (let ((label (empty-state-pane-action-label pane)))
    (when label
      (let* ((width (round (bounding-rectangle-width pane)))
             (height (round (bounding-rectangle-height pane)))
             (text (princ-to-string label))
             (button-width (max *feedback-action-width*
                                (+ 32 (* 8 (length text)))))
             (x1 (round (- width button-width) 2))
             (x2 (+ x1 button-width))
             (y2 (- height *feedback-padding*))
             (y1 (- y2 *feedback-action-height*)))
        (values x1 y1 x2 y2)))))

(defun empty-state-pane-activate (pane)
  (check-type pane empty-state-pane)
  (let ((callback (empty-state-pane-on-action pane)))
    (when (and (empty-state-pane-action-enabled-p pane)
               callback)
      (funcall callback pane)
      pane)))

(defmethod handle-repaint ((pane empty-state-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (title-lines (%feedback-lines (empty-state-pane-title pane)))
         (title-count (length title-lines))
         (message-lines (%feedback-lines (empty-state-pane-message pane)))
         (foreground (clim-theme-color pane :text +black+))
         (muted (clim-theme-color pane :text-muted
                                  (make-gray-color 0.42)))
         (surface (clim-theme-color pane :surface +white+))
         (accent (clim-theme-color pane :accent
                                   (make-rgb-color 0.18 0.45 0.86)))
         (accent-text (clim-theme-color pane :accent-text +white+))
         (disabled-surface (clim-theme-color pane :surface-sunken
                                             (make-gray-color 0.94)))
         (disabled-text (clim-theme-color pane :disabled-text
                                          (make-gray-color 0.62)))
         (y *feedback-padding*))
    (draw-rectangle* pane 0 0 width height :filled t :ink surface)
    (when (plusp (length (empty-state-pane-title pane)))
      (%feedback-draw-lines pane title-lines (round width 2) y
                            :align-x :center :ink foreground)
      (incf y (+ (* title-count *feedback-line-height*) 4)))
    (%feedback-draw-lines pane message-lines (round width 2) y
                          :align-x :center :ink muted)
    (multiple-value-bind (x1 y1 x2 y2)
        (%empty-state-action-rectangle pane)
      (when x1
        (let* ((enabled (and (empty-state-pane-action-enabled-p pane)
                             (empty-state-pane-on-action pane)))
               (button-bg (if enabled accent disabled-surface))
               (button-fg (if enabled accent-text disabled-text))
               (radius (clim-theme-size pane :radius-control 6))
               (label (princ-to-string
                       (empty-state-pane-action-label pane))))
          (eikonal.clim.extensions:draw-rounded-rectangle*
           pane x1 y1 x2 y2 :radius radius :filled t :ink button-bg)
          (draw-text* pane label
                      (round (+ x1 x2) 2)
                      (round (+ y1 y2) 2)
                      :align-x :center :align-y :center
                      :ink button-fg))))))

(defmethod handle-event ((pane empty-state-pane)
                         (event pointer-button-press-event))
  (multiple-value-bind (x1 y1 x2 y2)
      (%empty-state-action-rectangle pane)
    (when (and x1
               (%feedback-point-in-rect-p
                (pointer-event-x event) (pointer-event-y event)
                x1 y1 x2 y2))
      (empty-state-pane-activate pane)))
  (when (sheet-grafted-p pane)
    (activate-sheet-input-focus pane))
  t)

(defmethod handle-event ((pane empty-state-pane) (event key-press-event))
  (let ((name (ignore-errors (keyboard-event-key-name event)))
        (character (ignore-errors
                    (keyboard-event-character event))))
    (if (and (empty-state-pane-action-label pane)
             (empty-state-pane-action-enabled-p pane)
             (empty-state-pane-on-action pane)
             (or (member name '(:return :enter :space))
                 (eql character #\Space)))
        (progn
          (empty-state-pane-activate pane)
          t)
        (call-next-method))))

;;; ---------------------------------------------------------------------------
;;; Spinner
;;; ---------------------------------------------------------------------------

(defclass spinner-pane (feedback-animation-mixin application-pane)
  ((size :initarg :size :initform 24 :accessor spinner-pane-size)
   (dot-count :initarg :dot-count :initform 8
              :accessor spinner-pane-dot-count))
  (:default-initargs :background +white+ :foreground +black+ :animated-p t))

(defmethod compose-space ((pane spinner-pane) &key width height)
  (declare (ignore width height))
  (let ((size (max 8 (spinner-pane-size pane))))
    (make-space-requirement
     :width size :min-width size :max-width size
     :height size :min-height size :max-height size)))

(defmethod handle-repaint ((pane spinner-pane) region)
  (declare (ignore region))
  (let* ((size (max 8 (round (spinner-pane-size pane))))
         (width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (center-x (round width 2))
         (center-y (round height 2))
         (radius (max 4 (- (min width height) 8)))
         (dots (max 4 (spinner-pane-dot-count pane)))
         (phase (feedback-animation-phase pane))
         (active (mod phase dots))
         (inactive (clim-theme-color pane :border
                                     (make-gray-color 0.78)))
         (active-ink (clim-theme-color pane :accent
                                       (make-rgb-color 0.18 0.45 0.86))))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (dotimes (i dots)
      (let* ((angle (/ (* 2 pi i) dots))
             (x (+ center-x (* radius (cos angle))))
             (y (+ center-y (* radius (sin angle))))
             (ink (if (= i active) active-ink inactive)))
        (draw-circle* pane x y 2.5 :filled t :ink ink)))))

;;; ---------------------------------------------------------------------------
;;; Skeleton
;;; ---------------------------------------------------------------------------

(defclass skeleton-pane (feedback-animation-mixin application-pane)
  ((lines :initarg :lines :initform 3 :accessor skeleton-pane-lines)
   (line-height :initarg :line-height :initform 10
                :accessor skeleton-pane-line-height)
   (gap :initarg :gap :initform 6 :accessor skeleton-pane-gap))
  (:default-initargs :background +white+ :foreground +black+ :animated-p t))

(defmethod compose-space ((pane skeleton-pane) &key width height)
  (declare (ignore width height))
  (let* ((lines (max 1 (skeleton-pane-lines pane)))
         (line-height (max 1 (skeleton-pane-line-height pane)))
         (gap (max 0 (skeleton-pane-gap pane)))
         (total (+ (* lines line-height) (* (1- lines) gap))))
    (make-space-requirement
     :width 180 :min-width 40 :max-width +fill+
     :height total :min-height total :max-height total)))

(defmethod handle-repaint ((pane skeleton-pane) region)
  (declare (ignore region))
  (let* ((width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (lines (max 1 (skeleton-pane-lines pane)))
         (line-height (max 1 (skeleton-pane-line-height pane)))
         (gap (max 0 (skeleton-pane-gap pane)))
         (phase (feedback-animation-phase pane))
         (pulse (if (evenp (floor phase 5))
                    (clim-theme-color pane :surface-sunken
                                      (make-gray-color 0.94))
                    (clim-theme-color pane :surface-hover
                                      (make-gray-color 0.95))))
         (fractions '(1.0 0.78 0.92 0.66 0.86)))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (dotimes (i lines)
      (let* ((fraction (nth (mod i (length fractions)) fractions))
             (bar-width (round (* width fraction)))
             (y (+ (* i (+ line-height gap))))
             (radius (max 0 (min 4 (/ line-height 2)))))
        (eikonal.clim.extensions:draw-rounded-rectangle*
         pane 0 y bar-width (+ y line-height)
         :radius radius :filled t :ink pulse)))))

;;; ---------------------------------------------------------------------------
;;; Runtime updates
;;; ---------------------------------------------------------------------------

(defun %feedback-repaint (pane)
  (when (sheet-grafted-p pane)
    (dispatch-repaint pane (sheet-region pane))))

(defun %feedback-size-changed (pane)
  (change-space-requirements pane)
  (%feedback-repaint pane))

(defmethod (setf badge-pane-label) :after (value (pane badge-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf badge-pane-tone) :after (value (pane badge-pane))
  (declare (ignore value))
  (%feedback-repaint pane))

(defmethod (setf alert-pane-title) :after (value (pane alert-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf alert-pane-message) :after (value (pane alert-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf alert-pane-tone) :after (value (pane alert-pane))
  (declare (ignore value))
  (%feedback-repaint pane))

(defmethod (setf alert-pane-dismissible-p) :after
    (value (pane alert-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf empty-state-pane-title) :after
    (value (pane empty-state-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf empty-state-pane-message) :after
    (value (pane empty-state-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf empty-state-pane-action-label) :after
    (value (pane empty-state-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf empty-state-pane-action-enabled-p) :after
    (value (pane empty-state-pane))
  (declare (ignore value))
  (%feedback-repaint pane))

(defmethod (setf empty-state-pane-on-action) :after
    (value (pane empty-state-pane))
  (declare (ignore value))
  (%feedback-repaint pane))

(defmethod (setf spinner-pane-size) :after (value (pane spinner-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf spinner-pane-dot-count) :after
    (value (pane spinner-pane))
  (declare (ignore value))
  (%feedback-repaint pane))

(defmethod (setf skeleton-pane-lines) :after (value (pane skeleton-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf skeleton-pane-line-height) :after
    (value (pane skeleton-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf skeleton-pane-gap) :after (value (pane skeleton-pane))
  (declare (ignore value))
  (%feedback-size-changed pane))

(defmethod (setf feedback-animated-p) :after
    (value (pane feedback-animation-mixin))
  (if value
      (start-feedback-animation pane)
      (stop-feedback-animation pane)))
