;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.1: generic overlay positioning and a minimal overlay-shell lifecycle.
;;;
;;; This is deliberately a small protocol, not a new event loop.  A shell is an
;;; ordinary sheet with SHEET-OVERLAY-MIXIN, so a layout pane ignores it and the
;;; owner positions it.  Placement is a pure function of parent/anchor rectangles;
;;; the shell only records the anchor and applies the result.  Focus changes go
;;; through the public ACTIVATE-SHEET-INPUT-FOCUS helpers and timeouts use the
;;; existing function-event queue.
;;;
;;; Outside-click dismissal uses a full-parent scrim sheet underneath the shell;
;;; when CLOSE-ON-OUTSIDE-CLICK-P is NIL but BLOCKING-P is true, the same scrim
;;; swallows the press without closing (the modal-container case).  No second
;;; event loop is introduced.
;;;
;;; Keyboard/focus contract for this container:
;;;   * entry: :FOCUS-P T focuses :FOCUS-SHEET (default: the shell itself);
;;;   * leave: Esc closes when :CLOSE-ON-ESCAPE-P is true; HIDE restores the
;;;     previous focus when :RESTORE-FOCUS-P is true;
;;;   * Enter/acceptance, labels/status and disabled state belong to the content
;;;     pane.  A default button row and a modal focus trap are intentionally not
;;;     provided by this container.

(in-package #:eikonal.clim.internals)

;;; ---------------------------------------------------------------------------
;;; Geometry
;;; ---------------------------------------------------------------------------

(defun %overlay-clamp (value low high)
  "Clamp VALUE to [LOW, HIGH]; if the interval is empty, keep LOW."
  (if (<= low high)
      (max low (min high value))
      low))

(defun %overlay-align (start end size align)
  "Place a SIZE-long child relative to the anchor's START/END edge."
  (ecase align
    (:start start)
    (:center (round (- (+ start end) size) 2))
    (:end (- end size))))

(defun overlay-anchor-rectangle (parent anchor)
  "Return ANCHOR as a rectangle in PARENT's coordinate system.

PARENT may be a sheet or an already-resolved region.  A sheet anchor requires a
sheet parent (it is transformed through SHEET-DELTA-TRANSFORMATION).

ANCHOR may be:
  * NIL, meaning no anchor (only valid for :CENTER placement);
  * a sheet inside PARENT (its sheet region is transformed into PARENT);
  * a region already in PARENT coordinates;
  * a list of four numbers (X1 Y1 X2 Y2);
  * :PARENT, or a corner keyword :TOP-LEFT / :TOP-RIGHT / :BOTTOM-LEFT /
    :BOTTOM-RIGHT (a zero-size point at that corner of PARENT).
"
  (let ((parent-region (if (typep parent 'sheet)
                           (sheet-region parent)
                           (progn
                             (check-type parent region)
                             parent))))
    (cond
      ((null anchor) nil)
      ((eq anchor :parent) parent-region)
      ((member anchor '(:top-left :top-right :bottom-left :bottom-right))
       (multiple-value-bind (x1 y1 x2 y2)
           (bounding-rectangle* parent-region)
         (let ((x (if (member anchor '(:top-left :bottom-left)) x1 x2))
               (y (if (member anchor '(:top-left :top-right)) y1 y2)))
           (make-bounding-rectangle x y x y))))
      ((typep anchor 'sheet)
       (check-type parent sheet)
       (unless (or (eq anchor parent)
                   (sheet-ancestor-p anchor parent))
         (error "Overlay anchor ~s is not inside parent ~s." anchor parent))
       (if (eq anchor parent)
           parent-region
           (transform-region (sheet-delta-transformation anchor parent)
                             (sheet-region anchor))))
      ((typep anchor 'region) anchor)
      ((and (listp anchor)
            (= (length anchor) 4)
            (every #'realp anchor))
       (destructuring-bind (x1 y1 x2 y2) anchor
         (make-bounding-rectangle x1 y1 x2 y2)))
      (t
       (error "Unsupported overlay anchor: ~s" anchor)))))

(defun overlay-position (parent anchor width height
                         &key (direction :below) (gap 8) (margin 8)
                           (align :start))
  "Compute a child position in PARENT, avoiding the parent's margins.

PARENT and ANCHOR are rectangles.  The child is WIDTH by HEIGHT.  The preferred
DIRECTION is :BELOW, :ABOVE, :RIGHT, :LEFT or :CENTER.  Vertical placement uses
GAP below/above the anchor; horizontal placement uses GAP right/left of it.
ALIGN chooses :START, :CENTER or :END along the perpendicular axis.

The result flips to the opposite side when the preferred side does not fit,
then clamps inside PARENT minus MARGIN.  Returns (values X Y ACTUAL-DIRECTION
FITS-P); FITS-P is false when the child was clamped or could not fit.
"
  (multiple-value-bind (px1 py1 px2 py2) (bounding-rectangle* parent)
    (multiple-value-bind (ax1 ay1 ax2 ay2)
        (if anchor
            (bounding-rectangle* anchor)
            (values px1 py1 px2 py2))
      (let* ((width (round width))
             (height (round height))
             (min-x (+ px1 margin))
             (max-x (- px2 margin width))
             (min-y (+ py1 margin))
             (max-y (- py2 margin height)))
        (labels ((clamp-x (x) (%overlay-clamp x min-x max-x))
                 (clamp-y (y) (%overlay-clamp y min-y max-y))
                 (fits (x y)
                   (and (>= x min-x) (<= x max-x)
                        (>= y min-y) (<= y max-y)))
                 (finish (x y actual-direction)
                   (values x y actual-direction (fits x y)))
                 (free-below () (- py2 margin (+ ay2 gap)))
                 (free-above () (- (- ay1 gap) (+ py1 margin)))
                 (free-right () (- px2 margin (+ ax2 gap)))
                 (free-left () (- (- ax1 gap) (+ px1 margin))))
          (ecase direction
            (:center
             (let ((x (clamp-x (round (- (+ px1 px2) width) 2)))
                   (y (clamp-y (round (- (+ py1 py2) height) 2))))
               (finish x y :center)))
            ((:below :above)
             (let* ((x (clamp-x (%overlay-align ax1 ax2 width align)))
                    (below-y (+ ay2 gap))
                    (above-y (- ay1 gap height)))
               (cond
                 ((and (eq direction :below) (fits x below-y))
                  (finish x below-y :below))
                 ((and (eq direction :above) (fits x above-y))
                  (finish x above-y :above))
                 ((and (eq direction :below) (fits x above-y))
                  (finish x above-y :above))
                 ((and (eq direction :above) (fits x below-y))
                  (finish x below-y :below))
                 (t
                  (if (>= (free-below) (free-above))
                      (finish x (clamp-y below-y) :below)
                      (finish x (clamp-y above-y) :above))))))
            ((:right :left)
             (let* ((y (clamp-y (%overlay-align ay1 ay2 height align)))
                    (right-x (+ ax2 gap))
                    (left-x (- ax1 gap width)))
               (cond
                 ((and (eq direction :right) (fits right-x y))
                  (finish right-x y :right))
                 ((and (eq direction :left) (fits left-x y))
                  (finish left-x y :left))
                 ((and (eq direction :right) (fits left-x y))
                  (finish left-x y :left))
                 ((and (eq direction :left) (fits right-x y))
                  (finish right-x y :right))
                 (t
                  (if (>= (free-right) (free-left))
                      (finish (clamp-x right-x) y :right)
                      (finish (clamp-x left-x) y :left))))))))))))

;;; ---------------------------------------------------------------------------
;;; Minimal shell
;;; ---------------------------------------------------------------------------

(defclass overlay-scrim (sheet-overlay-mixin application-pane)
  ((owner :initarg :owner :initform nil :accessor overlay-scrim-owner)
   (ink :initarg :ink :initform +transparent-ink+ :accessor overlay-scrim-ink))
  (:default-initargs :background +transparent-ink+)
  (:documentation
   "A full-parent click-capturing layer below an overlay shell.

Its own background is transparent; an explicit :INK (for example a translucent
modal backdrop) is drawn over the parent.  It exists only while its owner shell
is active."))

(defmethod handle-repaint ((scrim overlay-scrim) region)
  (declare (ignore region))
  (let ((ink (overlay-scrim-ink scrim)))
    (unless (eq ink +transparent-ink+)
      (multiple-value-bind (x1 y1 x2 y2)
          (bounding-rectangle* (sheet-region scrim))
        (with-output-recording-options (scrim :record nil :draw t)
          (draw-rectangle* scrim x1 y1 x2 y2 :filled t :ink ink))))))

(defclass overlay-shell (sheet-overlay-mixin single-child-composite-pane)
  ((anchor :initarg :anchor :initform nil :accessor overlay-shell-anchor)
   (preferred-direction :initarg :preferred-direction :initform :below
                        :accessor overlay-shell-preferred-direction)
   (align :initarg :align :initform :start
          :accessor overlay-shell-align)
   (margin :initarg :margin :initform 8 :accessor overlay-shell-margin)
   (gap :initarg :gap :initform 8 :accessor overlay-shell-gap)
   (width :initarg :width :initform nil :accessor overlay-shell-width)
   (height :initarg :height :initform nil :accessor overlay-shell-height)
   (timeout :initarg :timeout :initform nil :accessor overlay-shell-timeout)
   (close-on-escape-p :initarg :close-on-escape-p :initform t
                       :accessor overlay-shell-close-on-escape-p)
   (close-on-outside-click-p :initarg :close-on-outside-click-p :initform t
                             :accessor overlay-shell-close-on-outside-click-p)
   (blocking-p :initarg :blocking-p :initform nil
               :accessor overlay-shell-blocking-p)
   (scrim-ink :initarg :scrim-ink :initform +transparent-ink+
              :accessor overlay-shell-scrim-ink)
   (scrim :initform nil :accessor overlay-shell-scrim)
   (restore-focus-p :initarg :restore-focus-p :initform t
                    :accessor overlay-shell-restore-focus-p)
   (focus-p :initarg :focus-p :initform nil :accessor overlay-shell-focus-p)
   (focus-sheet :initarg :focus-sheet :initform nil
                :accessor overlay-shell-focus-sheet)
   (on-close :initarg :on-close :initform nil :accessor overlay-shell-on-close)
   (active-p :initform nil :accessor overlay-shell-active-p)
   (parent-sheet :initform nil :accessor overlay-shell-parent-sheet)
   (previous-focus :initform nil :accessor overlay-shell-previous-focus)
   (timeout-generation :initform 0 :accessor overlay-shell-timeout-generation))
  (:default-initargs :background +transparent-ink+)
  (:documentation
   "An overlay shell: content pane plus positioning and lifecycle.

The caller supplies the content as the single :CONTENTS child (or gives the
shell explicit :WIDTH/:HEIGHT).  SHOW-OVERLAY-SHELL adopts it into a layout pane,
positions it, raises it, optionally focuses it, and starts an optional timeout.
HIDE-OVERLAY-SHELL disowns it and restores the previous input focus.  A
full-parent scrim captures outside presses when close-on-outside-click-p or
blocking-p is true; :SCRIM-INK can draw a translucent modal backdrop."))

(defparameter *overlay-modal-scrim-ink*
  (compose-in +black+ (make-opacity 0.25))
  "Default neutral dimming ink for MODAL-SHELL.")

(defclass tooltip-shell (overlay-shell)
  ()
  (:default-initargs
   :close-on-outside-click-p nil
   :focus-p nil
   :timeout 4
   :align :center)
  (:documentation "Lightweight timed hint; no scrim and no focus."))

(defclass popover-shell (overlay-shell)
  ()
  (:default-initargs
   :close-on-outside-click-p t
   :focus-p t
   :timeout nil)
  (:documentation "Anchored interactive shell that dismisses on an outside press."))

(defclass toast-shell (overlay-shell)
  ()
  (:default-initargs
   :close-on-outside-click-p nil
   :focus-p nil
   :timeout 4
   :anchor :top-right
   :align :end
   :margin 16)
  (:documentation "Timed corner notification; no scrim and no focus."))

(defclass modal-shell (overlay-shell)
  ()
  (:default-initargs
   :close-on-outside-click-p nil
   :blocking-p t
   :focus-p t
   :timeout nil
   :preferred-direction :center
   :align :center
   :scrim-ink *overlay-modal-scrim-ink*)
  (:documentation "Centered blocking shell with a dimming scrim."))

(defmethod handle-event ((shell overlay-shell) (event key-press-event))
  (if (and (overlay-shell-close-on-escape-p shell)
           (equal (keyboard-event-key-name event) :escape))
      (progn (hide-overlay-shell shell) t)
      (call-next-method)))

(defun %overlay-shell-timeout-delay (shell)
  (let ((timeout (overlay-shell-timeout shell)))
    (and (realp timeout) (plusp timeout) timeout)))

(defun %overlay-shell-schedule-timeout (shell)
  (let ((delay (%overlay-shell-timeout-delay shell)))
    (when delay
      (let* ((frame (ignore-errors (pane-frame shell)))
             (event-sheet (or (and frame (frame-top-level-sheet frame))
                              shell))
             (generation (overlay-shell-timeout-generation shell)))
        (schedule-function-event
         event-sheet
         (lambda ()
           (when (and (overlay-shell-active-p shell)
                      (eql generation
                           (overlay-shell-timeout-generation shell)))
             (hide-overlay-shell shell)))
         delay)
        ;; The SDL loop only wakes on a real event; use the same internal
        ;; wake-up event that queued damage uses so an idle frame still sees
        ;; its timeout.
        (let* ((input (and frame (ignore-errors (frame-standard-input frame)))))
          (when input
            (ignore-errors
              (queue-event input
                           (make-instance 'frame-wakeup-event
                                          :sheet input)))))))))

(defun %overlay-shell-sync-scrim (shell parent)
  (let ((scrim (overlay-shell-scrim shell)))
    (when scrim
      (let* ((region (sheet-region parent))
             (width (bounding-rectangle-width region))
             (height (bounding-rectangle-height region)))
        (resize-sheet scrim width height)
        (move-sheet scrim 0 0)))))

(defvar *overlay-shell-parents*
  (make-hash-table :test #'eq :weakness :key)
  "Active overlay shells per owner pane.  The key is weak so a dead pane
releases its shells.")

(defun %overlay-shell-register (shell parent)
  (let ((shells (gethash parent *overlay-shell-parents*)))
    (setf (gethash parent *overlay-shell-parents*)
          (pushnew shell shells :test #'eq))))

(defun %overlay-shell-unregister (shell parent)
  (when parent
    (let ((shells (remove shell
                          (gethash parent *overlay-shell-parents*)
                          :test #'eq)))
      (if shells
          (setf (gethash parent *overlay-shell-parents*) shells)
          (remhash parent *overlay-shell-parents*)))))

(defun show-overlay-shell (shell parent)
  "Adopt SHELL into PARENT, position it, raise it, and start its lifecycle.

PARENT must be a layout pane (SHEET-MULTIPLE-CHILD-MIXIN).  The shell is not a
layout client, so it must be positioned manually by this protocol."
  (check-type shell overlay-shell)
  (check-type parent sheet)
  (unless (typep parent 'sheet-multiple-child-mixin)
    (error "Overlay parent ~s must support multiple children." parent))
  (unless (sheet-grafted-p parent)
    (error "Overlay parent ~s must be grafted." parent))
  (let ((current (sheet-parent shell)))
    (when (and current (not (eq current parent)))
      (error "Overlay shell is already applied to another parent."))
    (when (and (eq current parent) (overlay-shell-active-p shell))
      (reposition-overlay-shell shell)
      (raise-sheet shell)
      (return-from show-overlay-shell shell))
    (unless (eq current parent)
      (sheet-adopt-child parent shell)))
  (setf (overlay-shell-parent-sheet shell) parent
        (overlay-shell-active-p shell) t
        (overlay-shell-previous-focus shell) nil
        (overlay-shell-timeout-generation shell)
        (1+ (overlay-shell-timeout-generation shell)))
  (%overlay-shell-register shell parent)
  (when (and (or (overlay-shell-blocking-p shell)
                 (overlay-shell-close-on-outside-click-p shell))
             (null (overlay-shell-scrim shell)))
    (let ((scrim (make-instance 'overlay-scrim
                                :owner shell
                                :ink (overlay-shell-scrim-ink shell))))
      (sheet-adopt-child parent scrim)
      (setf (overlay-shell-scrim shell) scrim)))
  (reposition-overlay-shell shell)
  (when (overlay-shell-scrim shell)
    (raise-sheet (overlay-shell-scrim shell)))
  (raise-sheet shell)
  (when (overlay-shell-focus-p shell)
    (let ((focus-sheet (or (overlay-shell-focus-sheet shell) shell)))
      (setf (overlay-shell-previous-focus shell)
            (activate-sheet-input-focus focus-sheet))))
  (%overlay-shell-schedule-timeout shell)
  shell)

(defun hide-overlay-shell (shell)
  "Disown SHELL, restore the focus it replaced, and clear its active state."
  (check-type shell overlay-shell)
  (let ((was-active (overlay-shell-active-p shell))
        (parent (or (sheet-parent shell) (overlay-shell-parent-sheet shell)))
        (previous (overlay-shell-previous-focus shell))
        (scrim (overlay-shell-scrim shell)))
    (setf (overlay-shell-active-p shell) nil
          (overlay-shell-timeout-generation shell)
          (1+ (overlay-shell-timeout-generation shell)))
    (when (and was-active
               (overlay-shell-restore-focus-p shell)
               previous
               (sheet-grafted-p previous))
      (activate-sheet-input-focus previous))
    (when (and parent (eq (sheet-parent shell) parent))
      (sheet-disown-child parent shell))
    (when (and parent scrim (eq (sheet-parent scrim) parent))
      (sheet-disown-child parent scrim))
    (%overlay-shell-unregister shell parent)
    (setf (overlay-shell-parent-sheet shell) nil
          (overlay-shell-previous-focus shell) nil
          (overlay-shell-scrim shell) nil)
    (when (and was-active (overlay-shell-on-close shell))
      (funcall (overlay-shell-on-close shell) shell)))
  shell)

(defun reposition-overlay-shell (shell)
  "Recompute SHELL's size and position from its parent and anchor.

Call this after a window/parent resize.  Returns (values X Y DIRECTION FITS-P)
or NIL when the shell has no parent."
  (check-type shell overlay-shell)
  (let* ((parent (or (overlay-shell-parent-sheet shell)
                     (sheet-parent shell)))
         (parent-region (and parent (sheet-region parent)))
         (explicit-width (overlay-shell-width shell))
         (explicit-height (overlay-shell-height shell))
         (requirement (and parent
                           (or (null explicit-width)
                               (null explicit-height))
                           (compose-space shell)))
         (width (or explicit-width
                    (and requirement (space-requirement-width requirement))
                    (and (sheet-region shell)
                         (bounding-rectangle-width
                          (sheet-region shell)))))
         (height (or explicit-height
                     (and requirement (space-requirement-height requirement))
                     (and (sheet-region shell)
                          (bounding-rectangle-height
                           (sheet-region shell))))))
    (when (and parent parent-region (sheet-grafted-p shell)
               (realp width) (plusp width)
               (realp height) (plusp height))
      (let* ((width (round width))
             (height (round height))
             (requested-direction (overlay-shell-preferred-direction shell))
             (anchor (overlay-anchor-rectangle
                      parent (overlay-shell-anchor shell))))
        (when (and (null anchor) (not (eq requested-direction :center)))
          (error "Overlay shell ~s needs an anchor for direction ~s."
                 shell requested-direction))
        (multiple-value-bind (x y direction fits)
            (overlay-position parent-region anchor width height
                              :direction requested-direction
                              :gap (overlay-shell-gap shell)
                              :margin (overlay-shell-margin shell)
                              :align (overlay-shell-align shell))
          (resize-sheet shell width height)
          (move-sheet shell x y)
          (%overlay-shell-sync-scrim shell parent)
          (values x y direction fits))))))

(defmethod handle-event ((scrim overlay-scrim)
                         (event pointer-button-press-event))
  "A press on the scrim is outside the shell: dismiss or swallow it."
  (declare (ignore event))
  (let ((owner (overlay-scrim-owner scrim)))
    (when (and owner (overlay-shell-active-p owner)
               (overlay-shell-close-on-outside-click-p owner))
      (hide-overlay-shell owner)))
  t)

(defmethod (setf sheet-region) :after (region (parent sheet-multiple-child-mixin))
  "Keep registered overlay shells aligned when their owner pane resizes."
  (declare (ignore region))
  (dolist (shell (gethash parent *overlay-shell-parents*))
    (when (and (overlay-shell-active-p shell)
               (eq (sheet-parent shell) parent))
      (reposition-overlay-shell shell))))
