;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CG6.1: the pane-level damage queue.
;;;
;;; The windowing substrate already had four different repaint entry points
;;; (QUEUE-REPAINT, DISPATCH-REPAINT, REPAINT-SHEET and application-side
;;; pending flags).  CG6.1 does not add a fifth one: DAMAGE-SHEET is a thin
;;; coalescing API in front of the one damage queue implemented here, and
;;; QUEUE-REPAINT for STANDARD-REPAINTING-MIXIN feeds the same queue.
;;;
;;; Coordinate spaces are fixed and documented:
;;;
;;;   DAMAGE-SHEET         PANE-local region
;;;   REPAINT-SHEET-REGION SHEET-local region (same as REPAINT-SHEET)
;;;   REPAINT-REGION       SHEET-local region
;;;
;;; Damaging never draws.  Drawing happens only when FLUSH-DAMAGE runs, which
;;; the frame thread does (either from the queued DAMAGE-EVENT or, when it is
;;; already on the frame thread, directly).
;;;
;;; The drawing step is fixed too:
;;;
;;;   with-sheet-medium -> :record nil / buffered -> set clip -> erase
;;;     -> REPAINT-REGION -> flush
;;;
;;; The clip must be installed after :record nil (SHEET-MEDIUM answers with a
;;; different medium while recording; see the old application-side
;;; %CALL-WITH-PANE-CLIP for the pitfall this avoids).
;;; ---------------------------------------------------------------------------

(in-package #:eikonal.clim.internals)

;;; ---------------------------------------------------------------------------
;;; Damage objects and the queue

(defstruct (damage
            (:constructor %make-damage
                (region &key (space :pane) role revision source (erase t))))
  (region +nowhere+ :type region)
  ;; SPACE is debugging/assertion data only; it is not a public parameter.
  (space :pane)
  role
  revision
  source
  (erase t))

(defvar *sheet-damage* (make-hash-table :test #'eq :weakness :key)
  "PANE -> DAMAGE.  Only the frame thread removes entries.")

(defvar *sheet-damage-lock*
  (eikonal.clim.sys:make-lock "CLIM sheet damage queue")
  "Protects *SHEET-DAMAGE* and *DAMAGE-EVENT-PENDING*; cross-thread write path.")

(defvar *damage-role* nil
  "Role list of the damage currently being flushed; NIL outside FLUSH-DAMAGE.")

(defun current-damage-role ()
  "The role list of the damage being painted, or NIL.

A pane that needs a different paint path for a whole-pane refresh (rather than
a clipped partial draw) can test this inside REPAINT-REGION."
  *damage-role*)

(defvar *damage-event-pending* (make-hash-table :test #'eq :weakness :key)
  "MIRRORED-ANCESTOR -> T while one DAMAGE-EVENT for it is still queued.")

(define-event-class damage-event (standard-event) ()
  (:documentation "Private wake-up for the frame thread; carries no region."))

(defun %damage-root (sheet)
  (or (ignore-errors (sheet-mirrored-ancestor sheet)) sheet))

(defun sheet-damage-region (sheet)
  "Pending damage region for SHEET in SHEET-local coordinates, or +NOWHERE+."
  (eikonal.clim.sys:with-lock-held (*sheet-damage-lock*)
    (if-let ((entry (gethash sheet *sheet-damage*)))
      (damage-region entry)
      +nowhere+)))

(defgeneric note-damage-queued (sheet)
  (:documentation "Called after a DAMAGE-EVENT was queued for SHEET's root.

The CLIM frames layer specializes this on a top-level sheet to wake a frame
blocked in its input wait (the event queue itself does not interrupt SDL)."))

(defmethod note-damage-queued ((sheet t))
  (declare (ignore sheet))
  nil)

(defun %queue-damage (sheet region &key role revision source (erase t))
  "Coalesce REGION into SHEET's pending damage and wake the frame thread.

SHEET may be any sheet (usually a pane).  REGION is SHEET-local.  This is the
only queue; QUEUE-REPAINT (STANDARD-REPAINTING-MIXIN) and DAMAGE-SHEET both
end up here.  No MEDIUM-DRAW-* call happens on this path, so a worker thread
may call it."
  (when (and sheet region (not (region-equal region +nowhere+)))
    (let ((root (%damage-root sheet)))
      (eikonal.clim.sys:with-lock-held (*sheet-damage-lock*)
        (let ((entry (gethash sheet *sheet-damage*)))
          (if entry
              (progn
                (setf (damage-region entry)
                      (region-union (damage-region entry) region))
                (when role
                  (pushnew role (damage-role entry) :test #'eq))
                (when source
                  (pushnew source (damage-source entry) :test #'eq))
                (setf (damage-revision entry) revision
                      (damage-erase entry) (or (damage-erase entry) erase)))
              (setf entry (%make-damage region
                                        :space :pane
                                        :role (and role (list role))
                                        :revision revision
                                        :source (and source (list source))
                                        :erase erase)
                    (gethash sheet *sheet-damage*) entry))))
        ;; One wake-up per mirrored ancestor is enough; QUEUE-EVENT on the
        ;; root sheet means the ordinary frame event loop consumes it.
        (unless (gethash root *damage-event-pending*)
          (setf (gethash root *damage-event-pending*) t)
          (handler-case
              (progn
                (queue-event root (make-instance 'damage-event :sheet root))
                ;; Wake a frame blocked in its input wait.  The hook lives in
                ;; the CLIM frames layer; SILEX only knows it exists.
                (note-damage-queued root))
            (error ()
              ;; A mute/uninput sheet cannot be woken; the damage stays
              ;; pending and a later FLUSH-DAMAGE picks it up.
              (remhash root *damage-event-pending*)))))
    region))

;;; QUEUE-REPAINT is the pre-existing contract; for STANDARD-REPAINTING-MIXIN
;;; it now feeds the same queue.  IMMEDIATE-REPAINTING-MIXIN keeps its
;;; "dispatch now" meaning (its QUEUE-REPAINT method delegates to
;;; DISPATCH-REPAINT in repaint.lisp).
(defmethod queue-repaint ((sheet standard-repainting-mixin) (region region))
  (%queue-damage sheet region :source :queue-repaint))

(defun damage-sheet (sheet region &key role revision source (erase t))
  "Queue a SHEET-local REGION for repaint.

This is a thin coalescing API; it does not draw.  ROLE/REVISION/SOURCE are
debugging and decoration metadata.  ERASE defaults to true and means \"erase
the damaged rectangle to the medium background before repainting it\"."
  (%queue-damage sheet region :role role :revision revision :source source
                               :erase erase))

;;; ---------------------------------------------------------------------------
;;; The paint lock
;;;
;;; One recursive lock per sheet.  FLUSH-DAMAGE takes it around each sheet it
;;; repaints, so a worker that still draws directly (the streaming chat path)
;;; must take the same lock.  Locks are never nested across panes.

(defvar *pane-paint-locks* (make-hash-table :test #'eq :weakness :key))

(defvar *pane-paint-locks-lock*
  (eikonal.clim.sys:make-lock "CLIM pane paint locks"))

(defun pane-paint-lock (sheet)
  "The recursive paint lock for SHEET; created on first use."
  (eikonal.clim.sys:with-lock-held (*pane-paint-locks-lock*)
    (or (gethash sheet *pane-paint-locks*)
        (setf (gethash sheet *pane-paint-locks*)
              (eikonal.clim.sys:make-recursive-lock "CLIM pane paint")))))

(defmacro with-pane-paint-lock ((sheet) &body body)
  "Run BODY while holding SHEET's paint lock (recursive, per-sheet)."
  (let ((sheet-var (gensym "SHEET")))
    `(let ((,sheet-var ,sheet))
       (if (typep ,sheet-var 'sheet)
           (eikonal.clim.sys:with-recursive-lock-held
               ((pane-paint-lock ,sheet-var))
             ,@body)
           (progn ,@body)))))

;;; ---------------------------------------------------------------------------
;;; Repainting one region

(defun %damage-margin-region (sheet region)
  "Give REGION the historical one-pixel margin and clip it to SHEET.

The margin is not cosmetic: the background rectangle below extends one pixel
past the right/bottom edge of REGION, and the paint code redraws those pixels
only when they are still inside the clip.  Losing the margin leaves either a
one-pixel residue or a clipped anti-aliasing edge."
  (multiple-value-bind (x1 y1 x2 y2) (bounding-rectangle* region)
    (let ((region (make-bounding-rectangle (- x1 1) (- y1 1) (+ x2 1) (+ y2 1))))
      (region-intersection region (sheet-region sheet)))))

(defun %damage-erase (sheet medium region)
  "Fill REGION's bounding rectangle with the medium background."
  (multiple-value-bind (x1 y1 x2 y2) (bounding-rectangle* region)
    (let ((ink (or (ignore-errors
                    (compose-over (medium-background medium) +black+))
                   +white+)))
      ;; The fill is half-open on this backend; extend right/bottom by one
      ;; pixel and let the clip discard anything outside REGION.
      (draw-rectangle* sheet x1 y1 (1+ x2) (1+ y2) :filled t :ink ink))))

(defgeneric repaint-region (sheet region)
  (:documentation "Paint SHEET's content clipped to REGION (sheet-local).

The default delegates to HANDLE-REPAINT.  CLIM's output recording streams add
a method that replays the output history; a projection pane may override it
with a direct clipped draw."))

(defmethod repaint-region ((sheet basic-sheet) region)
  (handle-repaint sheet region))

(defgeneric repaint-decoration-layer (sheet region &key layer)
  (:documentation "Paint SHEET's transient decoration layer clipped to REGION.

The damage queue calls this after REPAINT-REGION so content is restored before
the decoration is composited on top.  CLIM's decoration module adds the method;
the default is empty."))

(defmethod repaint-decoration-layer ((sheet t) region &key layer)
  (declare (ignore sheet region layer))
  nil)

(defun %repaint-with-medium (sheet region erase)
  (let ((medium (ignore-errors (sheet-medium sheet))))
    (if (null medium)
        (repaint-region sheet region)
        (with-sheet-medium (medium sheet)
          (let ((old-clip (medium-clipping-region medium)))
            (unwind-protect
                 (progn
                   ;; Clip after the :record nil medium binding.
                   (setf (medium-clipping-region medium) region)
                   (when erase
                     (%damage-erase sheet medium region))
                   (with-output-buffered (medium)
                     (repaint-decoration-layer sheet region :layer :under)
                     (repaint-region sheet region)
                     (repaint-decoration-layer sheet region :layer :over)
                     (repaint-overlay-layer sheet region)))
              (setf (medium-clipping-region medium) old-clip)))))))

(defgeneric repaint-sheet-region (sheet region &key erase)
  (:documentation "Synchronously repaint one SHEET-local REGION; frame thread only.

Does: with-sheet-medium -> buffered -> :record nil -> set clip -> erase ->
REPAINT-REGION.  The region gets the historical one-pixel margin."))

(defmethod repaint-sheet-region ((sheet t) region &key (erase t))
  (let* ((region (%damage-margin-region sheet region))
         (visible (ignore-errors (sheet-visible-region sheet)))
         (region (if visible (region-intersection region visible) region)))
    (unless (or (region-equal region +nowhere+)
                (null region))
      (%repaint-with-medium sheet region erase)
      t)))

;;; ---------------------------------------------------------------------------
;;; Drawing-time clipping helper
;;;
;;; Applications that need a temporary clip for a composition/decorative pass
;;; must not reach into WITH-SHEET-MEDIUM + MEDIUM-CLIPPING-REGION themselves.
;;; This is the public, sheet-level entry point; it restores the old clip even
;;; on a non-local exit and keeps the "medium after :record nil" pitfall in one
;;; place.

(defun call-with-drawing-clip (sheet region continuation &key (intersect t))
  (let ((medium (and (typep sheet 'sheet-with-medium-mixin)
                     (ignore-errors (sheet-medium sheet)))))
    (if (null medium)
        (funcall continuation)
        (with-sheet-medium (medium sheet)
          (let* ((old (medium-clipping-region medium))
                 (region (if intersect
                             (region-intersection old region)
                             region)))
            (unwind-protect
                 (progn
                   (setf (medium-clipping-region medium) region)
                   (funcall continuation))
              (setf (medium-clipping-region medium) old)))))))

(defmacro with-drawing-clip ((sheet region &key (intersect t)) &body body)
  "Run BODY with SHEET's drawing medium clipped to REGION.
INTERSECT (default T) also keeps the previous clip; NIL replaces it."
  (let ((fun (gensym "CONT")))
    `(flet ((,fun () ,@body))
       (declare (dynamic-extent (function ,fun)))
       (call-with-drawing-clip ,sheet ,region (function ,fun)
                               :intersect ,intersect))))

;;; ---------------------------------------------------------------------------
;;; Flushing

(defun %collect-damage (root)
  (eikonal.clim.sys:with-lock-held (*sheet-damage-lock*)
    (remhash root *damage-event-pending*)
    (let ((items '())
          (sheets '()))
      (maphash (lambda (sheet damage)
                 (when (eq (%damage-root sheet) root)
                   (push (cons sheet damage) items)
                   (push sheet sheets)))
               *sheet-damage*)
      (dolist (sheet sheets)
        (remhash sheet *sheet-damage*))
      (nreverse items))))

(defgeneric flush-damage (target)
  (:documentation "Consume pending damage for TARGET (a sheet or an application frame).

Draws on the frame thread.  A worker thread only calls DAMAGE-SHEET; it never
flushes.  The CLIM frames layer adds a method for APPLICATION-FRAME."))

(defmethod flush-damage ((sheet sheet))
  (let ((root (%damage-root sheet)))
    (dolist (pair (%collect-damage root))
      (let ((pane (car pair))
            (damage (cdr pair)))
        (when (and (ignore-errors (sheet-grafted-p pane))
                   (ignore-errors (sheet-viewable-p pane)))
          (let ((region (region-intersection (damage-region damage)
                                             (sheet-region pane))))
            (unless (region-equal region +nowhere+)
              (with-pane-paint-lock (pane)
                (let ((*damage-role* (damage-role damage)))
                  (repaint-sheet-region pane region
                                        :erase (damage-erase damage)))))))))
    t))

(defmethod handle-event ((sheet standard-sheet-input-mixin)
                         (event damage-event))
  (declare (ignore event))
  (flush-damage sheet))

(defmethod handle-event ((sheet basic-sheet) (event damage-event))
  (declare (ignore event))
  (flush-damage sheet))
