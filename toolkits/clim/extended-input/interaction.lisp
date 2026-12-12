;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CG6.4: transient interaction targets.
;;;
;;; A presentation is an object-level, recorded interaction (link, block,
;;; formula, menu item).  A caret, a table cell, a token or a form field is
;;; positional and transient: it must not enter the output history.  An
;;; INTERACTION-TARGET is the opaque value a pane returns for a position; the
;;; pane supplies geometry and semantics, CLIM only routes.
;;;
;;; Routing priority (kept in DISPATCH-INTERACTION-TARGET):
;;;
;;;   1. target carries a presentation -> :PRESENTATION (the caller runs the
;;;      normal translator, so a link inside text is not stolen by the text);
;;;   2. otherwise DISPATCH-TARGET-GESTURE (pane command layer);
;;;   3. :PASSTHROUGH -> the old presentation/pointer path.
;;;
;;; A target never stores two coordinate systems.  REGION is pane-local; a
;;; caller that needs sheet coordinates transforms it once.
;;; ---------------------------------------------------------------------------

(in-package #:eikonal.clim.internals)

(defstruct (interaction-target
            (:constructor make-interaction-target
                (&key type value region capabilities revision presentation)))
  ;; Application-defined kind, e.g. :GAP, :CELL, :TOKEN, :FIELD.
  (type nil)
  ;; Opaque application value (position, cell id, field id, ...).
  (value nil)
  ;; Pane-local region; NIL means "the pane decides".
  (region nil)
  ;; Application-defined capability set; CLIM does not interpret it.
  (capabilities nil)
  ;; Opaque revision; CLIM only compares it for debugging/caching.
  (revision nil)
  ;; Optional presentation: when present the presentation translator wins.
  (presentation nil))

(defgeneric dispatch-target-gesture (pane target gesture)
  (:documentation "Handle GESTURE on TARGET; return :HANDLED or :PASSTHROUGH.

The pane owns the semantics (move the caret, select a cell, ...).  CLIM does
not call this when the target carries a presentation."))

(defmethod dispatch-target-gesture ((pane t) (target interaction-target) gesture)
  (declare (ignore pane target gesture))
  :passthrough)

(defun interaction-target-at (pane x y)
  "The pane's interaction target at pane-local X/Y, or NIL.

This is PROJECTION-HIT-TEST plus a type check so a pane cannot accidentally
return a raw position where CLIM expects a target."
  (let ((target (projection-hit-test pane x y)))
    (if (or (null target) (interaction-target-p target))
        target
        nil)))

(defun interaction-target-region-in-sheet (pane target)
  "TARGET's pane-local region transformed into PANE's mirrored ancestor.

Returns NIL when the target has no region.  The target itself never stores
sheet coordinates."
  (let ((region (interaction-target-region target)))
    (when (and region (sheet-mirrored-ancestor pane))
      (transform-region (sheet-delta-transformation pane
                                                   (sheet-mirrored-ancestor pane))
                        region))))

(defun dispatch-interaction-target (pane target gesture)
  "Route GESTURE for TARGET.

Returns :PRESENTATION when the target carries a presentation (the caller must
run the normal translator), otherwise the pane's DISPATCH-TARGET-GESTURE
result (:HANDLED or :PASSTHROUGH).  NIL target returns :PASSTHROUGH."
  (cond
    ((null target) :passthrough)
    ((interaction-target-presentation target) :presentation)
    (t (dispatch-target-gesture pane target gesture))))
