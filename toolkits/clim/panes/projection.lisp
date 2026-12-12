;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CG6.2: the projection pane lifecycle.
;;;
;;; CLIM does not know what a position is.  A projection pane only promises:
;;;
;;;   PROJECTION-REVISION         opaque token; CLIM only compares it
;;;   PROJECTION-LAYOUT           width/height -> layout object (pane caches it)
;;;   PROJECTION-CONTENT-REGION   pane-local content rectangle (NIL = whole pane)
;;;   PROJECTION-CARET-REGION     pane-local caret/IME anchor (NIL = none)
;;;   PROJECTION-DRAW             draw the content clipped to a region
;;;   PROJECTION-HIT-TEST         pane-local x/y -> interaction target or NIL
;;;   PROJECTION-POSITION-REGION  opaque position -> pane region
;;;   PROJECTION-ENSURE-VISIBLE   opaque position -> scroll delta (not applied here)
;;;
;;; The mixin adds one HANDLE-REPAINT method: when the revision changed it
;;; asks for a fresh layout and draws; when it did not change it falls through
;;; to the ordinary output-history replay.  REDISPLAY's public semantics are
;;; unchanged: a pane that does not inherit the mixin keeps incremental
;;; redisplay, and a mixin pane still records output normally.
;;; ---------------------------------------------------------------------------

(in-package #:eikonal.clim.internals)

(defclass projection-pane-mixin ()
  ((projection-layout :initform nil
                      :accessor projection-pane-layout)
   (projection-revision :initform :none
                        :accessor projection-pane-revision)
   (projection-content :initform nil
                       :accessor projection-pane-content)
   (projection-caret :initform nil
                     :accessor projection-pane-caret)))

(defgeneric projection-revision (pane)
  (:documentation "Opaque revision token; CLIM only compares it with EQL."))

(defgeneric projection-layout (pane width height)
  (:documentation "Compute and return the layout for WIDTH x HEIGHT.

The pane is the only owner of the layout object; CLIM does not build a
general-purpose layout engine."))

(defgeneric projection-content-region (pane)
  (:documentation "Pane-local content rectangle; NIL means the whole pane."))

(defgeneric projection-caret-region (pane)
  (:documentation "Pane-local caret/IME anchor rectangle; NIL means none."))

(defgeneric projection-draw (pane region)
  (:documentation "Draw PANE's content clipped to the pane-local REGION.

Called from HANDLE-REPAINT/REPAINT-REGION; not a place to enqueue damage."))

(defgeneric projection-hit-test (pane x y)
  (:documentation "Pane-local X/Y -> interaction target or NIL.

Geometry belongs to the application; CLIM only routes the target."))

(defgeneric projection-position-region (pane position)
  (:documentation "Opaque POSITION -> pane-local region, or NIL when unknown."))

(defgeneric projection-ensure-visible (pane position)
  (:documentation "Opaque POSITION -> scroll delta (DX DY), or NIL.

The pane does not write the scroll position; the caller applies the delta."))

;;; Defaults make the mixin harmless: a pane that has not implemented a
;;; method simply reports no projection state.
(defmethod projection-revision ((pane projection-pane-mixin)) nil)
(defmethod projection-layout ((pane projection-pane-mixin) width height)
  (declare (ignore pane width height))
  nil)
(defmethod projection-content-region ((pane projection-pane-mixin))
  (declare (ignore pane))
  nil)
(defmethod projection-caret-region ((pane projection-pane-mixin))
  (declare (ignore pane))
  nil)
(defmethod projection-draw ((pane projection-pane-mixin) region)
  (declare (ignore pane region))
  nil)
(defmethod projection-hit-test ((pane projection-pane-mixin) x y)
  (declare (ignore pane x y))
  nil)
(defmethod projection-position-region ((pane projection-pane-mixin) position)
  (declare (ignore pane position))
  nil)
(defmethod projection-ensure-visible ((pane projection-pane-mixin) position)
  (declare (ignore pane position))
  nil)

(defun projection-layout-valid-p (pane)
  (and (projection-pane-layout pane)
       (eql (projection-pane-revision pane)
            (projection-revision pane))))

(defun ensure-projection-layout (pane)
  "Recompute PANE's layout when its revision changed; return the layout."
  (unless (projection-layout-valid-p pane)
    (multiple-value-bind (width height)
        (bounding-rectangle-size (sheet-region pane))
      (setf (projection-pane-layout pane)
            (projection-layout pane width height)
            (projection-pane-revision pane)
            (projection-revision pane)
            (projection-pane-content pane)
            (projection-content-region pane)
            (projection-pane-caret pane)
            (projection-caret-region pane))))
  (projection-pane-layout pane))

(defmethod repaint-region ((pane projection-pane-mixin) region)
  "Damage-driven repaint of a projection pane: clipped direct draw.

This method only applies when the mixin precedes the output-recording classes
in the pane's class precedence list (declare it first in the superclass list).
An application that records its projection can instead leave this method out
and let the recording-stream method replay the history."
  (ensure-projection-layout pane)
  (projection-draw pane region))

(defmethod handle-repaint :around ((pane projection-pane-mixin) region)
  "Draw a changed projection; replay the unchanged one.

A layout is invalid when the width/height changed (RESIZE-SHEET clears the
cache) even if the application revision did not move; that case redraws too.
The revision comparison is the only invalidation key CLIM owns."
  (let ((revision (projection-revision pane)))
    (if (and (projection-layout-valid-p pane)
             (eql revision (projection-pane-revision pane)))
        (call-next-method)
        (progn
          (ensure-projection-layout pane)
          (repaint-decoration-layer pane region :layer :under)
          (projection-draw pane region)
          (repaint-decoration-layer pane region :layer :over)
          (repaint-overlay-layer pane region)))))

(defmethod resize-sheet :after ((pane projection-pane-mixin) width height)
  (declare (ignore width height))
  ;; Width/height is CLIM's invalidation key; the pane's own revision key
  ;; (document edit epoch, list contents, ...) remains the application's.
  (setf (projection-pane-layout pane) nil
        (projection-pane-revision pane) :none))

(defun projection-refresh (pane &key (erase t))
  "Repaint PANE through the damage queue; ERASE is passed to the queue."
  (damage-sheet pane (or (projection-content-region pane)
                         (sheet-region pane))
                :source :projection
                :erase erase))
