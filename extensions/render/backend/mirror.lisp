(in-package #:eikonal.clim.render)

(defclass image-mirror-mixin ()
  ((image
    :initform nil
    :accessor image-mirror-image)
   (dirty-region
    :type region
    :initform +nowhere+
    :accessor image-dirty-region)
   ;; Number of disjoint pieces collected in DIRTY-REGION since the region was
   ;; reset, see %NOTIFY-IMAGE-UPDATED.
   (dirty-pieces
    :initform 0
    :accessor image-dirty-pieces)
   (state
    :initform (aa:make-state)
    :reader image-mirror-state)
   (image-lock
    :initform (eikonal.clim.sys:make-lock "image"))))

(defgeneric mirror-image-scale (mirror)
  (:documentation
   "The ratio between physical image pixels and logical sheet coordinates.

The default is 1.0.  Backends which render natively at a device pixel ratio
override this; image allocation, clipping and drawing then happen in physical
pixels while the sheet keeps its logical coordinates.")
  (:method (mirror)
    (declare (ignore mirror))
    1.0))

(defmethod image-mirror-image ((sheet sheet))
  (when-let ((mirror (sheet-mirror sheet)))
    (image-mirror-image mirror)))

(defmethod (setf image-mirror-image) (image (sheet sheet))
  (when-let ((mirror (sheet-mirror sheet)))
    (setf (image-mirror-image mirror) image)))

(defmacro with-image-locked ((mirror) &body body)
  `(eikonal.clim.sys:with-lock-held ((slot-value ,mirror 'image-lock))
     ,@body))

;;; implementation

(defun %set-image-region (mirror region)
  (let ((image (image-mirror-image mirror)))
    (with-bounding-rectangle* (:width w :height h) region
      (let ((scale (or (mirror-image-scale mirror) 1.0)))
        (setf w (ceiling (* w scale))
              h (ceiling (* h scale))))
      (if (or (null image)
              (/= w (pattern-width image))
              (/= h (pattern-height image)))
          (%create-mirror-image mirror w h)
          image))))

(defmethod %create-mirror-image (mirror width height)
  (setf width (ceiling width))
  (setf height (ceiling height))
  (let ((new-image  (make-image width height)))
    (setf (image-mirror-image mirror) new-image
          (image-dirty-region mirror) +nowhere+)
    new-image))

(defparameter *dirty-region-piece-limit* 32
  "How many disjoint rectangles the dirty region of a mirror collects before it
is reduced to its bounding rectangle.

A region that collects many disjoint pieces is a STANDARD-RECTANGLE-SET, and
every further REGION-UNION copies the whole structure: drawing N sparse figures
allocates O(N^2). Reducing the region to its bounding rectangle keeps the
further unions small; uploading a larger area than needed is always safe.")

(defun %notify-image-updated (mirror region)
  (note-mirror-paint :notify mirror region)
  (let ((dirty (image-dirty-region mirror)))
    (setf (image-dirty-region mirror)
          (if (eq dirty +nowhere+)
              (progn (setf (image-dirty-pieces mirror) 0)
                     region)
              (let ((union (region-union dirty region)))
                ;; Note that a rectangle set is a BOUNDING-RECTANGLE as well,
                ;; so the check is for a composite REGION-SET.
                (if (and (typep union 'region-set)
                         (> (incf (image-dirty-pieces mirror))
                            *dirty-region-piece-limit*))
                    (progn (setf (image-dirty-pieces mirror) 0)
                           (bounding-rectangle union))
                    union))))))

;;; XXX: this is used for scroll
(defun %draw-image (target source x y width height to-x to-y)
  (with-image-locked (target)
    (let* ((src-image (image-mirror-image source))
           (dst-image (image-mirror-image target))
           (region (copy-image src-image x y width height dst-image to-x to-y)))
      (%notify-image-updated target region))))

(defun %fill-image-mask (mirror x1 y1 x2 y2 ink clip-region
                         stencil x-dest y-dest)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let ((region (fill-image-mask (pattern-array image) ink
                                     x1 y1 x2 y2 clip-region
                                     (pattern-array stencil)
                                     x-dest y-dest)))
        (%notify-image-updated mirror region)))))

(defun %fill-image (mirror x1 y1 x2 y2 ink clip-region)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let ((region (fill-image (pattern-array image)
                                ink x1 y1 x2 y2 clip-region)))
        (%notify-image-updated mirror region)))))

(defun %fill-paths (mirror paths transformation region ink)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let* ((state (image-mirror-state mirror))
             (region (aa-fill-paths image ink paths state transformation region)))
        (%notify-image-updated mirror region)))))

(defun %stroke-paths (medium mirror paths line-style transformation region ink)
  (with-image-locked (mirror)
    (when-let ((image (image-mirror-image mirror)))
      (let* ((state (image-mirror-state mirror))
             (region (aa-stroke-paths medium image ink paths line-style
                                      state transformation region)))
        (%notify-image-updated mirror region)))))

;;; ---------------------------------------------------------------------------
;;; Paint recorder (GE1.1, 2026-12-14)
;;; ---------------------------------------------------------------------------
;;;
;;; Ghost-class bugs live in the gap between two sets of rectangles: the regions
;;; the renderer was told changed (NOTIFY) and the region the staging step
;;; actually copied for the window (PRESENT).  During the 2026-12-14 ghost hunt
;;; every hypothesis needed hand-wrapping `%NOTIFY-IMAGE-UPDATED' and
;;; `CAPTURE-MIRROR-FRAME' and hand-diffing their logs.  This recorder keeps
;;; both sides in one bounded ring, off by default, so a single call can answer
;;; "what was painted but never presented".
;;;
;;; The recorder never changes the paint path: when `*PAINT-RECORDER-ENABLED-P*'
;;; is NIL the only cost is one global read.  Entries hold the mirror itself for
;;; aggregation; the eikonal report strips it before rendering.

(defparameter *paint-recorder-limit* 512
  "Maximum retained recorder entries.  Older entries are dropped first.")

(defvar *paint-recorder-enabled-p* nil
  "Recording is off unless a caller opts in (see PAINT-RECORDER-START).")

(defvar *paint-recorder-entries* nil
  "Newest-first entries, each a plist.  Bounded by *PAINT-RECORDER-LIMIT*.")

(defvar *paint-recorder-lock*
  (eikonal.clim.sys:make-lock "eikonal paint recorder")
  "Leaf lock: the recorder is never acquired before an image/staging lock.")

(defun paint-recorder-enabled-p ()
  "Is the paint recorder on?"
  *paint-recorder-enabled-p*)

(defun paint-recorder-start (&key (limit *paint-recorder-limit*))
  "Turn the paint recorder on, dropping old entries."
  (setf *paint-recorder-limit* (max 1 (or limit 512))
        *paint-recorder-enabled-p* t)
  (paint-recorder-clear)
  t)

(defun paint-recorder-stop ()
  "Turn the paint recorder off; retained entries stay until CLEAR."
  (setf *paint-recorder-enabled-p* nil)
  nil)

(defun paint-recorder-clear ()
  "Drop recorded entries."
  (eikonal.clim.sys:with-lock-held (*paint-recorder-lock*)
    (setf *paint-recorder-entries* nil))
  nil)

(defun %paint-recorder-region (region)
  "Region -> :everywhere or a rounded (x1 y1 x2 y2) bounding rectangle."
  (cond ((null region) nil)
        ((or (eq region eikonal.clim:+everywhere+)
             (eq region :everywhere))
         :everywhere)
        (t
         (multiple-value-bind (x1 y1 x2 y2)
             (ignore-errors (eikonal.clim:bounding-rectangle* region))
           (when (and x1 y1 x2 y2)
             (list (round x1) (round y1) (round x2) (round y2)))))))

(defun note-mirror-paint (kind mirror region &key fresh staged)
  "Record one paint decision for MIRROR.

KIND is :NOTIFY (the renderer was told REGION changed) or :PRESENT (the staging
step copied/staged REGION for the window).  FRESH means the presenter had no
valid frame; STAGED NIL means nothing was copied (the presenter already held a
frame, or there was no image)."
  (when *paint-recorder-enabled-p*
    (let ((entry (list :kind kind
                       :mirror mirror
                       :region (%paint-recorder-region region)
                       :fresh (and fresh t)
                       :staged (and staged t)
                       :at (get-internal-real-time)
                       :thread (or (ignore-errors
                                     (sb-thread:thread-name
                                      sb-thread:*current-thread*))
                                   "?"))))
      (eikonal.clim.sys:with-lock-held (*paint-recorder-lock*)
        (push entry *paint-recorder-entries*)
        (when (> (length *paint-recorder-entries*) *paint-recorder-limit*)
          (setf *paint-recorder-entries*
                (nbutlast *paint-recorder-entries*
                          (- (length *paint-recorder-entries*)
                             *paint-recorder-limit*)))))))
  nil)

(defun paint-recorder-entries (&key mirror kind (limit 256))
  "Newest-first recorded entries, filtered by MIRROR and/or KIND."
  (eikonal.clim.sys:with-lock-held (*paint-recorder-lock*)
    (let ((out '()))
      (dolist (entry *paint-recorder-entries*)
        (when (and (or (null mirror) (eq (getf entry :mirror) mirror))
                   (or (null kind) (eq (getf entry :kind) kind))
                   (< (length out) limit))
          (push entry out)))
      out)))
