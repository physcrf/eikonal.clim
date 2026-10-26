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
      (setf w (ceiling w))
      (setf h (ceiling h))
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
