(in-package #:eikonal.clim.render)

;;; Image

(defun draw-image* (medium image x y
                    &rest args
                    &key clipping-region transformation)
  (declare (ignorable clipping-region transformation args))
  (climi::with-drawing-options* (medium args)
    (draw-pattern* medium image x y)))

(eikonal.clim.internals::def-graphic-op draw-image* (image x y))

;;; Image operations

(defun make-image (width height)
  "Create an empty transparent image of size WIDTH x HEIGHT."
  ;; XXX something in text rendering depends image being transparent by
  ;; default. This should be fixed.
  (make-instance 'clime:image-pattern :array (make-argb-pixel-array width height)))

;;; Unsafe versions of COPY-IMAGE. Caller must ensure that all arguments are
;;; valid and arrays are of proper type.
(macrolet
    ((define-copy-image (name backwardp)
       `(progn
          (declaim (inline ,name))
          (defun ,name (src-array dst-array x1s y1s x1d y1d x2 y2)
            (declare (type image-index x1s y1s x1d y1d x2 y2)
                     (type argb-pixel-array src-array dst-array)
                     (optimize (speed 3)
                               #-ccl (safety 0)
                               #+ccl (safety 1)))
            (do-regions ((src-j dest-j y1s y1d y2)
                         (src-i dest-i x1s x1d x2)
                         ,@(when backwardp
                             `(:backward t)))
              (setf (aref dst-array dest-j dest-i)
                    (aref src-array src-j src-i)))))))
  (define-copy-image %copy-image nil)
  (define-copy-image %copy-image* t))

#+sbcl
(defun %copy-image-rows-same-array (array sx sy dx dy width height)
  "Copy a same-array region row-wise with REPLACE (memmove overlap semantics).

The pixel loops in %COPY-IMAGE/%COPY-IMAGE* stay as the portable fallback.
Within one row, SBCL's REPLACE moves overlapping ranges in the correct
direction, matching the old BACKWARD/FORWARD x-loop choice."
  (declare (type argb-pixel-array array)
           (type fixnum sx sy dx dy width height))
  (let ((storage (sb-ext:array-storage-vector array))
        (array-width (array-dimension array 1)))
    (declare (type fixnum array-width))
    (cond
      ((and (= sx dx) (= sy dy))
       nil)
      ((= sy dy)
       (dotimes (i height)
         (let ((row (* (+ sy i) array-width)))
           (replace storage storage
                    :start1 (+ row dx) :end1 (+ row dx width)
                    :start2 (+ row sx) :end2 (+ row sx width)))))
      ((> dy sy)
       ;; Moving down: copy bottom rows first.
       (loop for i fixnum from (1- height) downto 0
             do (let* ((src-row (* (+ sy i) array-width))
                       (dst-row (* (+ dy i) array-width)))
                  (replace storage storage
                           :start1 (+ dst-row dx) :end1 (+ dst-row dx width)
                           :start2 (+ src-row sx) :end2 (+ src-row sx width)))))
      (t
       ;; Moving up: copy top rows first.
       (dotimes (i height)
         (let* ((src-row (* (+ sy i) array-width))
                (dst-row (* (+ dy i) array-width)))
           (replace storage storage
                    :start1 (+ dst-row dx) :end1 (+ dst-row dx width)
                    :start2 (+ src-row sx) :end2 (+ src-row sx width))))))
    (values)))

;;; XXX: We should unify it with COPY-AREA and MEDIUM-COPY-AREA. That means that
;;; raster images should be mediums on their own rights (aren't they?).
(defun copy-image (src-image sx sy width height dst-image dx dy
                   &aux
                   (sx (round sx))
                   (sy (round sy))
                   (dx (round dx))
                   (dy (round dy))
                   (width (round width))
                   (height (round height))
                   (src-array (climi::pattern-array src-image))
                   (dst-array (climi::pattern-array dst-image)))
  "Copy SRC-IMAGE to DST-IMAGE region-wise. Both may be the same image."
  (unless (%check-coords src-array dst-array sx sy dx dy width height)
    (return-from copy-image +nowhere+))
  #+sbcl
  (when (eq src-array dst-array)
    (%copy-image-rows-same-array src-array sx sy dx dy width height)
    (return-from copy-image
      (make-rectangle* dx dy (+ dx width) (+ dy height))))
  (let ((max-x (+ dx width))
        (max-y (+ dy height)))
    (declare (fixnum max-x max-y))
    (cond ((not (eq src-array dst-array))
           #1=(%copy-image src-array dst-array sx sy dx dy max-x max-y))
          ((> sy dy) #1#)
          ((< sy dy) #2=(%copy-image* src-array dst-array sx sy dx dy max-x max-y))
          ((> sx dx) #1#)
          ((< sx dx) #2#)
          (t nil))
    (make-rectangle* dx dy max-x max-y)))

(macrolet
    ((define-blend-image (name backwardp)
       `(progn
          (declaim (inline ,name))
          (defun ,name (src-array dst-array x1s y1s x1d y1d x2 y2)
            (declare (type image-index x1s y1s x1d y1d x2 y2)
                     (type argb-pixel-array src-array dst-array)
                     (optimize (speed 3) (safety 0)))
            (do-regions ((src-j dest-j y1s y1d y2)
                         (src-i dest-i x1s x1d x2) ,@(when backwardp
                                                       `(:backward t)))
              (let-rgba ((r.fg g.fg b.fg a.fg) (aref src-array src-j src-i))
                (let-rgba ((r.bg g.bg b.bg a.bg) (aref dst-array dest-j dest-i))
                  (setf (aref dst-array dest-j dest-i)
                        (octet-blend-function* r.fg g.fg b.fg a.fg
                                               r.bg g.bg b.bg a.bg)))))))))
  (define-blend-image %blend-image nil)
  (define-blend-image %blend-image* t))

(defun blend-image (src-image sx sy width height dst-image dx dy
                    &aux
                    (sx (round sx))
                    (sy (round sy))
                    (dx (round dx))
                    (dy (round dy))
                    (width (round width))
                    (height (round height))
                    (src-array (climi::pattern-array src-image))
                    (dst-array (climi::pattern-array dst-image)))
  "Blend SRC-IMAGE into DST-IMAGE region-wise. Both may be the same image."
  (unless (%check-coords src-array dst-array sx sy dx dy width height)
    (return-from blend-image nil))
  (let ((max-x (+ dx width))
        (max-y (+ dy height)))
    (cond ((not (eq src-array dst-array))
           ;; Different arrays never overwrite the source while blending, so
           ;; the forward loop is always safe.  The old (T NIL) branch made a
           ;; separate-array blend at equal sx/sy/dx/dy a silent no-op.
           #1=(%blend-image src-array dst-array sx sy dx dy max-x max-y))
          ((eq src-array dst-array)
           #1#)
          ((> sy dy) #1#)
          ((< sy dy) #2=(%blend-image* src-array dst-array sx sy dx dy max-x max-y))
          ((> sx dx) #1#)
          ((< sx dx) #2#)
          (t nil))
    (make-rectangle* dx dy max-x max-y)))

(defun clone-image (image)
  (let ((src-array (climi::pattern-array image)))
    (declare (type argb-pixel-array src-array))
    (make-instance 'climi::%rgba-pattern :array (alexandria:copy-array src-array))))

(defun %constant-image-value (design &key opaque)
  "The ARGB value DESIGN paints on every pixel, or NIL when the design is not a
constant ink (its value depends on the pixel) or, when OPAQUE is true, when the
value would have to be blended with the destination."
  (loop while (indirect-ink-p design)
        do (setf design (indirect-ink-ink design)))
  (typecase design
    ((or color opacity climi::uniform-compositum)
     (let ((rgba (climi::%rgba-value design)))
       (when (or (not opaque) (= #xff (ldb (byte 8 24) rgba)))
         rgba)))
    (t nil)))

(defun %fill-image-constant (image-array value clipping-region x1 y1 x2 y2)
  "Fill the rectangle with the constant VALUE. Returns the painted region, or
NIL when the rectangle is not covered by CLIPPING-REGION and the caller has to
fall back to the per pixel loop."
  (let ((max-x (array-dimension image-array 1))
        (max-y (array-dimension image-array 0)))
    (clampf x1 0 max-x)
    (clampf y1 0 max-y)
    (clampf x2 0 max-x)
    (clampf y2 0 max-y)
    (setf x1 (floor x1) y1 (floor y1) x2 (ceiling x2) y2 (ceiling y2))
    (when (and clipping-region
               (not (eq clipping-region +everywhere+))
               (not (region-contains-region-p
                     clipping-region (make-rectangle* x1 y1 x2 y2))))
      (return-from %fill-image-constant nil))
    ;; A multidimensional array is not a SEQUENCE, so the rows are filled
    ;; through the underlying storage vector (a simple vector of the same
    ;; element type, indexed in row-major order).
    #+sbcl
    (let ((storage (sb-ext:array-storage-vector image-array)))
      (loop for y of-type image-index from y1 below y2
            for row of-type fixnum = (* y max-x)
            do (fill storage value :start (+ row x1) :end (+ row x2))))
    #-sbcl
    (loop for y of-type image-index from y1 below y2
          do (loop for x of-type image-index from x1 below x2
                   do (setf (aref image-array y x) value)))
    (make-rectangle* x1 y1 x2 y2)))

(defun fill-image (image-array design x1 y1 x2 y2 clipping-region)
  (declare #-ccl (type argb-pixel-array image-array)
           (type design design))
  ;; An opaque constant ink paints the same value on every pixel, so the
  ;; rectangle can be filled row by row instead of per pixel. The background of
  ;; a pane is painted like this on every repaint.
  (let ((value (%constant-image-value design :opaque t))
        (region nil))
    (if (and value
             (setf region (%fill-image-constant image-array value
                                                clipping-region x1 y1 x2 y2)))
        region
        (with-brushes (nil)
          (do-regions* ((dst-j dst-i x1 y1 x2 y2))
            (set-value dst-i dst-j))))))

(defun clear-image (image-array design x1 y1 x2 y2 clipping-region)
  (declare #-ccl (type argb-pixel-array image-array)
           (type design design))
  ;; CLEAR-IMAGE stores the value of the design verbatim, so any constant ink
  ;; (including a transparent one) can be written row by row.
  (let ((value (%constant-image-value design))
        (region nil))
    (if (and value
             (setf region (%fill-image-constant image-array value
                                                clipping-region x1 y1 x2 y2)))
        region
        (with-brushes (nil)
          (do-regions* ((dst-j dst-i x1 y1 x2 y2))
            (src-value dst-i dst-j))))))

(defun fill-image-mask (image-array design x1 y1 x2 y2 clipping-region
                        stencil-array stencil-dx stencil-dy)
  (declare (type argb-pixel-array image-array)
           (type design design)
           (type stencil-array stencil-array)
           (type image-index-displacement stencil-dx stencil-dy))
  (with-brushes (t)
    (do-regions* ((dst-j dst-i x1 y1 x2 y2))
      (set-value dst-i dst-j))))
