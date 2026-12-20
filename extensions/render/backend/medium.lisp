(in-package #:eikonal.clim.render)

(defclass render-medium-mixin (ttf-medium-mixin basic-medium)
  ((%buffer% ;; stores the drawn string glyph ids.
    :initform (make-array 1024
                          :element-type 'eikonal.clim.truetype::glyph-code
                          :adjustable nil
                          :fill-pointer nil)
    :accessor render-medium-%buffer%
    :type (simple-array eikonal.clim.truetype::glyph-code))
   (%affine-glyph-cache
    :initform (make-hash-table :test #'eq)
    :reader %affine-glyph-cache)))

(defun medium-image-scale (medium)
  "Physical pixels per logical unit for the image MEDIUM draws into."
  (let* ((sheet (medium-sheet medium))
         (mirror (and sheet (sheet-mirror sheet))))
    (or (and mirror (mirror-image-scale mirror)) 1.0)))

(defun medium-image-scale-1-p (scale)
  (<= (abs (- (float scale 1.0) 1.0)) 1.0e-6))

(defmethod medium-device-transformation ((medium render-medium-mixin))
  (let ((transformation (call-next-method))
        (scale (medium-image-scale medium)))
    (if (medium-image-scale-1-p scale)
        transformation
        (compose-transformations
         (make-scaling-transformation scale scale)
         transformation))))

(defmethod medium-native-transformation ((medium render-medium-mixin))
  (let ((transformation (call-next-method))
        (scale (medium-image-scale medium)))
    (if (medium-image-scale-1-p scale)
        transformation
        (compose-transformations
         (make-scaling-transformation scale scale)
         transformation))))

(defmethod medium-device-region ((medium render-medium-mixin))
  (let ((sheet (medium-sheet medium))
        (scale (medium-image-scale medium)))
    (if (medium-image-scale-1-p scale)
        (call-next-method)
        (let* ((own (transform-region
                     (compose-transformations
                      (medium-device-transformation medium)
                      (medium-transformation medium))
                     (medium-clipping-region medium))))
          (if sheet
              (region-intersection
               (transform-region (make-scaling-transformation scale scale)
                                 (sheet-device-region sheet))
               own)
              own)))))

(defmethod medium-native-region ((medium render-medium-mixin))
  (let ((scale (medium-image-scale medium)))
    (if (medium-image-scale-1-p scale)
        (call-next-method)
        (transform-region (make-scaling-transformation scale scale)
                          (call-next-method)))))

(defun glyph-codes-buffer (medium length)
  (let ((buffer (render-medium-%buffer% medium)))
    (when (< (length (the (simple-array eikonal.clim.truetype::glyph-code)
                          (render-medium-%buffer% medium)))
             length)
      (setf buffer (make-array length
                               :element-type 'eikonal.clim.truetype::glyph-code
                               :adjustable nil :fill-pointer nil)
            (render-medium-%buffer% medium) buffer))
    buffer))

(defun %medium-stroke-paths (medium paths)
  (when-let ((mirror (medium-drawable medium)))
    (%stroke-paths medium mirror paths
                   (medium-line-style medium)
                   (medium-device-transformation medium)
                   (medium-device-region medium)
                   (transform-region (medium-native-transformation medium)
                                     (medium-ink medium)))))

(defun %medium-fill-paths (medium paths)
  (when-let ((mirror (medium-drawable medium)))
    (%fill-paths mirror paths
                 (medium-device-transformation medium)
                 (medium-device-region medium)
                 (transform-region (medium-native-transformation medium)
                                   (medium-ink medium)))))

(defun %medium-draw-image (target source x y width height to-x to-y)
  (%draw-image target source
               (round x) (round y)
               (round width) (round height)
               (round to-x) (round to-y)))

;;; XXX: used only for medium-draw-text* for now.
(defun %medium-fill-image-mask (medium mask-image x1 y1 x2 y2 mask-dx mask-dy)
  (when-let ((mirror (medium-drawable medium)))
    (%fill-image-mask mirror x1 y1 x2 y2
                      (transform-region (medium-native-transformation medium)
                                        (medium-ink medium))
                      (medium-device-region medium)
                      ;; Stencil
                      mask-image (floor mask-dx) (floor mask-dy))))

(defun %medium-fill-image (medium x1 y1 x2 y2)
  (when-let ((mirror (medium-drawable medium)))
    (%fill-image mirror x1 y1 x2 y2
                 (transform-region (medium-native-transformation medium)
                                   (medium-ink medium))
                 (medium-device-region medium))))

(defun %image-pattern-clip-rect (clip x1 y1 x2 y2)
  "The integer pixel rectangle of [X1,X2)x[Y1,Y2) inside device CLIP.

For a rectangular clip this uses the same integer containment as the
per-pixel path: a pixel at integer X is inside when clip-x1 <= X < clip-x2.
Returns NIL when CLIP could cut the rectangle in a shape this fast path
cannot express row-wise."
  (cond
    ((eq clip +everywhere+)
     (values x1 y1 x2 y2))
    ((typep clip 'eikonal.clim:rectangle)
     (multiple-value-bind (cx1 cy1 cx2 cy2)
         (bounding-rectangle* clip)
       (values (max x1 (ceiling cx1))
               (max y1 (ceiling cy1))
               (min x2 (ceiling cx2))
               (min y2 (ceiling cy2)))))
    ((region-contains-region-p clip (make-rectangle* x1 y1 x2 y2))
     (values x1 y1 x2 y2))
    (t
     (values nil nil nil nil))))

(defun %image-array-region-opaque-p (array sx sy width height)
  (declare (type argb-pixel-array array)
           (type fixnum sx sy width height)
           (optimize (speed 3) (safety 0)))
  (loop for y fixnum from sy below (+ sy height)
        do (loop for x fixnum from sx below (+ sx width)
                 do (unless (= (logand (aref array y x) #xff000000)
                               #xff000000)
                      (return-from %image-array-region-opaque-p nil))))
  t)

(defun %medium-draw-image-pattern (medium pattern x y)
  "Fast path for a plain IMAGE-PATTERN at an integrally rounded destination.

Return true when the draw was handled (including a completely clipped
rectangle); return NIL to let MEDIUM-DRAW-PATTERN* take the generic path for
transformed patterns, non-identity sheet transformations, rotated patterns or
non-rectangular clips."
  (when (and (medium-drawable medium)
             (typep pattern 'clime:image-pattern)
             (identity-transformation-p (medium-transformation medium))
             (identity-transformation-p (medium-native-transformation medium))
             (identity-transformation-p (medium-device-transformation medium)))
    (let* ((source (climi::pattern-array pattern))
           (width (array-dimension source 1))
           (height (array-dimension source 0))
           (dx (floor (+ x 0.5)))
           (dy (floor (+ y 0.5)))
           (x1 dx) (y1 dy) (x2 (+ dx width)) (y2 (+ dy height)))
      (when (and (plusp width) (plusp height))
        (multiple-value-bind (cx1 cy1 cx2 cy2)
            (%image-pattern-clip-rect (medium-device-region medium)
                                       x1 y1 x2 y2)
          (if (or (null cx1) (null cy1) (null cx2) (null cy2))
              ;; A non-rectangular clip (or one that is not known to contain
              ;; the whole rectangle) cannot be honoured row-wise here.
              nil
              (progn
                (when (and (< cx1 cx2) (< cy1 cy2))
                  (let ((mirror (medium-drawable medium)))
                    (with-image-locked (mirror)
                      (let ((image (image-mirror-image mirror)))
                        (when image
                          (let* ((target (climi::pattern-array image))
                                 (target-width (array-dimension target 1))
                                 (target-height (array-dimension target 0))
                                 (cx1 (max cx1 0))
                                 (cy1 (max cy1 0))
                                 (cx2 (min cx2 target-width))
                                 (cy2 (min cy2 target-height)))
                            (when (and (< cx1 cx2) (< cy1 cy2))
                              (let* ((sx (- cx1 x1))
                                     (sy (- cy1 y1))
                                     (width (- cx2 cx1))
                                     (height (- cy2 cy1))
                                     (region
                                       (if (%image-array-region-opaque-p
                                            source sx sy width height)
                                           (copy-image pattern sx sy width height
                                                       image cx1 cy1)
                                           (blend-image pattern sx sy width height
                                                        image cx1 cy1))))
                                (when region
                                  (%notify-image-updated mirror region))))))))))
                t)))))))

;;; standard medium protocol

(defmethod medium-clear-area ((medium render-medium-mixin) x1 y1 x2 y2)
  ;; The mirror's image is indexed in device coordinates, while the arguments
  ;; are the sheet's own: without the device transformation a pane that is not
  ;; at its mirror's origin gets its area cleared somewhere else - 29 pixels up
  ;; for the editor's text pane, which wiped the bottom of the line above.
  (when-let* ((mirror (medium-drawable medium))
              (image (image-mirror-image mirror)))
    (climi::with-transformed-positions* ((medium-device-transformation medium)
                                         x1 y1 x2 y2)
      (when (< x2 x1) (rotatef x2 x1))
      (when (< y2 y1) (rotatef y2 y1))
      (clear-image (pattern-array image)
                   (medium-background medium)
                   x1 y1 x2 y2
                   (medium-device-region medium)))))

(defun %polygon-path (points)
  (let ((path (make-path (first (first points)) (second (first points)))))
    (dolist (point (rest points))
      (line-to path (first point) (second point)))
    (close-path path)
    path))

(defun %axis-aligned-rectangle-stroke-paths (line-style medium x1 y1 x2 y2)
  "The exact two miter-stroke contours for an axis-aligned rectangle, or NIL.

The generic stroke offsetter (and its miter intersection math) reduces a
closed axis-aligned rectangle with a miter joint to the two polygons below.
Returning those directly keeps the same AA polygon but skips the offsetter;
non-miter joints, dashes, inverted coordinates or very thick borders fall
back to the generic path."
  (when (and (<= x1 x2) (<= y1 y2)
             (> x2 x1) (> y2 y1)
             (null (line-style-effective-dashes line-style medium))
             (eq (line-style-joint-shape line-style) :miter))
    (let* ((thickness (max 1 (line-style-effective-thickness line-style medium)))
           (half (/ thickness 2.0))
           (width (- x2 x1))
           (height (- y2 y1)))
      (when (and (< thickness width) (< thickness height))
        (list
         (%polygon-path
          (list (list (- x2 half) y2)
                (list x2 (- y2 half))
                (list x1 (- y2 half))
                (list (+ x1 half) y2)
                (list (+ x1 half) y1)
                (list x1 (+ y1 half))
                (list x2 (+ y1 half))
                (list (- x2 half) y1)))
         (%polygon-path
          (list (list (+ x2 half) (- y1 half))
                (list (- x1 half) (- y1 half))
                (list (- x1 half) (+ y2 half))
                (list (+ x2 half) (+ y2 half)))))))))

(defmethod medium-draw-rectangle* ((medium render-medium-mixin) x1 y1 x2 y2 filled)
  (let* ((transformation (medium-device-transformation medium))
         (fast-paths (and (not filled)
                          (%axis-aligned-rectangle-stroke-paths
                           (medium-line-style medium) medium x1 y1 x2 y2))))
    (cond
      ((and filled (rectilinear-transformation-p transformation))
       (climi::with-transformed-positions* (transformation x1 y1 x2 y2)
         (when (< x2 x1) (rotatef x2 x1))
         (when (< y2 y1) (rotatef y2 y1))
         (%medium-fill-image medium x1 y1 x2 y2)))
      (fast-paths
       (%medium-fill-paths medium fast-paths))
      (t
       (%medium-stroke-paths medium (let ((path (make-path x1 y1)))
                                      (line-to path x2 y1)
                                      (line-to path x2 y2)
                                      (line-to path x1 y2)
                                      (close-path path)
                                      (list path)))))))

(defmethod eikonal.clim.internals::medium-draw-pattern*
    ((medium render-medium-mixin) pattern x y)
  "Draw a plain image-pattern by blending its pixels directly.

The generic basic-medium method wraps the pattern in a translation and
fills a rectangle through the per-pixel design-ink dispatcher even when the
renderer could copy/blend the RGBA array directly.  Screen-sized images
(the 954x658 Figure 4) spent hundreds of milliseconds there.  This primary
method handles the common untransformed case: opaque regions use COPY-IMAGE,
translucent regions use BLEND-IMAGE, preserving alpha compositing and the
device clip; every other pattern goes through CALL-NEXT-METHOD."
  (unless (%medium-draw-image-pattern medium pattern x y)
    (call-next-method)))

(defmethod medium-draw-polygon* ((medium render-medium-mixin) coord-seq closed filled)
  (let ((x (elt coord-seq 0))
        (y (elt coord-seq 1)))
    (let ((path (make-path x y)))
      (do ((v 2 (+ 2 v)))
          ((>= v (length coord-seq)))
        (let ((x (elt coord-seq v))
              (y (elt coord-seq (1+ v))))
          (line-to path x y)))
      (when closed
        (close-path path))
      (if filled
          (%medium-fill-paths medium (list path))
          (%medium-stroke-paths medium (list path))))))

(defun %axis-aligned-line-stroke-path-p (line-style medium x1 y1 x2 y2)
  "The exact butt-capped stroke polygon for an axis-aligned line, or NIL.

STROKE-PATH turns a horizontal/vertical butt-capped, undashed segment into a
rectangle.  Building that rectangle directly lets AA-FILL-PATHS rasterize the
same polygon without the generic stroke offsetter; any other cap/dash/shape
returns NIL and keeps the old path."
  (when (and (or (= y1 y2) (= x1 x2))
             (not (and (= y1 y2) (= x1 x2)))
             (null (line-style-effective-dashes line-style medium))
             (member (line-style-cap-shape line-style) '(:butt :no-end-point)))
    (let* ((half (/ (max 1 (line-style-effective-thickness line-style medium)) 2.0))
           (horizontal-p (= y1 y2))
           (left (if horizontal-p (min x1 x2) (- x1 half)))
           (right (if horizontal-p (max x1 x2) (+ x1 half)))
           (top (if horizontal-p (- y1 half) (min y1 y2)))
           (bottom (if horizontal-p (+ y1 half) (max y1 y2)))
           (path (make-path left top)))
      (line-to path right top)
      (line-to path right bottom)
      (line-to path left bottom)
      (close-path path)
      path)))

(defmethod medium-draw-line* ((medium render-medium-mixin) x1 y1 x2 y2)
  (let ((line-style (medium-line-style medium)))
    (let ((path (%axis-aligned-line-stroke-path-p line-style medium x1 y1 x2 y2)))
      (if path
          (%medium-fill-paths medium (list path))
          (let ((path (make-path x1 y1)))
            (line-to path x2 y2)
            (%medium-stroke-paths medium (list path)))))))

(defmethod medium-draw-point* ((medium render-medium-mixin) x y)
  (let* ((line-style (medium-line-style medium))
         (thickness (line-style-effective-thickness line-style medium))
         (path (arc x y (max 1 (/ thickness 2)) pi (+ pi (* 2 pi)))))
    (%medium-fill-paths medium (list path))))

#+ (or)
(defun render-draw-circle*
    (medium center-x center-y radius start-angle end-angle filled)
  (let ((path (arc center-x center-y radius (+ pi start-angle) (+ pi end-angle))))
    (if filled
        (%medium-fill-paths medium (list path))
        (%medium-stroke-paths medium (list path)))))

(defmethod medium-draw-ellipse* ((medium render-medium-mixin) center-x center-y
                                 radius-1-dx radius-1-dy
                                 radius-2-dx radius-2-dy
                                 start-angle end-angle filled
                                 &aux (el (make-ellipse*
                                           center-x center-y
                                           radius-1-dx radius-1-dy
                                           radius-2-dx radius-2-dy
                                           :start-angle start-angle
                                           :end-angle end-angle)))
  (when (region-equal el +nowhere+)
    (return-from medium-draw-ellipse*))
  (multiple-value-bind (cx cy hx hy theta)
      (climi::ellipse-simplified-representation el)
    (declare (ignorable cx cy))
    (let* ((sa (- (* 2 pi) end-angle theta))
           (dalpha (- end-angle start-angle))
           (path (ellipse-arc center-x center-y hx hy theta
                              sa (+ sa dalpha))))
      (when filled
        (line-to path center-x center-y))
      (if filled
          (%medium-fill-paths medium (list path))
          (%medium-stroke-paths medium (list path))))))


(deftype index () `(integer 0 #.array-dimension-limit))
(define-modify-macro roundf () climi::round-coordinate)

(defun soft-render-composite-glyphs
    (target x y ink clip direction font glyph-codes length)
  ;; The image lock and the dirty region update happen once per string instead
  ;; of once per glyph; the region is the union of the rendered glyph boxes in
  ;; image pixels.
  (with-image-locked (target)
    (let ((image (image-mirror-image target)))
      (when image
        (let ((array (pattern-array image))
              ;; The ink and the clip don't change between the glyphs of a
              ;; string. Resolving the indirect ink here saves a call per glyph
              ;; in the prologue of WITH-BRUSHES.
              (ink (loop for i = ink then (indirect-ink-ink i)
                         while (indirect-ink-p i)
                         finally (return i)))
              (xmin nil) (ymin nil) (xmax nil) (ymax nil))
          (loop
            for id fixnum from 0 below length
            for code = (aref glyph-codes id)
            ;; compute coordinates
            for x0 fixnum = x then (+ x0 (glyph-info-advance-dx info))
            for y0 fixnum = y then (+ y0 (glyph-info-advance-dy info))
            for info = (font-glyph-info font code direction)
            for glyf = (glyph-info-pixarray info)
            do (let* ((stencil (or (glyph-info-stencil info)
                                   (setf (glyph-info-stencil info)
                                         (make-instance 'climi::%ub8-stencil
                                                        :array glyf))))
                      (x1 (- x0 (glyph-info-origin-x info)))
                      (y1 (- y0 (glyph-info-origin-y info)))
                      (x2 (+ x1 (pattern-width stencil)))
                      (y2 (+ y1 (pattern-height stencil))))
                 ;; A glyph without ink (a space, a control character) has an
                 ;; empty stencil; FILL-IMAGE-MASK would only clamp and
                 ;; dispatch the design for nothing.
                 (when (and (plusp (- x2 x1)) (plusp (- y2 y1)))
                   (fill-image-mask array ink x1 y1 x2 y2 clip
                                    glyf (- 0 x1) (- 0 y1))
                   (setf xmin (if xmin (min xmin x1) x1)
                         ymin (if ymin (min ymin y1) y1)
                         xmax (if xmax (max xmax x2) x2)
                         ymax (if ymax (max ymax y2) y2)))))
          (when xmin
            (%notify-image-updated target
                                   (make-rectangle* xmin ymin xmax ymax))))))))

(defun draw-glyphs/fast (font glyph-codes length
                         medium x y transformation direction)
  (declare (optimize (speed 3))
           (type index length))
  (when-let ((mirror (medium-drawable medium)))
    (let ((ink (medium-ink medium))
          (clip (medium-device-region medium)))
      (climi::with-transformed-position (transformation x y)
        (roundf x)
        (roundf y)
        (soft-render-composite-glyphs
         mirror x y ink clip direction font glyph-codes length)))))

;;; CD1 WP1: affine glyphs (per-glyph transformed masks, cached by matrix).

(defstruct (affine-glyph-mask (:constructor %make-affine-glyph-mask (array x y)))
  (array nil :type (or null (simple-array (unsigned-byte 8) (* *))))
  (x 0 :type integer)
  (y 0 :type integer))

(defun %bilinear-stencil-alpha (array x y)
  (let* ((height (array-dimension array 0))
         (width (array-dimension array 1))
         (x (max 0.0 (min (float (1- width)) x)))
         (y (max 0.0 (min (float (1- height)) y)))
         (x0 (floor x)) (y0 (floor y))
         (x1 (min (1- width) (1+ x0)))
         (y1 (min (1- height) (1+ y0)))
         (fx (- x x0)) (fy (- y y0)))
    (round (+ (* (aref array y0 x0) (- 1 fx) (- 1 fy))
              (* (aref array y0 x1) fx (- 1 fy))
              (* (aref array y1 x0) (- 1 fx) fy)
              (* (aref array y1 x1) fx fy)))))

(defun %compute-affine-glyph-mask (font code a b c d direction)
  (let* ((info (font-glyph-info font code direction))
         (stencil (glyph-info-pixarray info))
         (sh (and stencil (array-dimension stencil 0)))
         (sw (and stencil (array-dimension stencil 1))))
    (when (and stencil (plusp sh) (plusp sw))
      (let* ((ox (glyph-info-origin-x info))
             (oy (glyph-info-origin-y info))
             (det (- (* a d) (* b c))))
        (when (> (abs det) single-float-epsilon)
          (let* ((corners (list (list (- ox) (- oy))
                                (list (- sw ox) (- oy))
                                (list (- ox) (- sh oy))
                                (list (- sw ox) (- sh oy))))
                 (dxs (mapcar (lambda (p) (+ (* a (first p)) (* b (second p)))) corners))
                 (dys (mapcar (lambda (p) (+ (* c (first p)) (* d (second p)))) corners))
                 (x0 (floor (reduce #'min dxs)))
                 (y0 (floor (reduce #'min dys)))
                 (x1 (ceiling (reduce #'max dxs)))
                 (y1 (ceiling (reduce #'max dys)))
                 (width (max 1 (- x1 x0)))
                 (height (max 1 (- y1 y0)))
                 (array (make-array (list height width)
                                    :element-type '(unsigned-byte 8)
                                    :initial-element 0)))
            (dotimes (j height)
              (dotimes (i width)
                (let* ((px (+ x0 i 0.5))
                       (py (+ y0 j 0.5))
                       (lx (/ (- (* d px) (* b py)) det))
                       (ly (/ (- (* a py) (* c px)) det))
                       (sx (+ lx ox -0.5))
                       (sy (+ ly oy -0.5)))
                  (setf (aref array j i)
                        (%bilinear-stencil-alpha stencil sx sy)))))
            (%make-affine-glyph-mask array x0 y0)))))))

(defun %affine-glyph-mask (medium font code a b c d direction)
  (let* ((font-cache (or (gethash font (%affine-glyph-cache medium))
                         (setf (gethash font (%affine-glyph-cache medium))
                               (make-hash-table :test #'equal))))
         (key (list code direction (round (* a 1000)) (round (* b 1000))
                    (round (* c 1000)) (round (* d 1000)))))
    (multiple-value-bind (value present-p) (gethash key font-cache)
      (if present-p
          value
          (setf (gethash key font-cache)
                (%compute-affine-glyph-mask font code a b c d direction))))))

(defun draw-glyphs/affine (font glyph-codes length medium transformation direction)
  (when-let ((mirror (medium-drawable medium)))
    (when-let ((image (image-mirror-image mirror)))
      (let* ((target (pattern-array image))
             (ink (medium-ink medium))
             (clip (medium-device-region medium))
             (xmin nil) (ymin nil) (xmax nil) (ymax nil))
        ;; Linear part only: subtract the translation that TRANSFORM-POSITION
        ;; reports at the origin.
        (multiple-value-bind (a c) (transform-position transformation 1 0)
          (multiple-value-bind (b d) (transform-position transformation 0 1)
            (multiple-value-bind (tx ty) (transform-position transformation 0 0)
              (decf a tx) (decf c ty) (decf b tx) (decf d ty)
              (loop for index from 0 below length
                    for x0 = 0 then (+ x0 (glyph-info-advance-dx info))
                    for y0 = 0 then (+ y0 (glyph-info-advance-dy info))
                    for code = (aref glyph-codes index)
                    for info = (font-glyph-info font code direction)
                    do (multiple-value-bind (px py)
                           (transform-position transformation x0 y0)
                         (let ((mask (%affine-glyph-mask medium font code a b c d direction)))
                           (when mask
                             (let* ((array (affine-glyph-mask-array mask))
                                    (left (round (+ px (affine-glyph-mask-x mask))))
                                    (top (round (+ py (affine-glyph-mask-y mask))))
                                    (right (+ left (array-dimension array 1)))
                                    (bottom (+ top (array-dimension array 0))))
                               (fill-image-mask target ink left top right bottom clip
                                                array (- left) (- top))
                               (setf xmin (if xmin (min xmin left) left)
                                     ymin (if ymin (min ymin top) top)
                                     xmax (if xmax (max xmax right) right)
                                     ymax (if ymax (max ymax bottom) bottom)))))))
              (when xmin
                (%notify-image-updated mirror (make-rectangle* xmin ymin xmax ymax))))))))))

(defmethod medium-draw-text* ((medium render-medium-mixin) string x y
                              start end
                              align-x align-y
                              toward-x toward-y transform-glyphs)
  (if (null end)
      (setf end (length string))
      (minf end (length string)))
  (unless (medium-drawable medium)
    (return-from medium-draw-text*))
  (let* ((port (port medium))
         (text-style (medium-text-style medium))
         (font (text-style-mapping port text-style))
         (scale (medium-image-scale medium))
         (draw-font (font-at-scale font scale))
         (glyph-ids (glyph-codes-buffer medium (- end start)))
         (direction (medium-line-direction medium))
         (transformation
           (if transform-glyphs
               (let ((transformation
                       (compose-transformations
                        (medium-transformation medium)
                        (eikonal.clim.truetype:text-local-transformation
                         x y toward-x toward-y direction))))
                 (if (medium-image-scale-1-p scale)
                     transformation
                     (compose-transformations
                      (make-scaling-transformation scale scale)
                      transformation)))
               (eikonal.clim.truetype:text-transformation
                 medium x y toward-x toward-y direction nil))))
    (fill-glyph-indexes medium font string start end glyph-ids)
    (multiple-value-bind (x y)
        (font-prepare-glyphs medium font string start end align-x align-y)
      (with-identity-transformation (medium)
        (if (or (translation-transformation-p transformation)
                (and (null transform-glyphs)
                     (even-scaling-transformation-p transformation)))
            (draw-glyphs/fast draw-font glyph-ids (- end start)
                              medium x y transformation direction)
            (draw-glyphs/affine font glyph-ids (- end start)
                                medium transformation direction))))))
