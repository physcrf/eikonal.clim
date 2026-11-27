;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CD1 WP4/WP6: offscreen raster device and its thin protocol.
(in-package #:eikonal.clim.raster-image.test)

(in-suite :eikonal.clim-raster-image)

(defun device-alpha (device x y)
  (ldb (byte 8 24) (eikonal.clim:device-pixel device x y)))

(defun device-rgb (device x y)
  (logand #xFFFFFF (eikonal.clim:device-pixel device x y)))

(defmacro with-device ((device &rest options) &body body)
  `(let ((,device (eikonal.clim.raster-image:make-raster-device ,@options)))
     (unwind-protect (progn ,@body)
       (unless (eikonal.clim.raster-image:raster-device-finished-p ,device)
         (ignore-errors (eikonal.clim:device-end ,device))))))

(test device.size-and-background
  "A device has a logical size, a scale and a cleared pixel image."
  (with-device (device :width 40 :height 30 :scale 2)
    (is (= 40 (eikonal.clim:device-width device)))
    (is (= 30 (eikonal.clim:device-height device)))
    (is (= 2 (eikonal.clim:device-scale device)))
    (is (= 80 (eikonal.clim:device-pixel-width device)))
    (is (= 60 (eikonal.clim:device-pixel-height device)))
    (is (= 255 (device-alpha device 0 0)))
    (is (= #xFFFFFF (device-rgb device 0 0)))))

(test device.draw-and-pixel-access
  "Drawing on DEVICE-MEDIUM lands in the device pixels; the scale applies."
  (with-device (device :width 40 :height 30 :scale 2)
    (eikonal.clim:draw-rectangle* (eikonal.clim:device-medium device)
                                  5 5 15 15 :filled t :ink eikonal.clim:+black+)
    ;; logical 5..15 at scale 2 covers pixels 10..30
    (is (zerop (device-rgb device 20 20)))
    (is (= #xFFFFFF (device-rgb device 2 2)))
    (is (zerop (device-rgb device 10 10)))
    (is (= #xFFFFFF (device-rgb device 40 40)))))

(test device.setf-pixel
  "DEVICE-PIXEL is a setf-able accessor at physical coordinates."
  (with-device (device :width 8 :height 8)
    (is (equal (setf (eikonal.clim:device-pixel device 3 4) #xFFFF0000)
               #xFFFF0000))
    (is (= #xFFFF0000 (eikonal.clim:device-pixel device 3 4)))))

(test device.clear
  "DEVICE-CLEAR paints the whole surface, optionally with an explicit ink."
  (with-device (device :width 8 :height 8)
    (eikonal.clim:draw-rectangle* (eikonal.clim:device-medium device)
                                  0 0 8 8 :filled t :ink eikonal.clim:+black+)
    (is (zerop (device-rgb device 4 4)))
    (eikonal.clim:device-clear device)
    (is (= #xFFFFFF (device-rgb device 4 4)))
    (eikonal.clim:device-clear device :ink eikonal.clim:+black+)
    (is (zerop (device-rgb device 4 4)))))

(test device.alpha-background
  "A transparent background keeps alpha 0; drawing writes over it."
  (with-device (device :width 8 :height 8 :background eikonal.clim:+transparent-ink+)
    (is (zerop (device-alpha device 0 0)))
    (eikonal.clim:draw-rectangle* (eikonal.clim:device-medium device)
                                  2 2 4 4 :filled t :ink eikonal.clim:+black+)
    (is (= 255 (device-alpha device 3 3)))))

(test device.end-snapshots-pixels
  "DEVICE-END returns a stable image with the same pixels and tears the port down."
  (let* ((device (eikonal.clim.raster-image:make-raster-device :width 10 :height 10))
         (medium (eikonal.clim:device-medium device)))
    (eikonal.clim:draw-rectangle* medium 2 2 8 8 :filled t :ink eikonal.clim:+black+)
    (let ((image (eikonal.clim:device-end device)))
      (is (typep image 'eikonal.clim.extensions:image-pattern))
      (is (= 10 (eikonal.clim:pattern-width image)))
      (is (= 10 (eikonal.clim:pattern-height image)))
      (is (zerop (device-rgb device 5 5)))
      (is (= #xFFFFFF (device-rgb device 0 0)))
      (is (eikonal.clim.raster-image:raster-device-finished-p device))
      ;; stable: a second call returns the same snapshot
      (is (eq image (eikonal.clim:device-end device))))))

(test device.recording-is-optional
  "The protocol reserves recording entry points; unsupported devices signal."
  (with-device (device :width 4 :height 4)
    (is (null (eikonal.clim:device-recording-p device)))
    (is (null (eikonal.clim:device-recorded-operations device)))
    (signals eikonal.clim:device-recording-unsupported
      (eikonal.clim:device-start-recording device))))

;;; ---------------------------------------------------------------------------
;;; CD1 WP1: affine text rendering.
;;; ---------------------------------------------------------------------------

(defun text-ink-bbox (device)
  "Bounding box and ink pixel count of a white-background device image."
  (let* ((array (eikonal.clim.extensions:pattern-array
                 (eikonal.clim:device-image device)))
         (height (array-dimension array 0))
         (width (array-dimension array 1))
         (xmin width) (ymin height) (xmax -1) (ymax -1)
         (ink 0))
    (dotimes (y height)
      (dotimes (x width)
        (unless (= (aref array y x) #xFFFFFFFF)
          (incf ink)
          (setf xmin (min xmin x) xmax (max xmax x)
                ymin (min ymin y) ymax (max ymax y)))))
    (values xmin ymin xmax ymax ink)))

(defun text-device-bbox (thunk)
  (with-device (device :width 200 :height 100)
    (funcall thunk (eikonal.clim:device-medium device))
    (text-ink-bbox device)))

(defparameter *affine-test-style*
  (eikonal.clim:make-text-style :sans-serif :roman 20))

(test text.medium-string-width-matches-stream
  "STREAM-STRING-WIDTH on a raster medium is the cursor advance, like on a stream."
  (with-device (device :width 100 :height 40 :scale 2)
    (let* ((medium (eikonal.clim:device-medium device))
           (stream (eikonal.clim:medium-sheet medium))
           (style (eikonal.clim:make-text-style :sans-serif :roman 20)))
      (is (= (eikonal.clim:stream-string-width medium "Ag" :text-style style)
             (eikonal.clim:stream-string-width stream "Ag" :text-style style)))
      (is (= (eikonal.clim:stream-string-width medium "Ag" :text-style style)
             (nth-value 2 (eikonal.clim:text-size medium "Ag" :text-style style)))))))

(test text.affine.scale
  "TRANSFORM-GLYPHS scales glyphs by the medium matrix, not just the position."
  (multiple-value-bind (px0 py0 px1 py1 pink)
      (text-device-bbox
       (lambda (m)
         (eikonal.clim:draw-text* m "Ag" 10 60 :text-style *affine-test-style*)))
    (declare (ignore py0 py1))
    (multiple-value-bind (sx0 sy0 sx1 sy1 sink)
        (text-device-bbox
         (lambda (m)
           (eikonal.clim:with-drawing-options
               (m :transformation
                  (eikonal.clim:make-scaling-transformation 1.5 1.5))
             (eikonal.clim:draw-text* m "Ag" 10 60 :transform-glyphs t
                                      :text-style *affine-test-style*))))
      (declare (ignore sy0 sy1))
      (let ((ratio (/ (float (- sx1 sx0)) (max 1 (- px1 px0)))))
        (is (plusp pink))
        (is (plusp sink))
        (is (<= 1.25 ratio 1.9) (format nil "ratio=~a" ratio))))))

(test text.affine.shear
  "A horizontal shear reaches the glyphs, widening their ink box."
  (multiple-value-bind (px0 py0 px1 py1 pink)
      (text-device-bbox
       (lambda (m)
         (eikonal.clim:draw-text* m "A" 10 60 :text-style *affine-test-style*)))
    (declare (ignore py0 py1))
    (multiple-value-bind (sx0 sy0 sx1 sy1 sink)
        (text-device-bbox
         (lambda (m)
           (eikonal.clim:with-drawing-options
               (m :transformation
                  (eikonal.clim:make-3-point-transformation* 0 0 1 0 0 1 0 0 1 0 0.35 1))
             (eikonal.clim:draw-text* m "A" 10 60 :transform-glyphs t
                                      :text-style *affine-test-style*))))
      (declare (ignore sy0 sy1))
      (is (plusp pink))
      (is (plusp sink))
      ;; The sheared glyph is wider than the plain one (the exact pixels are
      ;; font-dependent; the direction is not).
      (is (> (- sx1 sx0) (- px1 px0))
          (format nil "plain=~a sheared=~a" (- px1 px0) (- sx1 sx0))))))

(test text.affine.rotation
  "Rotation from the TOWARD direction is applied to the glyph shapes."
  (multiple-value-bind (px0 py0 px1 py1 pink)
      (text-device-bbox
       (lambda (m)
         (eikonal.clim:draw-text* m "AAAA" 10 80 :text-style *affine-test-style*)))
    (declare (ignore px0 py0 pink))
    (multiple-value-bind (rx0 ry0 rx1 ry1 rink)
        (text-device-bbox
         (lambda (m)
           (eikonal.clim:draw-text* m "AAAA" 10 80 :toward-x 40 :toward-y 50
                                    :transform-glyphs t
                                    :text-style *affine-test-style*)))
      (declare (ignore rx0 ry0))
      (is (plusp rink))
      ;; A rotated run is taller than a horizontal one.
      (is (> (- ry1 ry0) (- py1 py0))
          (format nil "plain-h=~a rotated-h=~a" (- py1 py0) (- ry1 ry0))))))

;;; ---------------------------------------------------------------------------
;;; CD1 WP2: line styles (dash / cap / join) on the offscreen device.
;;; ---------------------------------------------------------------------------

(defun ink-p (device x y)
  (let ((pixel (eikonal.clim:device-pixel device x y)))
    (not (eql pixel #xFFFFFFFF))))

(defun row-runs (device row from to)
  "Number of ink runs on ROW between columns FROM and TO."
  (let ((runs 0)
        (inside nil))
    (loop for x from from below to
          for on = (ink-p device x row)
          do (unless (eq on inside)
               (setf inside on)
               (when on (incf runs))))
    runs))

(test line.dashes
  "DASHES splits a stroke into gaps on the offscreen device."
  (with-device (device :width 200 :height 20)
    (eikonal.clim:draw-line* (eikonal.clim:device-medium device)
                             5 10 195 10
                             :line-style (eikonal.clim:make-line-style
                                          :thickness 2 :dashes '(8 8)))
    (is (> (row-runs device 10 0 200) 3))
    (let ((ink (loop for x below 200 count (ink-p device x 10))))
      (is (< ink 190)))))

(test line.caps
  "ROUND/SQUARE caps extend the stroke past the endpoints; BUTT does not."
  (flet ((extent (cap)
           (with-device (device :width 100 :height 40)
             (eikonal.clim:draw-line* (eikonal.clim:device-medium device)
                                      30 20 70 20
                                      :line-style (eikonal.clim:make-line-style
                                                   :thickness 12 :cap-shape cap))
             (text-ink-bbox device))))
    (multiple-value-bind (bx0 by0 bx1 by1 bink) (extent :butt)
      (declare (ignore by0 by1))
      (multiple-value-bind (rx0 ry0 rx1 ry1 rink) (extent :round)
        (declare (ignore ry0 ry1))
        (is (plusp bink))
        (is (plusp rink))
        (is (> bx0 rx0) (format nil "butt=~a round=~a" bx0 rx0))
        (is (< bx1 rx1) (format nil "butt=~a round=~a" bx1 rx1))))))

;;; ---------------------------------------------------------------------------
;;; CD1 WP3: sheet/medium transform and clip caches.
;;; ---------------------------------------------------------------------------

(defvar *test-sheet-counter* 987000)

(defun make-test-sheet-tree (&key (child-kind :stream))
  "A fresh raster sheet tree: (values port graft top middle child).

TOP is the unmanaged top-level, MIDDLE a plain pane, CHILD the drawing target.
The middle pane lets a test move a parent (not the window-managed top level)
and check that the child's cached transformations are invalidated.  A unique
server path per call keeps tests from sharing a cached port."
  (let* ((port (eikonal.clim:find-port
                :server-path (list :raster :num-pages (incf *test-sheet-counter*)
                                   :width 100 :height 100)))
         (graft (eikonal.clim:find-graft :port port))
         (top (eikonal.clim.raster-image::make-raster-top-level-sheet port))
         (middle (make-instance 'climi::multiple-child-composite-pane :port port))
         (child (ecase child-kind
                  (:stream (eikonal.clim.raster-image::make-raster-image-stream port))
                  (:pane (make-instance 'eikonal.clim:basic-pane :port port)))))
    (eikonal.clim:sheet-adopt-child top middle)
    (eikonal.clim:sheet-adopt-child middle child)
    (eikonal.clim:sheet-adopt-child graft top)
    (setf (eikonal.clim:sheet-region middle)
          (eikonal.clim:make-rectangle* 0 0 100 100))
    (setf (eikonal.clim:sheet-region child)
          (eikonal.clim:make-rectangle* 0 0 100 100))
    (values port graft top middle child)))

(defun position-of-sheet-origin (sheet)
  (eikonal.clim:transform-position (eikonal.clim:sheet-device-transformation sheet) 0 0))

(test sheet.transformation-cache
  "Moving a parent sheet invalidates the child's cached device transformation."
  (multiple-value-bind (port graft top middle child)
      (make-test-sheet-tree :child-kind :stream)
    (declare (ignore graft top))
    (unwind-protect
         (progn
           (setf (eikonal.clim:sheet-transformation child)
                 (eikonal.clim:make-translation-transformation 10 20))
           (multiple-value-bind (x y) (position-of-sheet-origin child)
             (is (= 10 x)) (is (= 20 y)))
           (setf (eikonal.clim:sheet-transformation middle)
                 (eikonal.clim:make-scaling-transformation 2 2))
           (multiple-value-bind (x y) (position-of-sheet-origin child)
             (is (= 20 x) (format nil "x=~a" x))
             (is (= 40 y) (format nil "y=~a" y)))
           (setf (eikonal.clim:sheet-transformation middle)
                 (eikonal.clim:make-translation-transformation 5 5))
           (multiple-value-bind (x y) (position-of-sheet-origin child)
             (is (= 15 x) (format nil "x=~a" x))
             (is (= 25 y) (format nil "y=~a" y))))
      (ignore-errors (eikonal.clim:destroy-port port)))))

(test sheet.medium-clipping-cache
  "Changing the medium clipping region invalidates the cached device region."
  (multiple-value-bind (port graft top middle child)
      (make-test-sheet-tree :child-kind :pane)
    (declare (ignore graft top middle))
    (unwind-protect
         (progn
           (eikonal.clim:with-sheet-medium (medium child)
             (setf (eikonal.clim:medium-clipping-region medium)
                   (eikonal.clim:make-rectangle* 0 0 10 10))
             (let ((region (eikonal.clim:sheet-device-region child)))
               (is (eikonal.clim:region-contains-position-p region 5 5))
               (is (not (eikonal.clim:region-contains-position-p region 50 50))))
             (setf (eikonal.clim:medium-clipping-region medium)
                   (eikonal.clim:make-rectangle* 0 0 50 50))
             (let ((region (eikonal.clim:sheet-device-region child)))
               (is (eikonal.clim:region-contains-position-p region 40 40)))))
      (ignore-errors (eikonal.clim:destroy-port port)))))

(test clip.medium-level
  "MEDIUM-DEVICE-REGION intersects the medium's own clipping region."
  (with-device (device :width 100 :height 100)
    (let ((medium (eikonal.clim:device-medium device)))
      (eikonal.clim:with-drawing-options
          (medium :clipping-region (eikonal.clim:make-rectangle* 0 0 100 100))
        (eikonal.clim:with-drawing-options
            (medium :clipping-region (eikonal.clim:make-rectangle* 20 20 60 60))
          (eikonal.clim:draw-rectangle* medium 0 0 100 100
                                        :filled t :ink eikonal.clim:+black+))))
    (is (not (ink-p device 5 5)))
    (is (ink-p device 40 40))
    (is (not (ink-p device 90 90)))))

;;; ---------------------------------------------------------------------------
;;; CD1 WP5: per-character fallback chain.
;;; ---------------------------------------------------------------------------

(test fonts.fallback-chain
  "A per-script fallback chain draws characters the primary font lacks."
  (let* ((device (eikonal.clim.raster-image:make-raster-device :width 100 :height 60))
         (medium (eikonal.clim:device-medium device))
         (port (eikonal.clim:port medium))
         (style (eikonal.clim:make-text-style :sans-serif :roman 20))
         (font (eikonal.clim:text-style-mapping port style))
         (dejavu #p"/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf")
         (noto #p"/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc")
         (old-single eikonal.clim.truetype:*fallback-font-pathname*)
         (old-zpb eikonal.clim.truetype:*fallback-font-pathnames*)
         (old-ft eikonal.clim.truetype:*freetype-fallback-font-sources*)
         (old-single-ft eikonal.clim.truetype:*freetype-fallback-font-source*))
    (unwind-protect
         (if (and (probe-file dejavu) (probe-file noto))
             (let* ((code (eikonal.clim.truetype:char-glyph-code #\中 nil))
                    (ascent (eikonal.clim:text-style-ascent style medium))
                    (descent (eikonal.clim:text-style-descent style medium)))
               ;; No fallback: the primary has no ideograph, so this is the
               ;; .notdef shape (or whatever the primary supplies).
               (setf eikonal.clim.truetype:*fallback-font-pathname* nil
                     eikonal.clim.truetype:*fallback-font-pathnames* nil
                     eikonal.clim.truetype:*freetype-fallback-font-sources* nil
                     eikonal.clim.truetype:*freetype-fallback-font-source* nil)
               (let* ((plain (eikonal.clim.truetype:font-generate-glyph
                              port font code :left-to-right))
                      (plain-array (eikonal.clim.truetype:glyph-info-pixarray plain)))
                 ;; A single non-CJK fallback must not change the shape.
                 (setf eikonal.clim.truetype:*freetype-fallback-font-sources*
                       (list dejavu))
                 (let* ((single (eikonal.clim.truetype:font-generate-glyph
                                 port font code :left-to-right))
                        (single-array (eikonal.clim.truetype:glyph-info-pixarray single)))
                   (is (equalp plain-array single-array)))
                 ;; Adding Noto CJK (face 7) supplies the glyph.
                 (setf eikonal.clim.truetype:*freetype-fallback-font-sources*
                       (list dejavu (cons noto 7)))
                 (let* ((with (eikonal.clim.truetype:font-generate-glyph
                               port font code :left-to-right))
                        (with-array (eikonal.clim.truetype:glyph-info-pixarray with)))
                   (is (not (null with-array)))
                   (is (not (equalp plain-array with-array)))
                   (is (= ascent (eikonal.clim:text-style-ascent style medium)))
                   (is (= descent (eikonal.clim:text-style-descent style medium))))))
             (is (identity t) "skipped: fallback fonts not installed"))
      (setf eikonal.clim.truetype:*fallback-font-pathname* old-single
            eikonal.clim.truetype:*fallback-font-pathnames* old-zpb
            eikonal.clim.truetype:*freetype-fallback-font-sources* old-ft
            eikonal.clim.truetype:*freetype-fallback-font-source* old-single-ft)
      (ignore-errors (eikonal.clim:device-end device)))))

(test line.joins
  "MITER and ROUND joins differ on a stroked open polyline."
  (flet ((ink (joint)
           (with-device (device :width 100 :height 60)
             (eikonal.clim:draw-polygon* (eikonal.clim:device-medium device)
                                         (list 20 40 50 10 80 40)
                                         :closed nil :filled nil
                                         :line-thickness 12
                                         :line-joint-shape joint)
             (text-ink-bbox device))))
    (multiple-value-bind (mx0 my0 mx1 my1 mink) (ink :miter)
      (declare (ignore mx0 my0 mx1 my1))
      (multiple-value-bind (rx0 ry0 rx1 ry1 rink) (ink :round)
        (declare (ignore rx0 ry0 rx1 ry1))
        (is (plusp mink))
        (is (plusp rink))
        (is (/= mink rink) (format nil "miter=~a round=~a" mink rink))))))

;;; ---------------------------------------------------------------------------
;;; CD1 WP4: 1x/2x scale consistency.
;;; ---------------------------------------------------------------------------

(defun draw-scale-scene (medium)
  (eikonal.clim:draw-rectangle* medium 10 10 30 20 :filled t :ink eikonal.clim:+black+)
  (eikonal.clim:draw-line* medium 5 50 95 50
                           :line-style (eikonal.clim:make-line-style
                                        :thickness 3 :dashes '(6 4))
                           :ink eikonal.clim:+black+)
  (eikonal.clim:draw-text* medium "Ag" 40 30
                           :text-style (eikonal.clim:make-text-style
                                        :sans-serif :roman 14)))

(test device.scale-1x-2x
  "A 2x device renders the same scene as 1x, up to antialiasing."
  (let ((one (eikonal.clim.raster-image:make-raster-device :width 100 :height 60))
        (two (eikonal.clim.raster-image:make-raster-device
              :width 100 :height 60 :scale 2)))
    (draw-scale-scene (eikonal.clim:device-medium one))
    (draw-scale-scene (eikonal.clim:device-medium two))
    (let* ((a1 (eikonal.clim.extensions:pattern-array (eikonal.clim:device-image one)))
           (a2 (eikonal.clim.extensions:pattern-array (eikonal.clim:device-image two)))
           (total 0)
           (sum 0)
           (big 0))
      (dotimes (y 60)
        (dotimes (x 100)
          (let* ((p1 (aref a1 y x))
                 (r1 (ldb (byte 8 16) p1)) (g1 (ldb (byte 8 8) p1)) (b1 (ldb (byte 8 0) p1))
                 (r2 (round (+ (ldb (byte 8 16) (aref a2 (* 2 y) (* 2 x)))
                               (ldb (byte 8 16) (aref a2 (* 2 y) (1+ (* 2 x))))
                               (ldb (byte 8 16) (aref a2 (1+ (* 2 y)) (* 2 x)))
                               (ldb (byte 8 16) (aref a2 (1+ (* 2 y)) (1+ (* 2 x)))))
                            4))
                 (g2 (round (+ (ldb (byte 8 8) (aref a2 (* 2 y) (* 2 x)))
                               (ldb (byte 8 8) (aref a2 (* 2 y) (1+ (* 2 x))))
                               (ldb (byte 8 8) (aref a2 (1+ (* 2 y)) (* 2 x)))
                               (ldb (byte 8 8) (aref a2 (1+ (* 2 y)) (1+ (* 2 x)))))
                            4))
                 (b2 (round (+ (ldb (byte 8 0) (aref a2 (* 2 y) (* 2 x)))
                               (ldb (byte 8 0) (aref a2 (* 2 y) (1+ (* 2 x))))
                               (ldb (byte 8 0) (aref a2 (1+ (* 2 y)) (* 2 x)))
                               (ldb (byte 8 0) (aref a2 (1+ (* 2 y)) (1+ (* 2 x)))))
                            4))
                 (d (max (abs (- r1 r2)) (abs (- g1 g2)) (abs (- b1 b2)))))
            (incf total)
            (incf sum d)
            (when (> d 60) (incf big)))))
      ;; Text and dash AA are rendered at a different resolution in the 2x
      ;; device, so allow a small mean difference and a few edge pixels.
      (let ((mean (/ (float sum) total)))
        (is (< mean 10.0) (format nil "mean=~,2f" mean))
        (is (< big (* total 0.08)) (format nil "big=~a/~a" big total))))
    (eikonal.clim:device-end one)
    (eikonal.clim:device-end two)))
