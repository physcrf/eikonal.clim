;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2001 by Michael McDonald <mikemac@mikemac.com>
;;;  (c) Copyright 2001 by Gilbert Baumann <unk6@rz.uni-karlsruhe.de>
;;;  (c) Copyright 2020 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Themes
;;;
;;; Theming is a frequently requested feature. For now we'll just move things
;;; related to theming to a single file so it is easier to come up with the
;;; unified abstraction later on.
;;;

(in-package #:eikonal.clim.internals)

;;; ---------------------------------------------------------------------------
;;; CL3.1: theme objects and per-pane/frame/port resolution
;;; ---------------------------------------------------------------------------
;;;
;;; A theme is a small plist of semantic tokens (colors and a few sizes).  It
;;; deliberately is not EIKONAL.THEME's face/variable system: CLIM owns the
;;; visual mechanism for its own gadgets, and applications may install a theme
;;; on a pane, a frame, a port, or globally.  Resolution order is
;;; pane -> frame -> port -> default -> light.

(defstruct (clim-theme (:constructor %make-clim-theme)) name tokens)

(defvar *clim-themes* (make-hash-table :test #'equal)
  "Theme name -> CLIM-THEME object.")

(defvar *clim-light-theme* nil)
(defvar *default-clim-theme* nil
  "Theme used when no pane/frame/port override is installed.")

(defparameter +clim-theme-missing+ (gensym "MISSING-TOKEN"))

(defun define-clim-theme (name &rest tokens)
  "Define and register a CLIM theme NAME with TOKENS (a plist).
Unspecified tokens fall back to the light theme."
  (let ((theme (%make-clim-theme :name name :tokens (copy-list tokens))))
    (setf (gethash name *clim-themes*) theme)
    theme))

(defun find-clim-theme (name)
  "Resolve NAME (a theme object or a registered name) to a theme."
  (cond
    ((clim-theme-p name) name)
    ((gethash name *clim-themes*))
    (t (error "Unknown CLIM theme ~S" name))))

(defun resolve-clim-theme (theme)
  (or (and theme (if (clim-theme-p theme) theme (find-clim-theme theme)))
      *default-clim-theme*
      *clim-light-theme*))

(defun clim-theme-token (theme token &optional default)
  "Return TOKEN from THEME, falling back to DEFAULT, light theme, then NIL."
  (let ((theme (resolve-clim-theme theme)))
    (let ((value (getf (clim-theme-tokens theme) token +clim-theme-missing+)))
      (if (eq value +clim-theme-missing+)
          (let ((light (getf (clim-theme-tokens *clim-light-theme*)
                             token +clim-theme-missing+)))
            (if (eq light +clim-theme-missing+) default light))
          value))))

(defun pane-theme (pane)
  "The theme explicitly installed on PANE, or NIL."
  (get-property pane 'clim-theme nil))

(defun (setf pane-theme) (theme pane)
  (if theme
      (set-property pane 'clim-theme (find-clim-theme theme))
      (rem-property pane 'clim-theme))
  theme)

(defun frame-theme (frame)
  "The theme explicitly installed on FRAME, or NIL."
  (frame-properties frame 'clim-theme))

(defun (setf frame-theme) (theme frame)
  (setf (frame-properties frame 'clim-theme)
        (and theme (find-clim-theme theme)))
  theme)

(defun port-theme (port)
  "The theme explicitly installed on PORT, or NIL."
  (port-properties port 'clim-theme))

(defun (setf port-theme) (theme port)
  (setf (port-properties port 'clim-theme)
        (and theme (find-clim-theme theme)))
  theme)

(defun theme-for-pane (pane)
  "Resolve PANE's effective CLIM theme: pane, frame, port, default, light."
  (or (ignore-errors (pane-theme pane))
      (let ((frame (ignore-errors (pane-frame pane))))
        (and frame (ignore-errors (frame-theme frame))))
      (let ((port (ignore-errors (port pane))))
        (and port (ignore-errors (port-theme port))))
      *default-clim-theme*
      *clim-light-theme*))

(defun clim-theme-color (pane token &optional default)
  (clim-theme-token (theme-for-pane pane) token default))

(defun clim-theme-size (pane token &optional default)
  (clim-theme-token (theme-for-pane pane) token default))

(defun clim-theme-redraw-frame (frame)
  (let ((sheet (ignore-errors (frame-top-level-sheet frame))))
    (when (and sheet (sheet-grafted-p sheet))
      (queue-repaint sheet +everywhere+)))
  frame)

(defun clim-theme-redraw-port (port)
  (map-over-frames (lambda (frame) (clim-theme-redraw-frame frame)) :port port)
  port)

(defun install-clim-theme (theme &key frame port pane)
  "Install THEME (object or name) globally, or on a PANE/FRAME/PORT.
Only the affected frame panes are repainted; NIL clears a local override."
  (let ((resolved (and theme (find-clim-theme theme))))
    (cond
      (pane
       (setf (pane-theme pane) resolved)
       (when (and resolved pane)
         (dispatch-repaint pane +everywhere+)))
      (frame
       (setf (frame-theme frame) resolved)
       (clim-theme-redraw-frame frame))
      (port
       (setf (port-theme port) resolved)
       (clim-theme-redraw-port port))
      (t
       (setf *default-clim-theme* resolved)
       (map-over-frames #'clim-theme-redraw-frame)))
    (or resolved *clim-light-theme*)))

;;; Default light theme.  Values are intentionally close to the previous flat
;;; palette so existing layout and text metrics do not move, but controls now
;;; draw with semantic surface/border/accent tokens.

(setf *clim-light-theme*
      (define-clim-theme
          :light
        :surface (make-gray-color .985)
        :surface-raised +white+
        :surface-sunken (make-gray-color .94)
        :surface-hover (make-gray-color .95)
        :surface-pressed (make-gray-color .88)
        :border (make-gray-color .78)
        :border-strong (make-gray-color .60)
        :text (make-gray-color .12)
        :text-muted (make-gray-color .42)
        :accent (make-rgb-color .18 .45 .86)
        :accent-hover (make-rgb-color .12 .38 .78)
        :accent-text +white+
        :selection-bg (make-rgb-color .86 .91 .99)
        :selection-fg (make-rgb-color .06 .18 .38)
        :focus-ring (make-rgb-color .18 .45 .86)
        :danger (make-rgb-color .80 .20 .20)
        :disabled-text (make-gray-color .62)
        :input-bg +white+
        :shadow (make-gray-color .88)
        :track (make-gray-color .90)
        :thumb (make-gray-color .70)
        :radius-control 6
        :radius-surface 10
        :border-width 1
        :focus-ring-width 2
        :control-height 28
        :indicator-size 16
        :spacing-xs 4
        :spacing-sm 6
        :spacing-md 8
        :overlay-shadow-offset 3))

(define-clim-theme
    :dark
  :surface (make-gray-color .10)
  :surface-raised (make-gray-color .14)
  :surface-sunken (make-gray-color .07)
  :surface-hover (make-gray-color .16)
  :surface-pressed (make-gray-color .22)
  :border (make-gray-color .30)
  :border-strong (make-gray-color .44)
  :text (make-gray-color .88)
  :text-muted (make-gray-color .62)
  :accent (make-rgb-color .45 .68 1.0)
  :accent-hover (make-rgb-color .58 .78 1.0)
  :accent-text (make-gray-color .04)
  :selection-bg (make-rgb-color .18 .28 .42)
  :selection-fg (make-rgb-color .92 .96 1.0)
  :focus-ring (make-rgb-color .45 .68 1.0)
  :danger (make-rgb-color .95 .35 .35)
  :disabled-text (make-gray-color .45)
  :input-bg (make-gray-color .13)
  :shadow (make-gray-color .05)
  :track (make-gray-color .16)
  :thumb (make-gray-color .38)
  :radius-control 6
  :radius-surface 10
  :border-width 1
  :focus-ring-width 2
  :control-height 28
  :indicator-size 16
  :spacing-xs 4
  :spacing-sm 6
  :spacing-md 8
  :overlay-shadow-offset 3)

(define-clim-theme
    :contrast
  :surface +white+
  :surface-raised +white+
  :surface-sunken (make-gray-color .96)
  :surface-hover (make-gray-color .90)
  :surface-pressed (make-gray-color .82)
  :border (make-gray-color .25)
  :border-strong (make-gray-color .05)
  :text +black+
  :text-muted (make-gray-color .25)
  :accent (make-rgb-color .05 .20 .65)
  :accent-hover (make-rgb-color .03 .14 .52)
  :accent-text +white+
  :selection-bg (make-rgb-color .10 .30 .70)
  :selection-fg +white+
  :focus-ring (make-rgb-color .05 .20 .65)
  :danger (make-rgb-color .75 0 0)
  :disabled-text (make-gray-color .45)
  :input-bg +white+
  :shadow (make-gray-color .60)
  :track (make-gray-color .85)
  :thumb (make-gray-color .55)
  :radius-control 6
  :radius-surface 10
  :border-width 1
  :focus-ring-width 2
  :control-height 28
  :indicator-size 16
  :spacing-xs 4
  :spacing-sm 6
  :spacing-md 8
  :overlay-shadow-offset 3)

;;; Default Color Scheme Options

;;; Flat light theme
;;;
;;; These four variables are the toolkit's whole palette.  They used to
;;; be a Motif-ish set of mid grays with a strong light/dark contrast,
;;; which made every gadget look bevelled.  The values below keep the
;;; same roles but move everything towards the light end and shrink the
;;; contrast, so that the flat 1px borders drawn by DRAW-BORDERED-POLYGON
;;; read as separators rather than as mouldings.

(defparameter *3d-dark-color*   (make-gray-color .55)) ; edge ink / engraved labels
(defparameter *3d-normal-color* (make-gray-color .96)) ; gadget background
(defparameter *3d-light-color*  (make-gray-color 1.0)) ; highlight
(defparameter *3d-inner-color*  (make-gray-color .90)) ; recessed areas / tracks

;;; Flat borders use a single ink instead of a light/dark pair.

(defparameter *flat-border-color* (make-gray-color .75))

;;; Background painted under an armed (pressed or hovered) gadget.
;;; The old value was a 50%% white wash, which is invisible on the
;;; light gadget background; a pale blue reads as a highlight.
(defparameter *gadget-highlight-color* (make-rgb-color .82 .88 .96))

;;; Scroll bars.  Drawn flat: a light track and a mid-gray thumb.

(defparameter *scrollbar-track-color* (make-gray-color .93))
(defparameter *scrollbar-thumb-color* (make-gray-color .70))
(defparameter *scrollbar-thumb-armed-color* (make-gray-color .56))

;;;
;;; gadget's colors
;;;

(defgeneric gadget-highlight-background (gadget)
  (:method ((gadget gadget))
    (clim-theme-color gadget :selection-bg *gadget-highlight-color*)))

(defgeneric effective-gadget-foreground (gadget)
  (:method  ((gadget gadget))
    (let ((theme (theme-for-pane gadget)))
      (cond
        ((not (gadget-active-p gadget))
         (clim-theme-token theme :disabled-text
                           (compose-over (compose-in (pane-foreground gadget)
                                                     (make-opacity .5))
                                         (pane-background gadget))))
        ((and (pane-foreground gadget)
              (not (design-equalp (pane-foreground gadget) +black+)))
         (pane-foreground gadget))
        (t
         (clim-theme-token theme :text +foreground-ink+))))))

(defgeneric effective-gadget-background (gadget)
  (:method ((gadget gadget))
    (let ((theme (theme-for-pane gadget)))
      (cond
        ((and (gadget-active-p gadget)
              (gadget-armed-p gadget))
         (gadget-highlight-background gadget))
        ((and (pane-background gadget)
              (not (design-equalp (pane-background gadget) *3d-normal-color*)))
         (pane-background gadget))
        (t
         (clim-theme-token theme :surface *3d-normal-color*))))))

(defgeneric effective-gadget-input-area-color (gadget)
  (:method  ((gadget gadget))
    (let ((theme (theme-for-pane gadget)))
      (if (gadget-active-p gadget)
          (clim-theme-token theme :input-bg +lemonchiffon+)
          (clim-theme-token theme :surface-sunken
                            (compose-over (compose-in +lemonchiffon+
                                                      (make-opacity .5))
                                          (pane-background gadget)))))))

;;;
;;; 3D-BORDER-MIXIN Class
;;;

;;; 3D-BORDER-MIXIN class can be used to add a 3D-ish border to
;;; panes. There are three new options:
;;;
;;;  :border-width       The width of the border
;;;  :border-style       The border's style one of :inset, :outset, :groove, :ridge, :solid,
;;;                      :double, :dotted, :dashed
;;;                      [:dotted and :dashed are not yet implemented]
;;;
;;;  :border-color       The border's color
;;;                      [Not implemented yet]
;;;
;;; [These options are modelled after CSS].
;;;
;;; When using 3D-BORDER-MIXIN, one should query the pane's inner
;;; region, where drawing should take place, by PANE-INNER-REGION.
;;;
;;; --GB

(defparameter *3d-border-thickness* 1)

(defclass 3D-border-mixin ()
  ((border-width :initarg :border-width :initform 1)
   (border-style :initarg :border-style :initform :outset)
   (border-color :initarg :border-color :initform "???")))

(defgeneric pane-inner-region (pane)
  (:method  ((pane 3D-border-mixin))
    (with-slots (border-width) pane
      (with-bounding-rectangle* (x1 y1 x2 y2) (sheet-region pane)
        (make-rectangle* (+ x1 border-width) (+ y1 border-width)
                         (- x2 border-width) (- y2 border-width))))))

(defmethod handle-repaint :after ((pane 3D-border-mixin) region)
  (declare (ignore region))
  (with-slots (border-width border-style) pane
    (draw-bordered-polygon pane (polygon-points (bounding-rectangle (sheet-region pane)))
                           :border-width border-width
                           :style border-style
                           :flat-ink (clim-theme-color pane :border
                                                       *flat-border-color*))))

;;; 3D-ish Look

;; DRAW-BORDERED-POLYGON medium point-seq &key border-width style
;;
;; -GB
(defgeneric compose-label-space (gadget &key wider higher))
(defgeneric draw-label* (pane x1 y1 x2 y2 &key ink))

(labels ((line-hnf (x1 y1 x2 y2)
           (values (- y2 y1) (- x1 x2) (- (* x1 y2) (* y1 x2))))

         (line-line-intersection (x1 y1 x2 y2 x3 y3 x4 y4)
           (multiple-value-bind (a1 b1 c1) (line-hnf x1 y1 x2 y2)
             (multiple-value-bind (a2 b2 c2) (line-hnf x3 y3 x4 y4)
               (let ((d (- (* a1 b2) (* b1 a2))))
                 (cond ((< (abs d) 1e-6)
                        nil)
                       (t
                        (values (/ (- (* b2 c1) (* b1 c2)) d)
                                (/ (- (* a1 c2) (* a2 c1)) d))))))))

         (polygon-orientation (point-seq)
           "Determines the polygon's orientation.
            Returns:  +1 = counter-clock-wise
                      -1 = clock-wise

            The polygon should be clean from duplicate points or co-linear points.
            If the polygon self intersects, the orientation may not be defined, this
            function does not try to detect this situation and happily returns some
            value."
           ;;
           (let ((n (length point-seq)))
             (let* ((min-i 0)
                    (min-val (point-x (elt point-seq min-i))))
               ;;
               (loop for i from 1 below n do
                 (when (< (point-x (elt point-seq i)) min-val)
                   (setf min-val (point-x (elt point-seq i))
                         min-i i)))
               ;;
               (let ((p0 (elt point-seq (mod (+ min-i -1) n)))
                     (p1 (elt point-seq (mod (+ min-i 0) n)))
                     (p2 (elt point-seq (mod (+ min-i +1) n))))
                 (signum (- (* (- (point-x p2) (point-x p0)) (- (point-y p1) (point-y p0)))
                            (* (- (point-x p1) (point-x p0)) (- (point-y p2) (point-y p0)))))))))

         (clean-polygon (point-seq)
           "Cleans a polygon from duplicate points and co-linear points. Furthermore
            tries to bring it into counter-clock-wise orientation."
           ;; first step: remove duplicates
           (setf point-seq
                 (let ((n (length point-seq)))
                   (loop for i from 0 below n
                         for p0 = (elt point-seq (mod (+ i -1) n))
                         for p1 = (elt point-seq (mod (+ i 0) n))
                         unless (and (< (abs (- (point-x p0) (point-x p1))) 10e-8)
                                     (< (abs (- (point-y p0) (point-y p1))) 10e-8))
                           collect p1)))
           ;; second step: remove colinear points
           (setf point-seq
                 (let ((n (length point-seq)))
                   (loop for i from 0 below n
                         for p0 = (elt point-seq (mod (+ i -1) n))
                         for p1 = (elt point-seq (mod (+ i 0) n))
                         for p2 = (elt point-seq (mod (+ i +1) n))
                         unless (< (abs (- (* (- (point-x p1) (point-x p0)) (- (point-y p2) (point-y p0)))
                                           (* (- (point-x p2) (point-x p0)) (- (point-y p1) (point-y p0)))))
                                   10e-8)
                           collect p1)))
           ;; third step: care for the orientation
           (if (and (not (null point-seq))
                    (minusp (polygon-orientation point-seq)))
               (reverse point-seq)
               point-seq) ))

  (defun shrink-polygon (point-seq width)
    (let ((point-seq (clean-polygon point-seq)))
      (let ((n (length point-seq)))
        (values
         point-seq
         (loop for i from 0 below n
               for p0 = (elt point-seq (mod (+ i -1) n))
               for p1 = (elt point-seq (mod (+ i  0) n))
               for p2 = (elt point-seq (mod (+ i +1) n))
               collect
               (let* ((dx1 (- (point-x p1) (point-x p0)))
                      (dy1 (- (point-y p1) (point-y p0)))
                      (dx2 (- (point-x p2) (point-x p1)))
                      (dy2 (- (point-y p2) (point-y p1)))
                      ;;
                      (m1  (/ width (sqrt (+ (* dx1 dx1) (* dy1 dy1)))))
                      (m2  (/ width (sqrt (+ (* dx2 dx2) (* dy2 dy2)))))
                      ;;
                      (q0  (make-point (+ (point-x p0) (* m1 dy1))
                                       (- (point-y p0) (* m1 dx1))))
                      (q1  (make-point (+ (point-x p1) (* m1 dy1))
                                       (- (point-y p1) (* m1 dx1))))
                      (q2  (make-point (+ (point-x p1) (* m2 dy2))
                                       (- (point-y p1) (* m2 dx2))))
                      (q3  (make-point (+ (point-x p2) (* m2 dy2))
                                       (- (point-y p2) (* m2 dx2)))) )
                 ;;
                 (multiple-value-bind (x y)
                     (multiple-value-call #'line-line-intersection
                       (point-position q0) (point-position q1)
                       (point-position q2) (point-position q3))
                   (if x
                       (make-point x y)
                       (make-point 0 0)))))))))

  (defun draw-bordered-polygon (medium point-seq
                                &key (border-width 2)
                                  (style        :inset)
                                  flat-ink)
    (labels ((draw-pieces (outer-points inner-points dark light)
               (let ((n (length outer-points)))
                 (dotimes (i n)
                   (let* ((p1 (elt outer-points (mod (+ i  0) n)))
                          (p2 (elt outer-points (mod (+ i +1) n)))
                          (q1 (elt inner-points (mod (+ i  0) n)))
                          (q2 (elt inner-points (mod (+ i +1) n)))
                          (p1* (transform-region +identity-transformation+  p1))
                          (p2* (transform-region +identity-transformation+  p2))
                          (a (mod (atan (- (point-y p2*) (point-y p1*))
                                        (- (point-x p2*) (point-x p1*)))
                                  (* 2 pi))))
                     (draw-polygon medium (list p1 q1 q2 p2)
                                   :ink
                                   (if (<= (* 1/4 pi) a (* 5/4 pi))
                                       dark light)))))))
      (let ((light  *3d-light-color*)
            (dark   *3d-dark-color*))
        ;;
        (ecase style
          (:solid
           (multiple-value-call #'draw-pieces (shrink-polygon point-seq border-width)
             (or flat-ink +black+) (or flat-ink +black+)))
          ;; Flat: both edges use the same ink, so that :INSET and
          ;; :OUTSET read as a thin separator instead of a bevel.
          (:inset
           (multiple-value-call #'draw-pieces (shrink-polygon point-seq border-width)
             (or flat-ink *flat-border-color*) (or flat-ink *flat-border-color*)))
          (:outset
           (multiple-value-call #'draw-pieces (shrink-polygon point-seq border-width)
             (or flat-ink *flat-border-color*) (or flat-ink *flat-border-color*)))
          ;;
          ;; Mickey Mouse is the trademark of the Walt Disney Company.
          ;;
          (:mickey-mouse-outset
           (multiple-value-bind (outer-points inner-points)
               (shrink-polygon point-seq border-width)
             (declare (ignore outer-points))
             (multiple-value-bind (outer-points middle-points)
                 (shrink-polygon point-seq (/ border-width 2))
               (draw-pieces outer-points middle-points +white+ +black+)
               (draw-pieces middle-points inner-points light dark))))
          (:mickey-mouse-inset
           (multiple-value-bind (outer-points inner-points)
               (shrink-polygon point-seq border-width)
             (declare (ignore outer-points))
             (multiple-value-bind (outer-points middle-points)
                 (shrink-polygon point-seq (/ border-width 2))
               (draw-pieces outer-points middle-points dark light)
               (draw-pieces middle-points inner-points +black+ +white+))))
          ;;
          (:ridge
           (multiple-value-bind (outer-points inner-points)
               (shrink-polygon point-seq border-width)
             (declare (ignore outer-points))
             (multiple-value-bind (outer-points middle-points)
                 (shrink-polygon point-seq (/ border-width 2))
               (draw-pieces outer-points middle-points light dark)
               (draw-pieces middle-points inner-points dark light))))
          (:groove
           (multiple-value-bind (outer-points inner-points)
               (shrink-polygon point-seq border-width)
             (declare (ignore outer-points))
             (multiple-value-bind (outer-points middle-points)
                 (shrink-polygon point-seq (/ border-width 2))
               (draw-pieces outer-points middle-points dark light)
               (draw-pieces middle-points inner-points light dark))))
          (:double
           (multiple-value-bind (outer-points inner-points)
               (shrink-polygon point-seq border-width)
             (declare (ignore outer-points))
             (multiple-value-bind (outer-points imiddle-points)
                 (shrink-polygon point-seq (* 2/3 border-width))
               (declare (ignore outer-points))
               (multiple-value-bind (outer-points omiddle-points)
                   (shrink-polygon point-seq (* 1/3 border-width))
                 (draw-pieces outer-points omiddle-points +black+ +black+)
                 (draw-pieces imiddle-points inner-points +black+ +black+)))))))))

  (defun draw-bordered-rectangle* (medium x1 y1 x2 y2 &rest options)
    (apply #'draw-bordered-polygon
           medium
           (polygon-points (make-rectangle* x1 y1 x2 y2))
           options))

  (defun draw-engraved-label* (pane x1 y1 x2 y2)
    (draw-label* pane (1+ x1) (1+ y1) (1+ x2) (1+ y2) :ink *3d-light-color*)
    (draw-label* pane x1 y1 x2 y2 :ink *3d-dark-color*)))
