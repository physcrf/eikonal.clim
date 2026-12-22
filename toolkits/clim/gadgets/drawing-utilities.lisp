(in-package #:climi)

;;;;
;;;;  Drawing Utilities for Concrete Gadgets
;;;;

;;; Labels

(defmethod compose-label-space
    ((gadget labelled-gadget-mixin) &key (wider 0) (higher 0))
  (let* ((label (gadget-label gadget))
         (text-style (pane-text-style gadget))
         (as (text-style-ascent text-style gadget))
         (ds (text-style-descent text-style gadget))
         (w  (+ (text-size gadget label :text-style text-style) wider))
         (h  (+ as ds higher)))
    (make-space-requirement :width w  :min-width w  :max-width  +fill+
                            :height h :min-height h :max-height +fill+)))

(defmethod draw-label* ((pane labelled-gadget-mixin) x1 y1 x2 y2
                        &key (ink +foreground-ink+))
  (let* ((text-style (pane-text-style pane))
         (label (gadget-label pane))
         (align-x (pane-align-x pane))
         (align-y (pane-align-y pane))
         (as (text-style-ascent text-style pane))
         (ds (text-style-descent text-style pane))
         (w  (text-size pane label :text-style text-style)))
    (draw-text* pane label
                (case align-x
                  ((:left) x1)
                  ((:right) (- x2 w))
                  ((:center) (/ (+ x1 x2 (- w)) 2))
                  (otherwise x1)) ; defensive programming
                (case align-y
                  ((:top) (+ y1 as))
                  ((:center) (/ (+ y1 y2 (- as ds)) 2))
                  ((:bottom) (- y2 ds))
                  (otherwise (/ (+ y1 y2 (- as ds)) 2))) ;defensive programming
                ;; Giving the text-style here shouldn't be neccessary --GB
                :text-style text-style
                :ink ink)))

(defun display-gadget-background (gadget color x1 y1 x2 y2)
  (draw-rectangle* gadget x1 y1 x2 y2 :ink color :filled t))

(defun draw-gadget-control (gadget x1 y1 x2 y2 &key background border)
  "Draw a modern flat control surface inside (X1,Y1)-(X2,Y2).

BACKGROUND fills the surface; BORDER (when non-NIL) strokes a 1px token border.
The radius comes from the theme's :RADIUS-CONTROL token.  Geometry outside the
given box is never changed."
  (let ((radius (max 0 (clim-theme-size gadget :radius-control 6))))
    (when background
      (eikonal.clim.extensions:draw-rounded-rectangle*
       gadget x1 y1 x2 y2
       :radius radius :filled t :ink background))
    (when border
      (eikonal.clim.extensions:draw-rounded-rectangle*
       gadget x1 y1 x2 y2
       :radius radius :filled nil :ink border
       :line-thickness (max 1 (clim-theme-size gadget :border-width 1))))))
