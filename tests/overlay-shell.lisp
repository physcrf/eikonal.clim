;;;; CL2.1 overlay positioning and shell defaults.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.overlay
  :in :eikonal.clim)

(test overlay.position-below-and-flip
  "A child goes below the anchor, or above when there is no room below."
  (let* ((parent (make-bounding-rectangle 0 0 1000 800))
         (anchor (make-bounding-rectangle 100 100 200 120)))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent anchor 150 100
                          :direction :below :gap 8 :margin 8)
      (is (= x 100))
      (is (= y 128))
      (is (eq direction :below))
      (is (not (null fits))))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent
                          (make-bounding-rectangle 100 700 200 720)
                          150 100
                          :direction :below :gap 8 :margin 8)
      (is (= x 100))
      (is (= y 592))
      (is (eq direction :above))
      (is (not (null fits))))))

(test overlay.position-clamps-to-margin
  "Placement clamps inside the parent margin instead of leaving the viewport."
  (let* ((parent (make-bounding-rectangle 0 0 1000 800))
         (anchor (make-bounding-rectangle 950 100 980 120)))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent anchor 150 100
                          :direction :below :gap 8 :margin 8)
      (is (= x 842))
      (is (= y 128))
      (is (eq direction :below))
      (is (not (null fits))))))

(test overlay.position-horizontal
  "Right placement flips left; vertical alignment follows :align."
  (let* ((parent (make-bounding-rectangle 0 0 1000 800))
         (anchor (make-bounding-rectangle 800 100 850 150)))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent anchor 100 60
                          :direction :right :gap 8 :margin 8)
      (is (= x 858))
      (is (= y 100))
      (is (eq direction :right))
      (is (not (null fits))))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent
                          (make-bounding-rectangle 950 100 980 150)
                          100 60
                          :direction :right :gap 8 :margin 8)
      (is (= x 842))
      (is (= y 100))
      (is (eq direction :left))
      (is (not (null fits))))))

(test overlay.position-center
  "Center placement centers in the parent and reports oversized children."
  (let ((parent (make-bounding-rectangle 0 0 1000 800)))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent nil 200 100 :direction :center :margin 8)
      (is (= x 400))
      (is (= y 350))
      (is (eq direction :center))
      (is (not (null fits))))
    (multiple-value-bind (x y direction fits)
        (overlay-position parent nil 1200 100 :direction :center :margin 8)
      (is (= x 8))
      (is (= y 350))
      (is (not fits))
      (is (eq direction :center)))))

(test overlay.anchor-keywords-and-lists
  "Parent/corner keywords and coordinate lists resolve to rectangles."
  (let ((parent (make-bounding-rectangle 10 20 110 220)))
    (multiple-value-bind (x1 y1 x2 y2)
        (bounding-rectangle* (overlay-anchor-rectangle parent :top-right))
      (is (= x1 110))
      (is (= y1 20))
      (is (= x2 110))
      (is (= y2 20)))
    (multiple-value-bind (x1 y1 x2 y2)
        (bounding-rectangle* (overlay-anchor-rectangle parent :bottom-left))
      (is (= x1 10))
      (is (= y1 220))
      (is (= x2 10))
      (is (= y2 220)))
    (multiple-value-bind (x1 y1 x2 y2)
        (bounding-rectangle* (overlay-anchor-rectangle parent :parent))
      (is (= x1 10))
      (is (= y1 20))
      (is (= x2 110))
      (is (= y2 220)))
    (multiple-value-bind (x1 y1 x2 y2)
        (bounding-rectangle* (overlay-anchor-rectangle parent '(30 40 50 60)))
      (is (= x1 30))
      (is (= y1 40))
      (is (= x2 50))
      (is (= y2 60)))
    (is (null (overlay-anchor-rectangle parent nil)))
    (signals error (overlay-anchor-rectangle parent :bogus))))

(test overlay.shell-defaults
  "The shell composes from its content and refuses an ungrafted parent."
  (let* ((content (make-instance 'application-pane :width 200 :height 80))
         (shell (make-instance 'overlay-shell :contents (list content)))
         (requirement (compose-space shell)))
    (is (null (overlay-shell-active-p shell)))
    (is (= (space-requirement-width requirement) 200))
    (is (= (space-requirement-height requirement) 80))
    (signals error
      (show-overlay-shell shell (make-instance 'overlay-pane)))
    (finishes (hide-overlay-shell shell))))

(test overlay.shell-subclass-defaults
  "Tooltip/popover/toast/modal carry the expected lifecycle defaults."
  (let ((tooltip (make-instance 'tooltip-shell
                                :contents (list (make-instance 'application-pane)))))
    (is (null (eikonal.clim.internals::overlay-shell-close-on-outside-click-p
               tooltip)))
    (is (null (eikonal.clim.internals::overlay-shell-blocking-p tooltip)))
    (is (= 4 (eikonal.clim.internals::overlay-shell-timeout tooltip)))
    (is (eq :center (eikonal.clim.internals::overlay-shell-align tooltip))))
  (let ((popover (make-instance 'popover-shell
                                :contents (list (make-instance 'application-pane)))))
    (is (eikonal.clim.internals::overlay-shell-close-on-outside-click-p
         popover))
    (is (eikonal.clim.internals::overlay-shell-focus-p popover))
    (is (null (eikonal.clim.internals::overlay-shell-timeout popover))))
  (let ((toast (make-instance 'toast-shell
                              :contents (list (make-instance 'application-pane)))))
    (is (null (eikonal.clim.internals::overlay-shell-close-on-outside-click-p
               toast)))
    (is (eq :top-right (eikonal.clim.internals::overlay-shell-anchor toast)))
    (is (eq :end (eikonal.clim.internals::overlay-shell-align toast)))
    (is (= 16 (eikonal.clim.internals::overlay-shell-margin toast)))
    (is (= 4 (eikonal.clim.internals::overlay-shell-timeout toast))))
  (let ((modal (make-instance 'modal-shell
                              :contents (list (make-instance 'application-pane)))))
    (is (eikonal.clim.internals::overlay-shell-blocking-p modal))
    (is (eikonal.clim.internals::overlay-shell-focus-p modal))
    (is (null (eikonal.clim.internals::overlay-shell-close-on-outside-click-p
               modal)))
    (is (eq :center (eikonal.clim.internals::overlay-shell-preferred-direction
                     modal)))
    (is (not (eq (eikonal.clim.internals::overlay-shell-scrim-ink modal)
                 +transparent-ink+)))))
