;;;; CL2.4b minimal dock layout.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.dock
  :in :eikonal.clim)

(test dock.compose-space
  "Dock composes center plus fixed top/bottom/left/right sizes."
  (let* ((center (make-instance 'badge-pane :label ""))
         (left (make-instance 'badge-pane :label ""))
         (right (make-instance 'badge-pane :label ""))
         (top (make-instance 'badge-pane :label ""))
         (bottom (make-instance 'badge-pane :label ""))
         (dock (make-instance 'dock-pane
                              :center center :left left :right right
                              :top top :bottom bottom
                              :left-width 50 :right-width 50
                              :top-height 30 :bottom-height 20
                              :label "main")))
    (is (eq center (dock-pane-center dock)))
    (is (eq left (dock-pane-left dock)))
    (is (eq right (dock-pane-right dock)))
    (is (eq top (dock-pane-top dock)))
    (is (eq bottom (dock-pane-bottom dock)))
    (is (equal "main" (dock-pane-label dock)))
    (is (= 5 (length (sheet-children dock))))
    (let ((space (compose-space dock)))
      (is (= 140 (space-requirement-width space)))
      (is (= 74 (space-requirement-height space)))))
  (let* ((center (make-instance 'badge-pane :label ""))
         (dock (make-instance 'dock-pane :center center)))
    (let ((space (compose-space dock)))
      (is (= 40 (space-requirement-width space)))
      (is (= 22 (space-requirement-height space)))))
  (let ((dock (make-instance 'dock-pane)))
    (let ((space (compose-space dock)))
      (is (= 0 (space-requirement-width space)))
      (is (= 0 (space-requirement-height space))))))

(test dock.sizes-and-structure
  "Dock accessors expose configured side sizes and child structure."
  (let* ((center (make-instance 'badge-pane :label ""))
         (left (make-instance 'badge-pane :label ""))
         (dock (make-instance 'dock-pane
                              :center center :left left
                              :left-width 42 :right-width 43
                              :top-height 12 :bottom-height 13)))
    (is (= 42 (dock-pane-left-width dock)))
    (is (= 43 (dock-pane-right-width dock)))
    (is (= 12 (dock-pane-top-height dock)))
    (is (= 13 (dock-pane-bottom-height dock)))
    (is (null (dock-pane-right dock)))
    (is (null (dock-pane-top dock)))
    (is (= 2 (length (sheet-children dock))))
    (is (member center (sheet-children dock) :test #'eq))
    (is (member left (sheet-children dock) :test #'eq))))
