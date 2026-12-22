;;;; CL2.4b minimal splitter layout.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.splitter
  :in :eikonal.clim)

(test splitter.compose-space
  "The splitter combines two children and enforces minimum split sizes."
  (let* ((first (make-instance 'badge-pane :label ""))
         (second (make-instance 'badge-pane :label ""))
         (splitter (make-instance 'splitter-pane
                                  :first first :second second
                                  :orientation :horizontal)))
    (is (eq first (splitter-pane-first splitter)))
    (is (eq second (splitter-pane-second splitter)))
    (is (= 2 (length (sheet-children splitter))))
    (let ((space (compose-space splitter)))
      (is (= 86 (space-requirement-width space)))
      (is (= 22 (space-requirement-height space)))
      (is (= 86 (space-requirement-min-width space)))))
  (let* ((first (make-instance 'badge-pane :label ""))
         (second (make-instance 'badge-pane :label ""))
         (splitter (make-instance 'splitter-pane
                                  :first first :second second
                                  :orientation :vertical)))
    (let ((space (compose-space splitter)))
      (is (= 40 (space-requirement-width space)))
      (is (= 86 (space-requirement-height space)))))
  (let* ((first (make-instance 'badge-pane :label ""))
         (second (make-instance 'badge-pane :label ""))
         (splitter (make-instance 'splitter-pane
                                  :first first :second second
                                  :orientation :vertical
                                  :min-first 0 :min-second 0)))
    (is (= 50 (space-requirement-height (compose-space splitter))))))

(test splitter.accessors-and-edges
  "Configuration accessors and nil/one-child layouts stay safe."
  (let ((splitter (make-instance 'splitter-pane
                                 :orientation :vertical
                                 :ratio 0.25
                                 :divider-width 8
                                 :min-first 30
                                 :min-second 50
                                 :label "main"
                                 :disabled-p t)))
    (is (eq :vertical (splitter-pane-orientation splitter)))
    (is (= 0.25 (splitter-pane-ratio splitter)))
    (is (= 8 (splitter-pane-divider-width splitter)))
    (is (= 30 (splitter-pane-min-first splitter)))
    (is (= 50 (splitter-pane-min-second splitter)))
    (is (equal "main" (splitter-pane-label splitter)))
    (is (splitter-pane-disabled-p splitter)))
  (let ((empty (make-instance 'splitter-pane)))
    (let ((space (compose-space empty)))
      (is (= 0 (space-requirement-width space)))
      (is (= 0 (space-requirement-height space)))))
  (let* ((child (make-instance 'badge-pane :label ""))
         (splitter (make-instance 'splitter-pane :first child)))
    (let ((space (compose-space splitter)))
      (is (= 40 (space-requirement-width space)))
      (is (= 22 (space-requirement-height space))))))
