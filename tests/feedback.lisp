;;;; CL2.4a feedback pane models and callbacks.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.feedback
  :in :eikonal.clim)

(test feedback.badge
  "Badge exposes label/tone and a compact preferred size."
  (let ((badge (make-instance 'badge-pane
                              :label "New" :tone :success)))
    (is (equal "New" (badge-pane-label badge)))
    (is (eq :success (badge-pane-tone badge)))
    (let ((space (compose-space badge)))
      (is (= 22 (space-requirement-height space)))
      (is (>= (space-requirement-width space) 40)))))

(test feedback.alert
  "Alert callbacks fire programmatically and compose-space follows content."
  (let* ((dismissed nil)
         (count 0)
         (alert (make-instance
                 'alert-pane
                 :title "Heads up"
                 :message "Line one"
                 :tone :warning
                 :dismissible-p t
                 :on-dismiss (lambda (pane)
                               (setf dismissed pane)
                               (incf count)))))
    (is (equal "Heads up" (alert-pane-title alert)))
    (is (equal "Line one" (alert-pane-message alert)))
    (is (eq :warning (alert-pane-tone alert)))
    (is (alert-pane-dismissible-p alert))
    (let ((one-line (space-requirement-height (compose-space alert))))
      (setf (alert-pane-message alert)
            (format nil "Line one~%Line two"))
      (let ((two-lines (space-requirement-height
                        (compose-space alert))))
        (is (> two-lines one-line))))
    (is (eq alert (alert-pane-dismiss alert)))
    (is (eq alert dismissed))
    (is (= 1 count))
    (alert-pane-dismiss alert)
    (is (= 2 count)))
  (let ((alert (make-instance 'alert-pane
                              :dismissible-p nil)))
    (is (not (alert-pane-dismissible-p alert)))))

(test feedback.empty-state
  "Empty-state activation respects the action-enabled flag."
  (let* ((activated nil)
         (count 0)
         (state (make-instance
                 'empty-state-pane
                 :title "Nothing here"
                 :message "Create the first item."
                 :action-label "Create"
                 :on-action (lambda (pane)
                              (setf activated pane)
                              (incf count)))))
    (is (equal "Nothing here" (empty-state-pane-title state)))
    (is (equal "Create the first item."
               (empty-state-pane-message state)))
    (is (equal "Create" (empty-state-pane-action-label state)))
    (is (empty-state-pane-action-enabled-p state))
    (is (>= (space-requirement-height (compose-space state)) 80))
    (is (eq state (empty-state-pane-activate state)))
    (is (eq state activated))
    (is (= 1 count))
    (setf (empty-state-pane-action-enabled-p state) nil)
    (is (null (empty-state-pane-activate state)))
    (is (= 1 count))))

(test feedback.animation-panes
  "Spinner/skeleton have deterministic sizes and optional animation."
  (let ((spinner (make-instance 'spinner-pane
                                :size 30 :dot-count 6
                                :animated-p nil)))
    (is (= 30 (spinner-pane-size spinner)))
    (is (= 6 (spinner-pane-dot-count spinner)))
    (is (not (eikonal.clim.internals::feedback-animated-p spinner)))
    (let ((space (compose-space spinner)))
      (is (= 30 (space-requirement-width space)))
      (is (= 30 (space-requirement-height space)))))
  (let ((skeleton (make-instance 'skeleton-pane
                                 :lines 3 :line-height 10 :gap 6)))
    (is (= 3 (skeleton-pane-lines skeleton)))
    (is (= 10 (skeleton-pane-line-height skeleton)))
    (is (= 6 (skeleton-pane-gap skeleton)))
    (is (eikonal.clim.internals::feedback-animated-p skeleton))
    (let ((space (compose-space skeleton)))
      (is (= 180 (space-requirement-width space)))
      (is (= 42 (space-requirement-height space))))))
