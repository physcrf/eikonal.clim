;;; CG1.0: public helpers built on the exported queue accessors.
;;;
;;; `QUEUE-HEAD` is now exported from EIKONAL.CLIM (the accessor itself lives on
;;; the public symbol because the internals package inherits it), so the
;;; application can peek at pending events without spelling
;;; EIKONAL.CLIM.INTERNALS::.  Emptiness is the one check several call sites
;;; were hand-writing.
;;;
;;; NOTE: EIKONAL.CLIM does not import CL:DEFUN (the package imports individual
;;; CL symbols), so the definition must spell CL:DEFUN.
(cl:in-package #:eikonal.clim)

(cl:defun event-queue-empty-p (queue)
  "True when QUEUE has no pending events (including due scheduled ones)."
  (cl:when queue
    ;; Match EVENT-LISTEN: move due timer events into the queue before testing.
    (eikonal.clim.internals::check-schedule queue))
  (cl:or (cl:null queue) (cl:null (queue-head queue))))

;;; CG1.2: function events and accepting-values restart helpers.
;;;
;;; The application needs to schedule a function into the frame event loop (for
;;; the probe/test seam of ASK) and to submit/cancel an ACCEPTING-VALUES form
;;; without naming the internals restart symbols.

(cl:defun queue-function-event (sheet function)
  "Queue FUNCTION to run in SHEET's event loop; returns the event."
  (cl:let ((event (cl:make-instance 'eikonal.clim.internals::lambda-event
                                 :sheet sheet
                                 :thunk function)))
    (queue-event sheet event)
    event))

(cl:defun schedule-function-event (sheet function delay)
  "Schedule FUNCTION to run in SHEET's event loop after DELAY seconds."
  (cl:let ((event (cl:make-instance 'eikonal.clim.internals::lambda-event
                                    :sheet sheet
                                    :thunk function)))
    (eikonal.clim.extensions:schedule-event sheet event delay)
    event))

(cl:defun submit-accept-values ()
  "Submit the active ACCEPTING-VALUES form with its displayed values.

This is the programmatic/auto-submit seam: it does not call AV-VERIFY, so a
probe (or a timeout path) can submit the form even while a field is not yet
valid.  The keyboard accelerator keeps the verifying path."
  (cl:let ((av eikonal.clim.internals::*accepting-values-stream*))
    (cl:if av
           (eikonal.clim.internals::submit-accepting-values av :verify nil)
           (cl:when (cl:find-restart 'eikonal.clim.internals::submit)
             (cl:invoke-restart 'eikonal.clim.internals::submit)))))

(cl:defun cancel-accept-values ()
  "Invoke the CANCEL restart of the active ACCEPTING-VALUES form, if any."
  (when (cl:find-restart 'eikonal.clim.internals::cancel)
    (cl:invoke-restart 'eikonal.clim.internals::cancel)))
