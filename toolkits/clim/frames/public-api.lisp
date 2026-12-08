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
  "True when QUEUE has no pending events."
  (cl:or (cl:null queue) (cl:null (queue-head queue))))
