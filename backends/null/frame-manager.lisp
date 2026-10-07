;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2005 by Christophe Rhodes <c.rhodes@gold.ac.uk>
;;;
;;; ---------------------------------------------------------------------------
;;;

(in-package "EIKONAL.MCCLIM.NULL")

(defclass null-frame-manager (standard-frame-manager)
  ())

(defmethod climb:make-frame-manager ((port null-port))
  (make-instance 'null-frame-manager :port port))

(defmethod eikonal.clim:adopt-frame :after
    ((fm null-frame-manager) (frame eikonal.clim:application-frame))
  ())

(defmethod note-space-requirements-changed :after ((graft null-graft) pane)
  (declare (ignore pane))
  ())
