;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 1998-2000 by Michael McDonald <mikemac@mikemac.com>
;;;  (c) copyright 2001-2002 by Tim Moore <moore@bricoworks.com>
;;;  (c) copyright 2020-2026 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Implementatino of the presentation history. They are not well-specified in
;;; CLIM II, but it seems that they are mostly useful in ACCEPT. Entries in the
;;; history object are vectors that contain the input that replaces the part of
;;; the line that is currently edited. Items does not necessarily parse to the
;;; presentation type -- this is to enable users i.e to insert incomplete input.
;;;

(in-package "EIKONAL.CLIM.INTERNALS")

;;; This allocates a hash table even if the frame doesn't support
;;; histories!  I'm over it already. -- moore
(defclass presentation-history-mixin ()
  ((presentation-history :accessor frame-presentation-history
                         :initform (make-hash-table :test #'eq)))
  (:documentation "Mixin class for frames that implements presentation
type histories"))

(define-presentation-generic-function %presentation-type-history
    presentation-type-history
  (type-key parameters type))

;;; This function should exist for convenience even if not mentioned in the
;;; spec.

(defun presentation-type-history (type)
  (funcall-presentation-generic-function presentation-type-history type))

(defclass presentation-history ()
  ((stack :accessor presentation-history-array
          :initform (make-array 1 :fill-pointer 0
                                  :adjustable t)
          :documentation "The history, with the newest objects at
the end of the array. Should be a vector.")
   (pointer :accessor presentation-history-pointer
            :initform nil
            :documentation "The index of the \"current\" object,
used when navigating the history. If NIL, means that no
navigation has yet been performed."))
  (:documentation "Class for objects that contain the input history for
a specific type."))

(define-default-presentation-method presentation-type-history (type)
  (let ((frame *application-frame*))
    (and (frame-maintain-presentation-histories frame)
         (with-presentation-type-decoded (name) type
           (let* ((ptype (get-ptype-metaclass name))
                  (history (history ptype)))
             (case history
               ((t)
                (let ((history-table (frame-presentation-history frame)))
                  (ensure-gethash name history-table
                    (make-instance 'presentation-history))))
               ((nil)
                nil)
               (otherwise
                (funcall-presentation-generic-function presentation-type-history
                                                       type))))))))

(defun presentation-history-insert (history result)
  "Unconditionally insert vector RESULT at the top of the presentation history
HISTORY, as the most recently added object."
  (vector-push-extend result (presentation-history-array history)))

(defun presentation-history-top (history)
  "Find the topmost (most recently added) object of HISTORY. If no object can be
found, returns NIL."
  (let ((array (presentation-history-array history)))
    (if (emptyp array)
        nil
        (last-elt array))))

(defun presentation-history-add (history result)
  "Push RESULT to the HISTORY unless it is already at the front."
  (let ((top-result (presentation-history-top history)))
    (unless (equals result top-result)
      (presentation-history-insert history result))))
