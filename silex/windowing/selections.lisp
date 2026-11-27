;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2026 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Selection protocol implementation. This is a hybrid abstraction that is
;;; meant to work with producer/consumer and with store/load clipboard systems.
;;; 
;;; This file provides also a default implementation for BASIC-PORT that works
;;; on boxes contained in the image. Notably BOX argument is specialized to
;;; symbol, so it provides an implementation for :LOCAL-SELECTION and a fallback
;;; for boxes :CLIPBOARD, :PRIMARY and :SECONDARY.
;;;
(in-package "EIKONAL.CLIM.INTERNALS")

;;; Internal bookkeeping

;;; Local storage for :LOCAL-SELECTION and fallbacks.

(defun port-selection-boxes (port)
  (check-type port basic-port)
  (or (get-property port :selection-boxes)
      (set-property port :selection-boxes (make-hash-table))))

(defun stored-object (port box)
  (check-type box symbol)
  (assert (not (null box)))
  (gethash box (port-selection-boxes port)))

(defsetf stored-object (port box) (value)
  (once-only (port box value)
    `(progn
       (check-type ,box symbol)
       (assert (not (null ,box)))
       (if (null ,value)
           (remhash ,box (port-selection-boxes ,port))
           (setf (gethash ,box (port-selection-boxes ,port)) ,value)))))

;;; These are necessary to enable cancellation when sheets are degrafted.

(defun port-selection-actions (port)
  (check-type port basic-port)
  (or (get-property port :selection-actions)
      (set-property port :selection-actions (make-hash-table))))

(defun port-add-selection-action (port action)
  (let ((actions (port-selection-actions port))
        (sheet (selection-sheet action)))
    (push action (gethash sheet actions))))

(defun port-del-selection-action (port action)
  (let ((actions (port-selection-actions port))
        (sheet (selection-sheet action)))
    (setf (gethash sheet actions)
          (delete action (gethash sheet actions)))))

(defun port-release-sheet-selection-actions (port sheet)
  (let (sheet-actions)
    (with-port-locked (port)
      (let ((actions (port-selection-actions port)))
        (setf sheet-actions (gethash sheet actions))
        (remhash sheet actions)))
    (dolist (action sheet-actions)
      (let ((box (selection-box action)))
        (etypecase action
          (selection-publish
           (port-release-selection port box action))
          (selection-request
           (port-cancel-selection-request
            port box action :failure :degrafted)))))))

;;; Implements a protocol requirement. Backends may specialize this method to
;;; terminate pending transfers too, although this is not required.
(defmethod note-sheet-degrafted-internal :before ((port basic-port) (sheet basic-sheet))
  (port-release-sheet-selection-actions port sheet))

;;; Conditions
(define-condition selection-error (error)
  ((failure :initarg :failure :reader selection-error-failure)
   (cause   :initarg :cause   :reader selection-error-cause))
  (:default-initargs :failure :unknown :cause nil))

(define-condition selection-publish-error (selection-error)
  ((publish :initarg :publish :reader selection-error-publish)))

(define-condition selection-request-error (selection-error)
  ((request :initarg :request :reader selection-error-request)))

;;; Events
(define-event-class selection-event (window-manager-event)
  ;; Note: ACTION slot is coalesced between event classes.
  ((action :initarg :action :reader selection-event-action)))

(define-event-class selection-clear-event (selection-event)
  ((action :initarg :publish :reader selection-event-publish)))

(define-event-class selection-abort-event (selection-event)
  ((action :initarg :request :reader selection-event-request)
   (failure :initarg :failure :reader selection-event-failure)
   (cause   :initarg :cause   :reader selection-event-cause))
  (:default-initargs :failure :unknown :cause nil))

(define-event-class selection-paste-event (selection-event)
  ((action :initarg :request :reader selection-event-request)
   (value   :initarg :value   :reader selection-event-value)
   (format  :initarg :format  :reader selection-event-format)))

;;; Classes
(defclass selection-action ()
  ((sheet :initarg :sheet :reader selection-sheet)
   (formats :initarg :formats :reader selection-formats)
   ;; The port is the only writer and they are responsible for ensuring that the
   ;; operation is atomic. The port should never overwrite the terminal state.
   ;; Shared selection boxes must take care to synchronize this slot globally.
   ;;
   ;; INV unsubmitted(nil) -> {:requested, :published} -> :terminated
   (state :initarg :state :accessor selection-state)
   ;; SELECTION-BOX stores the box after the action is submitted. The value of
   ;; this slot never changes afterwards.
   (box :initarg :place :accessor selection-box)
   ;; SELECTION-EVENT stores the latest event pertaining the action.
   (event :initarg :event :accessor selection-event)
   ;; Backend hook to store the action context.
   (token :initarg :token :accessor selection-token))
  (:default-initargs :place nil :state nil :token nil :event nil))

(defmethod print-object ((self selection-action) stream)
  (print-unreadable-object (self stream :type t :identity nil)
    (format stream "~s" (selection-state self))))

(defclass selection-publish (selection-action)
  ((value :initarg :value :reader selection-value)))

(defun make-selection-publish (sheet value formats)
  (make-instance 'selection-publish :sheet sheet :value value
                                    :formats formats))

(defclass selection-request (selection-action)
  ())

(defun make-selection-request (sheet formats)
  (make-instance 'selection-request :sheet sheet
                                    :formats formats))

;;; Internal helpers.

;;; Deferred decision: should box be shared between ports? Currently they are
;;; port local. Could be expanded into specializable INVOKE-WITH-BOX-LOCK. When
;;; you do that, make sure that concurrent actions don't corrupt backpointers in
;;; PORT-SELECTION-ACTIONS (which are local to the port).

(defmacro with-box-locked ((port box) &body body)
  (declare (ignore box))
  `(with-port-locked (,port) ,@body))

;;; INV this function must be called with box locked.
(defun synthesize-terminal-selection-event (port box action type &rest initargs)
  (when (and (eql box (selection-box action))
             (not (eql(selection-state action) :terminated)))
    (let* ((sheet (selection-sheet action))
           (event (apply #'make-instance type
                         :sheet sheet :action action initargs)))
      (setf (selection-event action) event)
      (setf (selection-state action) :terminated)
      (port-del-selection-action port action)
      (return-from synthesize-terminal-selection-event event)))
  nil)

(defun distribute-terminal-selection-event (port box action type &rest initargs)
  (when-let ((event (with-box-locked (port box)
                      (apply #'synthesize-terminal-selection-event
                             port box action type initargs))))
    (distribute-event port event)
    event))

;;; Port protocols for conversions

(defun selection-format-compatible-p (port box sheet format-1 format-2)
  "Do FORMAT-1 and FORMAT-2 name a compatible selection format?

T is the wildcard accepted by REQUEST-SELECTION ("any type"); otherwise the
port's format equality is authoritative.  Without this check a request for an
incompatible type would still receive the stored object, and the caller could
not tell that no translation happened."
  (or (eq format-1 t)
      (eq format-2 t)
      (port-selection-format-equal-p port box sheet format-1 format-2)))

(defgeneric port-materialize-selection (port box sheet lisp-object lisp-format wire-format)
  (:method ((port basic-port) (box symbol) sheet lisp-object lisp-format wire-format)
    (when (selection-format-compatible-p port box sheet lisp-format wire-format)
      (values lisp-object lisp-format))))

(defgeneric port-internalize-selection (port box sheet wire-object wire-format lisp-format)
  (:method ((port basic-port) (box symbol) sheet wire-object wire-format lisp-format)
    (when (selection-format-compatible-p port box sheet wire-format lisp-format)
      (values wire-object wire-format))))

(defgeneric port-list-selection-wire-formats (port box sheet lisp-format)
  (:method ((port basic-port) (box symbol) sheet lisp-format)
    (list lisp-format)))

(defgeneric port-list-selection-lisp-formats (port box sheet wire-format)
  (:method ((port basic-port) (box symbol) sheet wire-format)
    (list wire-format)))

(defgeneric port-selection-format-equal-p (port box sheet format-1 format-2)
  (:method ((port basic-port) box sheet format-1 format-2)
    (equals format-1 format-2)))

;;; Port protocols for publish/release

(defun %publish-selection (port box publish)
  (with-box-locked (port box)
    (when (null (selection-state publish))
      (let ((old-publish (stored-object port box)))
        (port-add-selection-action port publish)
        (setf (selection-box publish) box)
        (setf (selection-state publish) :published)
        (setf (stored-object port box) publish)
        (return-from %publish-selection
          (and old-publish
               (synthesize-terminal-selection-event
                port box old-publish 'selection-clear-event))))))
  (error 'selection-publish-error :publish publish
                                  :failure :naughty
                                  :cause "Reused publish."))

(defgeneric port-publish-selection (port box publish)
  (:method ((port basic-port) (box symbol) publish)
    (when-let ((event (%publish-selection port box publish)))
      (distribute-event port event))
    publish))

(defun %release-selection (port box publish)
  (with-box-locked (port box)
    (when (eql (stored-object port box) publish)
      (setf (stored-object port box) nil)
      (return-from %release-selection
        (synthesize-terminal-selection-event
         port box publish 'selection-clear-event))))
  nil)

(defgeneric port-release-selection (port box publish)
  (:method ((port basic-port) (box symbol) publish)
    ;; The legacy sheet-level API ignored the publish argument; accepting NIL
    ;; means "release whatever currently occupies BOX" and keeps RELEASE-SELECTION
    ;; usable by callers that did not keep the object returned by PUBLISH.
    (when-let ((event (%release-selection port box (or publish (stored-object port box)))))
      (distribute-event port event)
      event)))

(defun %request-selection (port box request)
  (with-box-locked (port box)
    (when (null (selection-state request))
      (port-add-selection-action port request)
      (setf (selection-box request) box)
      (setf (selection-state request) :requested)
      (return-from %request-selection
        (stored-object port box))))
  (error 'selection-request-error :request request
                                  :failure :naughty
                                  :cause "Reused request."))

;;; Here we do an awkward dance around formats that are usually the same. Let's
;;; hope that backend developers will learn something from this painful (usually
;;; no-op) negotiation! That said there are meaningful in-image translations,
;;; like :OBJECT -> :STRING, so it is not literally pointless. -- jd 2026-08-20
(defun %fulfill-selection (port box publish request)
  (let ((sheet-1 (selection-sheet publish))
        (sheet-2 (selection-sheet request))
        (lisp-object (selection-value publish)))
    (dolist (lisp-format (selection-formats publish))
      (dolist (wire-format (port-list-selection-wire-formats port box sheet-1
                                                             lisp-format))
        (when-let ((wire-object (port-materialize-selection
                                 port box sheet-1
                                 lisp-object lisp-format wire-format)))
          (dolist (requested-format (selection-formats request))
            (multiple-value-bind (lisp-object lisp-format)
                (port-internalize-selection port box sheet-2
                                            wire-object wire-format requested-format)
              (when lisp-object
                (return-from %fulfill-selection
                  (values lisp-object lisp-format))))))))))

(defgeneric port-request-selection (port box request)
  (:method ((port basic-port) (box symbol) request)
    (flet ((cancel ()
             (return-from port-request-selection
               (distribute-terminal-selection-event port box request
                                                    'selection-abort-event
                                                    :failure :unavailable))))
      (let ((publish (%request-selection port box request)))
        (when (null publish)
          (cancel))
        (multiple-value-bind (lisp-object lisp-format)
            (%fulfill-selection port box publish request)
          (when (null lisp-format)
            (cancel))
          (distribute-terminal-selection-event port box request
                                               'selection-paste-event
                                               :value lisp-object
                                               :format lisp-format))))))

(defgeneric port-cancel-selection-request (port box request &key failure cause)
  (:method ((port basic-port) (box symbol) request
            &key (failure :aborted) cause)
    (distribute-terminal-selection-event port box request
                                         'selection-abort-event
                                         :failure failure :cause cause)))

;;; Consumer API

(defgeneric publish-selection (sheet box value formats)
  (:method (sheet box value formats)
    (let ((port (port sheet))
          (item (make-selection-publish sheet value
                                        (ensure-list formats))))
      (port-publish-selection port box item)
      item)))

(defgeneric release-selection (sheet box publish)
  (:method (sheet box publish)
    (let ((port (port sheet)))
      (port-release-selection port box publish))))

(defgeneric request-selection (sheet box format &key timeout errorp)
  (:method (sheet box format &key timeout errorp)
    (let ((port (port sheet))
          (request (make-selection-request sheet (ensure-list format))))
      (unwind-protect
           (flet ((done-p ()
                    ;; INV here we assume that first the event is assigned and
                    ;; then the state.
                    (eql (selection-state request) :terminated)))
             (port-request-selection port box request)
             (with-timeout-decay-loop (tvar timeout)
               (cond
                 ((done-p)
                  (loop-finish))
                 ((and tvar (zerop tvar))
                  ;; No-op if already terminated.
                  (port-cancel-selection-request port box request :failure :timeout)))
               (if (port-event-process port)
                   (event-listen-or-wait sheet :timeout tvar :wait-function #'done-p)
                   (process-next-event port :timeout tvar :wait-function #'done-p)))
             (let ((event (selection-event request)))
               (etypecase event
                 (selection-paste-event
                  (values (selection-event-value event)
                          (selection-event-format event)))
                 (selection-abort-event
                  (when errorp
                    (error 'selection-request-error
                           :request request
                           :failure (selection-event-failure event)
                           :cause (selection-event-cause event)))))))
        ;; No-op if already terminated.
        (port-cancel-selection-request port box request :failure :aborted)))))

;;; Helpers

(defun compute-published-wire-format-paths (port box sheet advertised-lisp-formats)
  "Computes all wire formats achievable from lisp formats (lisp->wire)."
  (mapcar (lambda (lisp-format)
            (cons lisp-format (port-list-selection-wire-formats port box sheet lisp-format)))
          advertised-lisp-formats))

(defun compute-requested-wire-format-paths (port box sheet requested-lisp-formats advertised-wire-formats)
  "Computes all wire formats achievable into lisp formats (lisp<-wire)."
  (mapcar (lambda (lisp-format)
            (cons lisp-format
                  (intersection advertised-wire-formats
                                (port-list-selection-wire-formats port box sheet lisp-format)
                                :test (curry #'port-selection-format-equal-p port box sheet))))
          requested-lisp-formats))

;;; This function computes the list of wire formats ready for the advertiser
;;; that preserves the correct order and deduplicates the result.
(defun compute-published-wire-formats (port box sheet lisp-formats)
  "Computes a list of all wire formats achievable from lisp formats (lisp->wire)."
  (remove-duplicates
   (mappend #'cdr (compute-published-wire-format-paths port box sheet lisp-formats))
   :test (curry #'port-selection-format-equal-p port box sheet)
   :from-end t))

(defun compute-requested-wire-formats (port box sheet lisp-formats wire-formats)
  "Computes a list of all wire formats that lead to lisp formats (lisp<-wire)."
  (remove-duplicates
   (mappend #'cdr (compute-requested-wire-format-paths port box sheet lisp-formats wire-formats))
   :test (curry #'port-selection-format-equal-p port box sheet)
   :from-end t))
