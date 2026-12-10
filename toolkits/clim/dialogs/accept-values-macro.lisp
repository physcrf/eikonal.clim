;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2025 by Daniel Kochmański <daniel.turtlewareeu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; EXIT-BOXES interpretation:
;;;
;;; The specification of EXIT-BOXES is lousy. Genera specified it is a boolean,
;;; but CLIM II says that default bahaves as if the following were supplied:
;;;
;;;   '((:exit "<End> uses these values")
;;;     (:abort "<Abort> aborts"))
;;;
;;; Technically presentation of exit buttons could be customized by subclassing
;;; ACCEPT-VALUES and specializing DISPLAY-EXIT-BOXES, but there is no protocol
;;; to query boxes specified by the user. Our interpretation of this argument is
;;; that this initarg may contain only entries for :EXIT and :ABORT and the list
;;; has the following shape and defaults:
;;;
;;;   (button-type pointer-documentation &key label)
;;;
;;; Where LABEL defaults to (string-capitalize button-type). This way it is
;;; possible to declare that some buttons are not present and to specify labels.
;;; We also change a bit default pointer documentation to:
;;;
;;;   '((:exit "Submit this form" :label "OK")
;;;     (:abort "Abort this form" :label "Cancel"))
;;; 
;;; To add other buttons use ACCEPT-VALUES-COMMAND-BUTTON. They will be
;;; displayed in the same row as "OK" and "Cancel", that is below the dialog.

(in-package "EIKONAL.CLIM.INTERNALS")

;;; FIXME some initargs are for the frame (frame-class, command-table, ...), and
;;; some are for the stream (scroll-bars, width, height, ...). -- jd 2025-09-23
(define-application-frame accept-values
    (standard-application-frame accept-values-mixin standard-encapsulating-stream)
  ((av-display-fun :accessor av-display-fun :initarg :displayer)
   (av-display-vals :accessor av-display-values :initform '())
   (av-display-exit :accessor av-display-exit-p :initform nil)
   ;; Initargs :FRAME-CLASS, :COMMAND-TABLE, :X-POSITION (->:LEFT), :Y-POSITION
   ;; (->:RIGHT), :WIDTH, :HEIGHT and :RESIZE-FRAME are MAKE-APPLICATION-FRAME.
   ;;
   ;; Moreover we need to keep track of the following options:
   (exit-boxes
    :initarg :exit-boxes
    :reader accept-values-exit-boxes)
   (initially-select-query-identifier
    :initarg :initially-select-query-identifier
    :reader initially-select-query-identifier
    :initform nil)
   (modify-initial-query
    :initarg :modify-initial-query
    :reader modify-initial-query
    :initform nil)
   (align-prompts
    :initarg :align-prompts
    :reader align-prompts
    :initform nil)
   ;; Frame options
   (own-window
    :initarg :own-window
    :reader accept-values-own-window-p
    :initform nil)
   ;; Stream options (applicable only when OWN-WINDOW is true).
   (view
    :initarg :default-view
    :initform +gadget-dialog-view+
    :accessor stream-default-view)
   (label
    :initarg :label
    :initform nil)
   (scroll-bars
    :initarg :scroll-bars
    :initform nil))
  (:menu-bar nil)
  (:pane (with-application-frame (frame)
           (with-slots (scroll-bars label view) frame
             (make-clim-stream-pane :type 'application-pane
                                    :scroll-bars scroll-bars
                                    :label label
                                    :default-view view
                                    :width 480 :height 360))))
  (:default-initargs :exit-boxes '((:exit "Submit this form" :label "OK")
                                   (:abort "Abort this form" :label "Cancel")))
  (:command-table (accept-values :inherit-from (accept-values-pane)
                                 :inherit-menu t)))

(defun accept-values-top-level (frame)
  (let* ((*command-parser* #'menu-command-parser)
         (*partial-command-parser* #'menu-read-remaining-arguments-for-partial-command)
         (av-stream frame)
         (*standard-input* frame)
         (*standard-output* frame)
         (*query-io* frame)
         #+ (or)
         (resizep (and (accept-values-own-window-p frame)
                       (frame-resize-frame frame)))
         (resyncp (resynchronize-every-pass frame)))
    (accept-values-pane-displayer frame av-stream
                                  :displayer #'display-accept-values
                                  :resynchronize-every-pass resyncp)
    ;; FIXME this is necessary to properly align gadgets. I don't want to dig
    ;; into table formatting and redisplay right now. -- jd 2026-03-20
    (accept-values-resynchronize av-stream)
    (when-let* ((qid (initially-select-query-identifier frame))
                (query (find-av-query qid frame)))
      (when (modify-initial-query frame)
        (setf (query-replace-p query) nil))
      (let ((event (make-instance 'lambda-event
                                  :sheet frame
                                  :thunk (curry #'av-invoke-query query))))
        (queue-event frame event)))
    (with-null-input-context ()
      (restart-case
          (letf (((stream-end-of-line-action av-stream) :allow)
                 ((stream-end-of-page-action av-stream) :allow))
            (loop (when-let ((command (read-frame-command frame)))
                    (execute-frame-command frame command))))
        (cancel ()
          (values))
        (submit (&rest values)
          (apply #'values values ))))))

(defmethod note-frame-enabled :after (fm (frame accept-values))
  (declare (ignore fm))
  (setf (slot-value frame 'stream)
        (frame-standard-output frame)))

(defmethod run-frame-top-level ((frame accept-values) &key &allow-other-keys)
  (accept-values-top-level frame))

(defmacro accepting-values ((&optional (stream t) &rest args)
                            &body body)
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (cont)
      `(flet ((,cont (,stream) ,@body))
         (invoke-accepting-values ,stream (function ,cont) ,@args)))))

;;; Display sections of the accepting values gadget.
(defgeneric display-av-label (frame stream view)
  (:method ((frame accept-values) stream view)
    (declare (ignore view))
    (unless (accept-values-own-window-p frame)
      (when-let ((label (slot-value frame 'label)))
        (format stream "~&~a~%" label)))))

(defgeneric display-av-queries (frame stream view)
  (:method ((frame accept-values) stream view)
    (declare (ignore view))
    (setf (slot-value frame 'stream) stream)
    (setf (av-display-values frame)
          (multiple-value-list
           (funcall (av-display-fun frame) frame)))))

(defgeneric display-accept-values (frame stream)
  (:method ((frame accept-values) stream)
    (let ((view (stream-default-view frame)))
      (display-av-label frame stream view)
      (display-av-queries frame stream view)
      (display-exit-boxes frame stream view))))


(defun av-focus-stream (stream query event)
  (unwind-protect
       (with-input-context ((query-ptype query))
           (object object-type)
           (let ((old-value (copy-seq (stream-input-buffer stream))))
             (when (query-replace-p query)
               (av-reset-stream stream ""))
             (setf (stream-open-p stream) t)
             (when event
               (stream-process-gesture stream event t))
             (handler-case (restart-input-editing stream)
               (:no-error (&rest values)
                 (declare (ignore values))
                 (av-apply-stream stream query))
               (abort-gesture ()
                 (av-reset-stream stream old-value))
               (serious-condition ()
                 (av-reset-stream stream old-value))))
         (t
          (av-update-query query object object-type)
          (av-reset-stream stream query)))
    (close stream)))

(defun av-query-prompt (query)
  (when-let* ((query-record (query-record query))
              (query-dialog (find-cached-output-record
                             query-record nil t
                             :unique-id :dialog-gadget
                             :unique-id-test #'eql)))
    (map-over-updating-output
     (lambda (record)
       (let ((unique-id (output-record-unique-id record)))
         (when (input-editing-stream-p unique-id)
           (return-from av-query-prompt unique-id))))
     query-dialog nil)
    nil))

;;; query <- stream
;;;
;;; KLUDGE to whisk away the accept-result from the buffer. -- jd 2025-12-18
(defun av-accept-from-stream (stream query)
  (reset-scan-pointer stream)
  (setf (stream-insertion-pointer stream)
        (stream-fill-pointer stream))
  (let ((type (query-ptype query)))
    (handler-case (stream-read-gesture stream :timeout 0)
      (accelerator-gesture (c)
        (let ((event (accelerator-gesture-event c)))
          (when (accept-result-p event)
            (let ((typ (accept-result-type event)))
              (when (presentation-subtypep typ type)
                (return-from av-accept-from-stream
                  (values (accept-result-object event) typ))))))))
    (let ((string (stream-input-buffer stream))
          (default (query-default-value query))
          (default-supplied-p (query-default-ptype query)))
      (if default-supplied-p
          (accept-from-string type string :default default
                                          :default-type type)
          (accept-from-string type string :default-type type)))))

(defun av-apply-stream (stream query)
  (handler-case
      (multiple-value-bind (object object-type)
          (av-accept-from-stream stream query)
        (av-update-query query object object-type))
    (error (condition)
      (declare (ignore condition))
      (let ((string (copy-seq (stream-input-buffer stream))))
        (if (and (presentation-subtypep (query-ptype query) 'string)
                 (equal string ""))
            ;; When the input is empty we may end up here.
            (av-update-query query string (query-ptype query))
            (av-update-query query string nil))))))

;;; stream <- (or string query)
(defun av-reset-stream (stream query)
  (setf (stream-scan-pointer stream)
        (stream-fill-pointer stream))
  (if (stringp query)
      (replace-input stream query)
      (if (query-current-ptype query)
          (presentation-replace-input stream
                                      (query-current-value query)
                                      (query-current-ptype query)
                                      (query-view query))
          (replace-input stream ""))))


(defun av-macro-submit ()
  (let ((av *accepting-values-stream*))
    (when (and (av-verify av) (find-restart 'submit))
      (accept-values-resynchronize av)
      (apply #'invoke-restart 'submit (av-display-values av)))))

;;; CG2.1 fix: the keyboard accelerator and SUBMIT-ACCEPT-VALUES go through the
;;; same verified/valued path as AV-MACRO-SUBMIT.  An invalid form stays open.
(defmethod submit-accepting-values ((av accept-values) &key (verify t))
  (when (find-restart 'submit)
    (when (or (not verify) (av-verify av))
      (accept-values-resynchronize av)
      (apply #'invoke-restart 'submit (av-display-values av)))))

(defun av-macro-cancel ()
  (when (find-restart 'cancel)
    (invoke-restart 'cancel)))

(macrolet ((define-accelerator (keystroke &body body)
             `(add-keystroke-to-command-table 'accept-values ',keystroke
                                              :action (lambda (&rest args)
                                                        (declare (ignore args))
                                                        ,@body)
                                              :errorp nil)))
  (define-accelerator (#\[ :control)
      (when-let ((av (focused-av-stream)))
        (av-execute-action av #'av-macro-submit t)))
  (define-accelerator (#\] :control)
      (when-let ((av (focused-av-stream)))
        (av-execute-action av #'av-macro-cancel t))))

(defmethod display-exit-boxes ((frame accept-values) stream view)
  (declare (ignore stream view))
  (let ((exits (accept-values-exit-boxes frame))
        (av-stream frame))
    (flet ((draw-exit (exit-button)
             (destructuring-bind (button pdoc
                                  &key (label (string-capitalize button)))
                 exit-button
               (accept-values-command-button
                   (av-stream :documentation pdoc
                              :query-identifier `(av ,button)
                              :resynchronize t)
                   label
                 (ecase button
                   (:exit (av-macro-submit))
                   (:abort (av-macro-cancel)))))))
      (loop for button in exits
            when button do
              (draw-exit button)))))



;;; "Upgrade" TEXTUAL-VIEW to TEXTUAL-DIALOG-VIEW.
(defun ensure-dialog-view (view)
  (etypecase view
    ((or textual-dialog-view gadget-dialog-view) view)
    (gadget-view +gadget-dialog-view+)
    ((or textual-view view) +textual-dialog-view+)))

(defun invoke-accepting-values (stream continuation &rest args
                                &key own-window view
                                     x-position y-position width height
                                &allow-other-keys)
  (let* ((frame (apply #'make-application-frame 'accept-values
                       :displayer continuation :stream stream
                       :calling-frame (ignore-errors (pane-frame stream))
                       :left x-position :top y-position
                       :width width :height height
                       args))
         (*accepting-values-stream* frame))
    (if own-window
        (run-frame-top-level frame)
        (let* ((pane-frame (pane-frame stream))
               (old-pretty (frame-pretty-name pane-frame))
               (new-pretty (format nil "~a - Accepting Values" old-pretty)))
          (letf (((frame-command-table pane-frame) (frame-command-table frame))
                 ((frame-pretty-name pane-frame) new-pretty))
            (setf (slot-value frame 'top-level-sheet)
                  (frame-top-level-sheet pane-frame))
            (orf view (ensure-dialog-view (stream-default-view stream)))
            (setf (stream-default-view frame) view)
            (unwind-protect (accept-values-top-level frame)
              (when-let ((record (av-record frame)))
                (multiple-value-bind (cx cy)
                    (output-record-start-cursor-position record)
                  (erase-output-record record stream nil)
                  ;; Decache all queries to avoid values leaking to other AV
                  ;; calls with coinciding QUERY-IDENTIFIERs. -- jd 2025-12-12
                  (map-over-updating-output
                   (lambda (rec)
                     (when-let ((pcache (parent-cache rec)))
                       (delete-from-map pcache
                                        (output-record-unique-id rec)
                                        (output-record-id-test rec))))
                   record nil)
                  (setf (stream-cursor-position stream)
                        (values cx cy))
                  (finish-output stream)))))))))


;;; Support for ALIGN-PROMPTS.

(defmethod stream-accept :around ((stream accept-values) ptype &rest args)
  (declare (ignore ptype args))
  (let (result)
    (flet ((maybe-table ()
             (if (align-prompts stream)
                 (formatting-row (stream)
                   (setf result (multiple-value-list (call-next-method))))
                 (setf result (multiple-value-list (call-next-method))))))
      (maybe-table)
      (apply #'values result))))

(defmethod prompt-for-accept :around ((stream accept-values) ptype view &rest args)
  (declare (ignore ptype view args))
  (if (align-prompts stream)
      (let (result)
        (formatting-cell (stream :align-x :right :align-y :center)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

(defmethod query-for-accept :around ((stream accept-values) query &rest args)
  (declare (ignore query args))
  (if (align-prompts stream)
      (let (result)
        (formatting-cell (stream :align-x :left :align-y :center)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))

(defmethod display-av-queries :around ((frame accept-values) stream view)
  (declare (ignore stream view))
  (if (align-prompts frame)
      (let (result)
        (formatting-table (frame)
          (setq result (multiple-value-list (call-next-method))))
        (apply #'values result))
      (call-next-method)))
