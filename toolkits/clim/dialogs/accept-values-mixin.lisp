;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2025-2026 by Daniel Kochmański <daniel.turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; ACCEPTING-VALUES-MIXIN is COMMON TO ACCEPTING-VALUES and ACCEPT-VALUES-PANE.
;;; It specializes STREAM-ACCEPT TO intercept calls to ACCEPT and shows prompts
;;; representing queries. ACCEPT-VALUES-QUERY class represents a query. This way
;;; we can call ACCEPT within a display function, and that in turn will remember
;;; the query and show its current value isng ACCEPT-PRESENT-DEFAULT.
;;; 
;;; Now that queries are displayed, it is possible to interact with them using
;;; presentation actions. We don't use commands to avoid progressing command
;;; loop when a dialog is executed in a frame (i.e using ACCEPT-VALUES-PANE).
;;; When the query is activated, then the query record is redisplayed and the
;;; interacgtive dialog is opened using the presentation method ACCEPT.
;;; 
;;; By default, for TEXTUAL-VIEW, we use input editing streams to accept new
;;; value of the query, but each call to ACCEPT may have specialized view, or if
;;; the STREAM-VIEW is GADGET-VIEW, then we pick up the most appropriate gadget
;;; for interacting with the user. I.e. for range types it may be a slider.
;;; 
;;; Depending on the value of the flag RESYNCHRONIZE-EVERY-PASS successfully
;;; modifying the query will result in either redisplaying only this query, or
;;; re-running whole continuation to update queries, Other actions, like chaning
;;; the query selection, will only redisplay queries that changed appearance.
;;;
;;; When the query is resynchronized, it is possible that the quary has changed
;;; its presentation type, default value and such; this implementations makes an
;;; attempt to rescast the old value to conform to new requirements.
;;; 
;;; Buttons created with ACCEPT-VALUES-COMMAND-BUTTON and buttons created with
;;; EXIT-BOXES argument to ACCEPTING-VALUES-MACRO are displayed at the bottom,
;;; disregarding of the place where the invocation happened. 

(in-package "EIKONAL.CLIM.INTERNALS")

(defclass accept-values-mixin ()
  ((query-from-id :accessor query-from-id :initform (make-hash-table :test #'equal))
   ;; These are ordered sequences used by next/prev commands.
   (queries :accessor queries :initform (make-array 0 :adjustable t :fill-pointer t))
   (buttons :accessor buttons :initform (make-array 0 :adjustable t :fill-pointer t))
   ;; Selected query receives is a target of some keyboard accelerators.
   ;; Executed query has an active dialog.
   (selected-query :accessor selected-query :initform nil)
   ;; A top-level record containing all displayed queries. Subject of redisplay.
   (av-record :accessor av-record :initform nil)
   ;; When true, each successful query change resynchronzie whole dialog.
   (resynchronize-every-pass
    :initarg :resynchronize-every-pass
    :accessor resynchronize-every-pass
    :initform nil)))

(defvar *accepting-values-stream* nil)

(defun focused-av-stream ()
  (or *accepting-values-stream*
      (with-application-frame (frame)
        (let ((sheet (focused-sheet (frame-top-level-sheet frame))))
          (when (typep sheet 'accept-values-mixin)
            sheet)))))

(defun find-av-button (query-identifier stream)
  (find query-identifier (buttons stream) :key #'query-identifier :test #'equal))

(defun find-av-query (query-identifier stream)
  (find query-identifier (queries stream) :key #'query-identifier :test #'equal))

(defun reset-queries (stream)
  (clrhash (query-from-id stream))
  (setf (fill-pointer (queries stream)) 0)
  (setf (fill-pointer (buttons stream)) 0))

(defun fresh-queries (stream)
  (setf (fill-pointer (queries stream)) 0)
  (setf (fill-pointer (buttons stream)) 0))

(defmethod accept-values-resynchronize ((stream accept-values-mixin))
  (when-let ((query (selected-query stream)))
    (av-accept-query query))
  (when-let ((record (av-record stream)))
    (fresh-queries stream)
    (redisplay-output-record (av-record stream) stream)))

(defun accept-values-redisplay-queries (stream &rest queries)
  (when-let ((av-record (av-record stream)))
    (let ((av-old-br  (copy-bounding-rectangle av-record)))
      (dolist (query (remove-duplicates queries))
        (when query
          (redisplay-output-record (query-record query) stream)))
      (dispatch-repaint (encapsulating-stream-stream* stream)
                        (region-union av-old-br av-record)))))

(defun accept-values-pane-displayer
    (frame stream &key displayer
                       resynchronize-every-pass
                       align-prompts
                  &allow-other-keys)
  (declare (ignore align-prompts))
  (fresh-queries stream)
  (setf (resynchronize-every-pass stream) resynchronize-every-pass)
  (let ((*accepting-values-stream* stream)
        (av stream))
    (setf (av-record stream)
          (updating-output (stream)
            (funcall displayer frame stream)
            (display-command-buttons av))))
  (fresh-line stream))

(defclass accept-values-query ()
  ((query-identifier :reader query-identifier :initarg :query-identifier)
   (query-ptype :accessor query-ptype :initarg :query-ptype)
   (query-record :accessor query-record :initarg :query-record)
   (query-view :accessor query-view :initarg :query-view)
   (query-stream :accessor query-stream :initarg :query-stream)
   (query-status :accessor query-status :initarg :query-status)
   ;; Values
   (query-default-value :accessor query-default-value :initarg :query-default-value)
   (query-default-ptype :accessor query-default-ptype :initarg :query-default-ptype)
   (query-current-value :accessor query-current-value :initarg :query-current-value)
   (query-current-ptype :accessor query-current-ptype :initarg :query-current-ptype)
   ;; Flags
   (replacep :accessor query-replace-p :initform t)
   (invalidp :accessor query-invalid-p :initform nil)
   (changedp :accessor query-changed-p :initform nil))
  (:default-initargs
   :query-identifier    (alexandria:required-argument :query-identifier)
   :query-ptype         (alexandria:required-argument :query-ptype)
   :query-record        nil
   :query-status        nil
   :query-default-value (alexandria:required-argument :query-default-value)
   :query-default-ptype (alexandria:required-argument :query-default-ptype)
   :query-current-value (alexandria:required-argument :query-current-value)
   :query-current-ptype (alexandria:required-argument :query-current-ptype)))

(defun av-update-query (query value ptype)
  (setf (query-current-ptype query) ptype
        (query-current-value query) value
        (query-replace-p query) nil
        (query-invalid-p query) (null ptype)
        (query-changed-p query) t))

(defun av-recast-query (query value ptype)
  (assert (not (presentation-typep value ptype)))
  (let* ((current-ptype (query-current-ptype query))
         (string (when value
                   (present-to-string value current-ptype))))
    (handler-case
        (let ((value (accept-from-string ptype string)))
          (setf (query-current-value query) value
                (query-current-ptype query) ptype
                (query-invalid-p query) (null ptype)
                (query-changed-p query) t))
      (error ()
        (setf (query-current-value query) string
              (query-current-ptype query) nil
              (query-changed-p query) t)
        (when (not (null string))
          (query-invalid-p query) t)))))

(defun av-query-ok-p (query)
  (let ((ptype (query-ptype query))
        (current-ptype (query-current-ptype query))
        (current-value (query-current-value query)))
    (and current-ptype
         (presentation-subtypep current-ptype ptype)
         (presentation-typep current-value ptype))))

(defun av-query-selected-p (query)
  (eql query (selected-query (query-stream query))))

(macrolet ((define-query-status-accessor (name value)
             (with-gensyms (query newval)
               `(progn
                  (defun ,name (,query)
                    (eql (query-status ,query) ,value))
                  (defun (setf ,name) (,newval ,query)
                    (ecase ,newval
                      ((nil) (setf (query-status ,query) nil))
                      ((t)   (setf (query-status ,query) ,value))))))))
  (define-query-status-accessor av-query-executed-p :executed)
  (define-query-status-accessor av-query-disabled-p :disabled))

(defun av-query-ink (query)
  (let ((selectedp (av-query-selected-p query))
        (executedp (av-query-executed-p query))
        (disabledp (av-query-disabled-p query))
        (invalidp (query-invalid-p query)))
    (cond
      ((and selectedp invalidp) +red+)
      (disabledp +dark-grey+)
      (executedp +dark-green+)
      (selectedp +blue+)
      (invalidp +dark-red+)
      (t +foreground-ink+))))


(defun ensure-query (stream ptype &rest args
                     &key prompt (query-identifier prompt) (active-p t)
                          default default-type (view (stream-default-view stream))
                     &allow-other-keys)
  (declare (ignore args))
  (check-type stream accept-values-mixin)
  ;; This assert is to ensure, that in the body there are no two accept
  ;; invocations with the same QUERY-IDENTIFIER. -- jd 2025-12-13
  (assert (not (find-av-query query-identifier stream))
          ()
          "ACCEPT-VALUES :QUERY-IDENTIFIER ~s is not unique." query-identifier)
  (multiple-value-bind (query presentp)
      (ensure-gethash query-identifier (query-from-id stream)
                      (make-instance 'accept-values-query
                                     :query-ptype ptype
                                     :query-view view
                                     :query-stream stream
                                     :query-status (if active-p nil :disabled)
                                     :query-identifier query-identifier
                                     :query-default-ptype default-type
                                     :query-default-value default
                                     :query-current-ptype default-type
                                     :query-current-value default))
    ;; We maintain a separate sequence for queries to maintains their order
    ;; for the keyboard navigation (next/previous query). The fill pointer is
    ;; re-set before each iteration.
    (vector-push-extend query (queries stream))
    (when presentp
      (update-query query ptype default default-type view))
    query))

;;; It is possible that the query properties changed between iterations, then
;;; the object must be updated accordingly.
(defun update-query (query ptype default default-type view)
  (setf (query-ptype query) ptype
        (query-view query) view
        (query-default-ptype query) default-type
        (query-default-value query) default)
  (let ((current-value (query-current-value query))
        (current-ptype (query-current-ptype query)))
    ;; ptype value
    ;; -----------
    ;; [null null] -> missing value (nothing was typed)
    ;; [null true] -> invalid value (i.e parsing error)
    ;; [true    T] -> correct value (succesfully typed)
    ;;
    ;; We want to update current type and value when a value is not missing
    ;; and when the current presentation type does not conform to the new
    ;; specification. Otherwise we may reuse old values. -- jd 2025-10-27
    (when (and (or current-ptype current-value)
               (or (null current-ptype)
                   (not (presentation-subtypep current-ptype ptype))))
      (if (presentation-typep current-value ptype)
          (av-update-query query current-value ptype)
          (av-recast-query query current-value ptype)))))

;;; This function is called instead of ACCEPT-1 in STREAM-ACCEPT.
(defgeneric query-for-accept (stream query &rest args)
  (:method ((stream accept-values-mixin) query &rest args)
    (declare (ignore args))
    (let ((real-stream (encapsulating-stream-stream* stream))
          (query-identifier (query-identifier query))
          (ptype (query-ptype query))
          (view (query-view query))
          (value (query-current-value query)))
      (accept-present-default ptype real-stream view value
                              (query-current-ptype query)
                              query query-identifier))))

;;; This method is used to intercept calls to ACCEPT create when necessary the
;;; intermediate query object. The object maintains the state and the output
;;; record of the accept form across the accepting values loop iterations.
(defmethod stream-accept ((stream accept-values-mixin) ptype &rest args
                          &key default default-type
                               view prompt (query-identifier prompt)
                          &allow-other-keys)
  (assert (presentation-subtypep default-type ptype))
  (when (and (null default-type) (presentation-typep default ptype))
    (setf default-type ptype))
  (let* ((real-stream (encapsulating-stream-stream* stream))
         (query (apply #'ensure-query stream ptype args))
         (value (query-current-value query))
         (invalidp (query-invalid-p query))
         (selected (av-query-selected-p query))
         (cache-value (list ptype view value invalidp selected)))
    (updating-output (real-stream :unique-id query-identifier
                                  :id-test #'equal
                                  :cache-value cache-value
                                  :cache-test #'equal
                                  :parent-cache real-stream)
      (setf (query-record query) *current-updating-output*)
      (with-drawing-options (real-stream :ink (av-query-ink query))
        (with-output-as-presentation
            (real-stream query 'accept-values-query :single-box t)
          (apply #'prompt-for-accept stream ptype (query-view query)
                 :display-default nil args)
          (apply #'query-for-accept stream query args))))
    (let ((changed-p (query-changed-p query)))
      (setf (query-changed-p query) nil)
      (values (query-current-value query)
              (query-current-ptype query)
              changed-p))))


;;; Operators defined below manipualte the whole stream.
(defun av-verify (av)
  (let ((all-good-p t))
    (domap (query (queries av))
      (unless (av-query-ok-p query)
        (setf (query-invalid-p query) t
              all-good-p nil)))
    all-good-p))

(defun av-submit (av)
  (when (av-verify av)
    (accept-values-resynchronize av)))

(defun av-cancel (av)
  (domap (query (queries av))
    (av-delete-query query)))


;;; Operators defined below manipulate the query state. They are responsible for
;;; propagating changes to the UI. Each query may be:
;;;
;;; - selected -- the query is focused and receives keyboard input
;;; - inactive -- the query is _not_ selected
;;;
;;; - executed -- the query is running the interaction
;;; - disabled -- the query can't be modified and can't interact
;;;
;;; Disabled queries are inactive and the executed query implies being selected.
;;; Note that there are heavy similarities between queris and gadgets, we may in
;;; the future reuse some of gadget protocols (gadget-armed-p etc).
;;;
;;; When we change the selected query, then previously selected query becomes
;;; inactive. When the previously selected query is executed, then its value is
;;; accepted and we close the dialog.

;;; Escape the query to deactivate its dialog - close a stream, close drop-down
;;; and revert the query to the state from before it was invoked.
(defun av-cancel-query (query)
  (declare (ignore query))
  (signal 'abort-gesture :event :abort))

;;; Accept the query to deactivate its dialog - close a stream, close drop-down
;;; and update the query with new values.
(defun av-accept-query (query)
  (let ((activator #\newline))
    (with-activation-gestures (activator)
      (signal 'accelerator-gesture :event activator)))
  ;; STREAM-READ-GESTURE may be blocked while waiting for the next event.
  (let* ((sheet (encapsulating-stream-stream* (query-stream query)))
         (port (port sheet))
         (pptr (port-pointer port))
         (event (synthesize-pointer-motion-event port pptr sheet)))
    (dispatch-event sheet event)))

;;; When we invoke the query, it may be possible to still use other translators,
;;; most notably when the dialog is implemented using the input editing stream.
;;; This allows i.e changing the selection. In such cases it is necessary to
;;; first deactivate a running dialog with AV-CANCEL-QUERY or AV-ACCEPT-QUERY.
;;; This imposes a few problems:
;;;
;;; - it is not known apriori whether the dialog is invoked or not, and it is
;;;   possible that immediately after closing one dialog we'll open another one
;;;
;;; - accepting or canceling the dialog may be processed after the translator
;;;   returns, or even perform a non-local jump. That means that forms after the
;;;   call to one of these functions may not be executed.
;;;
;;; To address these situations we define the macro WITH-AV-FOCUS-MANAGER that
;;; should wrap all dialogs. When a new dialog is to be opened, then the query
;;; focus manager schedules it to be started after the old one finishes.

(defvar *av-dialog-query* nil)
(defvar *av-active-query* nil)
(defvar *av-queued-query* nil) ;; (cons object continuation)

(defvar *av-resynchronize-p*)
(defvar *av-forced-resync-p*)
(defvar *av-updated-queries*)
(defvar *av-query-event* nil)

(defmacro changing-no-space-requirements (() &body body)
  `(let ((*changing-space-requirements* t)
         (*changed-space-requirements* (cons nil nil)))
     ,@body))

(defmacro with-av-focus-manager ((query exit-fn modifyp resyncp) &body body)
  (check-type query symbol)
  (with-gensyms (active-query queued-query stream event cont)
    `(if-let ((,active-query *av-active-query*))
       (let ((,event *av-query-event*))
         (flet ((,cont ()
                  (let ((*av-query-event* ,event))
                    (orf *av-resynchronize-p* ,modifyp)
                    (orf *av-forced-resync-p* ,resyncp)
                    ,@body)))
           ;; Last in, only out (LIOO:).
           (setf *av-queued-query* (cons ,query (function ,cont)))
           ,@(when exit-fn
               `((when (typep ,active-query 'accept-values-query)
                   (,exit-fn ,active-query))))))
       ;; FIXME when cells are redisplayed, then we try to change space
       ;; requirements to contain the pristine viewport. -- jd 2026-03-20
       (changing-no-space-requirements ()
         (let ((*av-active-query* ,query)
               (*av-updated-queries* '())
               (*av-resynchronize-p* ,modifyp)
               (*av-forced-resync-p* ,resyncp))
           ,@body
           (loop for ,queued-query = *av-queued-query*
                 while ,queued-query do
                   (setf *av-queued-query* nil)
                   (setf *av-active-query* (car ,queued-query))
                   (funcall (cdr ,queued-query)))
           (let ((,stream (typecase ,query
                            (accept-values-query (query-stream ,query))
                            (accept-values-mixin ,query)
                            (otherwise *accepting-values-stream*))))
             (if (or *av-forced-resync-p*
                     (and *av-resynchronize-p* (resynchronize-every-pass ,stream)))
                 (accept-values-resynchronize ,stream)
                 (apply #'accept-values-redisplay-queries
                        ,stream *av-updated-queries*))))))))

;;; Invoke the query to activate its dialog - open a stream, show drop-down etc.
;;;
;;; FIXME gadget dialogs like option-pane may expand its list without the help
;;; from the translator, so we are not in the context of AV-INVOKE-QUERY.
;;; Figure out how to estabilished this context, and how to update a selection.
(defun av-invoke-query (query)
  (when (eql query *av-dialog-query*)
    (return-from av-invoke-query))
  (with-av-focus-manager (query av-accept-query t nil)
    (let* ((*av-dialog-query* query)
           (av (query-stream query))
           (old-query (selected-query av)))
      (setf (selected-query av) query)
      (setf (av-query-executed-p query) t)
      (accept-values-redisplay-queries av query old-query)
      (unwind-protect
           (funcall-presentation-generic-function
            accept (query-ptype query) av (query-view query)
            :query-identifier (query-identifier query))
        (setf (av-query-executed-p query) nil)
        (push query *av-updated-queries*)))))

;;; Delete the query to bring its values to defaults.
(defun av-delete-query (query)
  (with-av-focus-manager (query av-cancel-query t nil)
    (let* ((av (query-stream query))
           (old-query (selected-query av)))
      (setf (selected-query av) query)
      (av-update-query query
                       (query-default-value query)
                       (query-default-ptype query))
      (setf (query-replace-p query) t)
      (setf (query-invalid-p query) nil)
      (push query *av-updated-queries*)
      (push old-query *av-updated-queries*))))

;;; Select the query to make it a subject of some keyboard accelerator
;;; operations.
(defun av-select-query (query)
  (let* ((av (query-stream query))
         (old-query (selected-query av)))
    (when (eql query old-query)
      (return-from av-select-query))
    (with-av-focus-manager (query av-accept-query nil nil)
      (setf (selected-query av) query)
      (push query *av-updated-queries*)
      (push old-query *av-updated-queries*))))

;;; AV-CHANGE-QUERY is different from AV-SELECT-QUERY and AV-DELETE-QUERY in
;;; that it is the result of the acceping the query from inside the dialog.
(defun av-change-query (query new-value)
  (with-av-focus-manager (query av-accept-query t nil)
    (let ((ptype (query-ptype query)))
      (if (presentation-typep new-value ptype)
          (av-update-query query new-value ptype)
          (av-update-query query new-value nil))
      (push query *av-updated-queries*))))

(defun av-execute-action (stream continuation resynchronizep)
  (with-av-focus-manager (stream av-accept-query nil resynchronizep)
    (funcall continuation)))

;;; This command table contains all av-specific translators and commands.
(define-command-table accept-values-pane)

(define-gesture-name av-submit :keyboard (#\[ :control))
(define-gesture-name av-cancel :keyboard (#\] :control))

(define-gesture-name av-invoke :indirect :edit)
(define-gesture-name av-invoke :indirect :select :unique nil)
(define-gesture-name av-invoke :keyboard #\return :unique nil)

(defmacro define-av-query-action ((name &rest translator-args) args &body body)
  `(define-presentation-action ,name
       (accept-values-query nil accept-values-pane
        :tester ((object) (not (av-query-disabled-p object)))
        ,@translator-args)
       (,@args event)
     (let ((*av-query-event* event))
       ,@body)))

;;; Keyboard actions rely on CLIM extension :ACTION. --jd 2026-01-05
(defmacro define-av-accelerator ((name &key keystroke) (av) &body body)
  (declare (ignore name))
  (let ((args (gensym)))
    `(add-keystroke-to-command-table
      'accept-values-pane ',keystroke
      :action (lambda (&rest ,args)
                (declare (ignore ,args))
                (when-let ((,av (focused-av-stream)))
                  ,@body))
      :errorp nil)))

(define-av-query-action (ptr-select-query :gesture nil
                                          :documentation "Select Query")
    (object)
  (av-select-query object))

(define-av-query-action (ptr-invoke-query :gesture av-invoke
                                          :documentation "Edit Query")
    (object)
  (av-invoke-query object))

(define-av-query-action (ptr-delete-query :gesture :delete
                                          :documentation "Reset Query")
    (object)
  (av-delete-query object))

;;; CG2.1 fix: the keyboard submit must behave like the mouse OK button, i.e.
;;; verify the queries and pass the displayed values to the SUBMIT restart.
;;; Invoking the restart with no values silently returns zero values from
;;; ACCEPTING-VALUES.  The ACCEPT-VALUES frame adds a method which supplies the
;;; values; the default method keeps the old behaviour for streams which have a
;;; submit restart but no AV value vector.
(defgeneric submit-accepting-values (av &key verify)
  (:documentation "Submit AV via its SUBMIT restart, keeping its field values.
VERIFY (default true) controls whether AV-VERIFY must accept the queries; the
programmatic SUBMIT-ACCEPT-VALUES seam forces a submit.")
  (:method ((av t) &key (verify t))
    (declare (ignore verify))
    (when (find-restart 'submit)
      (invoke-restart 'submit))))

(define-av-accelerator (kbd-submit :keystroke av-submit) (av)
  (submit-accepting-values av))

(define-av-accelerator (kbd-cancel :keystroke av-cancel) (av)
  (when (find-restart 'cancel)
    (invoke-restart 'cancel)))

(define-av-accelerator (kbd-invoke-selected-query :keystroke av-invoke) (av)
  (when-let ((query (selected-query av)))
    (unless (av-query-executed-p query)
      (av-invoke-query query))))

(define-av-accelerator (kbd-delete-selected-query :keystroke :delete) (av)
  (when-let ((query (selected-query av)))
    (av-delete-query query)))

(define-gesture-name av-next-query :keyboard (#\n :meta))
(define-gesture-name av-prev-query :keyboard (#\p :meta))

(defun find-next-active-query (head-queries tail-queries)
  (or (find-if-not #'av-query-disabled-p tail-queries)
      (find-if-not #'av-query-disabled-p head-queries)))

(define-av-accelerator (kbd-select-next-query :keystroke av-next-query) (av)
  (let* ((selected-query (selected-query av))
         (head-queries (coerce (queries av) 'list))
         (tail-queries (rest (member selected-query head-queries)))
         (new-query (find-next-active-query head-queries tail-queries)))
    (unless (eql new-query selected-query)
      (av-select-query new-query))))

(define-av-accelerator (kbd-select-prev-query :keystroke av-prev-query) (av)
  (let* ((selected-query (selected-query av))
         (head-queries (reverse (coerce (queries av) 'list)))
         (tail-queries (rest (member selected-query head-queries)))
         (new-query (find-next-active-query head-queries tail-queries)))
    (unless (eql new-query selected-query)
      (av-select-query new-query))))


(defclass accept-values-command-button ()
  ((query-identifier :reader query-identifier :initarg :query-identifier)
   (action :accessor av-command-button-action :initarg :action)
   (prompt :accessor av-command-button-prompt :initarg :prompt)
   (stream :accessor av-command-button-stream :initarg :stream)
   (documentation :accessor av-command-button-documentation :initarg :documentation)
   (resynchronize :accessor av-command-button-resynchronize :initarg :resynchronize)))

(defun ensure-command-button (stream &rest args &key query-identifier &allow-other-keys)
  (check-type stream accept-values-mixin)
  ;; This assert is to ensure, that in the body there are no two buttons with
  ;; the same QUERY-IDENTIFIER. -- jd 2026-02-18
  (assert (not (find-av-button query-identifier stream))
          ()
          "ACCEPT-VALUES :QUERY-IDENTIFIER ~s is not unique." query-identifier)
  (vector-push-extend (apply #'make-instance 'accept-values-command-button args)
                      (buttons stream)))

(defun display-command-buttons (stream)
  (let ((real (encapsulating-stream-stream* stream)))
    (fresh-line real)
    (formatting-item-list (real :row-wise t :x-spacing 5)
      (do-sequence (button (buttons stream))
        (formatting-cell (real)
          (updating-output (real :unique-id (query-identifier button)
                                 :id-test #'equal)
            (present* button stream)))))))

(define-presentation-method present
    (object (type accept-values-command-button) stream view &rest args)
  (declare (ignore type view args))
  (surrounding-output-with-border (stream :shape :rounded
                                          :background (theme-color
                                                       stream :surface-raised
                                                       +light-grey+)
                                          :highlight-background
                                          (theme-color stream :selection-bg
                                                       +light-yellow+))
    (funcall (av-command-button-prompt object) stream)))

(define-presentation-action act-av-execute-button
    (accept-values-command-button nil accept-values-pane
     :pointer-documentation ((object stream)
                             (funcall (av-command-button-documentation object) stream)))
    (object)
  (av-execute-action (av-command-button-stream object)
                     (av-command-button-action object)
                     (av-command-button-resynchronize object)))

(defmethod invoke-accept-values-command-button
    ((stream accept-values-mixin) continuation view prompt
     &key (documentation prompt) (query-identifier prompt)
          cache-value cache-test resynchronize)
  (declare (ignore view cache-value cache-test))
  (let ((pval (if (functionp prompt)
                  prompt
                  (lambda (stream)
                    (write-string prompt stream))))
        (dval (if (functionp documentation)
                  documentation
                  (lambda (stream)
                    (write-string documentation stream)))))
    (ensure-command-button stream :query-identifier query-identifier
                                  :stream stream
                                  :action continuation
                                  :prompt pval
                                  :documentation dval
                                  :resynchronize resynchronize)))

(defmacro accept-values-command-button
    ((&optional (stream t) &rest args
      &key documentation query-identifier resynchronize)
     prompt &body body)
  (declare (ignore documentation query-identifier resynchronize))
  (with-stream-designator (stream '*standard-input*)
    (with-gensyms (cont)
      `(flet ((,cont () ,@body))
         (invoke-accept-values-command-button ,stream (function ,cont)
                                              (stream-default-view ,stream)
                                              ,prompt
                                              ,@args)))))

;;; CG1.2: public accessor for an embedded ACCEPT-VALUES-PANE.
;;;
;;; The pane keeps one query per ACCEPT; the application reads their current
;;; values when the form's OK button fires.  QUERIES/QUERY-CURRENT-VALUE are
;;; internal accessors, so expose this small function instead.
(defun eikonal.clim.extensions:accept-values-pane-values (stream)
  "Return (presentation-type . current-value) for every query on STREAM."
  (loop for query across (queries stream)
        collect (cons (query-ptype query) (query-current-value query))))
