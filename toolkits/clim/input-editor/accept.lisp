;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2001 by Tim Moore (moore@bricoworks.com)
;;;  (c) copyright 2006-2008 by Troels Henriksen (athas@sigkill.dk)
;;;  (c) copyright 2022-2025 by Daniel Kochmański (daniel@turtleware.eu)
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; 23.5 Context-dependent (Typed) Input -- implementation of ACCEPT
;;;

(in-package "EIKONAL.CLIM.INTERNALS")

(defmacro with-accept-activators ((stream
                                   activators activatorsp additional-activators-p
                                   delimiters delimitersp additional-delimiters-p)
                                  &body body)
  (with-gensyms (gesture override-activators override-delimiters)
    (once-only (activators delimiters)
      `(progn
         (when (and ,activatorsp ,additional-activators-p)
           (error "Only one of :ACTIVATION-GESTURES or ~
                   :ADDITIONAL-ACTIVATION-GESTURES may be passed to ACCEPT."))
         (when (and delimitersp additional-delimiters-p)
           (error "Only one of :DELIMITER-GESTURES or ~
                   :ADDITIONAL-DELIMITER-GESTURES may be passed to ACCEPT."))
         (nest
          (multiple-value-bind (,activators ,override-activators)
              (if (or ,activatorsp ,additional-activators-p *activation-gestures*)
                  (values ,activators ,activatorsp)
                  *standard-activation-gestures*))
          (multiple-value-bind (,delimiters ,override-delimiters)
              (if (or ,delimitersp ,additional-delimiters-p *delimiter-gestures*)
                  (values ,delimiters ,delimitersp)
                  nil))
          (with-activation-gestures (,activators :override ,override-activators))
          (with-delimiter-gestures (,delimiters :override ,override-delimiters))
          (with-accelerator-gestures ((append *activation-gestures* *delimiter-gestures*)))
          (multiple-value-prog1 (progn ,@body)
            ;; Eat trailing activation and delimiter gestures.
            (unless *recursive-accept-p*
              (when-let ((,gesture (read-gesture :stream stream :peek-p t :timeout 0)))
                (when (or (activation-gesture-p ,gesture)
                          (delimiter-gesture-p ,gesture))
                  (stream-discard-gesture ,stream ,gesture))))))))))

;;; A convenience trampoline. This function is not specified.
(defun accept-present-default (ptype stream view
                               default default-supplied-p
                               present-p query-identifier)
  (funcall-presentation-generic-function
   accept-present-default ptype stream view
   default default-supplied-p present-p query-identifier))

;;; The spec says "default-type most be a presentation type specifier", but the
;;; examples we have imply that default-type is optional, so we'll be liberal in
;;; what we accept.

(defvar *recursive-accept-p* nil)
(defvar *recursive-accept-1-p* nil)

(defun accept (type &rest rest-args &key
               (stream *standard-input*)
               (view nil viewp)
               (default nil defaultp)
               (default-type nil default-type-p)
               provide-default insert-default replace-input
               (history nil historyp)   ; true default supplied below
               ;; CG1.1 extension: a plain LIST of strings for M-p/M-n, unlike
               ;; :HISTORY which names a presentation type history.
               (history-entries nil)
               active-p                 ; Don't think this will be used
               prompt prompt-mode display-default
               query-identifier
               (activation-gestures nil activatorsp)
               (additional-activation-gestures nil additional-activators-p)
               (delimiter-gestures nil delimitersp)
               (additional-delimiter-gestures nil additional-delimiters-p))
  (declare (ignore default insert-default replace-input active-p
                   prompt prompt-mode display-default query-identifier))
  (handler-bind ((abort-gesture
                   (lambda (condition)
                     ;; to give outer handlers a chance to say "I know
                     ;; how to handle this"
                     (signal condition)
                     (abort condition))))
    (let* ((real-type (expand-presentation-type-abbreviation type))
           (real-default-type (cond (default-type-p
                                     (expand-presentation-type-abbreviation
                                      default-type))
                                    ((or defaultp provide-default)
                                     real-type)
                                    (t nil)))
           (real-history-type (cond ((null historyp) real-type)
                                    ((null history) nil)
                                    (t (expand-presentation-type-abbreviation
                                        history))))
           (*recursive-accept-p* *recursive-accept-1-p*)
           (*recursive-accept-1-p* t))
      (with-keywords-removed (rest-args (:stream))
        (when (or default-type-p defaultp)
          (setf rest-args
                (list* :default-type real-default-type rest-args)))
        ;; According to the spec, if PROVIDE-DEFAULT is true, when DEFAULT not
        ;; supplied, we take it from the presentation type history.
        (when (and provide-default (null defaultp))
          (when-let* ((history (presentation-type-history real-history-type))
                      (result (presentation-history-top history)))
            (setf rest-args (list* :default (accept-result-object result) rest-args))))
        (when historyp
          (setf rest-args (list* :history real-history-type rest-args)))
        (when viewp
          ;; This seems to be an extension of dubious utility. -- jd 2026-03-24
          (typecase view
            (symbol (setf rest-args (list* :view (funcall #'make-instance view) rest-args)))
            (cons   (setf rest-args (list* :view (apply #'make-instance view) rest-args)))))
        (with-accept-activators
            (stream (or activation-gestures additional-activation-gestures)
                    activatorsp additional-activators-p
                    (or delimiter-gestures additional-delimiter-gestures)
                    delimitersp additional-delimiters-p)
          (apply #'stream-accept stream real-type rest-args))))))

(defun accept-1 (stream type &rest args
                 &key (view (stream-default-view stream))
                      (default nil defaultp) (default-type type) display-default
                      provide-default insert-default (replace-input t)
                      history history-entries active-p prompt prompt-mode
                      query-identifier
                      activation-gestures additional-activation-gestures
                      delimiter-gestures additional-delimiter-gestures)
  (declare (ignore args provide-default history active-p
                   prompt prompt-mode
                   display-default query-identifier
                   activation-gestures additional-activation-gestures
                   delimiter-gestures additional-delimiter-gestures))
  (let ((accepted-object nil)
        (accepted-type 'null)
        (initial-contents (cond
                            ((null insert-default)
                             "")
                            ((and default-type
                                  (presentation-subtypep default-type type)
                                  (presentation-typep default default-type))
                             (list default default-type))
                            ((if (null default)
                                 ""
                                 (present-to-string default))))))
    (nest
     (with-input-editing (stream :initial-contents initial-contents))
     (progn
       (when history-entries
         (install-input-history stream history-entries)))
     (flet ((invoke-accept (stream)
              (multiple-value-bind (object object-type)
                  (if defaultp
                      (funcall-presentation-generic-function accept type stream view
                                                             :default default
                                                             :default-type default-type)
                      (funcall-presentation-generic-function accept type stream view))
                (setf accepted-object object
                      accepted-type (or object-type type))))
            ;; This handler can be invoked only after the activation gesture
            ;; was pressed, so we should escape the input editing context.
            ;; Otherwise the rescan loop would handle the condition.
            (empty-input-handler (c)
              (let ((string (not-required-type-string c)))
                (when (and (typep string 'sequence) (emptyp string))
                  (unless defaultp
                    (simple-parse-error "Empty input for type ~S with no supplied default." type))
                  (setf accepted-object default accepted-type default-type)
                  (presentation-replace-input
                   stream default default-type view :rescan nil)
                  (return-from accept-1
                    (values accepted-object accepted-type)))))
            ;; We can reach EOF only when the stream has been
            ;; activated. Immediate rescan resets the activator.
            (end-of-file-handler (c)
              (declare (ignore c))
              (immediate-rescan stream))))
     (with-input-context (type)
         (object object-type event options)
         (handler-bind ((input-not-of-required-type #'empty-input-handler)
                        (end-of-file #'end-of-file-handler))
           (invoke-accept stream)
           (when (input-editing-stream-p stream)
             (sensitize-input stream accepted-object accepted-type view :rescan nil))
           (values accepted-object accepted-type))
       ;; A presentation was clicked on, or something.
       (t
        (setf accepted-object object
              accepted-type (or object-type type))
        (unless *recursive-accept-p*
          (setf (stream-activator stream) event))
        (if (and replace-input (getf options :echo t))
            (presentation-replace-input stream object object-type view :rescan nil)
            (setf accepted-type
                  (make-presentation-type-specifier accepted-type :echo nil)))
        (return-from accept-1
          (values accepted-object accepted-type)))))
    (values accepted-object accepted-type)))

(defun accept-from-string (type string
                           &rest args
                           &key view
                                default
                                default-type
                                activation-gestures
                                additional-activation-gestures
                                delimiter-gestures
                                additional-delimiter-gestures
                                (start 0)
                                (end (length string)))
  (declare (ignore view default default-type
                   activation-gestures additional-activation-gestures
                   delimiter-gestures additional-delimiter-gestures))
  (let ((stream (make-instance 'string-input-stream :string string
                                                    :start start :end end)))
    (multiple-value-bind (object type)
        (with-keywords-removed (args (:start :end))
          (apply #'accept type :stream stream args))
      (values object type (stream-scan-pointer stream)))))

(defun accept-using-read
    (stream ptype &key ((:read-eval *read-eval*) nil) &allow-other-keys)
  (let ((result (handler-case (read stream)
                  (error (c)
                    (simple-parse-error "~a" (princ-to-string c))))))
    (if (presentation-typep result ptype)
        (values result ptype)
        (input-not-of-required-type result ptype))))

(defun accept-using-completion (type stream func
                                &rest complete-with-input-key-args)
  "A wrapper around complete-with-input that returns the presentation type with
  the completed object."
  (multiple-value-bind (object success input)
      (apply #'complete-input stream func complete-with-input-key-args)
    (if success
        (values object type)
        (simple-parse-error "Error parsing ~S for presentation type ~S"
                            input
                            type))))

(defmethod stream-accept ((stream standard-extended-input-stream)
                          type &rest args)
  (if (interactive-stream-p stream)
      (with-input-editing (stream)
        (apply #'stream-accept stream type args))
      (call-next-method)))

(defmethod stream-accept ((stream string-input-stream) type &rest args)
  (apply #'accept-1 stream type args))

(defmethod stream-accept (stream type &rest args)
  (apply #'accept-1 stream type args))

;;; FIXME we should also specialize to all ANSI composite streams and ensure
;;; trampolines (i.e TWO-WAY-STREAM-INPUT-STREAM). -- jd 2026-03-23
(defmethod stream-accept ((stream string-stream) type &rest args)
  (unless (input-stream-p stream)
    (error "~s is not an input stream." stream))
  (let ((string (make-array 0 :adjustable t :fill-pointer t)))
    (loop for ch = (read-char stream nil nil)
          while ch
          do (vector-push-extend ch string))
    (let ((istr (make-instance 'string-input-stream :string string)))
      (apply #'accept-1 istr type args))))

(defmethod prompt-for-accept ((stream t)
                              type view
                              &rest accept-args
                              &key &allow-other-keys)
  (declare (ignore view))
  (apply #'prompt-for-accept-1 stream type accept-args))

(defun prompt-for-accept-1 (stream type
                            &key
                              (default nil defaultp)
                              (default-type type)
                              (insert-default nil)
                              (prompt t)
                              (prompt-mode :normal)
                              (display-default prompt)
                            &allow-other-keys)
  (flet ((display-using-mode (stream prompt default)
           (ecase prompt-mode
             (:normal
              (if *recursive-accept-p*
                  (input-editor-format stream "(~A~@[[~A]~]) " prompt default)
                  (input-editor-format stream "~A~@[[~A]~]: " prompt default)))
             (:raw
              (input-editor-format stream "~A" prompt)))))
    (let ((prompt-string (if (eq prompt t)
                             (format nil "~:[Enter ~;~]~A"
                                     *recursive-accept-p*
                                     (describe-presentation-type type nil nil))
                             prompt))
          ;; Don't display the default in the prompt if it is to be
          ;; inserted into the input stream.
          (default-string (and defaultp
                               (not insert-default)
                               display-default
                               (present-to-string default default-type))))
      (cond ((null prompt)
             nil)
            (t
             (display-using-mode stream prompt-string default-string))))))

;;; When no accept method has been defined for a type, allow some kind of
;;; input.  The accept can be satisfied with pointer input, of course, and this
;;; allows the clever user a way to input the type at the keyboard, using #. or
;;; some other printed representation.
;;;
;;; XXX Once we "go live" we probably want to disable this, probably with a
;;; beep and warning that input must be clicked on.

(define-default-presentation-method accept
    (type stream view &rest args)
  (declare (ignore view))
  (apply #'accept-using-read stream type :read-eval t args))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Presentation type history support
;;;
;;; Presentation histories are pretty underspecified, so we have to rely on
;;; internal features and implement input-editor support in CLIM-INTERNALS.

(defvar *active-type-history* nil)
(defvar *active-type-buffer-start* nil)

(defun history-accept-slide (stream)
  (let* ((buffer-start *active-type-buffer-start*)
         (scan-cursor (find-cursor stream :scan))
         (result-slide (find-slide stream :replace buffer-start scan-cursor)))
    (slide-items* result-slide)))

(defun history-replace-input (stream result)
  (replace-input stream result
                 :buffer-start *active-type-buffer-start* :redraw nil)
  (reset-scan-pointer stream *active-type-buffer-start*)
  (immediate-rescan stream))

(defmethod stream-accept :around
    ((stream standard-input-editing-stream) type &rest args)
  (declare (ignore args))
  ;; We insert only topmost ACCEPT results to the history.
  (if-let ((history (and (null *recursive-accept-p*)
                         (presentation-type-history type))))
    (let ((*active-type-history* history)
          (*active-type-buffer-start* (stream-scan-pointer stream))
          result-object
          result-type)
      (unwind-protect (multiple-value-setq (result-object result-type)
                        ;; We estabilish a new editing context to contain
                        ;; IMMEDIATE-RESCAN from history yank. -- jd 2026-03-31
                        (with-input-editing (stream)
                          (call-next-method)))
        (when-let ((ptr (presentation-history-pointer history)))
          ;; Close the history.
          (let ((array (presentation-history-array history)))
            ;; Delete the last entry when it is empty or when we have selected
            ;; something else (the last entry was never activated).
            (when (or (< ptr (1- (length array)))
                      (emptyp (last-elt array)))
              (vector-pop array))
            ;; close the history
            (setf (presentation-history-pointer history) nil)))
        ;; Add the current input to the history (unless empty).
        (let ((slide (history-accept-slide stream)))
          (unless (or (emptyp slide)
                      (equals slide (presentation-history-top history)))
            (presentation-history-add history slide))))
      (values result-object result-type))
    (call-next-method)))

(defun history-yank-next (stream input-buffer gesture numeric-argument)
  (declare (ignore input-buffer gesture numeric-argument))
  (when-let ((history *active-type-history*))
    (with-accessors ((ptr presentation-history-pointer)
                     (array presentation-history-array)) history
        ;; If no navigation has been performed, we have no object to go forwards to.
      (unless (or (null ptr) (>= (1+ ptr) (length array)))
        (setf (aref array ptr) (history-accept-slide stream)) ;save current state
        (incf ptr)
        (history-replace-input stream (aref array ptr))))))

(defun history-yank-prev (stream input-buffer gesture numeric-argument)
  (declare (ignore input-buffer gesture numeric-argument))
  (when-let ((history *active-type-history*))
    (with-accessors ((ptr presentation-history-pointer)
                     (array presentation-history-array))
        history
      (if (null ptr)
          ;; The first history access. If there are entries, then we want to save
          ;; the current line as a newest entry, and navigate to the previous one.
          (when (plusp (length array))
            (setf ptr (1- (fill-pointer array)))
            (presentation-history-add history (history-accept-slide stream))
            (history-replace-input stream (aref array ptr)))
          ;; When pointer is ZEROP, then we are already at the stack bottom.
          (when (plusp ptr)
            (setf (aref array ptr) (history-accept-slide stream)) ;save current state
            (decf ptr)
            (history-replace-input stream (aref array ptr)))))))

(add-input-editor-command '((#\n :meta)) 'history-yank-next)
(add-input-editor-command '((#\p :meta)) 'history-yank-prev)
