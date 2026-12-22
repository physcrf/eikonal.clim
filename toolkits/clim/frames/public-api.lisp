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

;;; CG6.1: a queued damage event must wake a frame blocked in its input wait.
;;; The SDL loop only wakes on real events, so mirror EXECUTE-FRAME-COMMAND's
;;; wake-up: put a FRAME-WAKEUP-EVENT on the standard input queue.
(cl:defmethod note-damage-queued ((sheet eikonal.clim.internals::top-level-sheet-mixin))
  (cl:let ((frame (cl:ignore-errors (pane-frame sheet))))
    (cl:when frame
      (cl:let ((input (cl:ignore-errors (frame-standard-input frame))))
        (cl:when (cl:and input (cl:not (cl:eq input sheet)))
          (cl:ignore-errors
            (queue-event input (cl:make-instance 'eikonal.clim.internals::frame-wakeup-event
                                                 :sheet input)))))))
  nil)

;;; CG6.1: a frame is a convenience target for the damage queue.  The generic
;;; function and its sheet method live in SILEX; this method just resolves the
;;; frame's top-level sheet.
(cl:defmethod flush-damage ((frame application-frame))
  (flush-damage (frame-top-level-sheet frame)))

;;; ---------------------------------------------------------------------------
;;; CG6.5: public, thread-safe sheet/input focus routing.
;;;
;;; These are the only CLIM entry points an application should use to point
;;; the keyboard at a sheet.  They do not touch *input-context* (the
;;; presentation input stack) and do not model application focus: the focus
;;; graph stays in the application.  The port lock makes the read/modify/write
;;; atomic with respect to the SDL event thread.

(cl:defun current-input-focus (frame)
  "The sheet currently receiving keyboard events for FRAME, or NIL."
  (cl:let ((sheet (cl:ignore-errors (frame-top-level-sheet frame))))
    (cl:when sheet
      (cl:let ((port (cl:ignore-errors (port sheet))))
        (cl:when port
          (port-keyboard-input-focus port))))))

(cl:defun activate-sheet-input-focus (sheet)
  "Make SHEET the keyboard focus; return the previously focused sheet.

Thread-safe.  The caller still owns the application-level focus model; this
only changes where the port delivers keyboard events."
  (cl:let ((port (cl:ignore-errors (port sheet))))
    (cl:if port
           (eikonal.clim.internals::with-port-locked (port)
             (stream-set-input-focus sheet))
           (stream-set-input-focus sheet))))

(cl:defun deactivate-sheet-input-focus (sheet)
  "Clear the keyboard focus if SHEET currently owns it; return T when cleared.

Thread-safe.  It never clears another sheet's focus, and it respects
WITH-INPUT-FOCUS's nesting lock.  The (SETF PORT-KEYBOARD-INPUT-FOCUS)
protocol has no NIL method, so the port slot is cleared directly and the
top-level sheet's remembered focus is cleared with it."
  (cl:let ((port (cl:ignore-errors (port sheet))))
    (cl:when port
      (eikonal.clim.internals::with-port-locked (port)
        (cl:when (cl:and (cl:eq (port-keyboard-input-focus port) sheet)
                         (cl:not (cl:plusp
                                  (eikonal.clim.internals::port-keyboard-input-focus-lock
                                   port))))
          (cl:let ((old (port-keyboard-input-focus port)))
            (cl:setf (eikonal.clim.internals::port-focused-sheet port) nil)
            (cl:let ((top (eikonal.clim.internals::get-top-level-sheet sheet)))
              (cl:when top
                (cl:setf (eikonal.clim.internals::focused-sheet top) nil)))
            (eikonal.clim.internals::note-input-focus-changed old nil))
          t)))))

;;; ---------------------------------------------------------------------------
;;; CG6.5 / CL1.2: narrow facades for output-history and pane repaint internals.
;;;
;;; Applications need to tear down a pane's output history, reset its
;;; incremental updating record, record directly into a parent record, consume
;;; the dirty region they caused, and inspect the pending highlight or a
;;; top-level sheet.  These wrappers keep the mechanism in CLIM while removing
;;; EIKONAL.CLIM.INTERNALS:: from application code.

(cl:defun clear-output-history (stream)
  "Clear STREAM's output history and mark the affected area dirty.
Returns STREAM.  This is the public facade over STREAM-CLEAR-OUTPUT-HISTORY."
  (eikonal.clim.internals::stream-clear-output-history stream)
  stream)

(cl:defun pop-output-dirty-region (stream)
  "Return and clear STREAM's pending dirty region."
  (eikonal.clim.internals::stream-pop-dirty-region stream))

(cl:defmacro with-output-to-record ((stream record) cl:&body body)
  "Run BODY with output recorded into RECORD, not replayed or drawn."
  `(eikonal.clim.internals::with-output-to-parent-record (,stream ,record)
     ,@body))

(cl:defun stream-updating-record (stream)
  "The current incremental updating record of STREAM, or NIL."
  (eikonal.clim.internals::updating-record stream))

(cl:defun (cl:setf stream-updating-record) (value stream)
  (cl:setf (eikonal.clim.internals::updating-record stream) value)
  value)

(cl:defun call-pane-display-function (frame pane)
  "Invoke PANE's display function for FRAME without finishing output.

This is the narrow direct-draw entry point used by panes that paint their
medium themselves; it deliberately does not replay output history."
  (cl:let ((display-function
            (eikonal.clim.internals::pane-display-function pane)))
    (cl:when display-function
      (cl:if (cl:consp display-function)
             (cl:apply (cl:car display-function) frame pane
                       (cl:cdr display-function))
             (cl:funcall display-function frame pane)))))

(cl:defun frame-highlighted-presentation (frame)
  "The (RECORD . PANE) currently highlighted by FRAME, or NIL."
  (eikonal.clim.internals::frame-highlited-presentation frame))

(cl:defun (cl:setf frame-highlighted-presentation) (value frame)
  (cl:setf (eikonal.clim.internals::frame-highlited-presentation frame) value)
  value)

(cl:defun top-level-sheet-p (object)
  "True when OBJECT is a CLIM top-level sheet pane."
  (eikonal.clim.internals::top-level-sheet-pane-p object))

;;; ---------------------------------------------------------------------------
;;; CL3.1: public CLIM theme entry points.

(cl:defun define-theme (name cl:&rest tokens)
  "Define and register a CLIM theme NAME with token key/value pairs."
  (cl:apply #'eikonal.clim.internals::define-clim-theme name tokens))

(cl:defun find-theme (name)
  "Find a registered CLIM theme by NAME (or return a theme object unchanged)."
  (eikonal.clim.internals::find-clim-theme name))

(cl:defun theme-p (object)
  "True when OBJECT is a CLIM theme object."
  (eikonal.clim.internals::clim-theme-p object))

(cl:defun theme-value (theme token cl:&optional default)
  "Return THEME's TOKEN, falling back to DEFAULT and the light theme."
  (eikonal.clim.internals::clim-theme-token theme token default))

(cl:defun current-theme (pane)
  "The effective CLIM theme for PANE (pane, frame, port, default, light)."
  (eikonal.clim.internals::theme-for-pane pane))

(cl:defun theme-color (pane token cl:&optional default)
  "The effective color TOKEN for PANE."
  (eikonal.clim.internals::clim-theme-color pane token default))

(cl:defun theme-size (pane token cl:&optional default)
  "The effective size TOKEN for PANE."
  (eikonal.clim.internals::clim-theme-size pane token default))

(cl:defun install-theme (theme cl:&key frame port pane)
  "Install THEME globally, or on a PANE/FRAME/PORT; NIL clears an override.
Only the affected frames are repainted."
  (eikonal.clim.internals::install-clim-theme
   theme :frame frame :port port :pane pane))
