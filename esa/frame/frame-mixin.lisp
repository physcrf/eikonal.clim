(cl:in-package #:eikonal.esclados.frame)

(defclass frame-mixin (cmd:command-processor)
  ((%windows :accessor windows)))

(defmethod present-buffer ((esclados frame-mixin))
  (first (buffers esclados)))

(defmethod present-window ((esclados frame-mixin))
  (first (windows esclados)))

(defmethod cmd:command-table ((frame frame-mixin))
  (find-applicable-command-table frame))

;; Defaults for non-ESCLADOS-frames.
(defmethod cmd:recordingp ((frame eikonal.clim:application-frame))
  nil)

(defmethod cmd:executingp ((frame eikonal.clim:application-frame))
  nil)

(defmethod cmd:recorded-keys ((frame eikonal.clim:application-frame))
  nil)

(defmethod cmd:remaining-keys ((frame eikonal.clim:application-frame))
  nil)

(defmethod minibuffer ((eikonal.clim:application-frame frame-mixin))
  (eikonal.clim:frame-standard-input eikonal.clim:application-frame))

(defmethod eikonal.clim:redisplay-frame-panes :around
    ((frame frame-mixin) &key force-p)
  (declare (ignore force-p))
  (when (null (cmd:remaining-keys frame))
    (setf (cmd:executingp frame) nil)
    (call-next-method)))

(defmethod eikonal.clim:execute-frame-command :after ((frame frame-mixin) command)
  ;; FIXME: I'm not sure that we want to do this for commands sent
  ;; from other threads; we almost certainly don't want to do it twice
  ;; in such cases...
  ;;
  ;; PRESENT-WINDOW is NIL while the frame has no current window - after the last
  ;; buffer has been closed, or early in the layout.  There is then no pane to
  ;; remember the command on, and (SETF PREVIOUS-COMMAND) has no method for NIL:
  ;; this used to signal NO-APPLICABLE-METHOD on the frame's own thread, which
  ;; cannot enter the debugger, and the window stayed frozen for good.
  (let ((pane (present-window frame)))
    ;; DOCUMENT-SURFACE-PANE 这类窗格不一定带 PANE-MIXIN 的 %PREVIOUS-COMMAND 槽
    ;; （聊天输入框就是）：没有槽就记不下上一条命令，跳过而不是报 NO-APPLICABLE-METHOD。
    (when (typep pane 'pane:pane-mixin)
      (setf (pane:previous-command pane) command))))

(defgeneric command-inhibits-frame-redisplay-p (frame command)
  (:documentation "Does COMMAND already redraw everything it changed itself?

When true, EXECUTE-FRAME-COMMAND skips the frame-wide REDISPLAY-FRAME-PANES that
follows every command.  The chat output pane needs this: its cursor commands
redraw the two character cells they touch, and a frame-wide redisplay also
re-runs UPDATE-VIEW on the editor and chat input buffers — measured ~70ms per
arrow key even when those panes are hidden.
")
  (:method ((frame frame-mixin) command)
    (declare (ignore frame command))
    nil))

(defmethod eikonal.clim:execute-frame-command :around ((frame frame-mixin) command)
  (flet ((run ()
           ;; 命令的返回值必须透传（Cut 2 的 COMMAND-OUTCOME 靠它拿成功值）；
           ;; 重画是命令边界的副作用，不能把值吞掉。
           (multiple-value-prog1 (call-next-method)
             (when (and (eq frame eikonal.clim:*application-frame*)
                        (not (command-inhibits-frame-redisplay-p frame command)))
               (eikonal.clim:redisplay-frame-panes frame)))))
    ;; 诊断开关：EIKONAL_PROFILE_KEYS=1 时把每条命令的耗时打到 stderr。
    ;; 「某处很卡」这类报告只靠猜没用 —— 让现场自己报数（读键之后的重画、刷新、
    ;; present 都在命令边界内，所以这一条数就是一次按键的真实成本）。
    (if (uiop:getenv "EIKONAL_PROFILE_KEYS")
        (let ((start (get-internal-real-time)))
          (prog1 (run)
            (format *error-output* "~&@@@ CMD ~a ~,1f ms~%"
                    (and (consp command) (first command))
                    (* 1000.0 (/ (- (get-internal-real-time) start)
                                 internal-time-units-per-second)))
            (finish-output *error-output*)))
        (run))))

(defgeneric find-applicable-command-table (frame)
  (:documentation "Return the command table object that commands
on `frame' should be found in."))

(defmethod find-applicable-command-table ((frame frame-mixin))
  (pane:command-table (car (windows frame))))

;;; For convenience.

(define-symbol-macro applicable-command-table
    (find-applicable-command-table eikonal.clim:*application-frame*))
