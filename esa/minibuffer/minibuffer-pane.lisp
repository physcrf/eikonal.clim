(cl:in-package #:eikonal.clim.esa.minibuffer)

(defgeneric minibuffer (eikonal.clim:application-frame))

(setf (documentation 'minibuffer 'function)
      (format nil "Return the minibuffer of APPLICATION-FRAME."))

(defvar *minibuffer* nil
  "The minibuffer pane of the running application.")

(defvar *minimum-message-time* 1
  "The minimum number of seconds a minibuffer message will be
  displayed." )

(defclass minibuffer-pane (eikonal.clim:application-pane)
  ((%message :initform nil
             :accessor message
             :documentation "An output record containing whatever
message is supposed to be displayed in the minibuffer.")
   (message-string :initform nil
                   :accessor message-string
                   :documentation "Plain text of the current message, or NIL.")
   (message-sticky-p :initform nil
                     :accessor message-sticky-p
                     :documentation "When true the message does not time out (prefix echo).")
   (message-time :initform 0
                 :accessor message-time
                 :documentation "The universal time at which the
current message was set."))
  (:default-initargs
   :display-function 'display-minibuffer
   :display-time :command-loop
   :incremental-redisplay t))

(defmethod eikonal.clim:handle-repaint ((eikonal.clim:pane minibuffer-pane) eikonal.clim:region)
  (declare (ignore eikonal.clim:region))
  (when (and (message eikonal.clim:pane)
             (not (message-sticky-p eikonal.clim:pane))
             (> (get-universal-time)
                (+ *minimum-message-time* (message-time eikonal.clim:pane))))
    ;; We are no longer allowed to call WINDOW-CLEAR from the
    ;; application thread.
    ;; (window-clear pane)
    (setf (message eikonal.clim:pane) nil
          (message-string eikonal.clim:pane) nil
          (message-sticky-p eikonal.clim:pane) nil))
  (call-next-method))

(defmethod (setf message) :after (new-value (eikonal.clim:pane minibuffer-pane))
  (declare (ignore new-value))
  (eikonal.clim:change-space-requirements eikonal.clim:pane))

(defmethod eikonal.clim:pane-needs-redisplay ((eikonal.clim:pane minibuffer-pane))
  ;; Always call the display function, never clear the window. This
  ;; allows us to time-out the message in the minibuffer.
  (values t nil))

(defvar *message-sticky* nil
  "Bind to T to keep the next DISPLAY-MESSAGE from timing out.

Prefix key echo (C-h / C-c) uses this: the prompt must stay until the next key
arrives, not disappear after *MINIMUM-MESSAGE-TIME* seconds.")

(defun display-minibuffer (frame eikonal.clim:pane)
  (declare (ignore frame))
  ;; The message record itself is not replayed reliably across repaints (the
  ;; command loop redisplays the minibuffer every iteration), so draw its text
  ;; directly.  Without this, C-h / C-c prefix echo and every other message was
  ;; painted once and then wiped by the next repaint.
  (let ((text (message-string eikonal.clim:pane)))
    (when (and text (plusp (length text)))
      ;; 垂直居中，不写死基线：minibuffer 的高度随字号（1.8×FONT-SIZE，实测 32px）变，
      ;; 写死 30 会把「C-x-」压到偏下（用户 2026-11-05 报「C-x 位置稍微偏低」）。
      (eikonal.clim:draw-text*
       eikonal.clim:pane text 6
       (floor (or (ignore-errors
                    (eikonal.clim:bounding-rectangle-height eikonal.clim:pane))
                  0)
              2)
       :align-y :center)))
  (finish-output eikonal.clim:pane))

(defmethod eikonal.clim:stream-accept :around
    ((eikonal.clim:pane minibuffer-pane) type &rest args)
  (declare (ignore type args))
  (when (message eikonal.clim:pane)
    (setf (message eikonal.clim:pane) nil
          (message-string eikonal.clim:pane) nil
          (message-sticky-p eikonal.clim:pane) nil))
  (eikonal.clim:window-clear eikonal.clim:pane)
  ;; FIXME: this isn't the friendliest way of indicating a parse
  ;; error: there's no feedback, unlike emacs' quite nice "[no
  ;; match]".
  (unwind-protect
       (loop
         (handler-case
             (eikonal.clim:with-input-focus (eikonal.clim:pane)
               (return (call-next-method)))
           (parse-error () nil)))
    (eikonal.clim:window-clear eikonal.clim:pane)))

(defmethod eikonal.clim:stream-accept
    ((eikonal.clim:pane minibuffer-pane)
     type
     &rest args
     &key (eikonal.clim:view (eikonal.clim:stream-default-view eikonal.clim:pane))
     &allow-other-keys)
  ;; default CLIM prompting is OK for now...
  (apply #'eikonal.clim:prompt-for-accept eikonal.clim:pane type eikonal.clim:view args)
  ;; CG1.1：先试标准 ACCEPT-1；若迷你缓冲的 sensitizer/空输入语义不兼容再回退
  ;; 到本文件的历史副本（见探针 check-minibuffer-pane-accept）。
  (apply #'eikonal.clim:accept-1 eikonal.clim:pane type args))

(defmethod eikonal.clim:compose-space ((eikonal.clim:pane minibuffer-pane) &key width height)
  (declare (ignore width height))
  (eikonal.clim:with-sheet-medium (eikonal.clim:medium eikonal.clim:pane)
    (let* ((sr (call-next-method))
           ;; We are no longer allowed to call text-style-height at
           ;; this point, because the medium is a BASIC-MEDIUM when we
           ;; start the application. 
           ;; (height (max (text-style-height (medium-merged-text-style medium)
           ;;                                 medium)
           ;;              (bounding-rectangle-height (stream-output-history pane)))))
           ;;
           ;; Local change: this used to be a hardcoded 100.  CLIM allocates
           ;; exactly what COMPOSE-SPACE asks for, and this method ignored the
           ;; :HEIGHT option of the pane, so the minibuffer always reserved
           ;; 100px and left a blank band below its text.  Honour an explicit
           ;; :HEIGHT when one was supplied (which PANE-HEIGHT reports, and
           ;; which is checked here first since the medium cannot be measured
           ;; yet), falling back to room for one line of a fixed text style.
           (height (or (eikonal.clim:pane-user-height eikonal.clim:pane) 32)))
      (eikonal.clim:make-space-requirement
       :height height :min-height height :max-height height
       :width (eikonal.clim:space-requirement-width sr)
       :min-width (eikonal.clim:space-requirement-min-width sr)
       :max-width (eikonal.clim:space-requirement-max-width sr)))))

;;; CG1.1: the former ACCEPT-1 copy (HANDLE-EMPTY-INPUT / EMPTY-INPUT-P /
;;; INVOKE-HANDLE-EMPTY-INPUT / ACCEPT-1-FOR-MINIBUFFER) is gone.  The
;;; minibuffer's STREAM-ACCEPT method above calls the standard
;;; EIKONAL.CLIM:ACCEPT-1, whose empty-input/default handling now covers the
;;; minibuffer too (probe: check-minibuffer-pane-accept).  Only the history
;;; reader left in the application is unrelated to this copy.
(defgeneric invoke-with-minibuffer-stream (minibuffer continuation))

(defmethod invoke-with-minibuffer-stream
    ((minibuffer minibuffer-pane) continuation)
  (eikonal.clim:window-clear minibuffer)
  (setf (message minibuffer)
        (eikonal.clim:with-new-output-record (minibuffer)
          (setf (message-time minibuffer) (get-universal-time))
          (eikonal.clim:filling-output
              (minibuffer :fill-width
                          (eikonal.clim:bounding-rectangle-width minibuffer))
            (funcall continuation minibuffer)))))

(defmethod invoke-with-minibuffer-stream
    ((minibuffer eikonal.clim:pointer-documentation-pane) continuation)
  (funcall continuation minibuffer))

(defmethod invoke-with-minibuffer-stream ((minibuffer null) continuation)
  (declare (ignore continuation))
  nil)

(defmacro with-minibuffer-stream ((stream-symbol) &body body)
  `(invoke-with-minibuffer-stream *minibuffer*
                                  #'(lambda (,stream-symbol)
                                      ,@body)))

(setf (documentation 'with-minibuffer-stream 'function)
      (format nil "Bind `stream-symbol' to the minibuffer stream and~@
                   evaluate `body'.~@
                   ~@
                   This macro makes sure to setup the initial blanking~@
                   of the minibuffer as well as taking care of for how~@
                   long the message should be displayed."))

(defun show-minibuffer-prompt (text &key (pane *minibuffer*))
  "把 TEXT 记成**常驻**提示，并画进 PANE。

读输入的那几条循环（M-x 的 smex 选择器、没有选择器时的回落）是直接往窗格里 `FORMAT`
的，而 `DISPLAY-MINIBUFFER` 每帧只重画 `MESSAGE-STRING` —— 别处一重画，提示就没了
（用户 2026-11-03 报「M-x 点开就被刷走」）。记进 `MESSAGE-STRING` 并标成 sticky，重画
时就会被原样画回来；读完记得 `CLEAR-MINIBUFFER-PROMPT`。"
  (when pane
    (setf (message-string pane) text
          (message-sticky-p pane) t))
  text)

(defun clear-minibuffer-prompt (&key (pane *minibuffer*))
  "清掉 SHOW-MINIBUFFER-PROMPT 记下的常驻提示。"
  (when pane
    (setf (message-string pane) nil
          (message-sticky-p pane) nil)))

(defun display-message (format-string &rest format-args)
  (let ((text (apply #'format nil format-string format-args)))
    ;; 现场诊断：minibuffer 只留一行，错误在命令边界之外时尤其难定位。设
    ;; EIKONAL_ERROR_LOG 且文本里出现 arity 错误，就把显示时的调用栈追加进去。
    (let ((path (uiop:getenv "EIKONAL_ERROR_LOG")))
      (when (and path (plusp (length path))
                 (search "invalid number of arguments" text))
        (ignore-errors
          (with-open-file (out path :direction :output :if-exists :append
                                    :if-does-not-exist :create
                                    :external-format :utf-8)
            (format out "~&MESSAGE: ~a~%" text)
            (sb-debug:print-backtrace :stream out :count 50)))))
    (when *minibuffer*
      (setf (message-string *minibuffer*) text
            (message-sticky-p *minibuffer*) *message-sticky*))
    (with-minibuffer-stream (minibuffer)
      (write-string text minibuffer))))

(defun clear-transient-message (&key (pane *minibuffer*))
  "清掉 PANE 上一条**非常驻**消息；返回真的清了没有。

命令写的提示应该活到下一个按键为止。以前只靠 HANDLE-REPAINT 里的
*MINIMUM-MESSAGE-TIME* 超时，而命令循环的增量重画不走 HANDLE-REPAINT ——
提示会一直留到下一次 DISPLAY-MESSAGE（用户 2026-11-05 报「显示是很久之前的提示」）。
前缀回显和 M-x 提示是 sticky，归 CLEAR-PENDING-GESTURE-ECHO / CLEAR-MINIBUFFER-PROMPT
管，这里不碰。"
  (when (and pane
             (message-string pane)
             (not (message-sticky-p pane)))
    (if (eq pane *minibuffer*)
        ;; 走 DISPLAY-MESSAGE：它会 WINDOW-CLEAR 再写空串，旧像素一起擦掉。
        (progn
          (display-message "")
          (setf (message-string pane) nil
                (message-sticky-p pane) nil))
        (progn
          (setf (message-string pane) nil
                (message pane) nil
                (message-sticky-p pane) nil
                (message-time pane) 0)
          (eikonal.clim:window-clear pane)))
    t))

(setf (documentation 'display-message 'function)
      (format nil "Display a message in the minibuffer.~@
                   ~@
                   Composes the string based on the `format-string' and~@
                   the `format-args'."))
