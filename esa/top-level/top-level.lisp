(cl:in-package #:eikonal.clim.esa.top-level)

(defgeneric top-level
    (frame
     &key
       command-parser
       command-unparser
       partial-command-parser
       prompt))

(defgeneric frame-standard-output-stream (frame)
  (:documentation
   "命令循环把 `*standard-output*` 绑到哪个流。

   默认就是 `FRAME-STANDARD-OUTPUT`（没有就退到别的窗格）。**帧可以覆盖它**：eikonal
   的窗口里没有任何东西该被 `FORMAT T` 画出来，它把这一格换成一丢弃流，见
   EIKONAL.EDITOR.BASE 的 FRAME-STANDARD-OUTPUT-STREAM 方法。"))

(defmethod frame-standard-output-stream ((frame eikonal.clim:application-frame))
  (or (eikonal.clim:frame-standard-output frame)
      (ignore-errors (car (frame:windows frame)))
      (eikonal.clim:frame-standard-input frame)))

(setf (documentation 'top-level 'function)
      (format nil "Run a top-level loop for `frame', reading gestures~@
                   and invoking the appropriate commands."))

(defmacro define-top-level
    ((frame
      command-parser
      command-unparser
      partial-command-parser
      prompt)
     &key bindings)
  `(defmethod top-level
       (,frame &key
                 (,command-parser 'cmp:command-parser)
                 ;; FIXME: maybe customize this?  Under what
                 ;; circumstances would it be used?  Maybe try
                 ;; turning the clim listener into an ESCLADOS?
                 (,command-unparser  'eikonal.clim:command-line-command-unparser)
                 (,partial-command-parser 'cmp:partial-command-parser)
                 (,prompt "Extended Command: "))
     ,(let ((frame (utils:unlisted frame)))
        `(with-accessors ((windows frame:windows)) ,frame
           (let ((*standard-output* (frame-standard-output-stream ,frame))
                 (*standard-input* (eikonal.clim:frame-standard-input ,frame))
                 (mini:*minibuffer* (frame:minibuffer ,frame))
                 (*print-pretty* nil)
                 (eikonal.clim:*abort-gestures* cmd:*abort-gestures*)
                 (eikonal.clim:*command-parser* ,command-parser)
                 (eikonal.clim:*command-unparser* ,command-unparser)
                 (eikonal.clim:*partial-command-parser* ,partial-command-parser)
                 (cmp:*extended-command-prompt* ,prompt)
                 (eikonal.clim:*pointer-documentation-output*
                   (eikonal.clim:frame-pointer-documentation-output ,frame))
                 (frame:*esclados-instance* ,frame))
             (unless (eq (eikonal.clim:frame-state ,frame) :enabled)
               (eikonal.clim:enable-frame ,frame))
             (eikonal.clim:redisplay-frame-panes ,frame :force-p t)
             (loop
               do (restart-case
                      (handler-case
                          (let* ((cmd:*command-processor* ,frame)
                                 (command-table frame:applicable-command-table)
                                 ,@bindings)
                            ;; for presentation-to-command-translators,
                            ;; which are searched for in
                            ;; (frame-command-table *application-frame*)
                            (eikonal.clim:redisplay-frame-pane ,frame (eikonal.clim:frame-standard-input ,frame))
                            (setf (eikonal.clim:frame-command-table ,frame) command-table)
                            ;; CG1.5：presentation 点击走 translator；不碰 input-wait-test，
                            ;; 键盘/迷你缓冲路径保持原样。
                            (eikonal.clim:call-with-pointer-input-context
                             (lambda ()
                               (cmd:process-gestures-or-command ,frame))))
                        (cmd:unbound-gesture-sequence (c)
                          (mini:display-message
                           "~A is not bound"
                           (utils:gesture-name (cmd:gestures c)))
                          (eikonal.clim:redisplay-frame-panes ,frame))
                        (eikonal.clim:abort-gesture (c)
                          (if (cmd:overriding-handler ,frame)
                              (let ((cmd:*command-processor* (cmd:overriding-handler ,frame)))
                                (cmd:process-gesture (cmd:overriding-handler ,frame)
                                                 (eikonal.clim:abort-gesture-event c)))
                              (mini:display-message "Quit"))
                          (eikonal.clim:redisplay-frame-panes ,frame))
                        ;; Anything else a command or an event handler signals has to
                        ;; be caught here.  This loop runs on a thread of its own, and
                        ;; a thread that is not the foreground thread cannot enter the
                        ;; debugger: SBCL blocks it on the foreground lock for good,
                        ;; and with it the window.  One click that landed on a pane the
                        ;; command did not expect (the menu bar, the left gutter, the
                        ;; minibuffer) was enough to freeze the whole application.  Say
                        ;; what went wrong in the minibuffer and keep reading events.
                        (error (c)
                          (mini:display-message "~a" c)
                          (eikonal.clim:redisplay-frame-panes ,frame)))
                    (return-to-esclados ()
                      (setf (cmd:overriding-handler ,frame) nil)
                      (setf (cmd:remaining-keys ,frame) nil)))))))))

(define-top-level
    (frame command-parser command-unparser partial-command-parser prompt))

(defmacro simple-command-loop
    (command-table
     loop-condition
     &optional
       end-clauses
       (abort-clauses
        '((signal 'eikonal.clim:abort-gesture :event *current-gesture*))))
  `(progn (setf (cmd:overriding-handler cmd:*command-processor*)
                (make-instance 'cmd:command-loop-command-processor
                  :command-table ,command-table
                  :end-condition #'(lambda ()
                                     (not ,loop-condition))
                  :super-command-processor cmd:*command-processor*
                  :end-function #'(lambda ()
                                    ,@end-clauses)
                  :abort-function #'(lambda ()
                                      ,@abort-clauses)))))
