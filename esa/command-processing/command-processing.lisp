(cl:in-package #:eikonal.esclados.command-processor)

(defparameter *abort-gestures*
  `((:keyboard #\g ,(eikonal.clim:make-modifier-state :control))))

(defparameter *abort-hooks* '()
  "abort 手势（C-g）被吃掉时要先跑的收尾，参数是命令处理器（通常就是 frame）。

本树新增：C-g 在查命令表**之前**就被 *ABORT-GESTURES* 吃掉，所以「C-g 取消选区」不能靠
键绑定；这里给上层一个挂收尾的地方（eikonal 用它清编辑区 / 聊天面板的选区）。")

(defun run-abort-hooks (command-processor)
  "把 *ABORT-HOOKS* 依次跑一遍；某一个钩子报错不影响别的，也不影响 abort 本身。"
  (dolist (hook *abort-hooks*)
    (ignore-errors (funcall hook command-processor))))

(defparameter *current-gesture* nil)

(defparameter *command-processor* nil)

(setf (documentation '*command-processor* 'variable)
      (format nil "While a command is being run, this variable will~@
                   be dynamically bound to the current command processor."))

(defun find-gestures (gestures start-table)
  (loop with table = (eikonal.clim:find-command-table start-table)
        for (gesture . rest) on gestures
        for item = (eikonal.clim:find-keystroke-item gesture table :errorp nil)
        until (null item)
        do (if (eq (eikonal.clim:command-menu-item-type item) :command)
               (return (if (null rest) item nil))
               (setf table (eikonal.clim:command-menu-item-value item)))
        finally (return item)))

(defun find-gestures-with-inheritance (gestures start-table)
  (or (find-gestures gestures start-table)
      (some (lambda (table)
              (find-gestures-with-inheritance gestures table))
            (eikonal.clim:command-table-inherit-from
             (eikonal.clim:find-command-table start-table)))))

(defun gesture-matches-gesture-name-p (gesture gesture-name)
  (eikonal.clim:event-matches-gesture-name-p gesture gesture-name))

(defun proper-gesture-p (gesture)
  (or (characterp gesture)
      (and (typep gesture 'eikonal.clim:keyboard-event)
           (or (eikonal.clim:keyboard-event-character gesture)
               (not (member (eikonal.clim:keyboard-event-key-name gesture)
                            '(:control-left :control-right
                              :shift-left :shift-right
                              :meta-left :meta-right
                              :super-left :super-right
                              :hyper-left :hyper-right
                              :shift-lock :caps-lock
                              :alt-left :alt-right)))))))

(setf (documentation 'proper-gesture-p 'function)
      (format nil "Return non-NIL if `gesture' is a proper gesture,~@
                   NIL otherwise. A proper gesture is loosely defined~@
                   as any gesture that is not just the sole pressing~@
                   of a modifier key."))

(define-condition unbound-gesture-sequence (simple-condition)
  (;; This slot contains a list of the provided gestures that resulted
   ;; in the signaling of this condition.
   (%gestures :initarg :gestures
              :reader gestures
              :initform '()))
  (:report (lambda (condition stream)
             (format stream
                     "The gesture sequence ~s was encountered, but~@
                      it cannot possibly result in command invocation."
                     (gestures condition)))))

(setf (documentation 'unbound-gesture-sequence 'type)
      (format nil "This condition is signaled during gesture processing,~@
                   when a sequence of gestures has been entered that does~@
                   not, and cannot by the addition of more gestures,~@
                   result in preferring to a command."))

(defclass command-processor ()
  ((%recordingp :initform nil :accessor recordingp)
   (%executingp :initform nil :accessor executingp)
   (%recorded-keys :initform '() :accessor recorded-keys)
   (%remaining-keys :initform '() :accessor remaining-keys)
   (%accumulated-gestures :initform '() :accessor accumulated-gestures)
   ;; When this slot contains an object other than NIL, any action on
   ;; the command processor will be forwarded to this object.  In
   ;; other words, whatever operator uses an instance of this class as
   ;; an argument, a recursive call to that operator will be made,
   ;; where the instance of this class is replaced by the object in
   ;; this slot.
   (%overriding-handler :initform nil
                        :accessor overriding-handler)
   ;; This slot contains the object used to execute commands.  It is
   ;; coerced to be a function, and that function is called with two
   ;; arguments, the command processor and the command.
   (%command-executor :initform 'eikonal.clim:execute-frame-command
                      :accessor command-executor
                      :initarg :command-executor)))

(setf (documentation 'command-processor 'type)
      (format nil "The command processor is fed gestures and will~@
                   execute commands or signal conditions when the~@
                   provided getures unambigiously suggest one of~@
                   these actions. ESCLADOS command processing works~@
                   through instances of this class."))

(defgeneric process-gesture (command-processor gesture))

(setf (documentation 'process-gesture 'function)
      (format nil "Tell the command processor to process `gesture'.~@
                   This might result in either the execution of a command~@
                   or the signaling of `unbound-gesture-sequence'.~@
                   This is the fundamental interface to the command~@
                   processor."))

(defgeneric directly-processing-p (command-processor)
  (:method ((command-processor command-processor))
    (null (overriding-handler command-processor))))

(setf (documentation 'directly-processing-p 'function)
      (format nil "Return true if `command-processor' is directly~@
                   processing commands. In most cases, this means that~@
                   `overriding-handler' is null."))

(defgeneric command-for-unbound-gestures (thing gestures)
  (:method (thing gestures)
    (declare (ignore thing gestures))
    nil))

(setf (documentation 'command-for-unbound-gestures 'function)
      (format nil "Called when `gestures' is input by the user and~@
                   there is no associated command in the current~@
                   command table. The function should return either~@
                   a (possibly incomplete) command or NIL. In the latter~@
                   case (which is handled by a default method), the~@
                   gestures will be treated as actual unbound gestures.~@
                   `Thing' is something that might be interested in~@
                   commands, at the beginning usually a command processor,~@
                   but it can call the function for other objects it knows~@
                   in order to get their opinion. `Gestures' is a list~@
                   of gestures."))

(defclass instant-macro-execution-mixin ()
  ())

(setf (documentation 'instant-macro-execution-mixin 'type)
      (format nil "Subclasses of this class will immediately process~@
                   the gestures of a macro when macro processing is~@
                   started by setting `executingp'. This is essential~@
                   for event-based command processing schemes."))

(defmethod (setf executingp) :after
    ((new-val (eql t)) (object instant-macro-execution-mixin))
  (loop until (null (remaining-keys object))
        for gesture = (pop (remaining-keys object))
        do (process-gesture object gesture)
        finally (setf (executingp object) nil)))

(defclass asynchronous-command-processor
    (command-processor instant-macro-execution-mixin)
  ())

(setf (documentation 'asynchronous-command-processor 'type)
      (format nil "Helper class that provides behavior necessary for~@
                   a command processor that expects to receive gestures~@
                   through asynchronous event handling, and not through~@
                   `read-gesture'."))

(defmethod process-gesture :before
    ((command-processor asynchronous-command-processor) gesture)
  (when (and (find gesture eikonal.clim:*abort-gestures*
                   :test #'gesture-matches-gesture-name-p)
             (directly-processing-p command-processor))
    (setf (accumulated-gestures command-processor) nil)
    (run-abort-hooks command-processor)
    (signal 'eikonal.clim:abort-gesture :event gesture)))

#.(defparameter *dead-key-state-documentation*
    (format nil "The state of dead key handling as per~@
                 `merging-dead-keys'."))

(defclass dead-key-merging-command-processor (command-processor)
  ((%dead-key-state :accessor dead-key-state
                    :initform nil
                    :documentation #.*dead-key-state-documentation*)))

(setf (documentation 'dead-key-merging-command-processor 'type)
      (format nil "Helper class useful for asynchronous command~@
                   processors, merges incoming dead keys with the~@
                   following key."))

(defmethod process-gesture :around ((command-processor dead-key-merging-command-processor) gesture)
  (clime:merging-dead-keys (gesture (dead-key-state command-processor))
    (call-next-method command-processor gesture)))

#.(defparameter *end-condition-documentation*
    (format nil "When this function of zero arguments returns true,~@
                 the `command-loop-command-processor' will disable~@
                 itself in its associated super command processor and~@
                 call its `end-function', effectively dropping out of~@
                 the sub-command-loop."))

#.(defparameter *end-function-documentation*
    (format nil "This function of zero arguments will be called when~@
                 the command processor disables itself."))

#.(defparameter *abort-function-documentation*
    (format nil "This function is called if the command processor~@
                 encounters an abort gesture."))

#.(defparameter *super-command-processor-documentation*
    (format nil "The command processor that the~@
                 `command-loop-command-processor' object handles~@
                  gestures for."))

(defclass command-loop-command-processor (command-processor)
  ((%command-table
    :reader command-table
    :initarg :command-table
    :initform nil)
   (%end-condition
    :reader end-condition
    :initarg :end-condition
    :initform (constantly nil)
    :documentation #.*end-condition-documentation*)
   (%end-function
    :reader end-function
    :initarg :end-function
    :initform (constantly nil)
    :documentation #.*end-function-documentation*)
   (%abort-function
    :reader abort-function
    :initarg :abort-function
    :initform (constantly nil)
    :documentation #.*abort-function-documentation*)
   (%super-command-processor
    :reader super-command-processor
    :initarg :super-command-processor
    :initform (error "Must provide a super command processor.")
    :documentation #.*super-command-processor-documentation*))
  (:default-initargs
   :command-executor
   #'(lambda (processor command)
       (funcall
        (command-executor (super-command-processor processor))
        (super-command-processor processor)
        command))))

(setf (documentation 'command-loop-command-processor 'type)
      (format nil "This class is used to run sub-command-loops within~@
                   the primary command loop of an application (for~@
                   example, to do stuff such as incremental search)."))

(defgeneric end-command-loop (command-processor)
  (:method ((command-processor command-processor))
    nil))

(setf (documentation 'end-command-loop 'function)
      (format nil "End the simulated command loop controlled by~@
                   `command-processor'."))

(defmethod end-command-loop
    ((command-processor command-loop-command-processor))
  (when (overriding-handler command-processor)
    (end-command-loop (overriding-handler command-processor)))
  (setf (overriding-handler (super-command-processor command-processor))
        nil))

(defmethod process-gesture :around
    ((command-processor command-loop-command-processor) gesture)
  (cond ((find gesture eikonal.clim:*abort-gestures*
               :test #'gesture-matches-gesture-name-p)
         ;; It is to be expected that the abort function might signal
         ;; `abort-gesture'. If that happens, we must end the command
         ;; loop, but ONLY if this is signaled.
         (run-abort-hooks command-processor)
         (handler-case (funcall (abort-function command-processor))
           (eikonal.clim:abort-gesture (c)
             (end-command-loop command-processor)
             (signal c))))
        (t
         (call-next-method)
         (when (funcall (end-condition command-processor))
           (funcall (end-function command-processor))
           (end-command-loop command-processor)))))

(defun process-gestures-for-universal-argument (gestures)
  (let ((numarg 4))
    (loop for gesture = (first gestures)
          while (gesture-matches-gesture-name-p
                 gesture 'universal-argument)
          do (setf numarg (* 4 numarg))
             (pop gestures))
    (let ((gesture (pop gestures))
          (sign +1))
      (when (and (characterp gesture)
                 (char= gesture #\-))
        (setf gesture (pop gestures)
              sign -1))
      (cond ((and (characterp gesture)
                  (digit-char-p gesture 10))
             (setf numarg (digit-char-p gesture 10))
             (loop for gesture = (first gestures)
                   while (and (characterp gesture)
                              (digit-char-p gesture 10))
                   do (setf numarg (+ (* 10 numarg)
                                      (digit-char-p gesture 10)))
                      (pop gestures)
                   finally (return (values (* numarg sign) t gestures))))
            (t
             (values (if (minusp sign) -1 numarg)
                     t
                     (if (null gesture)
                         nil
                         (cons gesture gestures))))))))

(defun process-gestures-for-numeric-argument (gestures)
  (let ((first-gesture (pop gestures)))
    (cond ((gesture-matches-gesture-name-p
            first-gesture 'universal-argument)
           (process-gestures-for-universal-argument gestures))
          (t (values 1
                     nil
                     (if (null first-gesture)
                         nil
                         (cons first-gesture gestures)))))))

(setf (documentation 'process-gestures-for-numeric-argument 'function)
      "Processes gestures for numeric-prefix information.  Returns the prefix
argument, whether a prefix was supplied, and the remaining gestures.  Only C-u
is a prefix now: C-u alone is 4, repeated C-u's multiply by 4, and C-u may be
followed by a minus sign and decimal digits.  M-digits are ordinary gestures
(they are no longer swallowed as a numeric prefix).  With no prefix it returns
1 and nil.")

(defvar *current-numeric-argument* nil
  "The C-u prefix (4, 16, 64 …) of the command currently executing, or NIL.

COMMAND-PROCESSING dynamically binds it around the command executor, so a
command that wants the prefix can read it without adding a required argument
(which would make M-x prompt for it).  EX3.2's export-pane-svg uses it for
`C-u M-x export-pane-svg` = read the output path.")

(defgeneric process-gestures (command-processor))

(setf (documentation 'process-gestures 'function)
      (format nil "Process the gestures accumulated in~@
                   `command-processor', returning T if there are no~@
                   gestures accumulated or the accumulated gestures~@
                   correspond to a command. In this case, the command~@
                   will also be executed and the list of accumulated~@
                   gestures set to NIL. Will return NIL if the accumulated~@
                   gestures do not yet correspond to a command, but~@
                   eventually could, if more gestures are provided.~@
                   Signals `unbound-gesture-sequence' if the accumulated~@
                   gestures could never refer to a command."))

(defmethod process-gestures ((command-processor command-processor))
  (multiple-value-bind (prefix-arg prefix-p gestures)
      (process-gestures-for-numeric-argument
       (accumulated-gestures command-processor))
    (flet ((commandp (object)
             (or (listp object) (symbolp object))))
      (if (null gestures)
          t
          (let* ((command-table (command-table command-processor))
                 (item (or (find-gestures-with-inheritance gestures command-table)
                           (command-for-unbound-gestures command-processor gestures))))
            (cond
              ((null item)
               (setf (accumulated-gestures command-processor) nil)
               (error 'unbound-gesture-sequence :gestures gestures))
              ((or (commandp item) ; c-f-u-g does not return a menu-item.
                   (eq (eikonal.clim:command-menu-item-type item) :command))
               (let ((command (if (commandp item) item
                                  (eikonal.clim:command-menu-item-value item)))
                     (*current-gesture* (first (last gestures)))
                     (*standard-input* (or mini:*minibuffer* *standard-input*)))
                 (unless (consp command)
                   (setf command (list command)))
                 ;; Call `*partial-command-parser*' to handle numeric
                 ;; argument.
                 (unwind-protect
                      (setq command
                            (funcall eikonal.clim:*partial-command-parser*
                                     (command-table command-processor)
                                     *standard-input*
                                     command 0 (when prefix-p prefix-arg)))
                   ;; If we are macrorecording, store whatever the user
                   ;; did to invoke this command.
                   (when (recordingp command-processor)
                     (setf (recorded-keys command-processor)
                           (append (accumulated-gestures command-processor)
                                   (recorded-keys command-processor))))
                   (setf (accumulated-gestures command-processor) nil))
                 (let ((*current-numeric-argument*
                         (and prefix-p prefix-arg)))
                   (funcall (command-executor command-processor)
                            command-processor command))
                 nil))
              (t t)))))))

(defmethod process-gesture :around
    ((command-processor command-processor) gesture)
  (with-accessors ((overriding-handler overriding-handler)) command-processor
    (if (null overriding-handler)
        (call-next-method)
        (let ((*command-processor* overriding-handler))
          (process-gesture overriding-handler gesture)))))

(defmethod process-gesture ((command-processor command-processor) gesture)
  (setf (accumulated-gestures command-processor)
        (nconc (accumulated-gestures command-processor)
               (list gesture)))
  (process-gestures command-processor))

(defun read-gesture
    (&key
       (command-processor *command-processor*)
       (stream *standard-input*))
  (unless (null (remaining-keys command-processor))
    (return-from read-gesture
      (pop (remaining-keys command-processor))))
  (loop for gesture = (eikonal.clim:read-gesture :stream stream)
        until (proper-gesture-p gesture)
        finally (return gesture)))

(defun unread-gesture
    (gesture
     &key
       (command-processor *command-processor*)
       (stream *standard-input*))
  (cond ((recordingp command-processor)
         (cond ((equal (first (recorded-keys command-processor))
                       gesture)
                (pop (recorded-keys command-processor)))
               ((equal (first (accumulated-gestures command-processor))
                       gesture)
                (pop (accumulated-gestures command-processor))))
         (eikonal.clim:unread-gesture gesture :stream stream))
        ((executingp command-processor)
         (push gesture (remaining-keys command-processor)))
        (t
         (eikonal.clim:unread-gesture gesture :stream stream))))

(eikonal.clim:define-gesture-name universal-argument :keyboard (#\u :control))

(eikonal.clim:define-gesture-name meta-minus :keyboard (#\- :meta))

(defgeneric process-gestures-or-command (command-processor))

(setf (documentation 'process-gestures-or-command 'function)
      (format nil "Process gestures for `command-processor' (typically~@
                   an application frame).  The commands are found by~@
                   calling `command-table', passing the~@
                   `command-processor' as an argument.  The command~@
                   is invoked using the `command-executor' which is a~@
                   slot in `command-processor'"))

(defmethod process-gestures-or-command :around
    ((command-processor eikonal.clim:application-frame))
  (eikonal.clim:with-input-context
      (`(eikonal.clim:command :command-table ,(command-table command-processor)))
      (object)
      (call-next-method)
    (eikonal.clim:command
     (funcall (command-executor command-processor)
              command-processor
              (eikonal.clim:ensure-complete-command
               object
               (command-table command-processor)
               *standard-input*)))))

(defmethod process-gestures-or-command :around
    ((command-processor command-processor))
  (handler-case (call-next-method)
    (eikonal.clim:abort-gesture (c)
      ;; If the user aborts, we want to forget whatever previous
      ;; gestures he entered since the last command execution.
      (setf (accumulated-gestures command-processor) nil)
      ;; eikonal 的 frame 是**普通** command-processor（不是 async / command-loop
      ;; 那两个子类），C-g 是 CLIM 的 STREAM-READ-GESTURE 在信号 abort；这条 :around
      ;; 才是它实际经过的路径。abort 钩子挂在这里，「C-g 取消选区」才生效。
      (run-abort-hooks command-processor)
      (signal c))))

;;; ---------------------------------------------------------------------------
;;; 前缀按键的回显：C-h / C-c 这类前缀按下去后，在迷你缓冲里显示「还在等下一个键」
;;; ---------------------------------------------------------------------------
;;;
;;; Emacs 在 echo area 显示 `C-h-' 这样的前缀；这里不显示，用户按了 C-h 只看到命令
;;; 循环停住，不知道它在等键。REPLAY 期间每次手势先把上一次的前缀回显擦掉，再让
;;; PROCESS-GESTURE 决定：仍是前缀就重新显示，变成命令/未绑定就自然清空。

(defvar *pending-gesture-echo-p* nil
  "迷你缓冲里现在显示的是不是前缀按键回显（而不是命令自己的消息）。")

(defun pending-gesture-echo-name (gesture)
  "把手势写成 C-h / C-c，而不是 GESTURE-NAME 的 C-H / C-C。

`UTILS:GESTURE-NAME` 从符号键名打印，字母是大写；回显照 Emacs 用小写。
"
  (let ((name (eikonal.esclados.utils:gesture-name gesture)))
    (let ((dash (position #\- name :from-end t)))
      (if (and dash
               (= (1+ dash) (1- (length name)))
               (alpha-char-p (char name (1+ dash))))
          (concatenate 'string
                       (subseq name 0 (1+ dash))
                       (string-downcase (char name (1+ dash))))
          name))))

(defun pending-gesture-echo-text (gestures)
  "把累计的手势写成 `C-h-' 这样的回显文本；没有手势给 NIL。"
  (when gestures
    (format nil "~{~a~^ ~}-"
            (mapcar #'pending-gesture-echo-name gestures))))

(defun redisplay-minibuffer ()
  "立刻重画迷你缓冲。

命令循环的外层每次循环才重画一次标准输入，而前缀手势会在
PROCESS-GESTURES-OR-COMMAND 的内层继续等下一个键；不在这里主动重画，
C-h / C-c 的回显要等到命令执行完才出现（用户 2026-10-25 报的「看不到」）。
"
  (let ((minibuffer mini:*minibuffer*))
    (when minibuffer
      (ignore-errors
       (eikonal.clim:redisplay-frame-pane
        (eikonal.clim:pane-frame minibuffer) minibuffer :force-p t)))))

(defun echo-pending-gestures (gestures)
  (let ((text (pending-gesture-echo-text gestures)))
    (when text
      (setf *pending-gesture-echo-p* t)
      (let ((mini:*message-sticky* t))
        (mini:display-message "~a" text))
      (redisplay-minibuffer))))

(defun clear-pending-gesture-echo ()
  "只擦前缀回显，不动命令刚写的消息。"
  (when *pending-gesture-echo-p*
    (setf *pending-gesture-echo-p* nil)
    (mini:display-message "")
    (redisplay-minibuffer)))

(defun clear-stale-minibuffer-message ()
  "新键来了：擦掉上一条**非常驻**消息，让下一个按键把它换掉或让它消失。

前缀回显与 M-x 提示是 sticky，跳过；前缀回显由 CLEAR-PENDING-GESTURE-ECHO 擦。"
  (ignore-errors (mini:clear-transient-message)))

(defmethod process-gestures-or-command
    ((command-processor command-processor))
  ;; Build up a list of gestures and repeatedly pass them to
  ;; `process-gestures'. This "clumsy" approach is chosen because we
  ;; want ESCLADOS command processing to support asynchronous operation as
  ;; well, something that either requires this kind of repeated
  ;; rescanning of accumulated input data or some yet-unimplemented
  ;; complex state retaining mechanism (such as continuations).
  (loop (let ((*current-gesture*
                (read-gesture :command-processor command-processor)))
          ;; 新键来了：先擦上一条普通消息，再擦上一次的前缀回显，然后判断它还是不是
          ;; 前缀。命令自己的新消息在 PROCESS-GESTURE 里才写，所以不会被这一擦吃掉。
          (clear-stale-minibuffer-message)
          (clear-pending-gesture-echo)
          (let ((more (process-gesture command-processor *current-gesture*)))
            (when more
              (echo-pending-gestures (accumulated-gestures command-processor)))
            (unless more
              (return))))))
