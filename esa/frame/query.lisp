(cl:in-package #:eikonal.clim.esa.frame)

(defvar *esclados-instance* nil)

(setf (documentation '*esclados-instance* 'variable)
      (format nil "This symbol should be bound to an ESCLADOS instance,~@
                   though any object will do, provided the proper methods~@
                   are defined. It will be used as the argument to the~@
                   various \"query\" functions defined by ESCLADOS.~@
                   For the vast majority of ESCLADOS instances,~@
                   `*esclados-instance*' will probably have the same value~@
                   as `eikonal.clim:*application-frame*'."))

(defgeneric buffers (esclados))

(setf (documentation 'buffers 'function)
      (format nil "Return a list of all the buffers of the application."))

(defgeneric present-buffer (esclados))

(setf (documentation 'present-buffer 'function)
      (format nil "Return the current buffer of the ESCLADOS~@
                   instance ESCLADOS."))

(defgeneric (setf present-buffer) (new-buffer esclados))

(setf (documentation '(setf present-buffer) 'function)
      (format nil "Replace the current buffer of the ESCLADOS instance~@
                   ESCLADOS with NEW-BUFFER."))

(defun current-buffer ()
  "Return the currently active buffer of the running ESCLADOS.

**没有正在运行的实例时返回 NIL，不报错**：`*ESCLADOS-INSTANCE*` 由命令循环
（top-level.lisp）绑定，而 frame 的布局（GENERATE-PANES / ADOPT-FRAME）跑在那之前，
那时它是 NIL。原来这里直接把它喂给 `PRESENT-BUFFER`，泛函数对 NIL 没有方法，于是
NO-APPLICABLE-METHOD —— 而这条错误出现在布局/重画的调用链上（`NOTE-SHEET-
TRANSFORMATION-CHANGED`、窗格的 DISPLAY-FUNCTION）就会**把整次布局打断**，窗格树
只摆了一半。"
  (and *esclados-instance* (present-buffer *esclados-instance*)))

(defun (setf current-buffer) (new-buffer)
  #.(format nil "Replace the current buffer of the current running~@
                 ESCLADOS instance with NEW-BUFFER.")
  (setf (present-buffer *esclados-instance*) new-buffer))

(defgeneric windows (esclados)
  (:method ((esclados eikonal.clim:application-frame))
    '()))

(setf (documentation 'windows 'function)
      (format nil "Return a list of all the windows of the ESCLADOS."))

(defgeneric present-window (esclados))

(setf (documentation 'present-window 'function)
      (format nil "Return the currently active window of ESCLADOS."))

(defun current-window ()
  (and *esclados-instance* (present-window *esclados-instance*)))

(setf (documentation 'current-window 'function)
      (format nil "Return the currently active window of the~@
                   running ESCLADOS instance, or NIL when there is none~@
                   (see CURRENT-BUFFER for why NIL must not signal)."))

(defgeneric command-table (esclados)
  (:documentation "Return command table of ESCLADOS."))

(defvar *previous-command* nil
  #.(format nil "When a command is being executed, the command~@
                 previously executed by the application."))

