(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.esclados.command-processor 
  (:use #:common-lisp)
  (:local-nicknames (#:mini #:eikonal.esclados.minibuffer)
                    (#:clime #:eikonal.clim.extensions))
  (:export
   #:command-processor
   #:command-loop-command-processor
   #:overriding-handler
   #:recordingp
   #:executingp
   #:recorded-keys
   #:remaining-keys
   #:command-table
   #:gestures
   #:*current-gesture*
   #:*current-numeric-argument*
   #:*command-processor*
   #:*abort-gestures*
   #:*abort-hooks*
   #:run-abort-hooks
   #:read-gesture
   #:process-gestures-or-command
   #:process-gesture
   #:find-gestures
   #:find-gestures-with-inheritance
   ;; 没绑定任何命令的按键交给谁处理：本树新增的导出（见 local-progress §3.3）。
   ;; 它的文档字符串早就写着「子类该实现它」，只是上游忘了导出。
   #:command-for-unbound-gestures
   #:unbound-gesture-sequence))

