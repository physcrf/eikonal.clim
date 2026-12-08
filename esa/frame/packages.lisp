(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.esclados.frame 
  (:use #:common-lisp)
  (:local-nicknames (#:cmd #:eikonal.esclados.command-processor)
                    (#:pane #:eikonal.clim.esa.pane))
  (:export
   #:*esclados-instance*
   #:buffers
   #:present-buffer
   #:current-buffer
   #:windows
   #:present-window
   #:current-window
   #:*previous-command*
   #:frame-mixin
   #:minibuffer
   #:find-applicable-command-table
   #:applicable-command-table
   #:command-inhibits-frame-redisplay-p))
