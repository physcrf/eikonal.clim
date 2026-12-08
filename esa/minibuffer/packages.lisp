(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.clim.esa.minibuffer 
  (:use #:common-lisp)
  (:export
   #:minibuffer-pane
   #:*minibuffer*
   #:show-minibuffer-prompt
   #:clear-minibuffer-prompt
   #:clear-transient-message
   #:display-message
   #:*message-sticky*
   #:with-minibuffer-stream))
