(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.esclados.top-level 
  (:use #:common-lisp)
  (:local-nicknames (#:utils #:eikonal.esclados.utils)
                    (#:cmd #:eikonal.esclados.command-processor)
                    (#:mini #:eikonal.esclados.minibuffer)
                    (#:frame #:eikonal.esclados.frame)
                    (#:cmp #:eikonal.esclados.command-parser))
  (:export
   #:*extended-command-prompt*
   #:frame-standard-output-stream
   #:top-level))
