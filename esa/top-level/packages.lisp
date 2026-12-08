(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.clim.esa.top-level 
  (:use #:common-lisp)
  (:local-nicknames (#:utils #:eikonal.clim.esa.utils)
                    (#:cmd #:eikonal.clim.esa.command-processor)
                    (#:mini #:eikonal.clim.esa.minibuffer)
                    (#:frame #:eikonal.esclados.frame)
                    (#:cmp #:eikonal.clim.esa.command-parser))
  (:export
   #:*extended-command-prompt*
   #:frame-standard-output-stream
   #:top-level))
