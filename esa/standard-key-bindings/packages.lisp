(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.clim.esa.standard-key-bindings 
  (:use #:common-lisp)
  (:local-nicknames (#:tbl #:eikonal.clim.esa.command-table-manipulation)
                    (#:frame #:eikonal.clim.esa.frame)
                    (#:mini #:eikonal.clim.esa.minibuffer))
  (:export
   #:global-table
   #:com-quit
   #:com-extended-command))
