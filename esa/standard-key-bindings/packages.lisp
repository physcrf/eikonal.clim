(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.esclados.standard-key-bindings 
  (:use #:common-lisp)
  (:local-nicknames (#:tbl #:eikonal.esclados.command-table-manipulation)
                    (#:frame #:eikonal.esclados.frame)
                    (#:mini #:eikonal.esclados.minibuffer))
  (:export
   #:global-table
   #:com-quit
   #:com-extended-command))
