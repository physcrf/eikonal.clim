(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.esclados.keyboard-macros 
  (:use #:common-lisp)
  (:local-nicknames (#:tbl #:eikonal.esclados.command-table-manipulation)
                    (#:cmd #:eikonal.esclados.command-processor)
                    (#:utils #:eikonal.esclados.utils))
  (:export #:keyboard-macro-table
           #:com-start-kbd-macro
           #:com-end-kbd-macro
           #:com-call-last-kbd-macro))
