(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.clim.esa.keyboard-macros 
  (:use #:common-lisp)
  (:local-nicknames (#:tbl #:eikonal.clim.esa.command-table-manipulation)
                    (#:cmd #:eikonal.clim.esa.command-processor)
                    (#:utils #:eikonal.clim.esa.utils))
  (:export #:keyboard-macro-table
           #:com-start-kbd-macro
           #:com-end-kbd-macro
           #:com-call-last-kbd-macro))
