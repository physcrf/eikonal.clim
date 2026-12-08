(cl:in-package #:common-lisp-user)

(defpackage #:eikonal.esclados.command-parser 
  (:use #:common-lisp)
  (:export
   #:command-parser
   #:partial-command-parser
   #:*extended-command-prompt*))
