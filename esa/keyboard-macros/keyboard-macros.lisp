(cl:in-package #:eikonal.clim.esa.keyboard-macros)

(eikonal.clim:define-command-table keyboard-macro-table)

(eikonal.clim:define-command
    (com-start-kbd-macro
     :name t
     :command-table keyboard-macro-table)
    ()
  (setf (cmd:recordingp cmd:*command-processor*) t)
  (setf (cmd:recorded-keys cmd:*command-processor*) '()))

(tbl:set-key 'com-start-kbd-macro 'keyboard-macro-table
             '((#\x :control) #\())

(eikonal.clim:define-command
    (com-end-kbd-macro
     :name t
     :command-table keyboard-macro-table)
    ()
  (setf (cmd:recordingp cmd:*command-processor*) nil)
  (setf (cmd:recorded-keys cmd:*command-processor*)
        ;; this won't work if the command was invoked in any old way
        (reverse (cddr (cmd:recorded-keys cmd:*command-processor*)))))

(tbl:set-key 'com-end-kbd-macro 'keyboard-macro-table '((#\x :control) #\)))

(eikonal.clim:define-command
    (com-call-last-kbd-macro
     :name t
     :command-table keyboard-macro-table)
    ((count 'integer :prompt "How many times?" :default 1))
  (setf (cmd:remaining-keys cmd:*command-processor*)
        (loop repeat count
              append (cmd:recorded-keys cmd:*command-processor*)))
  (setf (cmd:executingp cmd:*command-processor*) t))

(tbl:set-key `(com-call-last-kbd-macro ,eikonal.clim:*numeric-argument-marker*)
             'keyboard-macro-table '((#\x :control) #\e))

(utils:define-menu-table keyboard-macro-menu-table (keyboard-macro-table)
  'com-start-kbd-macro
  'com-end-kbd-macro
  `(com-call-last-kbd-macro ,eikonal.clim:*unsupplied-argument-marker*))

(setf (documentation 'com-start-kbd-macro 'function)
      (format nil "Start recording keys to define a keyboard macro.~@
                   ~@
                   Use C-x ) to finish recording the macro,~@
                   and C-x e to run it."  ))

(setf (documentation 'com-end-kbd-macro 'function)
      (format nil "Finish recording keys that define a keyboard macro.~@
                   ~@
                   Use C-x ( to start recording a macro,~@
                   and C-x e to run it."))

(setf (documentation 'com-call-last-kbd-macro 'function)
      (format nil "Run the last keyboard macro that was defined.~@
                   ~@
                   Use C-x ( to start and C-x ) to finish recording~@
                   a keyboard macro."))
