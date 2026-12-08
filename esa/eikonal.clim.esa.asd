;;;; eikonal.clim.esa — the adopted ESA application framework (CG1.7).
;;;;
;;;; One system for the 12 modules that used to live in eikonal/esclados/.
;;;; The files stay in their directories; the system is serial so the package
;;;; definitions load in the same order the module systems used to.
(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa"
  :version "1.0.0"
  :license "BSD"
  :description "ESA application framework, adopted into eikonal.clim"
  :depends-on ("eikonal.clim")
  :serial t
  :components
  ((:file "utilities/packages")
   (:file "utilities/utils")
   (:file "utilities/build-menu")
   (:file "utilities/define-menu-table")
   (:file "utilities/name-mixin")
   (:file "utilities/gesture-name")
   (:file "info-pane/packages")
   (:file "info-pane/info-pane")
   (:file "pane/packages")
   (:file "pane/pane-mixin")
   (:file "buffer/packages")
   (:file "buffer/buffer")
   (:file "command-table-manipulation/packages")
   (:file "command-table-manipulation/command-table-manipulation")
   (:file "minibuffer/packages")
   (:file "minibuffer/minibuffer-pane")
   (:file "command-parser/packages")
   (:file "command-parser/command-parser")
   (:file "command-processing/packages")
   (:file "command-processing/command-processing")
   (:file "keyboard-macros/packages")
   (:file "keyboard-macros/keyboard-macros")
   (:file "frame/packages")
   (:file "frame/query")
   (:file "frame/frame-mixin")
   (:file "standard-key-bindings/packages")
   (:file "standard-key-bindings/standard-key-bindings")
   (:file "top-level/packages")
   (:file "top-level/top-level"))
  :in-order-to ((test-op (test-op "eikonal.clim.esa/tests"))))

(defsystem "eikonal.clim.esa/tests"
  :version "1.0.0"
  :license "BSD"
  :description "Standalone load test for eikonal.clim.esa"
  :depends-on ("eikonal.clim.esa")
  :components ((:file "tests/tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "EIKONAL.CLIM.ESA.TESTS" "RUN-TESTS")))
