;;;; eikonal.clim.esa — ESA 收编伞系统（CG1.7）。
;;;;
;;;; 原 eikonal/esclados/ 的 12 个模块现在都在本仓 esa/ 下，各有独立系统；
;;;; 这个伞系统只是把它们按依赖顺序装进来，方便 eikonal 只依赖一个名字。
(cl:in-package #:asdf-user)

(defsystem "eikonal.clim.esa"
  :version "1.0.0"
  :license "BSD"
  :description "ESA application framework, adopted into eikonal.clim"
  :depends-on ("eikonal.clim.esa.utilities"
               "eikonal.clim.esa.info-pane"
               "eikonal.clim.esa.pane"
               "eikonal.clim.esa.buffer"
               "eikonal.clim.esa.command-table-manipulation"
               "eikonal.clim.esa.minibuffer"
               "eikonal.clim.esa.command-parser"
               "eikonal.clim.esa.command-processing"
               "eikonal.clim.esa.keyboard-macros"
               "eikonal.clim.esa.frame"
               "eikonal.clim.esa.standard-key-bindings"
               "eikonal.clim.esa.top-level"))
