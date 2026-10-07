#| dummy system to make Quicklisp happy |#
(defsystem "eikonal.mcclim.layouts")

(defsystem "eikonal.mcclim.layouts/tab"
  :depends-on ("eikonal.clim.core")
  :components ((:file "tab-layout")))
