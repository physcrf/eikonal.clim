(in-package #:eikonal.clim.sdl3.bindings)

(defun get-window-surface (window)
  "Return the window surface. The caller must not free it."
  (check-nullptr (sdl-get-window-surface window)))
