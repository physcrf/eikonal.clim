(in-package #:eikonal.clim.sdl3.bindings)

(defun make-rect (x y width height)
  "Allocate and return an SDL_Rect with the given coordinates."
  (c-let ((rect eikonal.clim.sdl3.ffi:sdl-rect))
    (setf (rect :x) x
          (rect :y) y
          (rect :w) width
          (rect :h) height)
    rect))
