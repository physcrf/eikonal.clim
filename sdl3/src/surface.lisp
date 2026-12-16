(in-package #:eikonal.clim.sdl3.bindings)

(declaim (inline surface-width surface-height surface-pixels surface-format surface-pitch))

(defun surface-width (surface)
  (c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :w))

(defun surface-height (surface)
  (c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :h))

(defun surface-pixels (surface)
  (c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :pixels))

(defun surface-format (surface)
  (c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :format))

(defun surface-pitch (surface)
  (c-ref surface eikonal.clim.sdl3.ffi:sdl-surface :pitch))
