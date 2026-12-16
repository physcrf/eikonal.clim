;;;; Package definitions for the SDL3 FFI bindings.

(pushnew :sdl3 *features*)

(uiop:define-package #:eikonal.clim.sdl3.ffi
  (:use))

(uiop:define-package #:eikonal.clim.sdl3.ffi.accessors
  (:use))

(uiop:define-package #:eikonal.clim.sdl3.ffi.functions
  (:use)
  (:export #:sdl-quit))

(defpackage #:eikonal.clim.sdl3.bindings
  (:use #:cl
        #:alexandria
        #:autowrap.minimal
        #:plus-c
        #:eikonal.clim.sdl3.ffi.accessors
        #:eikonal.clim.sdl3.ffi.functions)
  (:import-from
   #:cffi
   #:mem-ref
   #:with-foreign-objects
   #:with-foreign-object
   #:foreign-alloc
   #:foreign-free
   #:null-pointer-p)
  (:shadow #:sdl-error)
  (:export
   #:sdl-error
   #:sdl-rc-error
   #:sdl-error-string
   #:sdl-error-code
   #:sdl-true-p
   #:check-true
   #:check-nonzero
   #:check-nullptr
   #:check-nil
   #:make-rect
   #:surface-width
   #:surface-height
   #:surface-pixels
   #:surface-format
   #:surface-pitch
   #:get-window-surface
   #:get-event-type
   #:register-user-event-type
   #:push-user-event
   #:push-event
   #:next-event
   #:with-sdl-event
   #:scancode-key-to-value
   #:scancode-symbol
   #:scancode
   #:scancode=
   #:get-key-from-scancode
   #:get-key-name
   #:set-text-input-rect))
