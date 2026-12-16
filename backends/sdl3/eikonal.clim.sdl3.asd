(in-package #:asdf-user)

(defsystem "eikonal.clim.sdl3"
  :author "Daniel Kochmański"
  :description "SDL3 backend"
  :depends-on ("eikonal.clim.sdl3/base"
               "eikonal.clim.sdl3/slow"
               "eikonal.clim.sdl3/fast"))

(defsystem "eikonal.clim.sdl3/base"
  :depends-on ("eikonal.clim.core"
               "eikonal.clim.render"
               "eikonal.clim.null"
               "eikonal.clim.sdl3.ffi"
               "log4cl"
               "lparallel"
               "float-features")
  :serial t
  :components ((:file "packages")
               (:file "utilities")      ; sdl3 glue
               (:file "resources")      ; sdl3 memory
               (:file "port")           ; sdl3 <-> clim
               (:file "pointer")        ; touch, mouse, cursors
               (:file "text-input")     ; keysyms, input methods
               (:file "keyboard")       ; keyboard
               (:file "input-events")   ; synthetic SDL input (agent probes/tests)
               (:file "screen")         ; screen dimensions and root window
               (:file "window")         ; mirrors
               (:file "clipboard")      ; selections backed by the clipboard
               ))

;;; Frame staging shared by the render-based ports.
(defsystem "eikonal.clim.sdl3/staging"
  :depends-on ("eikonal.clim.sdl3/base" "eikonal.clim.render")
  :components ((:file "staging")))

;;; Soft renderer (slow)
(defsystem "eikonal.clim.sdl3/slow"
  :depends-on ("eikonal.clim.sdl3/staging")
  :components ((:file "medium-sw")))

;;; SDL3 renderer (fast) - uses the SDL3 2D rendering API (SDL_Renderer).
(defsystem "eikonal.clim.sdl3/fast"
  :depends-on ("eikonal.clim.sdl3/staging")
  :components ((:file "medium-hw")))

(defsystem "eikonal.clim.sdl3/full"
  :depends-on ("eikonal.clim.core"
               "eikonal.clim.bitmaps"         ; PLAIN-SHEET decodes a PNG at load time
               "eikonal.clim.sdl3/base"
               "eikonal.clim.sdl3/slow"
               "eikonal.clim.sdl3/fast")
  :components ((:file "plain-sheet")))  ; testing

(defsystem "eikonal.clim.sdl3/test"
  :depends-on ("eikonal.clim.sdl3"
               ;; WP4: the window frame is compared against the offscreen device.
               "eikonal.clim.raster-image")
  :components ((:file "sdl3-backend-tests"))
  :perform (test-op (operation component)
             (let ((failures (uiop:symbol-call '#:eikonal.clim.sdl3
                                               '#:run-backend-tests)))
               (when (plusp failures)
                 (error "The SDL3 backend test suite failed (~d checks)."
                        failures)))))
