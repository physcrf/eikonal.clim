(in-package #:asdf-user)

(defsystem "eikonal.mcclim.sdl2"
  :author "Daniel Kochmański"
  :description "SDL2 backend"
  :depends-on ("eikonal.mcclim.sdl2/base"
               "eikonal.mcclim.sdl2/slow"
               "eikonal.mcclim.sdl2/fast"))

(defsystem "eikonal.mcclim.sdl2/base"
  :depends-on ("eikonal.clim.core"
               "eikonal.mcclim.null"
               "eikonal.sdl2"
               "log4cl"
               "lparallel"
               "float-features")
  :serial t
  :components ((:file "packages")
               (:file "utilities")      ; sdl2 glue
               (:file "resources")      ; sdl2 memory
               (:file "port")           ; sdl2 <-> clim
               (:file "pointer")        ; touch, mouse, cursors
               (:file "text-input")     ; keysyms, input methods
               (:file "keyboard")       ; keyboard
               (:file "screen")         ; screen dimensions and root window
               (:file "window")         ; mirrors
               (:file "clipboard")      ; selections backed by the clipboard
               ))

;;; Frame staging shared by the render-based ports.
(defsystem "eikonal.mcclim.sdl2/staging"
  :depends-on ("eikonal.mcclim.sdl2/base" "eikonal.mcclim.render")
  :components ((:file "staging")))

;;; Soft renderer (slow)
(defsystem "eikonal.mcclim.sdl2/slow"
  :depends-on ("eikonal.mcclim.sdl2/staging")
  :components ((:file "medium-sw")))

;;; SDL2 renderer (fast) - uses the SDL2 2D rendering API (SDL_Renderer).
(defsystem "eikonal.mcclim.sdl2/fast"
  :depends-on ("eikonal.mcclim.sdl2/staging")
  :components ((:file "medium-hw")))

(defsystem "eikonal.mcclim.sdl2/full"
  :depends-on ("eikonal.mcclim"
               "eikonal.mcclim.bitmaps"         ; PLAIN-SHEET decodes a PNG at load time
               "eikonal.mcclim.sdl2/base"
               "eikonal.mcclim.sdl2/slow"
               "eikonal.mcclim.sdl2/fast")
  :components ((:file "plain-sheet")))  ; testing

(defsystem "eikonal.mcclim.sdl2/test"
  :depends-on ("eikonal.mcclim.sdl2")
  :components ((:file "sdl2-backend-tests"))
  :perform (test-op (operation component)
             (let ((failures (uiop:symbol-call '#:eikonal.mcclim.sdl2
                                               '#:run-backend-tests)))
               (when (plusp failures)
                 (error "The SDL2 backend test suite failed (~d checks)."
                        failures)))))
