(asdf:defsystem #:eikonal.clim.sdl3.ffi
  :description "Bindings for SDL3 using c2ffi."
  :license "MIT"
  :in-order-to ((asdf:test-op (asdf:test-op #:eikonal.clim.sdl3.ffi/test)))
  :pathname "src"
  :serial t
  :depends-on (#:alexandria
               #:cl-autowrap
               #:cl-plus-c
               #:cl-ppcre
               #:trivial-channels
               #:trivial-features
               #:bordeaux-threads)
  :components
  ((:module autowrap-spec
    :pathname "spec"
    :components
    ((:static-file "SDL3.h")
     (:static-file "SDL3.x86_64-pc-linux-gnu.spec")))
   (:file "package")
   (:file "library")
   (:file "autowrap")
   (:file "sdl3")
   (:file "rect")
   (:file "surface")
   (:file "video")
   (:file "events")
   (:file "keyboard")))

(asdf:defsystem #:eikonal.clim.sdl3.ffi/test
  :description "Headless self-check for the eikonal.clim.sdl3.ffi bindings."
  :license "MIT"
  :depends-on (#:eikonal.clim.sdl3.ffi)
  :pathname "test"
  :serial t
  :components ((:file "test-eikonal-sdl3-ffi"))
  :perform (asdf:test-op (op component)
             (declare (ignore op component))
             (uiop:symbol-call :eikonal.clim.sdl3.ffi.test :run-tests)))
