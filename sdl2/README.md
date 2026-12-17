# cl-sdl2

> Inherited upstream cl-sdl2 binding notes for the vendored fork. The system is
> `eikonal.sdl2`, used by the explicit SDL2 fallback `eikonal.clim.sdl2`; see
> [`../backends/sdl2/README.org`](../backends/sdl2/README.org) for backend notes
> and [`../sdl3/README.md`](../sdl3/README.md) for the default SDL3 backend.

`cl-sdl2` is a Common Lisp wrapper for SDL 2.0, MIT-licensed and maintained
upstream by Michael Fiano. The SDL 2.0 C library must be installed; on Linux it
is usually the distribution package `libsdl2-2.0` (Debian/Ubuntu) or `sdl2`
(Arch).

Load the bindings with `(ql:quickload "eikonal.sdl2")`. The test and example
systems are `eikonal.sdl2/test` and `eikonal.sdl2/examples`; CLIM backend tests
run offscreen with `SDL_VIDEODRIVER=offscreen`.

## Platform notes

- On newer macOS versions, calls that require `nextEventMatchingMask` must run
  on the main thread. For SBCL, initialize through
  `eikonal.sdl2:make-this-thread-main`, e.g.
  `#+sbcl (eikonal.sdl2:make-this-thread-main #'eikonal.sdl2.examples:basic-test)`.
- Upstream Swank/Slynk restart integration is present; it activates when ASDF
  can find `swank.asd` or `slynk.asd`.
