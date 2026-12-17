# SDL3 bindings

`eikonal.clim.sdl3.ffi` contains SDL3 FFI bindings generated with `cl-autowrap`
and `c2ffi`. The CLIM backend is in
[`../backends/sdl3`](../backends/sdl3/README.org) as `eikonal.clim.sdl3`
(`:sdl3-soft` and `:sdl3-hw`).

## Version and toolchain

- Target SDL **3.4.2**; only `x86_64-pc-linux-gnu` is generated and committed.
- Generation uses `c2ffi` branch `llvm-21.1.0` (commit `f52a6c9`).
- Loading needs neither `c2ffi` nor Clang (the spec is committed under
  [`src/spec`](src/spec)); it checks `SDL_GetVersion` and rejects a linked
  libSDL3 older than 3.4.2.

## Regenerating

Run [`src/spec/generate-spec.sh`](src/spec/generate-spec.sh) with `c2ffi` in
`PATH` (or set `C2FFI=...`); it keeps the used `SDL_`/`SDLK_` families and emits
`src/spec/SDL3.x86_64-pc-linux-gnu.spec`. `src/autowrap.lisp` filters system
headers at load time.

Generated packages are `eikonal.clim.sdl3.ffi` (types/constants),
`eikonal.clim.sdl3.ffi.functions` and `eikonal.clim.sdl3.ffi.accessors`;
`eikonal.clim.sdl3.bindings` holds hand-written helpers (events, rects,
surfaces, keyboard, text input).

## Loading

`(ql:quickload "eikonal.clim.sdl3")` loads neither `eikonal.sdl2` nor `libSDL2`.
`eikonal.clim` defaults to SDL3; select explicitly with
`(eikonal.clim:find-port :server-path '(:sdl3-soft))` or `'(:sdl3-hw)`.

## High-DPI

`EIKONAL_HIDPI=1` enables native high-DPI frames: the mirror image, drawing and
glyph rasterization use physical pixels while sheet/input coordinates stay
logical. `EIKONAL_HIDPI_SCALE=<n>` forces a test scale; display-scale and
pixel-size events reallocate and repaint. The affine transformed-glyph path
still uses logical 1x masks scaled by its matrix; see
[`hidpi.md`](../../eikonal/documentation/hidpi.md).

## Tests

With `SDL_VIDEODRIVER=offscreen`, run
`sbcl --non-interactive --eval '(asdf:test-system "eikonal.clim.sdl3.ffi/test")'`
and the same for `eikonal.clim.sdl3/test`. Both suites pass offscreen (including
forced 2x HiDPI and scale/pixel-size events); the backend suite also passes on
X11 and Wayland.

## SDL3-specific notes

- C `bool` replaces `SDL_bool`; success checks use true/false.
- `SDL_Keymod` is a `Uint16` with `SDL_KMOD_*`; `SDL_Keysym` no longer exists.
  Keyboard events carry `scancode`, `key`, `mod`, `down` and `repeat`.
- Window events are top-level (`SDL_EVENT_WINDOW_RESIZED`, …);
  `SDL_EVENT_WINDOW_RESIZED` reports window coordinates and is used for sheet
  geometry, while `SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED` is the drawable size.
- `SDL_PixelFormat` is an enum; surfaces take a pixel format and details come
  from `SDL_GetPixelFormatDetails`. `SDL_RendererInfo` and query-by-index helpers
  are gone; renderers are created by name and identified with
  `SDL_GetRendererName`. `SDL_RenderReadPixels` returns a new surface.
- `SDL_RegisterEvents` returns 0 on failure (not `#xFFFFFFFF`); `SDL_PushEvent`
  and most video/render functions return bool.
- Text input is per-window (`SDL_StartTextInput(window)`,
  `SDL_SetTextInputArea(window, rect, cursor)`).
- The X11 error-handler patch from the SDL2 backend is retained and still needs
  validation against newer SDL3 video drivers.
- The event loop runs on a dedicated Lisp thread: this works on Linux, but
  Apple platforms require the process main thread.
