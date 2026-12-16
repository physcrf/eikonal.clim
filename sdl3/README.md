# SDL3 bindings

This directory contains `eikonal.clim.sdl3.ffi`, the SDL3 FFI binding system
generated with `cl-autowrap` and `c2ffi`. The CLIM backend lives in
[`../backends/sdl3`](../backends/sdl3/README.org) as
`eikonal.clim.sdl3` (`:sdl3-soft` and `:sdl3-hw`).

## Version and toolchain

- Target: SDL **3.4.2** (`libsdl3-dev`, `pkg-config --modversion sdl3` = 3.4.2).
- Spec: only `x86_64-pc-linux-gnu` is generated and committed. Other
  architectures are later work.
- Generation tools used: `c2ffi` branch `llvm-21.1.0` (commit `f52a6c9`),
  Clang 21.1.8, CMake 4.2.3.
- Loading the system needs neither `c2ffi` nor Clang: the generated spec is
  committed under [`src/spec`](src/spec).
- Loading checks `SDL_GetVersion` and rejects a linked libSDL3 older than
  3.4.2 (the version the spec was generated from).

## Regenerating the spec

Run [`src/spec/generate-spec.sh`](src/spec/generate-spec.sh) with `c2ffi` in
`PATH` (or set `C2FFI=/path/to/c2ffi`). It:

1. runs `c2ffi` on [`src/spec/SDL3.h`](src/spec/SDL3.h) to collect macros;
2. keeps only the `SDL_`/`SDLK_` constant families used by the backend and
   bindings (`BUTTON`, `KMOD`, `WINDOW`, `INIT`, `BLENDMODE`, `TOUCH`,
   `MOUSEWHEEL` and the version numbers);
3. runs a second `c2ffi` pass that emits
   `src/spec/SDL3.x86_64-pc-linux-gnu.spec`.

`SDL3.h` defines `SDL_oldnames_h_` before including `<SDL3/SDL.h>` so that
SDL's legacy alias header is not parsed; the bindings use the SDL3 names
directly. The spec still contains the declarations from all headers included
by `SDL3.h`; `src/autowrap.lisp` filters system headers at load time.

## Packages

| Package | Contents |
| --- | --- |
| `eikonal.clim.sdl3.ffi` | Generated types and constants |
| `eikonal.clim.sdl3.ffi.functions` | Generated functions |
| `eikonal.clim.sdl3.ffi.accessors` | Generated accessors |
| `eikonal.clim.sdl3.bindings` | Hand-written convenience helpers (events, rects, surfaces, keyboard, text input) |

## Loading

```lisp
(ql:quickload "eikonal.clim.sdl3")
```

Loading `eikonal.clim.sdl3` does not load `eikonal.sdl2` or `libSDL2`. Since
2026-12-16 `eikonal.clim` defaults to SDL3; select it explicitly with:

```lisp
(eikonal.clim:find-port :server-path '(:sdl3-soft))
(eikonal.clim:find-port :server-path '(:sdl3-hw))
```

## High-DPI

`EIKONAL_HIDPI=1` enables native high-DPI frames: the mirror image is allocated
at the window's pixel density, drawing transforms and glyph rasterization use
the physical pixel grid, and sheet/input coordinates remain logical.
`EIKONAL_HIDPI_SCALE=<n>` forces a pixel scale for tests on 1x displays;
window display-scale and pixel-size events reallocate and repaint the frame.
The transformed-glyph (affine) text path still uses the logical 1x masks scaled
by its matrix; see [`hidpi.md`](../../eikonal/documentation/hidpi.md).

## Tests

```sh
SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --eval '(asdf:test-system "eikonal.clim.sdl3.ffi/test")'

SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --eval '(asdf:test-system "eikonal.clim.sdl3/test")'
```

The binding suite passes 44/44 checks and the backend suite passes 179/179
checks offscreen (including forced 2x HiDPI and scale/pixel-size event tests);
the backend suite also passes 179/179 on X11 and Wayland.

## SDL3-specific notes

- C `bool` replaces `SDL_bool`; all success checks use true/false.
- `SDL_Keymod` is a `Uint16` with `SDL_KMOD_*` constants; `SDL_Keysym` no
  longer exists. Keyboard events carry `scancode`, `key`, `mod`, `down` and
  `repeat`.
- Window events are top-level (`SDL_EVENT_WINDOW_RESIZED`, …);
  `SDL_EVENT_WINDOW_RESIZED` reports window coordinates and is used for sheet
  geometry, while `SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED` is the drawable size.
- `SDL_PixelFormat` is an enum; `SDL_CreateSurface`/`SDL_CreateSurfaceFrom`
  take a pixel format, and format details come from
  `SDL_GetPixelFormatDetails`.
- `SDL_RendererInfo` and the renderer query-by-index helpers are gone;
  renderers are created by name and identified with `SDL_GetRendererName`.
  `SDL_RenderReadPixels` returns a new surface (its pixel format is
  backend-dependent; the tests convert readbacks to ARGB8888).
- `SDL_RegisterEvents` returns 0 on failure (not `#xFFFFFFFF`);
  `SDL_PushEvent` and most video/render functions return bool.
- Text input is per-window (`SDL_StartTextInput(window)`,
  `SDL_SetTextInputArea(window, rect, cursor)`).
- The X11 error-handler patch from the SDL2 backend is retained; it still
  needs validation against newer SDL3 video drivers.
- The SDL event loop still runs on a dedicated Lisp thread. This works on
  Linux (`SDL_Init` defines the main thread there), but Apple platforms
  require the process main thread; that constraint must be handled before
  claiming support for those platforms.
