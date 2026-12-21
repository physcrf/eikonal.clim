# eikonal.clim — CLIM over SDL3

`eikonal.clim` is a trimmed fork of
[McCLIM](https://common-lisp.net/project/mcclim/), renamed and reshaped to the
`eikonal.clim` prefix (Silex systems use `eikonal.silex`). It keeps the CLIM
core, Silex, the ESA application framework, and the SDL3 backend with FFI
bindings. It is not meant to be merged upstream; unused backends, applications
and libraries were dropped to keep the tree small.

SDL3 is the only window backend. The editor is in the sibling checkout
[`../eikonal`](../eikonal) (system `eikonal.editor`).

The SDL3 bindings are vendored in [`sdl3/`](sdl3) as
`eikonal.clim.sdl3.ffi`, with the backend in
[`backends/sdl3/`](backends/sdl3) as `eikonal.clim.sdl3`.

SDL3 renders high-DPI frames natively: with `EIKONAL_HIDPI=1`, image, glyph
and vector drawing use the window's pixel density while sheet and input
coordinates stay logical (`EIKONAL_HIDPI_SCALE=<n>` overrides for tests).

The input editor (Edward, system `eikonal.clim.core/frames`) uses the in-tree
`eikonal.clim.line-buffer`.

## Documentation

| Document | What it is |
| --- | --- |
| [`documentation/clim-capabilities.md`](documentation/clim-capabilities.md) | Current device/renderer capability matrix; the only current status page |
| [`extensions/fonts/README.md`](extensions/fonts/README.md) | TrueType/CFF font backend notes |
| [`sdl3/README.md`](sdl3/README.md) · [`backends/sdl3/README.org`](backends/sdl3/README.org) | SDL3 bindings, backend notes and differences |

Upstream reference material remains under `documentation/` (`notes/`, `manual/`,
`specification/`, `drei/`, `esa/`, `guided-tour/`); `documentation/historical-documents.tar.gz`
keeps NEWS/release history. Root `NEWS` and `TODO` are inherited upstream
records kept as history only.

## Systems

- `eikonal.clim` — CLIM core plus the SDL3 port and renderer (main entry point)
- `eikonal.clim.core` — CLIM toolkit core (also `/frames`, `/streams`)
- `eikonal.clim.esa` — ESA application framework (also `/tests`)
- `eikonal.clim.sdl3` — SDL3 port and `:sdl3-soft`/`:sdl3-hw` media (also `/full`, `/fast`, `/slow`, `/staging`, `/base`, `/test`); `eikonal.clim.sdl3.ffi` — SDL3 FFI bindings (also `/test`)
- `eikonal.clim/extensions`, `eikonal.clim.render`, `eikonal.clim.fonts/truetype` — extensions, raster and font support
- `eikonal.clim.raster-image`, `eikonal.clim.bitmaps` — output-to-image backend and image loading, used by `eikonal.export`
- `eikonal.clim.null`, `eikonal.clim.layouts/tab` — null backend and tab layout extension
- Test suites: `eikonal.clim/test`, `eikonal.clim.raster-image/test`, `eikonal.clim.sdl3/test`, `eikonal.clim.sdl3.ffi/test`

## Getting started

```lisp
(ql:quickload "eikonal.clim")
(eikonal.clim:find-port :server-path '(:sdl3-soft))
```

`(:sdl3-soft)` uses the software renderer, `(:sdl3-hw)` the SDL3 2D rendering
API; without an explicit `:server-path`, `find-port` prefers `:sdl3-hw` and
falls back to `:sdl3-soft` when the renderer cannot be created. Without
`DISPLAY`/`WAYLAND_DISPLAY` the offscreen driver is used. Pass the port to
`make-application-frame` when creating a frame; see
[`sdl3/README.md`](sdl3/README.md) for binding details.

## Tests

Run `sbcl --non-interactive --eval '(asdf:test-system "<system>")'` for
`eikonal.clim/test` and `eikonal.clim.raster-image/test`; prefix
`SDL_VIDEODRIVER=offscreen` for `eikonal.clim.sdl3.ffi/test` and
`eikonal.clim.sdl3/test`. The default, raster-image and SDL3 suites pass;
window suites run offscreen, and SDL3 is also exercised on X11 and Wayland.

The CD1 device capability audit lives in
[`../eikonal/dev/probes/check-clim-capabilities.lisp`](../eikonal/dev/probes/check-clim-capabilities.lisp);
run it from `../eikonal` as `SDL_VIDEODRIVER=offscreen sbcl --non-interactive --load dev/probes/check-clim-capabilities.lisp`.

## What was removed

The SDL2 backend and vendored SDL2 bindings (`eikonal.clim.sdl2`,
`eikonal.sdl2`, `backends/sdl2/`, `sdl2/`) were removed after SDL3 became the
only backend; they are recoverable from git history. The CLX, CLX-fb, PDF,
PostScript, SVG and OpenGL-SDL2 backends, Drei, Slim, the applications built on
them, deprecated/auxiliary tools, unused extensions, and the demos (`examples/`,
recoverable from the `7ee8af1` snapshot). Silex is kept because the toolkit
uses its portability layer at load time.
