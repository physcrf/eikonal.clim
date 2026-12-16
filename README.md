# eikonal.clim — CLIM over SDL2 and SDL3

`eikonal.clim` is a trimmed fork of
[McCLIM](https://common-lisp.net/project/mcclim/), the free implementation of
the CLIM II specification. The tree has been renamed and reshaped: every system
and package carries the `eikonal.clim` prefix, and only the CLIM core, Silex,
the SDL3 backend and FFI bindings (default), and the SDL2 backend and its FFI
bindings (fallback) are kept. It is not meant to be merged back upstream, so the
backends, applications and libraries which are not used by eikonal have been
dropped to keep the tree small and the dependency set short. SDL3 is the
default backend as of 2026-12-16; SDL2 remains available explicitly through
`eikonal.clim.sdl2` and `:sdl2-soft`/`:sdl2-hw` as a fallback.

The editor built on this toolkit lives in the sibling checkout
[`../eikonal`](../eikonal) (system `eikonal.editor`). The SDL2 bindings are no
longer a separate checkout: they are vendored in [`sdl2/`](sdl2) as the
`eikonal.sdl2` system, so `eikonal.clim.sdl2` finds them in this tree.
The SDL3 bindings are vendored in [`sdl3/`](sdl3) as the
`eikonal.clim.sdl3.ffi` system; the backend lives in
[`backends/sdl3/`](backends/sdl3) as `eikonal.clim.sdl3`.

SDL3 also renders high-DPI frames natively. With `EIKONAL_HIDPI=1` the image,
glyph rasterization and vector drawing use the window's pixel density while
sheet and input coordinates stay logical. `EIKONAL_HIDPI_SCALE=<n>` is a
test/debug override for 1x displays. The SDL2 backend keeps the older
logical-frame scaled-presentation path.

The input editor (Edward, system `eikonal.clim.core/streams`) is built on
`eikonal.clim.line-buffer`, a small in-tree line buffer
(`toolkits/clim/system/line-buffer.lisp`). It no longer needs the sibling checkout that used to provide it.

## Documentation

| Document | What it is |
| --- | --- |
| [`documentation/clim-capabilities.md`](documentation/clim-capabilities.md) | Current device/renderer capability matrix; the only current status page for this checkout |
| [`documentation/notes/`](documentation/notes/) | Upstream McCLIM/CLIM design notes kept for reference |
| [`documentation/manual/`](documentation/manual/) · [`documentation/specification/`](documentation/specification/) | Upstream McCLIM manual and CLIM II specification sources, kept for reference |
| [`documentation/drei/`](documentation/drei/) · [`documentation/esa/`](documentation/esa/) · [`documentation/guided-tour/`](documentation/guided-tour/) | Upstream Drei, ESA, and guided-tour documentation, kept for reference |
| [`documentation/historical-documents.tar.gz`](documentation/historical-documents.tar.gz) | Upstream NEWS/release history, kept as history (packed 2026-12; extract to read) |
| [`extensions/fonts/README.md`](extensions/fonts/README.md) | TrueType/CFF font backend notes |
| [`sdl2/README.md`](sdl2/README.md) · [`backends/sdl2/README.org`](backends/sdl2/README.org) | SDL2 bindings and backend notes |
| [`sdl3/README.md`](sdl3/README.md) · [`backends/sdl3/README.org`](backends/sdl3/README.org) | SDL3 bindings, backend notes and known differences |

Root `NEWS` and `TODO` are inherited upstream McCLIM records, not eikonal status;
the current state of this checkout is [`documentation/clim-capabilities.md`](documentation/clim-capabilities.md).

## Systems

| System | Contents |
| --- | --- |
| `eikonal.clim` | CLIM core plus the default SDL3 port and renderer, the usual entry point |
| `eikonal.clim/extensions` | Alias of the extensions which are still present |
| `eikonal.clim.core` | The CLIM toolkit core (also `/frames` and `/streams`) |
| `eikonal.clim.sdl2` | Base port and the software (`:sdl2-soft`) and renderer (`:sdl2-hw`) media (also `/full`, `/fast`, `/slow`, `/staging`, `/base`) |
| `eikonal.sdl2` | Vendored cl-sdl2 fork: the SDL2 FFI bindings used by the backend (also `/test`, `/examples`) |
| `eikonal.clim.sdl3` | Default SDL3 backend: base port and `:sdl3-soft`/`:sdl3-hw` media (also `/full`, `/fast`, `/slow`, `/staging`, `/base`, `/test`) |
| `eikonal.clim.sdl3.ffi` | SDL3 FFI bindings generated with autowrap + c2ffi (also `/test`) |
| `eikonal.clim.render`, `eikonal.clim.fonts/truetype` | Raster and font support used by the backends |
| `eikonal.clim.raster-image` | Output-to-image backend, used by `eikonal.export` |
| `eikonal.clim.bitmaps` | PNG/JPEG/XPM image loading, used by `eikonal.export` |
| `eikonal.clim.null`, `eikonal.clim.layouts/tab` | Null backend and the tab layout extension |
| `eikonal.clim/test`, `eikonal.clim.sdl2/test`, `eikonal.clim.sdl3/test`, `eikonal.clim.sdl3.ffi/test`, `eikonal.clim.raster-image/test` | Test suites |

## Getting started

Load the toolkit:

```lisp
(ql:quickload "eikonal.clim")
```

The SDL3 port is selected when a frame is created:

```lisp
(eikonal.clim:run-frame-top-level
 (eikonal.clim:make-application-frame 'my-app
                                      :port (eikonal.clim:find-port
                                             :server-path '(:sdl3-soft))))
```

`(:sdl3-soft)` uses the software renderer, `(:sdl3-hw)` uses the SDL3 2D
rendering API. When neither `DISPLAY` nor `WAYLAND_DISPLAY` is set, the
offscreen SDL3 driver is used.

To use the SDL2 fallback explicitly:

```lisp
(ql:quickload "eikonal.clim.sdl2")
(eikonal.clim:find-port :server-path '(:sdl2-soft))
```

`:sdl2-soft` uses the software renderer and `:sdl2-hw` the SDL2 2D rendering
API. See [`sdl3/README.md`](sdl3/README.md) for the binding generation notes
and SDL3-specific differences.

## Tests

```sh
sbcl --non-interactive --eval '(asdf:test-system "eikonal.clim/test")'
sbcl --non-interactive --eval '(asdf:test-system "eikonal.clim.raster-image/test")'

SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --eval '(asdf:test-system "eikonal.clim.sdl3.ffi/test")'
SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --eval '(asdf:test-system "eikonal.clim.sdl3/test")'

SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --eval '(asdf:test-system "eikonal.clim.sdl2/test")'
```

The default suites pass: `eikonal.clim/test` 2236/2236,
`eikonal.clim.raster-image/test` 81/81, and the SDL2 fallback
`eikonal.clim.sdl2/test` 139/139 (offscreen). The two former known failures (`TEXT-SELECTION.SMOKE`,
`OUTPUT-DESTINATION.SMOKE`) were fixed in WP8 of CD1. The 2236 count is the
2026-12-15 run after CM4.4 repeat coalescing and CL2.4 copy-image tests; it
grew from 2193 (2026-12-10 CG4.0 re-run).
The SDL3 suites added on 2026-12-16 pass: `eikonal.clim.sdl3.ffi/test`
44/44 and `eikonal.clim.sdl3/test` 179/179 offscreen (including forced 2x
HiDPI and scale/pixel-size event checks); the SDL3 backend suite also passes
179/179 on X11 and Wayland. SDL3 is now the default backend; the
SDL2 suites still pass as the explicit fallback.

The CD1 device capability audit lives in the sibling `eikonal` checkout; run it
manually before changing the device or drawing layer:

```sh
cd ../eikonal && SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --load dev/audits/check-clim-capabilities.lisp
```

## What was removed

The CLX, CLX-fb, PDF, PostScript, SVG and OpenGL-SDL2 backends, the Drei, ESA
and Slim libraries, the applications built on them, the deprecated
experimental/auxiliary tools, the extensions which were only used by them, and
the demo applications (`examples/`). The demo sources are recoverable from the
`7ee8af1` snapshot commit:

```sh
git checkout 7ee8af1 -- examples            # restore the demo tree
git show 7ee8af1:examples/address-book.lisp # inspect a single file
```

Silex is kept: the toolkit uses its portability layer (packages, `clim-sys`
locks and processes, geometry and transformation macros) at load time.

## Links

- [Upstream McCLIM](https://common-lisp.net/project/mcclim/)
- [CLIM II specification](http://bauhh.dyndns.org:8000/clim-spec/index.html)
- [#clim @ irc.libera.chat](https://libera.chat)
