# eikonal.clim — CLIM over SDL2

`eikonal.clim` is a trimmed, single-backend fork of
[McCLIM](https://common-lisp.net/project/mcclim/), the free implementation of
the CLIM II specification. The tree has been renamed and reshaped: every system
and package carries the `eikonal.clim` prefix, and only the CLIM core, Silex,
the SDL2 backend and its FFI bindings are kept. It is not meant to be merged
back upstream, so the backends, applications and libraries which are not used
by eikonal have been dropped to keep the tree small and the dependency set
short.

The editor built on this toolkit lives in the sibling checkout
[`../eikonal`](../eikonal) (system `eikonal.editor`). The SDL2 bindings are no
longer a separate checkout: they are vendored in [`sdl2/`](sdl2) as the
`eikonal.sdl2` system, so `eikonal.clim.sdl2` finds them in this tree.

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

Root `NEWS` and `TODO` are inherited upstream McCLIM records, not eikonal status;
the current state of this checkout is [`documentation/clim-capabilities.md`](documentation/clim-capabilities.md).

## Systems

| System | Contents |
| --- | --- |
| `eikonal.clim` | CLIM core plus the SDL2 port and renderer, the usual entry point |
| `eikonal.clim/extensions` | Alias of the extensions which are still present |
| `eikonal.clim.core` | The CLIM toolkit core (also `/frames` and `/streams`) |
| `eikonal.clim.sdl2` | Base port and the software (`:sdl2-soft`) and renderer (`:sdl2-hw`) media (also `/full`, `/fast`, `/slow`, `/staging`, `/base`) |
| `eikonal.sdl2` | Vendored cl-sdl2 fork: the SDL2 FFI bindings used by the backend (also `/test`, `/examples`) |
| `eikonal.clim.render`, `eikonal.clim.fonts/truetype` | Raster and font support used by the backends |
| `eikonal.clim.raster-image` | Output-to-image backend, used by `eikonal.export` |
| `eikonal.clim.bitmaps` | PNG/JPEG/XPM image loading, used by `eikonal.export` |
| `eikonal.clim.null`, `eikonal.clim.layouts/tab` | Null backend and the tab layout extension |
| `eikonal.clim/test`, `eikonal.clim.sdl2/test`, `eikonal.clim.raster-image/test` | Test suites |

## Getting started

Load the toolkit:

```lisp
(ql:quickload "eikonal.clim")
```

The SDL2 port is selected when a frame is created:

```lisp
(clim:run-frame-top-level
 (clim:make-application-frame 'my-app
                              :port (clim:find-port :server-path '(:sdl2-soft))))
```

`(:sdl2-soft)` uses the software renderer, `(:sdl2-hw)` uses the SDL2 2D
rendering API. When neither `DISPLAY` nor `WAYLAND_DISPLAY` is set, the
offscreen SDL2 driver is used.

## Tests

```sh
SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
  --eval '(asdf:test-system "eikonal.clim.sdl2/test")'

sbcl --non-interactive --eval '(asdf:test-system "eikonal.clim/test")'
sbcl --non-interactive --eval '(asdf:test-system "eikonal.clim.raster-image/test")'
```

All three suites pass: `eikonal.clim/test` 2193/2193,
`eikonal.clim.raster-image/test` 81/81, and `eikonal.clim.sdl2/test`
139/139 (offscreen). The two former known failures (`TEXT-SELECTION.SMOKE`,
`OUTPUT-DESTINATION.SMOKE`) were fixed in WP8 of CD1. The 2193 count is the
2026-12-10 CG4.0 re-run; it grew from 2101 through CG1–CG3.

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
