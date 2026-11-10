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

## Systems

| System | Contents |
| --- | --- |
| `eikonal.clim` | CLIM core plus the SDL2 port and renderer, the usual entry point |
| `eikonal.clim/extensions` | Alias of the extensions which are still present |
| `eikonal.clim.core` | The CLIM toolkit core (also `/frames` and `/streams`) |
| `eikonal.clim.sdl2` | Base port and the software (`:sdl2-soft`) and renderer (`:sdl2-hw`) media (also `/full`, `/fast`, `/slow`, `/staging`, `/base`) |
| `eikonal.sdl2` | Vendored cl-sdl2 fork: the SDL2 FFI bindings used by the backend (also `/test`, `/examples`) |
| `eikonal.clim.render`, `eikonal.clim.fonts/truetype` | Raster and font support used by the backends |
| `eikonal.clim.raster-image` | Output-to-image backend, used by some examples |
| `eikonal.clim.bitmaps` | PNG/JPEG/XPM image loading, used by some examples |
| `eikonal.clim.null`, `eikonal.clim.layouts/tab` | Null backend and the tab layout extension |
| `eikonal.clim.examples` | Demo applications (`eikonal.clim.demo:demodemo`) |
| `eikonal.clim/test`, `eikonal.clim.sdl2/test`, `eikonal.clim.raster-image/test` | Test suites |

## Getting started

Load the toolkit and run a demo:

```lisp
(ql:quickload "eikonal.clim")
(ql:quickload "eikonal.clim.examples")
(eikonal.clim.demo:demodemo)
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
```

The core suite has one known failure (`TEXT-SELECTION.SMOKE`). It is unrelated
to the backend: the test requests a selection on a plain `basic-sheet`, while
`dispatch-event` is only defined on the sheet input mixins, so the event has no
applicable method. `eikonal.clim.raster-image/test` similarly fails its
`OUTPUT-DESTINATION.SMOKE` check, which writes characters to a stream the
destination declares as `(unsigned-byte 8)`.

## What was removed

The CLX, CLX-fb, PDF, PostScript, SVG and OpenGL-SDL2 backends, the Drei, ESA
and Slim libraries, the applications built on them, the deprecated
experimental/auxiliary tools, and the extensions which were only used by them.
Everything is still available in the `Import CLIM source tree as baseline`
commit:

```sh
git checkout 0ddefcf -- Backends/CLX        # restore a single subtree
git show 0ddefcf:path/to/file.lisp          # inspect a single file
```

Silex is kept: the toolkit uses its portability layer (packages, `clim-sys`
locks and processes, geometry and transformation macros) at load time.

## Links

- [Upstream McCLIM](https://common-lisp.net/project/mcclim/)
- [CLIM II specification](http://bauhh.dyndns.org:8000/clim-spec/index.html)
- [#clim @ irc.libera.chat](https://libera.chat)
