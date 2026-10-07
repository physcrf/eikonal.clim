# McCLIM — SDL2 fork

This is a trimmed checkout of [McCLIM](https://common-lisp.net/project/mcclim/),
an implementation of the CLIM II specification. It is maintained as a
single-backend fork: the CLIM core plus the SDL2 backend. It is not meant to be
merged back upstream, so the backends, applications and libraries which are not
used here have been dropped to keep the tree small and the dependency set
short.

## Systems

| System | Contents |
| --- | --- |
| `mcclim` | `clim-core` plus `mcclim-sdl2`, the usual entry point |
| `mcclim/looks` | Alias of `mcclim`, kept for compatibility |
| `mcclim/extensions` | Alias of the extensions which are still present |
| `mcclim-sdl2` | Base port and the software (`:sdl2-soft`) and renderer (`:sdl2-hw`) media |
| `mcclim-sdl2/full` | Backend plus the `plain-sheet` test sheet |
| `mcclim-render`, `mcclim-fonts/truetype` | Raster and font support used by the backends |
| `mcclim-raster-image` | Output-to-image backend, used by some examples |
| `mcclim-bitmaps` | PNG/JPEG/XPM image loading, used by some examples |
| `mcclim-null` | Null backend, required by the SDL2 port |
| `clim-examples` | Demo applications |
| `mcclim-climacs` | An Emacs-like editor (`Applications/Climacs`, inspired by Climacs) |
| `mcclim/test`, `mcclim-sdl2/test` | Test suites |
 
## The editor

`Applications/Climacs` contains an Emacs-like editor written on top of this
fork: a line based buffer protocol with undo and redo, a kill ring, incremental
search, Lisp syntax highlighting, a command registry which `M-x` completes over
and the three pane layout of the original Climacs (editor, mode line,
minibuffer).

```lisp
(ql:quickload "mcclim-climacs")
(climacs:run-climacs)                     ; or :file "foo.lisp"
```

See [Applications/Climacs/README.md](Applications/Climacs/README.md) for the
key bindings.

## Getting started

Load the toolkit and run a demo:

```lisp
(ql:quickload "eikonal.mcclim")
(ql:quickload "eikonal.clim.examples")
(clim-demo:demodemo)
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
  --eval '(asdf:test-system "eikonal.mcclim.sdl2/test")'

sbcl --non-interactive --eval '(asdf:test-system "eikonal.mcclim/test")'
```

The core suite has one known failure (`TEXT-SELECTION.SMOKE`). It is unrelated
to the backend: the test requests a selection on a plain `basic-sheet`, while
`dispatch-event` is only defined on the sheet input mixins, so the event has no
applicable method. `mcclim-raster-image/test` similarly fails its
`OUTPUT-DESTINATION.SMOKE` check, which writes characters to a stream the
destination declares as `(unsigned-byte 8)`.

## What was removed

The CLX, CLX-fb, PDF, PostScript, SVG and OpenGL-SDL2 backends, the Drei, ESA
and Slim libraries, the applications built on them, the deprecated
experimental/auxiliary tools, and the extensions which were only used by them.
Everything is still available in the `Import McCLIM source tree as baseline`
commit:

```sh
git checkout 0ddefcf -- Backends/CLX        # restore a single subtree
git show 0ddefcf:path/to/file.lisp          # inspect a single file
```

Silex is kept: the toolkit uses its portability layer (packages, `clim-sys`
locks and processes, geometry and transformation macros) at load time.

## Links

- [Homepage](https://common-lisp.net/project/mcclim/)
- [CLIM II specification](http://bauhh.dyndns.org:8000/clim-spec/index.html)
- [#clim @ irc.libera.chat](https://libera.chat)
