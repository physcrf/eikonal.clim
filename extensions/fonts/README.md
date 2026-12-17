# CLIM native TrueType implementation internal notes

> Inherited upstream McCLIM notes, kept for background. The XRender/CLX backend
> and the `xrender-fonts` component below are not part of `eikonal.clim`; the
> current implementation is in this directory, and the current fallback-chain
> description is in
> [`../../documentation/clim-capabilities.md`](../../documentation/clim-capabilities.md) §2.4.

Upstream, this system extended the CLX backend with antialiased font rendering in
100% Common Lisp (no foreign code), using `XRender`, `zpb-ttf` and `cl-vectors`.
Its three components were: **clim-native-ttf** (native TrueType access/drawing,
kerning, tracking, leading, missing-glyph boxes, transformations, font listing),
**fontconfig** (mapping predefined text styles to concrete fonts, validated with
`zpb-ttf:with-font-loader`), and **xrender-fonts** (glue to the XRender extension
in the CLX backend). The upstream TODO and subpixel wish-list items are history;
see git.
