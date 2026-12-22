(defpackage #:eikonal.clim.truetype 
  (:use #:climi #:eikonal.clim #:eikonal.clim.lisp #:climb #:clime)
  (:import-from #:climi
                #:round-coordinate
                #:find-angle
                #:with-transformed-positions*)
  (:import-from :alexandria
                #:ensure-gethash
                #:when-let
                #:if-let
                #:minf
                #:maxf
                #:assoc-value
                #:read-file-into-byte-vector
                #:maphash-values)
  ;; Fontconfig
  (:export #:*truetype-font-path*
           #:*families/faces*
           #:*freetype-families/faces*
           #:*freetype-fallback-font-source*
           #:*freetype-fallback-font-sources*
           #:*truetype-fallback-font-pathname*
           #:*truetype-fallback-font-pathnames*
           #:*fallback-font-pathname*
           #:*fallback-font-pathnames*
           #:ensure-freetype-font
           #:register-font-fallback
           #:invalidate-port-font-cache
           #:freetype-font
           #:freetype-font-close
           #:freetype-font-has-char-p
           #:*zpb-font-lock*
           #:truetype-device-font-name
           #:fontconfig-font-name
           #:make-truetype-device-font-name
           #:make-fontconfig-font-name
           #:find-fontconfig-font
           #:find-fontconfig-face
           #:*fontconfig-face-cache*
           #:*fontconfig-face-cache-write-hook*
           #:fontconfig-face-cache-entries
           #:fontconfig-face-cache-store
           #:clear-fontconfig-face-cache
           #:register-font-face
           #:unregister-font-face
           #:install-font-family
           #:uninstall-font-family
           #:invoke-with-truetype-path-restart)
  ;; Implementation classes
  (:export #:truetype-font
           #:truetype-font-family
           #:truetype-face
           #:cached-truetype-font)
  ;; Atlas implementgation
  (:export #:font-ascent
           #:font-descent
           #:font-glyph-info
           #:font-glyph-info*
           #:font-glyph-outline
           #:font-generate-glyph
           #:font-at-scale
           #:string-glyph-codes
           #:char-glyph-code
           #:glyph-code-char)
  ;; Glyph metrics
  (:export #:glyph-info
           #:glyph-info-id
           #:glyph-info-pixarray
           ;; bearings
           #:glyph-info-left
           #:glyph-info-top
           ;; glyph dimensions
           #:glyph-info-width
           #:glyph-info-height
           ;; original advances (vy is hacked to line heigh)
           #:glyph-info-advance-hx
           #:glyph-info-advance-vy
           ;; effective origin and advance width/height
           #:glyph-info-origin-x
           #:glyph-info-origin-y
           #:glyph-info-advance-dx
           #:glyph-info-advance-dy
           ;; cached stencil object (software renderer)
           #:glyph-info-stencil)
  ;; Helpers
  (:export #:fill-glyph-indexes
           #:font-prepare-glyphs
           #:text-transformation
           #:text-local-transformation)
  ;; Consumer exports
  (:export #:ttf-port-mixin
           #:ttf-medium-mixin))
