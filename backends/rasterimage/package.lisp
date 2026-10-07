(defpackage #:eikonal.mcclim.raster.image 
    (:use :eikonal.clim :eikonal.clim.lisp :eikonal.clim.backend :eikonal.mcclim.render)
    (:import-from :climi
                  #:port-grafts
                  #:do-sequence
                  #:with-transformed-position
                  #:with-transformed-positions
                  #:unmanaged-top-level-sheet-pane
                  #:vbox-pane)
    (:import-from :eikonal.mcclim.render
                  #:render-medium-mixin
                  #:render-port-mixin
                  #:image-mirror-image
                  #:image-mirror-mixin
                  #:image-mirror-image
                  ;;#:save-image-to-file
                  ;;#:save-image-to-stream
                  )
    ;; deprecated
    (:export
     #:with-output-to-raster-image-stream
     #:with-output-to-raster-image-file
     #:with-output-to-rgba-pattern))
