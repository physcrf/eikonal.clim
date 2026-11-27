(defpackage #:eikonal.clim.raster-image 
    (:use :eikonal.clim :eikonal.clim.lisp :eikonal.clim.backend :eikonal.clim.render)
    (:import-from :climi
                  #:port-grafts
                  #:do-sequence
                  #:with-transformed-position
                  #:with-transformed-positions
                  #:unmanaged-top-level-sheet-pane
                  #:vbox-pane)
    (:import-from :eikonal.clim.render
                  #:render-medium-mixin
                  #:render-port-mixin
                  #:image-mirror-image
                  #:image-mirror-mixin
                  #:image-mirror-image
                  ;;#:save-image-to-file
                  ;;#:save-image-to-stream
                  )
    (:export
     ;; CD1 WP4/WP6: persistent offscreen device.
     #:make-raster-device
     #:raster-device
     #:raster-device-p
     #:raster-device-port
     #:raster-device-sheet
     #:raster-device-finished-p
     #:*raster-device-counter*
     #:*raster-device-live-counter*)
    ;; deprecated
    (:export
     #:with-output-to-raster-image-stream
     #:with-output-to-raster-image-file
     #:with-output-to-rgba-pattern))
