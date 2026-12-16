(defpackage #:eikonal.clim.render
  (:nicknames #:clim-render)
  (:use #:eikonal.clim #:clime #:climb #:eikonal.clim.lisp #:eikonal.clim.truetype)
  ;; FIXME document mixins and add examples.
  (:export #:render-port-mixin
           #:render-medium-mixin
           #:image-mirror-mixin)
  (:export
   ;; colors
   #:octet
   #:color-octet-xor
   #:octet-mult
   #:octet-blend-function
   #:octet-rgba-blend-function
   #:octet-rgb-blend-function
   #:octet-gray-blend-function
   #:octet-alpha-blend-function
   #:color-value->octet
   #:color-octet->value
   #:rgba->rgb
   #:rgba->gray
   #:rgba->gray-alpha
   #:rgba->alpha
   #:rgb->rgba
   #:rgb->gray
   #:rgb->alpha
   #:gray->rgba
   #:gray->rgb
   #:gray->alpha
   #:color->octets
   ;; image-mirror-mixin
   #:image-mirror-image
   #:mirror-image-scale
   #:image-dirty-region
   ;; announcing painted-but-unreported pixels (not the CLIM geometry
   ;; notification, which is the separate one-argument NOTE-SHEET-REGION-CHANGED;
   ;; see the comment at this function's definition in backend/port.lisp)
   #:note-sheet-region-painted
   ;; GE1.1 paint recorder: what was notified vs what was staged for the window
   #:note-mirror-paint
   #:paint-recorder-start
   #:paint-recorder-stop
   #:paint-recorder-clear
   #:paint-recorder-enabled-p
   #:paint-recorder-entries
   ;; image
   #:draw-image*
   ;; image ops
   #:with-image-locked
   #:make-image
   #:clone-image
   #:copy-image
   #:blend-image
   #:fill-image)
  (:import-from #:alexandria
                #:when-let
                #:when-let*
                #:ensure-gethash)
  (:import-from #:eikonal.clim.internals
                #:standard-color
                #:standard-flipping-ink
                #:maxf #:minf #:nconcf #:orf #:clampf)
  (:import-from #:eikonal.clim.backend
                #:put-mirror-geometry
                #:set-mirror-geometry
                #:medium-native-transformation
                #:medium-device-transformation
                #:medium-native-region
                #:medium-device-region))
