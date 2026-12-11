;;; Package definition.

(defpackage #:eikonal.clim.sdl2 
  (:use #:eikonal.clim.lisp #:eikonal.clim #:clime #:climb)
  (:local-nicknames (#:alx #:alexandria)
                    (#:tch #:lparallel.queue))
  (:export
   ;; input-events.lisp: synthesize real SDL input through PUSH-EVENT.
   #:mirror-window-id
   #:push-key-event
   #:push-text-event
   #:push-mouse-motion-event
   #:push-mouse-button-event
   #:push-mouse-wheel-event))
(in-package #:eikonal.clim.sdl2)
