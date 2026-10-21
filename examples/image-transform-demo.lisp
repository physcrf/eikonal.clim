;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2018 Elias Mårtenson <lokedhs@gmail.com>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Demonstrates the application of transforms to image patterns and text.

(defpackage #:eikonal.clim.demo.image-transform-demo 
  (:use #:eikonal.clim.lisp)
  (:export #:image-transform-demo))

(in-package #:eikonal.clim.demo.image-transform-demo)

(defun make-slider (initial-value min-value max-value)
  (eikonal.clim:make-pane :slider
                  :value initial-value
                  :show-value-p nil
                  :orientation :horizontal
                  :min-value min-value
                  :max-value max-value
                  :value-changed-callback 'slider-updated-callback
                  :drag-callback 'slider-updated-callback))

(eikonal.clim:define-application-frame image-transform-demo ()
  ((image :initarg :image
          :accessor image))
  (:menu-bar nil)
  (:panes (image-demo :application
                      :display-function 'display-image-demo
                      :scroll-bars :both
                      :incremental-redisplay t)
          (rot-slider (make-slider 0 0 (* pi 2)))
          (x-slider (make-slider 0 0 200))
          (y-slider (make-slider 0 0 200))
          (scale-slider (make-slider 1 0.1 5))
          (x-skew-slider (make-slider 0 -1 1))
          (y-skew-slider (make-slider 0 -1 1)))
  (:layouts (default (eikonal.clim:vertically ()
                       (7/10 (eikonal.clim:labelling (:label "Test Image"
                                              :align-x :center
                                              :label-alignment :top)
                               image-demo))
                       (eikonal.clim:horizontally ()
                         (eikonal.clim:vertically ()
                           (1/2 (eikonal.clim:labelling (:label "Rotate")
                                  rot-slider))
                           (1/2 (eikonal.clim:labelling (:label "Translate X")
                                  x-slider)))
                         (eikonal.clim:vertically ()
                           (1/2 (eikonal.clim:labelling (:label "Translate Y")
                                  y-slider))
                           (1/2 (eikonal.clim:labelling (:label "Scale")
                                  scale-slider)))
                         (eikonal.clim:vertically ()
                           (1/2 (eikonal.clim:labelling (:label "Skew X")
                                  x-skew-slider))
                           (1/2 (eikonal.clim:labelling (:label "Skew Y")
                                  y-skew-slider))))))))

(defmethod initialize-instance :after ((instance image-transform-demo) &key)
  (setf (image instance)
        (eikonal.clim:make-pattern-from-bitmap-file
         (merge-pathnames #p"images/kitten.jpg"
                          (asdf:system-source-directory :clim-examples)))))

(defun slider-updated-callback (gadget value)
  (declare (ignore value))
  (let* ((frame (eikonal.clim:gadget-client gadget))
         (image-pane (eikonal.clim:find-pane-named frame 'image-demo)))
    (eikonal.clim:redisplay-frame-pane frame image-pane)))

(defun make-skew-transformation (x-skew y-skew)
  (eikonal.clim:make-transformation 1 (tan x-skew)
                            (tan y-skew) 1
                            0 0))

(defun display-image-demo (frame stream)
  (eikonal.clim:updating-output (stream)
    (let* ((image (image frame))
           (width (eikonal.clim:pattern-width image))
           (height (eikonal.clim:pattern-height image))
           (rotation (eikonal.clim:gadget-value (eikonal.clim:find-pane-named frame 'rot-slider)))
           (x-translation (eikonal.clim:gadget-value (eikonal.clim:find-pane-named frame 'x-slider)))
           (y-translation (eikonal.clim:gadget-value (eikonal.clim:find-pane-named frame 'y-slider)))
           (scale (eikonal.clim:gadget-value (eikonal.clim:find-pane-named frame 'scale-slider)))
           (x-skew (eikonal.clim:gadget-value (eikonal.clim:find-pane-named frame 'x-skew-slider)))
           (y-skew (eikonal.clim:gadget-value (eikonal.clim:find-pane-named frame 'y-skew-slider)))
           (tr (eikonal.clim:compose-transformations
                (eikonal.clim:make-translation-transformation x-translation y-translation)
                (eikonal.clim:compose-transformations
                 (eikonal.clim:make-scaling-transformation scale scale)
                 (eikonal.clim:compose-transformations
                  (eikonal.clim:make-rotation-transformation* rotation (/ width 2) (/ height 2))
                  (make-skew-transformation x-skew y-skew))))))
      (eikonal.clim:with-drawing-options (stream :transformation tr)
        (eikonal.clim:draw-design stream image)
        (eikonal.clim:draw-rectangle* stream 0 0 width height :filled nil :ink eikonal.clim:+blue+)
        (eikonal.clim:with-text-size (stream 60)
          (eikonal.clim:draw-text* stream "Can transform text, too" 100 100
                           :transform-glyphs t))))))

(defun image-transform-demo ()
  (let ((frame (eikonal.clim:make-application-frame 'image-transform-demo)))
    (eikonal.clim:run-frame-top-level frame)))
