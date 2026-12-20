;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2019 Jan Moringen <jmoringe@techfak.uni-bielefeld.de>
;;;
;;; ---------------------------------------------------------------------------
;;;

(in-package #:eikonal.clim.raster-image.test)

(in-suite :eikonal.clim-raster-image)

(test with-output-to-drawing-stream.smoke
  "Smoke test for the WITH-OUTPUT-TO-RASTER-IMAGE macro."

  (flet ((do-it (width height)
           (let* ((name (format nil "with-output-to-drawing-stream-raster-~A-~A"
                                width height))
                  (pathname (make-pathname :name name :type "png"))
                  (string   (with-output-to-string (*standard-output*)
                              (room))))
             (clime:with-output-to-drawing-stream
                 (stream :raster pathname :width width :height height)
               (write-string string stream)))))
    (map-product (lambda (&rest args)
                   (finishes (apply #'do-it args)))
                 '(60 :compute) '(60 :compute))))

(test with-output-to-image.nesting
  (finishes
    (clime:with-output-to-drawing-stream (str :raster :pattern :image nil)
      (let ((image (clime:with-output-to-drawing-stream
                       (str2 :raster :pattern :image nil)
                     (eikonal.clim:draw-line* str2 0 0 10 10))))
        (eikonal.clim:draw-design str image)))))

;;; RD4.5: axis-aligned line/rectangle stroke fast paths must rasterize the
;;; same pixels as the generic stroker.  The reference below calls the old
;;; path (STROKE-PATH + %MEDIUM-STROKE-PATHS) directly; the candidate calls
;;; DRAW-LINE*/DRAW-RECTANGLE*, which may use the rectangle fast path.

(defun axis-stroke-test-canvas (drawer &key (width 64) (height 64))
  (clime:with-output-to-drawing-stream (stream :raster :pattern
                                                      :width width :height height)
    (eikonal.clim:draw-rectangle* stream 0 0 width height
                                  :filled t :ink eikonal.clim:+white+)
    (funcall drawer stream)
    (finish-output stream)))

(defun axis-stroke-test-pixels (image)
  (let ((array (eikonal.clim.extensions:pattern-array image)))
    (loop for y below (array-dimension array 0)
          nconc (loop for x below (array-dimension array 1)
                      collect (aref array y x)))))

(defun axis-stroke-test-old-line (stream x1 y1 x2 y2 thickness cap)
  (eikonal.clim:with-drawing-options (stream :line-thickness thickness
                                            :line-cap-shape cap
                                            :ink eikonal.clim:+black+)
    (eikonal.clim:with-sheet-medium (medium stream)
      (let ((path (eikonal.clim.render::make-path x1 y1)))
        (eikonal.clim.render::line-to path x2 y2)
        (eikonal.clim.render::%medium-stroke-paths medium (list path))))))

(defun axis-stroke-test-old-rect (stream x1 y1 x2 y2 thickness joint)
  (eikonal.clim:with-drawing-options (stream :line-thickness thickness
                                            :line-joint-shape joint
                                            :ink eikonal.clim:+black+)
    (eikonal.clim:with-sheet-medium (medium stream)
      (let ((path (eikonal.clim.render::make-path x1 y1)))
        (eikonal.clim.render::line-to path x2 y1)
        (eikonal.clim.render::line-to path x2 y2)
        (eikonal.clim.render::line-to path x1 y2)
        (eikonal.clim.render::close-path path)
        (eikonal.clim.render::%medium-stroke-paths medium (list path))))))

(test axis-aligned-stroke-pixel-parity
  (flet ((same-pixels (old new)
           (equalp (axis-stroke-test-pixels old)
                   (axis-stroke-test-pixels new))))
    (dolist (case '((10 20 50 20 1 :butt)
                    (10 20 50 20 2 :butt)
                    (10 20 50 20 1.5 :butt)
                    (10 20 50 20 1 :no-end-point)
                    (10 20 50 20 2 :square)
                    (10 20 10 50 3.5 :butt)
                    (50.5 20.25 10.5 20.25 1 :butt)
                    (10 20 50 21 2 :butt)))
      (destructuring-bind (x1 y1 x2 y2 thickness cap) case
        (let ((old (axis-stroke-test-canvas
                    (lambda (s) (axis-stroke-test-old-line
                                 s x1 y1 x2 y2 thickness cap))))
              (new (axis-stroke-test-canvas
                    (lambda (s) (eikonal.clim:draw-line*
                                 s x1 y1 x2 y2
                                 :line-thickness thickness
                                 :line-cap-shape cap
                                 :ink eikonal.clim:+black+)))))
          (is (same-pixels old new)
              "axis line ~s" case))))
    (dolist (case '((10 20 50 40 1 :miter)
                    (10 20 50 40 2 :miter)
                    (10 20 50 40 3 :miter)
                    (10 20 50 40 1.5 :miter)
                    (10 20 50 40 2 :round)
                    (10.5 20.25 50.5 40.75 2 :miter)
                    (10 20 50 30 20 :miter)))
      (destructuring-bind (x1 y1 x2 y2 thickness joint) case
        (let ((old (axis-stroke-test-canvas
                    (lambda (s) (axis-stroke-test-old-rect
                                 s x1 y1 x2 y2 thickness joint))))
              (new (axis-stroke-test-canvas
                    (lambda (s) (eikonal.clim:draw-rectangle*
                                 s x1 y1 x2 y2 :filled nil
                                 :line-thickness thickness
                                 :line-joint-shape joint
                                 :ink eikonal.clim:+black+)))))
          (is (same-pixels old new)
              "axis rectangle ~s" case))))))
