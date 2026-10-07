;;; ------------------------------------
;;; coordinate-swizzling.lisp

(defpackage #:eikonal.clim.demo.coord.swizzling 
  (:use #:eikonal.clim.lisp #:eikonal.clim)
  (:export #:run #:coordinate-swizzling))
(in-package #:eikonal.clim.demo.coord.swizzling)

(eikonal.clim:define-application-frame coordinate-swizzling ()
  ()
  (:menu-bar nil)
  (:panes (app :application
               :scroll-bars t
               :display-time t)
          (int :interactor
               :scroll-bars t))
  (:geometry :left 200 :top 200 :width 480 :height 640)
  (:layouts
   (:default (eikonal.clim:vertically ()
               (4/5 app)
               (1/5 int)))))

(defun run ()
  (eikonal.clim:run-frame-top-level
   (eikonal.clim:make-application-frame 'coordinate-swizzling)))

(define-coordinate-swizzling-command (com-clear :name t) ()
  (window-clear (eikonal.clim:find-pane-named eikonal.clim:*application-frame* 'app))
  (window-clear (eikonal.clim:find-pane-named eikonal.clim:*application-frame* 'int)))

(define-coordinate-swizzling-command (com-fill :name t) ()
  (let ((pane (eikonal.clim:find-pane-named eikonal.clim:*application-frame* 'app))
        (time (get-internal-real-time)))
    (loop for i from 0 to 4400
          do (format pane "~4,'0d~%" i))
    (setf time (- (get-internal-real-time) time))
    (let ((output (make-broadcast-stream *standard-input* *debug-io*)))
      (format output "Fill took ~,2fs.~%" (/ time internal-time-units-per-second)))))

(define-coordinate-swizzling-command (com-quit :name t) ()
  (eikonal.clim:frame-exit eikonal.clim:*application-frame*))
