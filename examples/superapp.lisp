(defpackage #:eikonal.clim.demo.app 
  (:use #:eikonal.clim #:eikonal.clim.lisp)
  (:export #:app-main))

(in-package #:eikonal.clim.demo.app)

(define-application-frame superapp ()
  ()
  (:panes
   (int :interactor)
   (lab1 :push-button-pane :label "dummy-1")
   (lab2 :label-pane :label "dummy-2" :background +blue-violet+))
  (:layouts
   (default (vertically () #|int|#
              int
              lab1 lab2))))

(defun app-main ()
  (let ((frame (make-application-frame 'superapp)))
    (values frame
            (eikonal.clim.sys:make-process
             (lambda ()
               (run-frame-top-level frame))))))
