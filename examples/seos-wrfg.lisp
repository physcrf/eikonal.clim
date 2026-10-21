(defpackage "EIKONAL.CLIM.DEMO.SEOS-WRFG" (:nicknames "CLIM-DEMO.SEOS-WRFG")
  (:use "EIKONAL.CLIM.LISP" "EIKONAL.CLIM" "CLIME")
  (:export "SEOS-WRFG"))
(in-package "EIKONAL.CLIM.DEMO.SEOS-WRFG")

;;; This demo should evolve towards line/page direction test suite. Currently
;;; LTR/TTB text is supported, with some limited support for RTL/TTB. Other text
;;; directions are very much broken (i.e not implemented). Currently it nicely
;;; illustrates embedding graphics on the line.
;;; 
;;; Rectangles are inserted as elements on the text line (move cursor is true),
;;; and circles are on the line, but do not advance the cursor nor change the
;;; line dimensions.

(defparameter *descent* 30)

(defparameter *tile*
  (let ((array (make-array '(100 100) :element-type 'fixnum :initial-element 0))
        (basel (- 100 *descent*)))
    ;; 100x100 cell
    (loop for i from 0 below 100 by 4 do (setf (aref array i 0) 1))
    (loop for i from 0 below 100 by 1 do (setf (aref array 0 i) 1))
    ;; 1/4 markers
    ;; (loop for i from 0 below 100 do (setf (aref array i 50) 2))
    ;; (loop for i from 0 below 100 do (setf (aref array 50 i) 2))
    ;; baseline
    (loop for i from 0 below 100 by 2 do (setf (aref array basel i) 3))
    (make-rectangular-tile (make-pattern array (list +white+ +black+ +light-pink+ +blue+)) 100 100)))

(defun seed-data (n)
  (loop for index from 0 below n
        collect (case (random 10)
                  ((0 1 2 3 4 5 6) :rect)
                  ((7 8) :text)
                  (9 :elli))))

(defun draw-frame* (stream x1 y1 x2 y2)
  (draw-rectangle* stream x1 y1 x2 (1+ y1))
  (draw-rectangle* stream x1 y2 x2 (1- y2))
  (draw-rectangle* stream x1 y1 (1+ x1) y2)
  (draw-rectangle* stream x2 y1 (1- x2) y2))

(defun display (frame stream)
  (draw-text* stream (princ-to-string (get-internal-real-time)) 0 0 :align-x :left :align-y :top)
  (draw-design stream (stream-page-region stream) :filled nil :line-thickness 5)
  (with-drawing-options (stream :text-size 25 :text-family :fix)
    (loop with off = (- *descent*)
          for index from 0
          for ink = (if (zerop (mod index 2)) +gray48+ +gray36+)
          for elt in (data frame)
          do (case elt
               (:rect
                (with-room-for-graphics (stream :move-cursor t)
                  (draw-rectangle* stream off off (+ off 100) (+ off 100) :ink (compose-in ink (make-opacity .5)))
                  ;(draw-frame* stream off off (+ off 100) (+ off 100))
                  (draw-rectangle* stream -3 -3 3 3 :ink +white+)
                  (with-drawing-options (stream :line-direction :left-to-right)
                    (draw-text* stream (let ((*print-base* 16))
                                         (princ-to-string index))
                                0 0 :text-size :normal))))
               (:elli
                (with-room-for-graphics (stream :move-cursor nil)
                  (draw-circle* stream 0 0 80 :filled nil :line-thickness 4)
                  ;(draw-circle* stream 0 0 80 :ink (compose-in +blue+ (make-opacity .2)))
                  (draw-circle* stream 0 0 6 :filled nil)))
               (:text
                (with-room-for-graphics (stream :move-cursor t)
                  (format stream " Hello ~2x " index)))))))

(define-application-frame seos-wrfg ()
  ((data :initform (seed-data 100) :accessor data))
  (:panes (app :application
               :width 1920
               :height 1080
               :background *tile*
               :display-function #'display
               :vertical-spacing 0
               :horizontal-spacing 0
               ;; FIXME vertical lines still don't work.
               ;; :line-direction :top-to-bottom
               ;; :page-direction :right-to-left
               :line-direction :left-to-right
               :page-direction :top-to-bottom
               :end-of-line-action :wrap
               :end-of-page-action :allow
               :text-margins '(:left (:relative 100)
                               :right (:absolute 1600)
                               :top (:relative 100)
                               :bottom (:absolute 900))))
  (:reinitialize-frames t))

(define-seos-wrfg-command (reseed :keystroke (#\r :control)) ()
  (setf (data *application-frame*)
        (seed-data 175)))

(define-seos-wrfg-command (refresh :keystroke (#\space)) ())

(define-seos-wrfg-command (toggle-line-direction :menu t :keystroke (#\space :control)) ()
  (with-application-frame (frame)
    (let ((stream (find-pane-named frame 'app)))
      ;; FIXME MEDIUM-LINE-DIRECTION should be outumatically propagated.
      (ecase (climi::stream-line-direction stream)
        (:left-to-right
         (setf (climi::stream-line-direction stream) :right-to-left
               (climi::medium-line-direction stream) :right-to-left))
        (:right-to-left
         (setf (climi::stream-line-direction stream) :left-to-right
               (climi::medium-line-direction stream) :left-to-right))))))

;; (find-application-frame 'seos-wrfg)

