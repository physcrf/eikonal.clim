(in-package :eikonal.sdl2.examples)

(require :eikonal.sdl2)

(defun test-render-clear (renderer)
  (eikonal.sdl2:set-render-draw-color renderer 0 0 0 255)
  (eikonal.sdl2:render-clear renderer))

(defun test-render-hello (renderer)
  (eikonal.sdl2:set-render-draw-color renderer 255 0 0 255)
  ;; H
  (eikonal.sdl2:render-draw-line renderer 20 20 20 100)
  (eikonal.sdl2:render-draw-line renderer 20 60 60 60)
  (eikonal.sdl2:render-draw-line renderer 60 20 60 100)
  ;; E
  (eikonal.sdl2:render-draw-line renderer 80 20 80 100)
  (eikonal.sdl2:render-draw-line renderer 80 20 120 20)
  (eikonal.sdl2:render-draw-line renderer 80 60 120 60)
  (eikonal.sdl2:render-draw-line renderer 80 100 120 100)
  ;; L
  (eikonal.sdl2:render-draw-line renderer 140 20 140 100)
  (eikonal.sdl2:render-draw-line renderer 140 100 180 100)
  ;; L
  (eikonal.sdl2:render-draw-line renderer 200 20 200 100)
  (eikonal.sdl2:render-draw-line renderer 200 100 240 100)
  ;; O
  (eikonal.sdl2:render-draw-line renderer 260 20 260 100)
  (eikonal.sdl2:render-draw-line renderer 260 100 300 100)
  (eikonal.sdl2:render-draw-line renderer 300 20 300 100)
  (eikonal.sdl2:render-draw-line renderer 260 20 300 20))

(defun test-render-lines (renderer)
  (eikonal.sdl2:with-points ((a 200 200)
                     (b 300 400)
                     (c 400 200))
    (eikonal.sdl2:set-render-draw-color renderer 0 0 255 255)
    (multiple-value-bind (points num) (eikonal.sdl2:points* a b c)
      (eikonal.sdl2:render-draw-lines renderer points num))))

(defun test-render-points (renderer)
  (eikonal.sdl2:with-points ((a (random 800) (random 800))
                     (b (random 800) (random 800))
                     (c (random 800) (random 800)))
    (eikonal.sdl2:set-render-draw-color renderer 0 255 0 255)
    (multiple-value-bind (points num) (eikonal.sdl2:points* a b c)
      (eikonal.sdl2:render-draw-points renderer points num))))

(defun test-render-rect (renderer)
  (eikonal.sdl2:render-draw-rect renderer (eikonal.sdl2:make-rect 400 400 35 35)))

(defun test-render-rects (renderer)
  (multiple-value-bind (rects num)
      (apply #'eikonal.sdl2:rects*
             (loop :for x :upto 5
                   :for y :upto 5
                   :collect (eikonal.sdl2:make-rect (+ 400 (* x 10)) (+ 200 (* y 10)) 8 8)))
    (eikonal.sdl2:render-draw-rects renderer rects num)))

(defun test-render-fill-rect (renderer)
  (eikonal.sdl2:render-fill-rect renderer (eikonal.sdl2:make-rect 445 400 35 35)))

(defun test-render-fill-rects (renderer)
  (multiple-value-bind (rects num)
      (apply #'eikonal.sdl2:rects*
             (loop :for x :upto 5
                   :collect (eikonal.sdl2:make-rect (+ 500 (* x 10)) 400 8 8)))
    (eikonal.sdl2:set-render-draw-color renderer 255 0 255 255)
    (eikonal.sdl2:render-fill-rects renderer rects num)))

(defun renderer-test ()
  "Test the SDL_render.h API"
  (eikonal.sdl2:with-init (:everything)
    (eikonal.sdl2:with-window (win :title "SDL2 Renderer API Demo" :flags '(:shown))
      (eikonal.sdl2:with-renderer (renderer win :flags '(:accelerated))
        (eikonal.sdl2:with-event-loop (:method :poll)
          (:keyup
           (:keysym keysym)
           (when (eikonal.sdl2:scancode= (eikonal.sdl2:scancode-value keysym) :scancode-escape)
             (eikonal.sdl2:push-event :quit)))
          (:idle
           ()
           (test-render-clear renderer)
           (test-render-hello renderer)
           (test-render-lines renderer)
           (test-render-points renderer)
           (test-render-rect renderer)
           (test-render-rects renderer)
           (test-render-fill-rect renderer)
           (test-render-fill-rects renderer)
           (eikonal.sdl2:render-present renderer)
	   (eikonal.sdl2:delay 33))
          (:quit () t))))))
