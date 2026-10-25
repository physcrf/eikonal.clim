;;;; Headless self-check for eikonal.sdl2.
;;;;
;;;; Run with:
;;;;   (asdf:test-system :eikonal.sdl2)
;;;; or directly:
;;;;   sbcl --non-interactive --load test/test-eikonal-sdl2.lisp \
;;;;        --eval '(eikonal.sdl2.test:run-tests)'
;;;;
;;;; The suite forces the dummy SDL video/audio backends when the environment
;;;; does not already pick one, so it works without a display.

(defpackage #:eikonal.sdl2.test
  (:use #:cl #:eikonal.sdl2)
  (:export #:run-tests))

(in-package #:eikonal.sdl2.test)

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *tests* nil)

(defmacro deftest (name &body body)
  `(eval-when (:load-toplevel :execute)
     (setf *tests* (remove ,(string name) *tests* :key #'car :test #'string=))
     (push (cons ,(string name) (lambda () ,@body)) *tests*)))

(defmacro check (form)
  `(handler-case
       (if ,form
           (progn (incf *passed*) t)
           (progn (incf *failed*)
                  (format t "~&  FAIL ~S~%" ',form)
                  nil))
     (error (e)
       (incf *failed*)
       (format t "~&  ERROR ~S~%    ~A~%" ',form e)
       nil)))

(defmacro check-equal (expected form)
  `(handler-case
       (let ((got (progn ,form))
             (want ,expected))
         (if (equalp got want)
             (progn (incf *passed*) t)
             (progn (incf *failed*)
                    (format t "~&  FAIL ~S~%    expected ~S~%    got      ~S~%" ',form want got)
                    nil)))
     (error (e)
       (incf *failed*)
       (format t "~&  ERROR ~S~%    ~A~%" ',form e)
       nil)))

(defmacro check-error (form)
  `(handler-case
       (progn ,form
              (incf *failed*)
              (format t "~&  FAIL (expected an error) ~S~%" ',form)
              nil)
     (error () (incf *passed*) t)))

(defmacro check-close (expected form &optional (tolerance 1d-6))
  `(let ((got (float (progn ,form) 1d0))
         (want (float ,expected 1d0)))
     (if (< (abs (- got want)) ,tolerance)
         (progn (incf *passed*) t)
         (progn (incf *failed*)
                (format t "~&  FAIL ~S~%    expected ~S~%    got      ~S~%" ',form want got)
                nil))))

(defun drain-events ()
  "Discard everything currently on the SDL event queue."
  (with-sdl-event (ev)
    (loop :while (> (next-event ev :poll) 0))))

;;;; Core

(deftest version
  (multiple-value-bind (major minor patch) (version)
    (check (and (integerp major) (integerp minor) (integerp patch)))
    (check (and (>= major 2) (>= minor 0)))))

(deftest version-wrapped
  (check-equal eikonal.sdl2.ffi:+sdl-major-version+ (version-wrapped))
  (check (integerp (version-wrapped))))

(deftest platform
  (check (stringp (platform)))
  (check (plusp (cpu-count))))

(deftest hints
  (set-hint :render-driver "software")
  (check-equal "software" (get-hint :render-driver))
  (check-error (get-hint :definitely-not-a-hint))
  (check-error (set-hint :definitely-not-a-hint "1")))

(deftest init-flags
  (check (was-init :video))
  (check (eikonal.sdl2::sdl-true-p
          (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-bool :true)))
  (check (not (eikonal.sdl2::sdl-true-p
               (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-bool :false)))))

;;;; Video

(deftest window
  (let ((win (create-window :title "self-check" :x 12 :y 34 :w 320 :h 240 :flags '(:hidden))))
    (unwind-protect
         (progn
           (check-equal "self-check" (get-window-title win))
           (check-equal '(320 240) (multiple-value-list (get-window-size win)))
           (check-equal '(:hidden) (get-window-flags win))
           (check (keywordp (get-window-pixel-format win)))
           (check (plusp (get-window-id win)))
           (check (>= (get-window-display-index win) 0)))
      (destroy-window win))))

(deftest window-pos-from-coord
  (check-equal eikonal.sdl2.ffi:+sdl-windowpos-centered-mask+ (windowpos-centered))
  (check-equal eikonal.sdl2.ffi:+sdl-windowpos-undefined-mask+ (windowpos-undefined))
  (check-equal (windowpos-centered) (windowpos-from-coord :centered))
  (check-equal 42 (windowpos-from-coord 42)))

;;;; Surfaces

(deftest surface
  (let ((surface (create-rgb-surface 4 4 32
                                     :r-mask #xff000000 :g-mask #xff0000
                                     :b-mask #xff00 :a-mask #xff)))
    (unwind-protect
         (progn
           (check-equal 4 (surface-width surface))
           (check-equal 4 (surface-height surface))
           (check (plusp (surface-pitch surface)))
           (check-equal :rgba8888 (surface-format-format surface))
           (check (not (cffi:null-pointer-p (surface-pixels surface))))
           (with-rects ((r 0 0 2 2))
             (check-equal 0 (fill-rect surface r #xFFFFFFFF)))
           (let ((converted (convert-surface-format surface +pixelformat-bgra8888+)))
             (unwind-protect
                  (check-equal :bgra8888 (surface-format-format converted))
               (free-surface converted))))
      (free-surface surface))))

;;;; Rectangles

(deftest rect-accessors
  (with-rects ((r 1 2 3 4))
    (check-equal 1 (rect-x r))
    (check-equal 2 (rect-y r))
    (check-equal 3 (rect-width r))
    (check-equal 4 (rect-height r))
    (setf (rect-x r) 10
          (rect-height r) 20)
    (check-equal 10 (rect-x r))
    (check-equal 20 (rect-height r))))

(deftest rect-copy-and-equal
  (with-rects ((a 0 0 10 10)
               (b 0 0 0 0))
    (copy-into-rect b a)
    (check (rect-equals a b))
    (let ((c (copy-rect a)))
      (unwind-protect
           (progn
             (check (rect-equals a c))
             (check-equal (list 0 0 10 10)
                          (list (rect-x c) (rect-y c) (rect-width c) (rect-height c))))
        (free-rect c)))))

(deftest rect-predicates
  (with-rects ((empty 0 0 0 0)
               (full 0 0 10 10)
               (overlap 5 5 10 10))
    (check (rect-empty empty))
    (check (not (rect-empty full)))
    (check (has-intersect full overlap))
    (multiple-value-bind (intersects-p r) (intersect-rect full overlap)
      (check intersects-p)
      (unwind-protect
           (check-equal (list 5 5 5 5)
                        (list (rect-x r) (rect-y r) (rect-width r) (rect-height r)))
        (free-rect r)))))

(deftest rect-union
  (with-rects ((a 0 0 10 10)
               (b 5 5 10 10))
    (let ((u (union-rect a b)))
      (unwind-protect
           (check-equal (list 0 0 15 15)
                        (list (rect-x u) (rect-y u) (rect-width u) (rect-height u)))
        (free-rect u)))))

(deftest rects-array
  (with-rects ((a 1 1 1 1)
               (b 2 2 2 2))
    (multiple-value-bind (ptr count) (rects* a b)
      (check (not (cffi:null-pointer-p ptr)))
      (check-equal 2 count))))

(deftest f-rect
  (with-f-rects ((r 1.5 2.5 3.5 4.5))
    (check-close 1.5 (f-rect-x r))
    (check-close 3.5 (f-rect-width r))
    (check (not (f-rect-empty r))))
  (with-f-rects ((e 0.0 0.0 0.0 0.0))
    (check (f-rect-empty e)))
  (let ((a (make-f-rect 0.0 0.0 2.0 2.0))
        (b (make-f-rect 0.0 0.0 2.0 2.0)))
    (unwind-protect
         (check (f-rect-equals a b))
      (free-f-rect a)
      (free-f-rect b))))

;;;; Points

(deftest point
  (with-points ((p 3 4))
    (check-equal 3 (point-x p))
    (check-equal 4 (point-y p))
    (setf (point-x p) 7)
    (check-equal 7 (point-x p)))
  (let ((p (make-point 1 2)))
    (unwind-protect
         (let ((q (copy-point p)))
           (unwind-protect
                (progn
                  (check-equal 1 (point-x q))
                  (check-equal 2 (point-y q))
                  (multiple-value-bind (ptr count) (points* p q)
                    (check (not (cffi:null-pointer-p ptr)))
                    (check-equal 2 count)))
             (free-point q)))
      (free-point p))))

;;;; Events

(deftest event-types
  (check-equal (autowrap:enum-value 'eikonal.sdl2.ffi:sdl-event-type :quit)
               (eikonal.sdl2::get-event-code :quit))
  (check-equal :quit (get-event-type (new-event :quit)))
  (check-equal nil (eikonal.sdl2::get-event-code :definitely-not-an-event))
  (let ((user (register-user-event-type :self-check-event)))
    (check (integerp user))
    (check-equal user (register-user-event-type :self-check-event))
    (check-equal user (eikonal.sdl2::get-event-code :self-check-event))
    (with-sdl-event (ev :self-check-event)
      (check-equal :self-check-event (get-event-type ev)))))

(deftest event-push-poll
  (drain-events)
  (push-event :quit)
  (with-sdl-event (ev)
    (check-equal 1 (next-event ev :poll))
    (check-equal :quit (get-event-type ev))
    (check-equal 0 (next-event ev :poll))))

(deftest user-event-data
  (register-user-event-type :self-check-data)
  (drain-events)
  (push-user-event :self-check-data :the-payload)
  (with-sdl-event (ev)
    (check-equal 1 (next-event ev :poll))
    (check-equal :self-check-data (get-event-type ev))
    (check-equal :the-payload
                 (eikonal.sdl2::get-user-data
                  (plus-c:c-ref ev eikonal.sdl2.ffi:sdl-event :user :code)))))

;;;; Keyboard / mouse

(deftest keyboard
  (check (key-down-p eikonal.sdl2.ffi:+sdl-pressed+))
  (check (key-up-p eikonal.sdl2.ffi:+sdl-released+))
  (check-equal :scancode-a (scancode-symbol (scancode-key-to-value :scancode-a)))
  (check (scancode= (scancode-key-to-value :scancode-a) :scancode-a))
  (check (stringp (scancode-name (scancode-key-to-value :scancode-a))))
  (check (not (keyboard-state-p :scancode-a))))

(deftest mouse
  (check-equal 3 (length (multiple-value-list (mouse-state))))
  (check-equal 3 (length (multiple-value-list (get-global-mouse-state))))
  (check (not (mouse-state-p 1)))
  (check (not (global-mouse-state-p 1))))

;;;; Timers / event loop

(deftest ticks-monotonic
  (let ((a (get-ticks)))
    (delay 5)
    (check (>= (get-ticks) a))))

(deftest event-loop-quit
  (bt:make-thread (lambda () (sleep 0.05) (push-event :quit)) :name "self-check-quitter")
  (let ((quit nil))
    (with-event-loop (:method :poll)
      (:quit () (setf quit t)))
    (check quit)))

(deftest event-loop-fps
  "A paced loop must run far fewer idle iterations than the unpaced busy loop.
The bound is deliberately loose: we only assert that pacing is in effect."
  (let ((idle 0))
    (bt:make-thread (lambda () (sleep 0.2) (push-event :quit)) :name "self-check-pacer")
    (with-event-loop (:method :poll :fps 60)
      (:idle () (incf idle))
      (:quit () t))
    (check (plusp idle))
    (check (< idle 1000))))

;;;; Runner

(defun run-tests ()
  (unless (uiop:getenv "SDL_VIDEODRIVER")
    (setf (uiop:getenv "SDL_VIDEODRIVER") "dummy"))
  (unless (uiop:getenv "SDL_AUDIODRIVER")
    (setf (uiop:getenv "SDL_AUDIODRIVER") "dummy"))
  (setf *passed* 0 *failed* 0)
  (init :video :timer)
  (unwind-protect
       (dolist (test (reverse *tests*))
         (format t "~&--- ~A~%" (car test))
         (handler-case (funcall (cdr test))
           (error (e)
             (incf *failed*)
             (format t "~&  TEST-ERROR ~A: ~A~%" (car test) e))))
    (quit))
  (format t "~&~%~D passed, ~D failed~%" *passed* *failed*)
  (when (plusp *failed*)
    (error "eikonal.sdl2 self-check: ~D failure(s)" *failed*))
  (values *passed* *failed*))
