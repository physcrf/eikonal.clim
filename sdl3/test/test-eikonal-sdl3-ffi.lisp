;;;; Headless self-check for eikonal.clim.sdl3.ffi.
;;;;
;;;; Run with:
;;;;   SDL_VIDEODRIVER=offscreen sbcl --non-interactive \
;;;;     --eval '(asdf:test-system "eikonal.clim.sdl3.ffi/test")'

(defpackage #:eikonal.clim.sdl3.ffi.test
  (:use #:cl
        #:eikonal.clim.sdl3.ffi
        #:eikonal.clim.sdl3.ffi.functions
        #:eikonal.clim.sdl3.bindings)
  (:export #:run-tests))

(in-package #:eikonal.clim.sdl3.ffi.test)

(defvar *passed* 0)
(defvar *failed* 0)
(defvar *tests* nil)

(defmacro deftest (name &body body)
  `(eval-when (:load-toplevel :execute)
     (setf *tests* (remove ,(string name) *tests* :key #'car :test #'string=))
     (push (cons ,(string name) (lambda () ,@body)) *tests*)))

(defmacro check (form)
  (let ((value (gensym "VALUE")))
    `(handler-case
         (let ((,value ,form))
           (if ,value
               (progn (incf *passed*) t)
               (progn (incf *failed*)
                      (format t "~&  FAIL ~S~%" ',form)
                      nil)))
       (error (condition)
         (incf *failed*)
         (format t "~&  ERROR ~S~%    ~A~%" ',form condition)
         nil))))

(defmacro check-equal (expected form)
  (let ((got (gensym "GOT"))
        (want (gensym "WANT")))
    `(handler-case
         (let ((,got ,form) (,want ,expected))
           (if (equalp ,got ,want)
               (progn (incf *passed*) t)
               (progn (incf *failed*)
                      (format t "~&  FAIL ~S~%    expected ~S~%    got      ~S~%"
                              ',form ,want ,got)
                      nil)))
       (error (condition)
         (incf *failed*)
         (format t "~&  ERROR ~S~%    ~A~%" ',form condition)
         nil))))

(defmacro check-error (form)
  `(handler-case
       (progn ,form
              (incf *failed*)
              (format t "~&  FAIL (expected an error) ~S~%" ',form)
              nil)
     (error () (incf *passed*) t)))

(defun drain-events ()
  "Discard everything currently on the SDL event queue."
  (with-sdl-event (event)
    (loop :while (plusp (next-event event :poll)))))

;;;; Core

(deftest version-and-platform
  (check (integerp (sdl-get-version)))
  (check (stringp (sdl-get-platform)))
  (check (plusp (sdl-get-num-logical-cpu-cores)))
  (check (plusp (sdl-was-init +sdl-init-video+))))

(deftest init-flags
  (check (sdl-true-p 1))
  (check (not (sdl-true-p 0)))
  (check (plusp (sdl-was-init +sdl-init-video+))))

(deftest hints
  (check (sdl-true-p (sdl-set-hint "eikonal.test.hint" "1")))
  (check-equal "1" (sdl-get-hint "eikonal.test.hint")))

;;;; Video

(deftest window
  (let ((window (sdl-create-window "self-check" 320 240 +sdl-window-hidden+)))
    (check (not (autowrap:wrapper-null-p window)))
    (unwind-protect
         (progn
           (check-equal "self-check" (sdl-get-window-title window))
           (plus-c:c-with ((width :int) (height :int))
             (check (sdl-true-p
                     (sdl-get-window-size window (width plus-c:&) (height plus-c:&))))
             (check-equal '(320 240) (list width height)))
           (check (plusp (sdl-get-window-id window)))
           (check (not (zerop (logand (sdl-get-window-flags window)
                                      +sdl-window-hidden+)))))
      (sdl-destroy-window window))))

;;;; Surfaces

(deftest surface
  (let ((surface (sdl-create-surface 4 4 +sdl-pixelformat-argb8888+)))
    (check (not (autowrap:wrapper-null-p surface)))
    (unwind-protect
         (progn
           (check-equal 4 (surface-width surface))
           (check-equal 4 (surface-height surface))
           (check (plusp (surface-pitch surface)))
           (check-equal +sdl-pixelformat-argb8888+ (surface-format surface))
           (check (not (cffi:null-pointer-p (surface-pixels surface))))
           (check (sdl-true-p (sdl-lock-surface surface)))
           (unwind-protect
                (check (sdl-true-p
                        (sdl-fill-surface-rect
                         surface (make-rect 0 0 2 2) #xFFFFFFFF)))
             (sdl-unlock-surface surface)))
      (sdl-destroy-surface surface))))

;;;; Rectangles

(deftest rect
  (let ((rect (make-rect 1 2 3 4)))
    (check-equal 1 (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :x))
    (check-equal 2 (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :y))
    (check-equal 3 (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :w))
    (check-equal 4 (plus-c:c-ref rect eikonal.clim.sdl3.ffi:sdl-rect :h))))

;;;; Events

(deftest event-types
  (check-equal (autowrap:enum-value 'eikonal.clim.sdl3.ffi:sdl-event-type :quit)
               (eikonal.clim.sdl3.bindings::get-event-code :quit))
  (with-sdl-event (event :quit)
    (check-equal :quit (get-event-type event)))
  (check-equal nil (eikonal.clim.sdl3.bindings::get-event-code :definitely-not-an-event))
  (let ((user (register-user-event-type :self-check-event)))
    (check (integerp user))
    (check-equal user (register-user-event-type :self-check-event))
    (check-equal user (eikonal.clim.sdl3.bindings::get-event-code :self-check-event))
    (with-sdl-event (event :self-check-event)
      (check-equal :self-check-event (get-event-type event)))))

(deftest event-push-poll
  (drain-events)
  (push-event :quit)
  (with-sdl-event (event)
    (check-equal 1 (next-event event :poll))
    (check-equal :quit (get-event-type event))
    (check-equal 0 (next-event event :poll))))

(deftest user-event-data
  (register-user-event-type :self-check-data)
  (drain-events)
  (push-user-event :self-check-data :the-payload)
  (with-sdl-event (event)
    (check-equal 1 (next-event event :poll))
    (check-equal :self-check-data (get-event-type event))
    (check-equal :the-payload
                 (eikonal.clim.sdl3.bindings::get-user-data
                  (plus-c:c-ref event eikonal.clim.sdl3.ffi:sdl-event :user :code)))))

;;;; Keyboard / timers

(deftest keyboard
  (check-equal :a (scancode-symbol (scancode-key-to-value :a)))
  (check (scancode= (scancode-key-to-value :a) :a))
  (check (stringp (get-key-name (get-key-from-scancode
                                 (scancode-key-to-value :a) 0 1)))))

(deftest ticks-monotonic
  (let ((before (sdl-get-ticks)))
    (sdl-delay 5)
    (check (>= (sdl-get-ticks) before))))

;;;; Runner

(defun run-tests ()
  (unless (uiop:getenv "SDL_VIDEODRIVER")
    (setf (uiop:getenv "SDL_VIDEODRIVER") "dummy"))
  (unless (uiop:getenv "SDL_AUDIODRIVER")
    (setf (uiop:getenv "SDL_AUDIODRIVER") "dummy"))
  (setf *passed* 0 *failed* 0)
  (let ((initialized (sdl-true-p (sdl-init +sdl-init-video+))))
    (unless initialized
      (format t "~&SDL3 init failed: ~a~%" (sdl-get-error)))
    (unwind-protect
         (when initialized
           (dolist (test (reverse *tests*))
             (format t "~&--- ~A~%" (car test))
             (handler-case (funcall (cdr test))
               (error (condition)
                 (incf *failed*)
                 (format t "~&  TEST-ERROR ~A: ~A~%" (car test) condition)))))
      (when initialized
        (sdl-quit)))
    (format t "~&~%~D passed, ~D failed~%" *passed* *failed*)
    (when (plusp *failed*)
      (error "eikonal.clim.sdl3.ffi self-check: ~D failure(s)" *failed*))
    (values *passed* *failed*)))
