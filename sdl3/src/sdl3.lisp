(in-package #:eikonal.clim.sdl3.bindings)

;;; The committed spec is generated from SDL 3.4.2 headers. SDL_GetVersion may
;;; be called before SDL_Init, so guard against loading an older library.
(let* ((version (sdl-get-version))
       (major (floor version 1000000))
       (minor (mod (floor version 1000) 1000))
       (patch (mod version 1000)))
  (when (< version 3004002)
    (error "eikonal.clim.sdl3.ffi needs SDL >= 3.4.2, but libSDL3 is ~d.~d.~d."
           major minor patch)))

(define-condition sdl-error (error)
  ((string :initarg :string :initform nil :accessor sdl-error-string))
  (:report (lambda (condition stream)
             (with-slots (string) condition
               (format stream "SDL Error: ~A" string)))))

(define-condition sdl-rc-error (sdl-error)
  ((code :initarg :rc :initform nil :accessor sdl-error-code))
  (:report (lambda (condition stream)
             (with-slots (code string) condition
               (format stream "SDL Error (~A): ~A" code string)))))

(declaim (inline sdl-true-p))
(defun sdl-true-p (value)
  "Return true when VALUE is a true SDL3 bool/nonzero value."
  (not (zerop value)))

(defmacro check-true (form)
  "Evaluate FORM and signal an error unless the result is true."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,form))
       (unless (sdl-true-p ,value)
         (error 'sdl-rc-error :rc ,value :string (sdl-get-error)))
       ,value)))

(defmacro check-nonzero (form)
  "Evaluate FORM and signal an error when the result is zero."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,form))
       (when (zerop ,value)
         (error 'sdl-rc-error :rc ,value :string (sdl-get-error)))
       ,value)))

(defmacro check-nullptr (form)
  "Evaluate FORM and signal an error when it is a null pointer."
  (let ((wrapper (gensym "WRAPPER")))
    `(let ((,wrapper ,form))
       (if (null-pointer-p (autowrap:ptr ,wrapper))
           (error 'sdl-error :string (sdl-get-error))
           ,wrapper))))

(defmacro check-nil (form)
  "Evaluate FORM and signal an error when it returns NIL."
  (let ((value (gensym "VALUE")))
    `(let ((,value ,form))
       (if (null ,value)
           (error 'sdl-error :string (sdl-get-error))
           ,value))))
