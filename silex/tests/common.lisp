(defpackage "EIKONAL.SILEX/TESTS" (:nicknames "SILEX/TESTS")
  (:use "EIKONAL.CLIM.LISP" "EIKONAL.CLIM" "EIKONAL.CLIM.EXTENSIONS"))
(in-package "EIKONAL.SILEX/TESTS")

(5am:in-suite* "silex")

(defun run-tests ()
  (5am:run 5am::*suite*))

(defmacro ist (test &body body)
  (when (constantp test)
    (setf test `(not (null ,test))))
  `(let ((^it (progn ,@body)))
     (5am:is ,test)
     ^it))

;; (defmacro ev (form event-type)
;;   `(let ((^it ,form))
;;      (assert ,test)
;;      ^it))

(defun true (x)
  (not (null x)))


;;; This special-tailored sheet is used to test event flow. We mute all output.
;;; Tests are executed against the null backend so they can run headless.

(defclass test-sheet (;; only input
                      standard-sheet-input-mixin
                      sheet-mute-repainting-mixin
                      sheet-mute-output-mixin
                      ;; normal scaffolding
                      sheet-identity-transformation-mixin
                      sheet-parent-mixin
                      sheet-leaf-mixin
                      top-level-sheet-mixin
                      mirrored-sheet-mixin
                      basic-sheet)
  ())

(defmacro with-test-port ((port-var sheet-var) &body body)
  `(flet ((open-sheet (port)
            (let ((sheet (make-instance 'test-sheet))
                  (graft (find-graft :port port)))
              (sheet-adopt-child graft sheet)
              (climb:enable-mirror port sheet)
              sheet))
          (kill-sheet (sheet)
            (sheet-disown-child (graft sheet) sheet)))
     (let* ((,port-var (eikonal.clim:find-port :server-path '(:null)))
            (,sheet-var (open-sheet ,port-var)))
       (unwind-protect (progn ,@body)
         (kill-sheet ,sheet-var)
         (destroy-port ,port-var)))))
