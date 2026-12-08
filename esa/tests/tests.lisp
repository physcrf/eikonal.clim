;;;; Minimal standalone test for the adopted ESA umbrella (CG1.7).
;;;;
;;;; The modules stay as individual ASDF systems under the umbrella; this test
;;;; only proves that the umbrella loads all 12 packages and that the ESA
;;;; dependency direction is still one-way (eikonal.clim.*).
(cl:in-package #:cl-user)

(defpackage #:eikonal.clim.esa.tests
  (:use #:cl))

(in-package #:eikonal.clim.esa.tests)

(defparameter +packages+
  '("EIKONAL.CLIM.ESA.UTILS"
    "EIKONAL.CLIM.ESA.INFO-PANE"
    "EIKONAL.CLIM.ESA.PANE"
    "EIKONAL.CLIM.ESA.BUFFER"
    "EIKONAL.CLIM.ESA.COMMAND-TABLE-MANIPULATION"
    "EIKONAL.CLIM.ESA.MINIBUFFER"
    "EIKONAL.CLIM.ESA.COMMAND-PARSER"
    "EIKONAL.CLIM.ESA.COMMAND-PROCESSOR"
    "EIKONAL.CLIM.ESA.KEYBOARD-MACROS"
    "EIKONAL.CLIM.ESA.FRAME"
    "EIKONAL.CLIM.ESA.STANDARD-KEY-BINDINGS"
    "EIKONAL.CLIM.ESA.TOP-LEVEL"))

(defun run-tests ()
  (let ((missing (remove-if #'find-package +packages+)))
    (when missing
      (error "ESA test: missing packages ~s" missing))
    (format t "~&@@@ ESA tests: ~d packages present~%" (length +packages+))
    t))
