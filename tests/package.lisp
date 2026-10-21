(cl:defpackage "EIKONAL.CLIM.TESTS" (:nicknames "CLIM-TESTS")
  (:use "EIKONAL.CLIM.LISP" "EIKONAL.CLIM" "CLIME" "FIVEAM")
  (:shadowing-import-from "FIVEAM" "TEST")
  (:import-from "CLIMI"
                "COORDINATE="
                "BASIC-OUTPUT-RECORD"
                "NULL-BOUNDING-RECTANGLE-P")
  (:import-from "CLIMI"
                "DSET" "DREF" "DLET"
                "MAKE-DYNAMIC-VARIABLE" "MAKE-THREAD-LOCAL-VARIABLE"
                "DYNAMIC-VARIABLE-BOUND-P" "DYNAMIC-VARIABLE-MAKUNBOUND"
                "CLASS-WITH-DYNAMIC-SLOTS" "SLOT-DLET"
                "DEFINE-CLASS-WITH-DYNAMIC-SLOTS")
  (:import-from "EIKONAL.CLIM.TEST.UTIL" "FAILS" "COMPILATION-SIGNALS")
  (:export "RUN-TESTS"))

(cl:in-package "EIKONAL.CLIM.TESTS")

(def-suite :eikonal.clim)

(defun run-tests ()
  (run! :eikonal.clim))
