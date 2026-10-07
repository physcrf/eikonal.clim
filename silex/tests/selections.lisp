(in-package "EIKONAL.SILEX/TESTS")

;;; Constructors
(5am:def-test construct ()
  "Construct a few tests, verify that constructors return correct data types."
  (with-test-port (port sheet)
    (ist (typep ^it 'selection-publish)
      (make-selection-publish sheet 13 '(:object :string)))
    (ist (typep ^it 'selection-publish)
      (make-selection-publish sheet 42 '(:object :string)))
    (ist (typep ^it 'selection-request)
      (make-selection-request sheet '(:object)))
    (ist (typep ^it 'selection-request)
      (make-selection-request sheet '(:string)))
    (ist (typep ^it 'selection-request)
      (make-selection-request sheet '(:object)))
    (ist (typep ^it 'selection-request)
      (make-selection-request sheet '(:string)))))

;;; Publication

(5am:def-test publish+reuse ()
  "Publish, replace publication, try reusing same actions (error)."
  (with-test-port (port sheet)
    (let ((p1 (make-selection-publish sheet "xy" '(:object :string)))
          (p2 (make-selection-publish sheet 1337 '(:object :string))))
      (5am:finishes
        (port-publish-selection port :local-selection p1))
      (5am:finishes
        (port-publish-selection port :local-selection p2))
      (5am:signals selection-publish-error
        (port-publish-selection port :local-selection p1))
      (5am:signals selection-publish-error
        (port-publish-selection port :local-selection p2)))))

;;; Requests

(5am:def-test request+reuse ()
  "Two requests, try reusing same actions (error)."
  (with-test-port (port sheet)
    (let ((r1 (make-selection-request sheet '(:string)))
          (r2 (make-selection-request sheet '(:object))))
      (5am:finishes
        (port-request-selection port :local-selection r1))
      (5am:finishes
        (port-request-selection port :local-selection r2))
      (5am:signals selection-request-error
        (port-request-selection port :local-selection r2))
      (5am:signals selection-request-error
        (port-request-selection port :local-selection r2)))))

;;; Releases

(5am:def-test publish+release ()
  (with-test-port (port sheet)
    (let ((p1 (make-selection-publish sheet "xy" '(:object :string)))
          (p2 (make-selection-publish sheet 1337 '(:object :string))))
      (port-publish-selection port :local-selection p1)
      (port-publish-selection port :local-selection p2)
      ;; Returns NULL, because P2 replaces P1.
      (ist (null ^it)
        (port-release-selection port :local-selection p1))
      (ist (true ^it)
        (port-release-selection port :local-selection p2))
      (ist (null ^it)
        (port-release-selection port :local-selection p2)))))

(5am:def-test request+cancel ()
  (with-test-port (port sheet)
    (let ((r1 (make-selection-request sheet '(:string)))
          (r2 (make-selection-request sheet '(:object))))
      (port-request-selection port :local-selection r1)
      (port-request-selection port :local-selection r2)
      ;; Request for local selection, when nothing is present, returns
      ;; immediately, so there is nothing to cancel.
      (ist (null ^it)
        (port-cancel-selection-request port :local-selection r1))
      (ist (null ^it)
        (port-cancel-selection-request port :local-selection r2)))))
