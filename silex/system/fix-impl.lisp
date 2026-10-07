;;; -*- Mode: Lisp; Package: User -*-

(in-package "CL-USER")

#+excl
(progn
  ;; Needed to keep ACL from issuing warnings about toplevel (shadow ...) forms
  (setq comp:*cltl1-compile-file-toplevel-compatibility-p* nil)
  (eval-when (:compile-toplevel :load-toplevel :execute)
    (require :loop)))

#+clisp
(ext:without-package-lock ("GRAY" "COMMON-LISP")
  ;; CLIM expects INPUT-STREAM-P to be a generic function.
  (unless (typep #'input-stream-p 'generic-function)
    (let ((sym (intern "ORIGINAL-INPUT-STREAM-P" (find-package :gray))))
      (setf (fdefinition sym) #'input-stream-p)
      (fmakunbound 'input-stream-p)
      (defgeneric input-stream-p (stream)
        (:method ((stream stream))
          (funcall (fdefinition sym) stream)))))

  ;; CLIM expects OUTPUT-STREAM-P to be a generic function.
  (unless (typep #'output-stream-p 'generic-function)
    (let ((sym (intern "ORIGINAL-OUTPUT-STREAM-P" (find-package :gray))))
      (setf (fdefinition sym) #'output-stream-p)
      (fmakunbound 'output-stream-p)
      (defgeneric output-stream-p (stream)
        (:method ((stream stream))
          (funcall (fdefinition sym) stream))))))

#+sbcl
(progn
  ;; Needed to keep SBCL from issuing warnings about &OPTIONAL and &KEY in the
  ;; same lambda list. We use internal symbol, so wrap it in ignore-errors.
  (let ((sym (find-symbol "&OPTIONAL-AND-&KEY-IN-LAMBDA-LIST" "SB-KERNEL")))
    (unless (subtypep sym sb-ext:*muffled-warnings*)
      (setf sb-ext:*muffled-warnings*
            `(or ,sb-ext:*muffled-warnings* ,sym)))))
