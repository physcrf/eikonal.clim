(in-package "CLIMI")

;;; This file brings together presentation translators and selections.
;;; Translators applicable to selections are called selection translators.
;;; 
;;; The specification enlists predefined formats that should be supported by all
;;; backends: STRING. We treat STRING as an intermediate format.

;;; * -> TARGET-TYPE  -> (find-selection-translators table nil target-type)
;;; SOURCE-TYPE -> *  -> (find-selection-translators table source-type t)
(defun find-selection-translators (table source-type target-type)
  (let* ((all (find-presentation-translators source-type target-type table))
         (sel (remove-if-not (lambda (tr) (typep tr 'selection-translator)) all)))
    (remove-duplicates sel :test #'equals :from-end t)))


;;; selection translator exists: STRING -> FLOAT
;;; selection translator exists: STRING <- INTEGER

;;;
;;; (publish 'integer)
;;;   (see-translated-lisp-formats) 'string
;;;   (see-advertised-wire-formats) "text/plain", "text/utf-8"
;;;

(defmethod port-list-selection-wire-formats ((port basic-port)
                                             (box symbol)
                                             (sheet output-recording-stream)
                                             lisp-format)
  (when (port-selection-format-equal-p port box sheet lisp-format 'string)
    (return-from port-list-selection-wire-formats
      (call-next-method)))
  (let* ((frame (pane-frame sheet))
         (table (frame-command-table frame)))
    (remove-duplicates
     (append (list lisp-format)
             (mapcar #'to-type (find-selection-translators table lisp-format t))
             (call-next-method))
     :test (curry #'port-selection-format-equal-p port box sheet)
     :from-end t)))

(defmethod port-materialize-selection ((port basic-port)
                                       (box symbol)
                                       (sheet output-recording-stream)
                                       lisp-object lisp-format wire-format)
  (when (port-selection-format-equal-p port box sheet wire-format lisp-format)
    (return-from port-materialize-selection
      (values lisp-object lisp-format)))
  (let* ((frame (pane-frame sheet))
         (table (frame-command-table frame))
         (translators (find-selection-translators table lisp-format 'string))
         (presentation (make-instance 'standard-presentation
                                      :object lisp-object
                                      :type lisp-format
                                      :view +textual-view+)))
    (domap (translator translators)
      (when (test-presentation-translator translator presentation 'string
                                          frame sheet nil nil)
        (let ((string (call-presentation-translator translator presentation 'string
                                                    frame nil sheet nil nil)))
          (return-from port-materialize-selection
            (port-materialize-selection port box sheet string 'string wire-format)))))
    (values nil nil)))

;;;
;;; (request 'float)
;;;   (see-advertised-wire-formats) -> "text/plain", "text/utf-8", "xxx", "yyy"
;;;   (see-recognized-wire-formats) -> "text/plain", "text/utf-8"
;;;   (see-acceptable-lisp-formats) -> string
;;;   (see-translated-lisp-formats) -> float
;;; 
;;; (request 'integer)
;;;   (see-advertised-wire-formats) -> "text/plain", "text/utf-8", "xxx", "yyy"
;;;   (see-recognized-wire-formats) -> "text/plain", "text/utf-8"
;;;   (see-acceptable-lisp-formats) -> string
;;;   (see-translated-lisp-formats) ()
;;; 

(defmethod port-list-selection-lisp-formats ((port basic-port)
                                             (box symbol)
                                             (sheet output-recording-stream)
                                             wire-format)
  (let* ((lisp-formats (call-next-method))
         (frame (pane-frame sheet))
         (table (frame-command-table frame)))
    (remove-duplicates
     (append (mappend
              (lambda (lisp-format)
                (mapcar #'from-type (find-selection-translators table lisp-format t)))
              lisp-formats)
             (call-next-method))
     :test (curry #'port-selection-format-equal-p port box sheet)
     :from-end t)))

(defmethod port-internalize-selection ((port basic-port)
                                       (box symbol)
                                       (sheet output-recording-stream)
                                       wire-object wire-format lisp-format)
  (when (port-selection-format-equal-p port box sheet wire-format lisp-format)
    (return-from port-internalize-selection
      (values wire-object lisp-format)))
  (multiple-value-bind (object ptype) (call-next-method)
    (unless ptype
      (return-from port-internalize-selection (values object ptype)))
    (let* ((frame (pane-frame sheet))
           (table (frame-command-table frame))
           (translators (find-selection-translators table nil lisp-format))
           (presentation (make-instance 'standard-presentation
                                        :object object
                                        :type ptype
                                        :view +textual-view+)))
      (domap (translator translators)
        (when (test-presentation-translator translator presentation lisp-format
                                            frame sheet nil nil)
          (return-from port-internalize-selection
            (call-presentation-translator translator presentation lisp-format
                                          frame nil sheet nil nil))))
      (values nil nil))))


