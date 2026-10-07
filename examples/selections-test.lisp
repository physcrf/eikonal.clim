(in-package "EIKONAL.CLIM.DEMO")

(define-application-frame selections-test ()
  ((pasted-elements :initform nil :accessor pasted-elements)
   (selection-box :initform :local-selection :accessor selection-box))
  (:panes (app :application :display-function #'display
               :scroll-bars nil)
          (pas :application :display-function #'display-paste
               :scroll-bars nil))
  (:reinitialize-frames t)
  (:geometry :width 1280 :height 720)
  (:layouts (default (horizontally ()
                       (1/2 app)
                       (1/2 pas))))
  (:pointer-documentation t))

(defmethod display ((frame selections-test) stream)
  (flet ((present-1 (object ptype)
           (surrounding-output-with-border (stream)
             (format stream "Ptype: ~s~%" ptype)
             (format stream "Wire formats: ~s~%"
                     (climi::port-list-selection-wire-formats (port stream)
                                                              (selection-box frame)
                                                              stream
                                                              ptype))
             (with-room-for-graphics (stream :first-quadrant nil)
               (present* object stream :type ptype :single-box t)))
           (fresh-line stream)))
    (present-1 "example string" 'string)
    (present-1 "Short text (chrzęść Mårt)." 'string)
    (present-1 (format nil "This whole text is a string: ~{~R~^, ~}."
                       (alexandria:iota 8 :start 42 :step 6))
               'string)
    (present-1 42 'integer)
    (present-1 31337 'float)
    (present-1 (make-instance 'image) 'image)
    (present-1 (make-instance 'image :caption "Figure 1: Glider.") 'figure)
    (format stream " ")))

(defun display-paste (frame stream)
  (with-output-as-presentation (stream (selection-box frame) 'current-box)
    (format stream "Selection box ~s.~%~%" (selection-box frame)))
  (flet ((present-1 (object ptype requested-ptype)
           (surrounding-output-with-border (stream)
             (format stream "Requested ptype: ~s~%" requested-ptype)
             (format stream "Received ptype: ~s~%" ptype)
             (format stream "Lisp formats: ~s~%"
                     (climi::port-list-selection-lisp-formats (port stream)
                                                              (selection-box frame)
                                                              stream
                                                              requested-ptype))
             (with-drawing-options (stream :ink (if object +red+ +blue+))
               (if object
                   (progn
                     (format stream "~s~%" object)
                     (with-room-for-graphics (stream :first-quadrant nil)
                       (present* object stream :type requested-ptype :single-box t
                                               :sensitive nil)))
                   (format stream "(nothing)"))))
           (fresh-line stream)))
    (loop for (object ptype requested-ptype) in (pasted-elements frame)
          do (present-1 object ptype requested-ptype)))
  (format stream " "))

(define-selections-test-command (com-paste :menu t :keystroke (#\v :control))
    ()
  (with-application-frame (frame)
    (let ((stream (find-pane-named frame 'pas)))
      (setf (pasted-elements frame)
            (loop for requested-ptype in '(t
                                           string
                                           integer
                                           float
                                           image
                                           figure
                                           )
                  collect (multiple-value-bind (object ptype)
                              (request-selection stream
                                                 (selection-box frame)
                                                 requested-ptype
                                                 :timeout 0.1 :errorp nil)
                            (list object ptype requested-ptype)))))))

(define-presentation-type current-box ())

(defun accept-popup (default)
  (let ((view (make-instance 'climi::pop-up-menu-view)))
    (accept '(completion (:clipboard :primary :secondary :local-selection))
            :default default
            :view view :prompt nil)))

(define-presentation-action act-change-box
    (current-box nil selections-test)
    (object)
  (with-application-frame (frame)
    (let ((result (accept-popup object)))
      (when result
        (setf (selection-box frame) result)
        (redisplay-frame-panes frame)))))

(define-presentation-to-command-translator act-paste-box
    (blank-area com-paste selections-test :gesture nil :menu t)
    (object)
  `())

(defclass image ()
  ((image :initform (make-pattern-from-bitmap-file
                     (merge-pathnames
                      #p"images/glider.png"
                      (asdf:system-source-directory :clim-examples)))
          :reader pattern)
   (caption :initform nil :initarg :caption :reader caption)))

(define-presentation-type image ())
(define-presentation-type figure ())

(define-presentation-method present (object (type image) stream view &key)
  (ignore-errors (draw-design stream (pattern object))))

(define-presentation-method present (object (type figure) stream view &key)
  (ignore-errors
   (draw-design stream (pattern object))
   (draw-text* stream (caption object) 0 105 :align-y :top :text-size :small)))

(macrolet ((defcopy (name type)
             `(define-presentation-action ,name
                  (,type nil selections-test :gesture :select)
                  (object)
                (with-application-frame (frame)
                  (let ((stream (frame-standard-output frame))
                        (box (selection-box frame)))
                    (publish-selection stream box object ',type))))))
  (defcopy copy-integer integer)
  (defcopy copy-string string)
  (defcopy copy-figure figure)
  (defcopy copy-image image)
  (defcopy copy-float float))

(define-selection-translator int->float
    (integer float global-command-table) (object)
  (coerce object 'float))

(define-selection-translator figure->int
    (figure integer global-command-table) (object)
  (values 31337 'integer))

(define-selection-translator image->int
    (image integer global-command-table) (object)
  42)

(define-selection-translator int->string
    (integer string global-command-table) (object)
  (format nil "~d" object))

;;; this selection translator shows how to add testers to translators.
(defun test--string->int (obj &rest args)
  (declare (ignore args))
  (parse-integer obj :junk-allowed t))

(define-selection-translator string->int
    (string integer global-command-table :tester test--string->int) (object)
  (values (parse-integer object :junk-allowed t) 'integer))

(define-selection-translator figure->string
    (figure string global-command-table) (object)
  (caption object))

(define-selection-translator figure->image
    (figure image global-command-table) (object)
  object)

;; (find-application-frame 'selections-test)

;; (climi::find-selection-translators (find-command-table 'selections-test)
;;                                    'integer t)
