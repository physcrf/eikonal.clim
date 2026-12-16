(in-package #:eikonal.clim.sdl3.bindings)

(defvar *user-event-types* (make-hash-table))
(defvar *user-event-codes* (make-hash-table))
(defvar *user-events* (make-hash-table))
;; ADD-USER-DATA may run on another thread while the event loop reads/frees it.
(defvar *user-events-lock*
  (bordeaux-threads:make-lock "eikonal.clim.sdl3 user events"))
(defvar *user-event-id* 0)

(defun free-event (event)
  (foreign-free (autowrap:ptr event))
  (autowrap:invalidate event))

(defun %build-event-type-tables ()
  "Walk the foreign SDL_EventType enum once."
  (let ((enum-values (autowrap:foreign-enum-values
                      (autowrap:find-type 'eikonal.clim.sdl3.ffi:sdl-event-type)))
        (to-code (make-hash-table :test #'eq))
        (to-keyword (make-hash-table)))
    (dolist (pair enum-values)
      (let ((key (car pair))
            (code (cdr pair)))
        (unless (nth-value 1 (gethash key to-code))
          (setf (gethash key to-code) code))
        (unless (nth-value 1 (gethash code to-keyword))
          (setf (gethash code to-keyword) key))))
    (values to-code to-keyword)))

(defvar *event-keyword->code* nil)
(defvar *event-code->keyword* nil)
(multiple-value-setq (*event-keyword->code* *event-code->keyword*)
  (%build-event-type-tables))

(defun get-event-code (event-type)
  (multiple-value-bind (user-event-code is-user-event)
      (gethash event-type *user-event-codes*)
    (if is-user-event
        user-event-code
        (gethash event-type *event-keyword->code*))))

(defun get-event-type (event)
  (c-let ((event eikonal.clim.sdl3.ffi:sdl-event :from event))
    (let ((type (event :type)))
      (multiple-value-bind (user-event-type is-user-event)
          (gethash type *user-event-types*)
        (if is-user-event
            user-event-type
            (or (gethash type *event-code->keyword*) type))))))

(defun user-event-type-p (event-type)
  (nth-value 1 (gethash event-type *user-event-codes*)))

(defun register-user-event-type (user-event-type)
  "Register USER-EVENT-TYPE and return its SDL event code."
  (unless (keywordp user-event-type)
    (error "Event types must be given as keywords"))
  (multiple-value-bind (event-type-code event-type-found)
      (gethash user-event-type *user-event-codes*)
    (if event-type-found
        event-type-code
        (let ((new-event-code (sdl-register-events 1)))
          (if (plusp new-event-code)
              (progn
                (setf (gethash user-event-type *user-event-codes*) new-event-code)
                (setf (gethash new-event-code *user-event-types*) user-event-type)
                new-event-code)
              (error "Failed to register new user-event type: ~a" user-event-type))))))

(defun new-event (&optional (event-type :first))
  (c-let ((event eikonal.clim.sdl3.ffi:sdl-event))
    (setf (event :type) (or (get-event-code event-type) 0))
    event))

(defmacro with-sdl-event ((event &optional (event-type :first)) &body body)
  "Allocate and automatically free an SDL event struct."
  `(c-let ((,event eikonal.clim.sdl3.ffi:sdl-event :from (new-event ,event-type)))
     (unwind-protect (progn ,@body)
       (free-event ,event))))

(defun add-user-data (user-data)
  (bordeaux-threads:with-lock-held (*user-events-lock*)
    (let ((event-id (incf *user-event-id*)))
      (setf (gethash event-id *user-events*) user-data)
      event-id)))

(defun free-user-data (event-id)
  (bordeaux-threads:with-lock-held (*user-events-lock*)
    (remhash event-id *user-events*)))

(defun get-user-data (event-id)
  "Return the user data attached to EVENT-ID."
  (bordeaux-threads:with-lock-held (*user-events-lock*)
    (gethash event-id *user-events*)))

(defun push-event (event)
  "Push an SDL event into the queue."
  (etypecase event
    (symbol
     (with-sdl-event (ev event)
       (check-true (sdl-push-event ev))))
    (eikonal.clim.sdl3.ffi:sdl-event
     (check-true (sdl-push-event event)))))

(defun push-user-event (user-event &optional user-data)
  "Allocate and push a user event carrying USER-DATA."
  (if (user-event-type-p user-event)
      (with-sdl-event (event user-event)
        (let ((event-id (add-user-data user-data)))
          (setf (event :user :code) event-id)
          (push-event event)))
      (error "Not a known user-event type")))

(defun push-quit-event ()
  (push-event :quit))

(defun next-event (event &optional (method :poll) timeout)
  "Read an event with :POLL or :WAIT."
  (case method
    (:poll (sdl-poll-event event))
    (:wait
     (if timeout
         (sdl-wait-event-timeout event timeout)
         (sdl-wait-event event)))
    (:wait-with-timeout
     (sdl-wait-event-timeout event (or timeout 0)))
    (otherwise (error "Event method must be :poll or :wait"))))
