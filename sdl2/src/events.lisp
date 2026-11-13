(in-package #:eikonal.sdl2)

(declaim (inline get-event-type))

(defvar *user-event-types* (make-hash-table))
(defvar *user-event-codes* (make-hash-table))
(defvar *user-events* (make-hash-table))
;; ADD-USER-DATA 从任意推事件的线程跑，事件循环的 GET/FREE 在另一条线程；
;; SBCL 的 hash table 并发写会报 "Unsafe concurrent operations on ... detected"。
(defvar *user-events-lock*
  (bordeaux-threads:make-lock "eikonal.sdl2 user events"))
(defun make-user-event-id ()
  "Foreign SDL_ATOMIC_T used as the user-event id counter."
  (c-let ((new-atomic eikonal.sdl2.ffi:sdl-atomic-t))
    (setf (new-atomic :value) 0)
    new-atomic))

(defvar *user-event-id* (make-user-event-id))

#+sbcl
(defun reinitialize-user-event-id ()
  "Reallocate *USER-EVENT-ID* after restoring a dumped core.

SAVE-LISP-AND-DIE does not carry the foreign heap: the SDL_ATOMIC_T the old
value points at is gone, and the first PUSH-USER-EVENT (SDL_AtomicAdd) writes
into unmapped memory -- SB-SYS:MEMORY-FAULT-ERROR.  SBCL runs *INIT-HOOKS*
right after core load, before --eval/--load, which is exactly the window we
need."
  (setf *user-event-id* (make-user-event-id)))

#+sbcl
(pushnew 'reinitialize-user-event-id sb-ext:*init-hooks*)

(defvar *event-loop* nil)

(defun new-event (&optional (event-type :firstevent))
  (c-let ((event eikonal.sdl2.ffi:sdl-event))
    (setf (event :type) (get-event-code event-type))
    event))

(defun free-event (event)
  (foreign-free (ptr event))
  (invalidate event))

(defun register-user-event-type (user-event-type)
  "Register a new sdl event-type if it doesn't already exist"
  (when (not (keywordp user-event-type))
    (error "Event types must be given as keywords"))
  (multiple-value-bind (event-type-code event-type-found)
      (gethash user-event-type *user-event-codes*)
    (if event-type-found
        event-type-code
        (let ((new-event-code (eikonal.sdl2.ffi.functions::sdl-register-events 1)))
          (if (not (= new-event-code 4294967295))
              (progn
                (setf (gethash user-event-type *user-event-codes*) new-event-code)
                (setf (gethash new-event-code *user-event-types*) user-event-type)
                new-event-code)
              (error (format nil "Failed to register new user-event type: ~a" user-event-type)))))))

(defmacro with-sdl-event ((event &optional (event-type :firstevent)) &body body)
  "Allocate and automatically free an sdl event struct."
  `(c-let ((,event eikonal.sdl2.ffi:sdl-event :from (new-event ,event-type)))
     (unwind-protect (progn ,@body)
       (free-event ,event))))

(defun add-user-data (user-data)
  (bordeaux-threads:with-lock-held (*user-events-lock*)
    (let* ((event-id (sdl-atomic-add *user-event-id* 1))
           (id-in-use (nth-value 1 (gethash event-id *user-events*))))
      (when id-in-use
        (error "Event ID already in use"))
      (setf (gethash event-id *user-events*) user-data)
      event-id)))

(defun free-user-data (event-id)
  (bordeaux-threads:with-lock-held (*user-events-lock*)
    (remhash event-id *user-events*)))

(defun get-user-data (event-id)
  "Returns the user-data attached to an event-id and if the event-id was found"
  (bordeaux-threads:with-lock-held (*user-events-lock*)
    (gethash event-id *user-events*)))

(defun %build-event-type-tables ()
  "Walk the foreign SDL_EventType enum once and return two hash tables: one
mapping keyword -> numeric code and one mapping numeric code -> keyword.  Doing
this at load time keeps GET-EVENT-CODE / GET-EVENT-TYPE from walking the enum's
association list on every event."
  (let ((enum-values (autowrap:foreign-enum-values
                      (autowrap:find-type 'eikonal.sdl2.ffi:sdl-event-type)))
        (to-code (make-hash-table :test #'eq))
        (to-keyword (make-hash-table)))
    (dolist (pair enum-values)
      (let ((key (car pair))
            (code (cdr pair)))
        ;; First definition wins, matching AUTOWRAP:ENUM-KEY / ENUM-VALUE.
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
  (multiple-value-bind (user-event-code is-user-event) (gethash event-type *user-event-codes*)
    (cond
      (is-user-event
       user-event-code)
      ((eq :lisp-message event-type)
       *lisp-message-event*)
      (t
       (gethash event-type *event-keyword->code*)))))

(defun get-event-type (event)
  (c-let ((event eikonal.sdl2.ffi:sdl-event :from event))
    (let ((type (event :type)))
      (multiple-value-bind (user-event-type is-user-event) (gethash type *user-event-types*)
        (cond
          (is-user-event
           user-event-type)
          ((eq type *lisp-message-event*)
           :lisp-message)
          (t
           (or (gethash type *event-code->keyword*)
               type)))))))

(defun user-event-type-p (event-type)
  (nth-value 1 (gethash event-type *user-event-codes*)))

(defun pump-events ()
  (sdl-pump-events))

(defun push-event (event)
  "Allocates a new sdl event struct of the specified type and pushes it into the queue."
  (etypecase event
    (symbol
     (with-sdl-event (ev event)
       (setf (ev :type) (get-event-code event))
       (check-rc (sdl-push-event ev))))
    (eikonal.sdl2.ffi:sdl-event
     (check-rc (sdl-push-event event)))
    (eikonal.sdl2.ffi:sdl-user-event
     (check-rc (sdl-push-event event)))))

(defun push-user-event (user-event &optional user-data)
  "Allocates a new user-defined sdl event struct of the specified type and pushes it into the queue.
Stores the optional user-data in eikonal.sdl2::*user-events*"
  (if (user-event-type-p user-event)
      (with-sdl-event (event user-event)
        (let ((event-id (add-user-data user-data)))
          (setf (event :user :code) event-id)
          (push-event event)))
      (error "Not a known user-event type")))

(defun push-quit-event ()
  (push-event :quit))

(defun next-event (event &optional (method :poll) timeout)
  "Method can be either :poll, :wait. If :wait is used, `TIMEOUT` may be specified."
  (case method
    (:poll (sdl-poll-event event))
    (:wait
     (if timeout
         (sdl-wait-event-timeout event timeout)
         (sdl-wait-event event)))
    (:wait-with-timeout
     (sdl-wait-event-timeout event (or timeout 0)))
    (otherwise (error "Event method must be :poll or :wait"))))

(defun expand-idle-handler (event-handlers)
  (remove nil (mapcar #'(lambda (handler)
                          (cond ((eq (first handler) :idle)
                                 `(progn ,@(rest (rest handler))))))
                      event-handlers)))

(defun expand-quit-handler (sdl-event forms quit)
  (declare (ignore sdl-event))
  `(:quit (setf ,quit (funcall #'(lambda () ,@forms)))))

(defparameter *event-type-to-accessor*
  '((:controlleraxismotion . :caxis)
    (:controllerbuttondown . :cbutton)
    (:controllerbuttonup . :cbutton)
    (:controllerdeviceadded . :cdevice)
    (:controllerdeviceremapped . :cdevice)
    (:controllerdeviceremoved . :cdevice)
    (:dollargesture . :dgesture)
    (:dropfile . :drop)
    (:fingermotion . :tfinger)
    (:fingerdown . :tfinger)
    (:fingerup . :tfinger)
    (:joyaxismotion . :jaxis)
    (:joyballmotion . :jball)
    (:joybuttondown . :jbutton)
    (:joybuttonup . :jbutton)
    (:joydeviceadded . :jdevice)
    (:joydeviceremoved . :jdevice)
    (:joyhatmotion . :jhat)
    (:keydown . :key)
    (:keyup . :key)
    (:mousebuttondown . :button)
    (:mousebuttonup . :button)
    (:mousemotion . :motion)
    (:mousewheel . :wheel)
    (:multigesture . :mgesture)
    (:syswmevent . :syswm)
    (:textediting . :edit)
    (:textinput . :text)
    (:userevent . :user)
    (:lisp-message . :user)
    (:windowevent . :window)))

(defun unpack-event-params (event-var event-type params)
  (mapcar (lambda (param)
            (let ((keyword (first param))
                  (binding (second param))
                  (ref (or (cdr (assoc event-type *event-type-to-accessor*))
                           :user)))
              (if (eql keyword :user-data)
                  `(,binding (get-user-data (c-ref ,event-var eikonal.sdl2.ffi:sdl-event ,ref :code)))
                  (if (and (or (eql ref :text) (eql ref :edit)) (eql keyword :text))
                      `(,binding (c-ref ,event-var eikonal.sdl2.ffi:sdl-event ,ref ,keyword string))
                      `(,binding (c-ref ,event-var eikonal.sdl2.ffi:sdl-event ,ref ,keyword))))))
          params))

(defun expand-handler (sdl-event event-type params forms)
  (let ((parameter-pairs nil))
    (do ((keyword params (if (cdr keyword)
                             (cddr keyword)
                             nil)))
        ((null keyword))
      (push (list (first keyword) (second keyword)) parameter-pairs))
    `(,event-type
      (let (,@(unpack-event-params sdl-event
                                   event-type
                                   (nreverse parameter-pairs)))
        ,@forms))))

(defmacro with-event-loop ((&key background (method :poll) (timeout nil) fps recursive)
                           &body event-handlers)
  "Run an SDL2 event loop.

METHOD is :poll or :wait.  FPS, when given, is a target frame rate: each
iteration runs the event handlers and the :IDLE handler once and then sleeps
whatever is left of the 1/FPS second frame budget.  Without FPS a :poll loop
spins as fast as it can (letting vsync pace rendering); with FPS the loop is
paced from Lisp instead."
  (let ((quit (gensym "QUIT-"))
        (sdl-event (gensym "SDL-EVENT-"))
        (sdl-event-type (gensym "SDL-EVENT-TYPE"))
        (sdl-event-id (gensym "SDL-EVENT-ID"))
        (idle-func (gensym "IDLE-FUNC-"))
        (rc (gensym "RC-"))
        (frame-ms (gensym "FRAME-MS-"))
        (frame-start (gensym "FRAME-START-"))
        (frame-elapsed (gensym "FRAME-ELAPSED-")))
    `(when (or ,recursive (not *event-loop*))
       (setf *event-loop* t)
       (in-main-thread (:background ,background)
         (let ((,quit nil)
               (,idle-func nil)
               (,frame-ms (and ,fps (max 1 (round 1000 ,fps)))))
           (unwind-protect
                (with-sdl-event (,sdl-event)
                  (setf ,idle-func #'(lambda () ,@(expand-idle-handler event-handlers)))
                  (progn ,@(cddr (find :initialize event-handlers :key #'first)))
                  (loop :until ,quit
                        :do (let ((,frame-start (and ,frame-ms (sdl-get-ticks))))
                              (loop :as ,rc = (next-event ,sdl-event ,method ,timeout)
                                    ,@(if (eq :poll method)
                                          `(:until (= 0 ,rc))
                                          `(:until ,quit))
                                    :do (let* ((,sdl-event-type (get-event-type ,sdl-event))
                                               (,sdl-event-id (and (user-event-type-p ,sdl-event-type)
                                                                   (,sdl-event :user :code))))
                                          (case ,sdl-event-type
                                            (:lisp-message () (get-and-handle-messages))
                                            ,@(loop :for (type params . forms) :in event-handlers
                                                    :collect
                                                    (if (eq :quit type)
                                                        (expand-quit-handler sdl-event forms quit)
                                                        (expand-handler sdl-event type params forms))
                                                      :into results
                                                    :finally (return (remove nil results))))
                                          (when (and ,sdl-event-id
                                                     (not (eq ,sdl-event-type :lisp-message)))
                                            (free-user-data ,sdl-event-id))))
                              (unless ,quit
                                (funcall ,idle-func)
                                (when ,frame-ms
                                  ;; SDL_GetTicks is a wrapped 32-bit counter; mask the
                                  ;; difference so the arithmetic survives the wrap.
                                  (let ((,frame-elapsed (logand (- (sdl-get-ticks) ,frame-start)
                                                                #xFFFFFFFF)))
                                    (when (< ,frame-elapsed ,frame-ms)
                                      (sdl-delay (- ,frame-ms ,frame-elapsed)))))))
             (setf *event-loop* nil)))))))))
