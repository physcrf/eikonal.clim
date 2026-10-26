;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2024-2026 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; First class dynamic and thread-local variables
;;; Metaclass with dynamic and thread-local slots
;;; Adapted from: https://turtleware.eu/tag/mop.html
;;; For development notes see: /documentation/notes/dynamic-vars.org
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; [2026-02-16 Daniel Kochmański]
;;;
;;; I've removed variations of dynamic variables and thread-local variables to
;;; have uniform behavior as well as removed function trampolines for binds to
;;; avoid consuming up stack (it became unreadable).
;;;
;;; Moreover the abstraction is defined in a separate package, because we really
;;; want to use "CLOSER-COMMON-LISP" here, so that it works on broken MOPs like
;;; LW (CLIM is not ready to use "CLOSER-COMMON-LISP" due to some issues with
;;; gf keyword args). Additional kludge is added for LispWorks to make it work.
;;;

(eval-when (:compile-toplevel :execute :load-toplevel)
  (when (member :lispworks *features*)
    (unless (member :std-access-kludge *features*)
      (format t "~&;; Using STD-ACCESS-KLUDGE LispWorks.~%")
      (push :std-access-kludge *features*))))

#+ (or)                                 ;for standalone tests
(progn
 (eval-when (:compile-toplevel :execute :load-toplevel)
   (ql:quickload "closer-mop")
   (ql:quickload "trivial-garbage")
   (ql:quickload "bordeaux-threads"))

 (cl:defpackage "EIKONAL.CLIM.SYS" (:nicknames "CLIM-SYS")
   (:use "CL")
   (:export "MAKE-LOCK" "WITH-LOCK-HELD" "CURRENT-PROCESS"))
 (cl:in-package "EIKONAL.CLIM.SYS")

 (defun make-lock ()
   (bt:make-lock))

 (defun current-process ()
   (bt:current-thread))

 (defmacro with-lock-held ((var) &body body)
   `(bt:with-lock-held (,var) ,@body)))

(defpackage "EIKONAL.CLIM.SYS/DYNAMIC.VARS" (:nicknames "CLIM-SYS/DYNAMIC-VARS")
  (:use "CLOSER-COMMON-LISP" "EIKONAL.CLIM.SYS")
  (:local-nicknames ("MOP" "C2MOP")))
(in-package "EIKONAL.CLIM.SYS/DYNAMIC.VARS")

(defgeneric dynamic-variable-bindings (dvar))
(defgeneric (setf dynamic-variable-bindings) (value dvar))
(defgeneric dynamic-variable-value (dvar))
(defgeneric (setf dynamic-variable-value) (value dvar))
(defgeneric dynamic-variable-bound-p (dvar))
(defgeneric dynamic-variable-makunbound (dvar))

(defgeneric make-dynamic-variable-using-key (key &rest initargs)
  (:method (class &rest initargs)
    (apply #'make-instance class initargs))
  (:method ((class (eql t)) &rest initargs)
    (apply #'make-instance 'dynamic-variable initargs))
  (:method ((class (eql :tls)) &rest initargs)
    (apply #'make-dynamic-variable-using-key 'thread-local-variable initargs))
  (:method ((class null) &rest initargs)
    (declare (ignore class initargs))
    (error "Making a dynamic variable that is not, huh?")))

(defun make-dynamic-variable (&rest initargs)
  (apply #'make-dynamic-variable-using-key t initargs))

(defun make-thread-local-variable (&rest initargs)
  (apply #'make-dynamic-variable-using-key
         'thread-local-variable initargs))

(defmacro create-tls-variable (&optional (form nil fp) &rest initargs)
  `(make-thread-local-variable 
    ,@(when fp `(:initfun (lambda () ,form)))
    ,@initargs))

(defmacro define-tls-variable (name &rest initform-and-initargs)
  `(defvar ,name (create-tls-variable ,@initform-and-initargs)))

(defmacro define-tls-parameter (name &rest initform-and-initargs)
  `(defparameter ,name (create-tls-variable ,@initform-and-initargs)))


(defmacro dlet (bindings &body body)
  (flet ((pred (binding)
           (and (listp binding) (= 2 (length binding)))))
    (unless (every #'pred bindings)
      (error "DLET: bindings must be lists of two values.~%~
              Invalid bindings:~%~{ ~s~%~}" (remove-if #'pred bindings))))
  (loop for (var val) in bindings
        collect var into vars
        collect val into vals
        finally (return `(dynamic-variable-progv (,@vars) (,@vals)
                           ,@body))))

(defmacro dset (&rest pairs)
  `(setf ,@(loop for (var val) on pairs by #'cddr
                 collect `(dref ,var)
                 collect val)))

(defmacro dref (variable)
  `(dynamic-variable-value ,variable))

(defmacro dynamic-variable-progv (vars vals &body body)
  (multiple-value-bind (let-bindings var-bindings cleanup)
   (loop for dvar in vars
         for dsym = (gensym)
         for dval = (if vals (pop vals) '+fake-unbound+)
         collect `(,dsym ,dvar)
           into vsyms
         collect `(push ,dval (car (%ensure-binding-cell ,dsym)))
           into binds
         collect `(pop (car (%ensure-binding-cell ,dsym)))
           into frees
         finally
            (return (values vsyms binds frees)))
    `(let ,let-bindings
       ,@var-bindings
       (unwind-protect (progn ,@body)
         ,@cleanup))))


(defclass tls-table ()
  ((table :initform (trivial-garbage:make-weak-hash-table
                     :test #'eq :weakness :key))
   (lock :initform (eikonal.clim.sys:make-lock))))

(defun make-tls-table ()
  (make-instance 'tls-table))

(defmacro with-tls-table ((var self) &body body)
  (let ((obj (gensym)))
    `(let* ((,obj ,self)
            (,var (slot-value ,obj 'table)))
       (eikonal.clim.sys:with-lock-held ((slot-value ,obj 'lock)) ,@body))))



(defvar +fake-unbound+ 'unbound)
(defvar +cell-unbound+ '(no-binding))

(defclass dynamic-variable ()
  ((tls-table
    :initform (make-tls-table)
    :reader dynamic-variable-tls-table)
   (top-value
    :initform +fake-unbound+
    :accessor dynamic-variable-top-value)
   ;; Cache of (THREAD . BINDINGS-CELL) for the thread that accessed this
   ;; variable last. Reading the thread-local bindings through the weak hash
   ;; table takes a lock and a hash lookup; a stream reads its dynamic slots
   ;; (cursor, recording-p, the current output record, ...) dozens of times per
   ;; written line, so the fast path below matters a lot.
   (cached-binding
    :initform nil
    :accessor %dynamic-variable-cached-binding)))

;;; The thread-local bindings of a dynamic variable live in a weak hash table
;;; keyed by the thread, guarded by a lock. A stream reads its dynamic slots
;;; (cursor, recording-p, the current output record, ...) dozens of times per
;;; written line, and in a single-threaded program the accessing thread never
;;; changes, so caching the (THREAD . CELL) pair on the variable turns the
;;; lookup into two slot reads.
;;;
;;; The table stays authoritative: whenever a cell is created or replaced, the
;;; table and the cache are both updated. Binding does not replace the cell
;;; (see MAKE-BINDING-CELL), so the table is written once per thread instead of
;;; once per binding, and reads take the fast path above.

(declaim (inline %thread-binding))
(defun %thread-binding (dvar process)
  "The cached bindings cell of PROCESS, or NIL when there is no valid cache."
  (let ((cached (%dynamic-variable-cached-binding dvar)))
    ;; The cons is immutable once published, so a concurrent update can only
    ;; make this test fail; it can not expose a half-written pair.
    (when (and (consp cached) (eq (car cached) process))
      (cdr cached))))

(defun %ensure-binding-cache (dvar process)
  "Return the cell of PROCESS, looking it up in the table when not cached."
  (or (%thread-binding dvar process)
      (let ((cell (with-tls-table (tls-table (dynamic-variable-tls-table dvar))
                    (gethash process tls-table +cell-unbound+))))
        (setf (%dynamic-variable-cached-binding dvar) (cons process cell))
        cell)))

(defgeneric %slow-dynamic-variable-bindings (dvar process)
  (:documentation "Look the binding cell of PROCESS up in the TLS table."))

(defmethod %slow-dynamic-variable-bindings ((dvar dynamic-variable) process)
  (with-tls-table (tls-table (dynamic-variable-tls-table dvar))
    (let ((cell (gethash process tls-table +cell-unbound+)))
      (setf (%dynamic-variable-cached-binding dvar) (cons process cell))
      cell)))

(declaim (inline %bindings-cell))
(defun %bindings-cell (dvar)
  "The binding cell of the current thread. The common case is answered by the
cache of DVAR, so the generic function is only called on a cache miss."
  (let ((process (eikonal.clim.sys:current-process)))
    (or (%thread-binding dvar process)
        (%slow-dynamic-variable-bindings dvar process))))

(defmethod dynamic-variable-bindings ((dvar dynamic-variable))
  (%bindings-cell dvar))

(defmethod (setf dynamic-variable-bindings) (value (dvar dynamic-variable))
  (let ((process (eikonal.clim.sys:current-process)))
    (with-tls-table (tls-table (dynamic-variable-tls-table dvar))
      (setf (gethash process tls-table) value)
      (setf (%dynamic-variable-cached-binding dvar) (cons process value)))
    value))

;;; A binding cell is a box: a cons whose car is the stack of bound values, so
;;; the current value is (CAR (CAR CELL)). The box itself never changes, which
;;; means that DYNAMIC-VARIABLE-PROGV can push and pop without publishing a new
;;; cell: the TLS table and the cache are written once per thread, when the box
;;; is created, instead of on every binding.
(defun make-binding-cell (value)
  (list (list value)))

(defun %ensure-binding-cell (dvar)
  "The binding box of the current thread, created when DVAR has none yet."
  (let ((cell (dynamic-variable-bindings dvar)))
    (if (eq cell +cell-unbound+)
        (let ((new (make-binding-cell (dynamic-variable-top-value dvar))))
          (setf (dynamic-variable-bindings dvar) new)
          new)
        cell)))

(defun %dynamic-variable-value (dvar)
  (let ((cell (%bindings-cell dvar)))
    (if (eq cell +cell-unbound+)
        (dynamic-variable-top-value dvar)
        (car (car cell)))))

(defmethod dynamic-variable-value ((dvar dynamic-variable))
  (let ((tls-value (%dynamic-variable-value dvar)))
    (when (eq tls-value +fake-unbound+)
      (error 'unbound-variable :name "(unnamed)"))
    tls-value))

(defun %set-dynamic-variable-value (value dvar)
  (let ((cell (%bindings-cell dvar)))
    (if (eq cell +cell-unbound+)
        (setf (dynamic-variable-top-value dvar) value)
        (setf (car (car cell)) value))))

(defmethod (setf dynamic-variable-value) (value (dvar dynamic-variable))
  (%set-dynamic-variable-value value dvar))

(defmethod dynamic-variable-bound-p ((dvar dynamic-variable))
  (not (eq +fake-unbound+ (%dynamic-variable-value dvar))))

(defmethod dynamic-variable-makunbound ((dvar dynamic-variable))
  (setf (dynamic-variable-value dvar) +fake-unbound+))


(defclass thread-local-variable (dynamic-variable)
  ((tls-initfun
    :initarg :initfun
    :initform nil
    :accessor thread-local-variable-initfun)
   (tls-initval
    :initarg :initval
    :initform +fake-unbound+
    :accessor thread-local-variable-initval)))

(defmethod %slow-dynamic-variable-bindings ((tvar thread-local-variable) key)
  (flet ((make-new-tls-bindings ()
           (let ((initval (thread-local-variable-initval tvar))
                 (initfun (thread-local-variable-initfun tvar)))
             (cond
               ((not (eq +fake-unbound+ initval))
                (make-binding-cell initval))
               ((not (null initfun))
                (make-binding-cell (funcall initfun)))
               (t
                (make-binding-cell +fake-unbound+))))))
    (let ((cell (with-tls-table (tls-table (dynamic-variable-tls-table tvar))
                  (or (gethash key tls-table)
                      (setf (gethash key tls-table)
                            (make-new-tls-bindings))))))
      (setf (%dynamic-variable-cached-binding tvar) (cons key cell))
      cell)))

(defmethod dynamic-variable-bindings ((tvar thread-local-variable))
  (%bindings-cell tvar))


;;; Slot definitions
;;; There is a considerable boilerplate involving customizing slots.
;;;
;;; - direct slot definition: local to a single defclass form
;;;
;;; - effective slot definition: combination of all direct slots with the same
;;;   name in the class and its superclasses
;;;
(defclass dynamic-direct-slot (mop:standard-direct-slot-definition)
  ((dynamic :initform nil :initarg :dynamic :reader dynamic-variable-type)))

;;; The metaobject protocol did not specify an elegant way to communicate
;;; between the direct slot definition and the effective slot definition.
;;; Luckily we have dynamic bindings! :-)
(defvar *kludge/mop-deficiency/dynamic-variable-type* nil)

;;; DYNAMIC-EFFECTIVE-SLOT is implemented to return as slot-value values of the
;;; dynamic variable that is stored with the instance.
;;;
;;; It would be nice if we could specify :ALLOCATION :DYNAMIC for the slot, but
;;; then STANDARD-INSTANCE-ACCESS would go belly up. We could make a clever
;;; workaround, but who cares?
(defclass dynamic-effective-slot (mop:standard-effective-slot-definition)
  ((dynamic :initform *kludge/mop-deficiency/dynamic-variable-type*
            :reader dynamic-variable-type)))

(defmethod make-dynamic-variable-using-key
    ((key dynamic-effective-slot) &rest initargs)
  (let* ((dvar-type (dynamic-variable-type key))
         (dvar (make-dynamic-variable-using-key dvar-type)))
    (when (typep dvar 'thread-local-variable)
      (loop with slot-initargs = (mop:slot-definition-initargs key)
            for (key val) on initargs by #'cddr
            when (member key slot-initargs) do
              (setf (thread-local-variable-initval dvar) val))
      (setf (thread-local-variable-initfun dvar)
            (mop:slot-definition-initfunction key)))
    dvar))

;;; A dynamic slot is read by a very hot path (a stream reads a dozen of them
;;; per written line), so the value is fetched with one lookup instead of
;;; DYNAMIC-VARIABLE-BOUND-P followed by DREF.
(defmethod mop:slot-value-using-class
    ((class standard-class)
     object
     (slotd dynamic-effective-slot))
  (let* ((dvar (slot-dvar object slotd))
         (value (%dynamic-variable-value dvar)))
    (if (eq value +fake-unbound+)
        (slot-unbound class object (mop:slot-definition-name slotd))
        value)))

(defmethod (setf mop:slot-value-using-class)
    (new-value
     (class standard-class)
     object
     (slotd dynamic-effective-slot))
  (%set-dynamic-variable-value new-value (slot-dvar object slotd)))

(defmethod mop:slot-boundp-using-class
  ((class standard-class)
   object
   (slotd dynamic-effective-slot))
  (dynamic-variable-bound-p (slot-dvar object slotd)))

(defmethod mop:slot-makunbound-using-class
  ((class standard-class)
   object
   (slotd dynamic-effective-slot))
  (dynamic-variable-makunbound (slot-dvar object slotd)))


;;; This is a metaclass that allows defining dynamic slots that are bound with
;;; the operator SLOT-DLET, and, depending on the type, may have thread-local
;;; top value.
;;;
;;; The metaclass CLASS-WITH-DYNAMIC-SLOTS specifies alternative effective slot
;;; definitions for slots with an initarg :dynamic.
(defclass class-with-dynamic-slots (standard-class) ())

;;; This is the superclass of all instances of CLASS-WITH-DYNAMIC-SLOTS.
(defclass object-with-dynamic-slots ()
  (#+std-access-kludge
   (locs :reader locations)))

(defmacro define-class-with-dynamic-slots (name supers slots &rest options)
  (unless supers
    (setf supers '(object-with-dynamic-slots)))
  `(defclass ,name ,supers ,slots
     (:metaclass class-with-dynamic-slots)
     ,@options))

(defmacro instance-access (object location)
  #-std-access-kludge
  `(mop:standard-instance-access ,object ,location)
  #+std-access-kludge
  `(aref (locations ,object) ,location))

(defun allocate-dynamic-slot (object location value)
  #-std-access-kludge
  (setf (mop:standard-instance-access object location) value)
  #+std-access-kludge
  (let ((array (locations object)))
    (unless (< location (length array))
      (adjust-array array (1+ location)))
    (setf (aref array location) value)))

(defun initialize-dynamic-slot (object location value)
  #-std-access-kludge
  (setf (mop:standard-instance-access object location) value)
  #+std-access-kludge
  (let ((array (locations object)))
    (unless (< location (length array))
      (adjust-array array (1+ location)))
    (setf (aref array location) value)))

;;; Class with dynamic slots may be subclasses of the standard class.
(defmethod mop:validate-superclass ((class class-with-dynamic-slots)
                                    (super standard-class))
  t)

;;; When allocating the instance we initialize all dynamic slots to a fresh
;;; symbol that represents the dynamic variable.
(defmethod allocate-instance ((class class-with-dynamic-slots) &rest initargs)
  (let ((object (call-next-method)))
    #+std-access-kludge
    (let ((locs (find 'locs (mop:class-slots class)
                      :key #'mop:slot-definition-name)))
      (setf (slot-value object locs) (make-array 0 :adjustable t)))
    (loop for slotd in (mop:class-slots class)
          when (typep slotd 'dynamic-effective-slot) do
            (initialize-dynamic-slot
             object (mop:slot-definition-location slotd)
             (apply #'make-dynamic-variable-using-key slotd initargs)))
    object))

;;; When the implementation bypasses SLOT-*-USING-CLASS, we need to pick up
;;; initialized values from the write location.
#+std-access-kludge
(defmethod initialize-instance :after ((object object-with-dynamic-slots)
                                       &rest initargs)
  (loop with class = (class-of object)
        for slotd in (mop:class-slots class)
        when (typep slotd 'dynamic-effective-slot) do
          (let* ((location (mop:slot-definition-location slotd))
                 (umm-val (mop:standard-instance-access object location)))
            (unless (eql umm-val clos::*slot-unbound*)
              (dset (instance-access object location) umm-val)))))

;;; To improve potential composability of CLASS-WITH-DYNAMIC-SLOTS with other
;;; metaclasses we treat specially only slots that has :DYNAMIC in initargs,
;;; otherwise we call the next method.
(defmethod mop:direct-slot-definition-class
    ((class class-with-dynamic-slots) &rest initargs)
  (loop for (key) on initargs by #'cddr
        when (eq key :dynamic)
          do (return-from mop:direct-slot-definition-class
               (find-class 'dynamic-direct-slot)))
  (call-next-method))

(defmethod mop:compute-effective-slot-definition
    ((class class-with-dynamic-slots)
     name
     direct-slotds)
  (declare (ignore name))
  (let ((latest-slotd (first direct-slotds)))
    (if (typep latest-slotd 'dynamic-direct-slot)
        (let ((*kludge/mop-deficiency/dynamic-variable-type*
                (dynamic-variable-type latest-slotd)))
          (call-next-method))
        (call-next-method))))

(defmethod mop:effective-slot-definition-class
    ((class class-with-dynamic-slots) &rest initargs)
  (declare (ignore initargs))
  (if *kludge/mop-deficiency/dynamic-variable-type*
      (find-class 'dynamic-effective-slot)
      (call-next-method)))

;;; Accessing and binding symbols behind the slot. We don't use SLOT-VALUE,
;;; because it will return the _value_ of the dynamic variable, and not the
;;; variable itself.
(defun slot-dvar (object slotd)
  (check-type slotd dynamic-effective-slot)
  (instance-access
   object (mop:slot-definition-location slotd)))

;;; SLOT-DLET resolves the dynamic variable of a slot by its name at run time,
;;; which means a linear search through the class slots (and a MOP call) for
;;; every binding. Streams bind their dynamic slots dozens of times per written
;;; line, so the resolution is memoized per class. The cache is dropped when a
;;; class is redefined (see REINITIALIZE-INSTANCE below).
(defvar *slot-dvar-cache* (make-hash-table :test #'eq))

(defun slot-dvar* (object slot-name)
  (let* ((class (class-of object))
         (cache (or (gethash class *slot-dvar-cache*)
                    (setf (gethash class *slot-dvar-cache*)
                          (make-hash-table :test #'eq))))
         (slotd (or (gethash slot-name cache)
                    (setf (gethash slot-name cache)
                          (find slot-name (mop:class-slots class)
                                :key #'mop:slot-definition-name)))))
    (slot-dvar object slotd)))

(defmethod reinitialize-instance :after
    ((class class-with-dynamic-slots) &rest initargs)
  (declare (ignore initargs))
  (remhash class *slot-dvar-cache*))

(defmacro slot-dlet (bindings &body body)
  `(dlet ,(loop for ((object slot-name) val) in bindings
                collect `((slot-dvar* ,object ,slot-name) ,val))
     ,@body))
