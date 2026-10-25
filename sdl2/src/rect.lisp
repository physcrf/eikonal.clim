;;;; Geometry: SDL_Point, SDL_Rect and SDL_FRect.
;;;;
;;;; The three families share almost all of their convenience API (constructor,
;;;; field accessors, printer, copy helpers, WITH-<X>S and <X>S*).  That
;;;; boilerplate is generated once by DEFINE-STRUCT-FAMILY; the pieces that
;;;; genuinely differ - the C-<X> reader macros and the geometric predicates -
;;;; are written out below.

(in-package #:eikonal.sdl2)

;;;; Expansion helpers (plain functions, so DEFINE-STRUCT-FAMILY never has to
;;;; nest backquotes).

(defun expand-with-struct (make free nfields binding body)
  "Expand one binding of WITH-<X>S into a LET + UNWIND-PROTECT."
  (cond
    ((symbolp binding)
     `(let ((,binding (,make ,@(make-list nfields :initial-element 0))))
        (unwind-protect (progn ,@body) (,free ,binding))))
    ((= (length binding) (1+ nfields))
     `(let ((,(first binding) (,make ,@(cdr binding))))
        (unwind-protect (progn ,@body) (,free ,(first binding)))))
    (t
     (error "~A: a binding must be a symbol or a symbol followed by ~D forms"
            make nfields))))

(defun expand-with-structs (make free nfields bindings body)
  (if bindings
      (expand-with-struct make free nfields (car bindings)
                          (list (expand-with-structs make free nfields (cdr bindings) body)))
      `(progn ,@body)))

(defun expand-let-structs (foreign-type bindings body)
  `(c-let (,@(loop :for binding :in bindings
                   :collect (list binding foreign-type)))
     ,@body))

(defmacro define-struct-family ((prefix foreign-type) fields
                                &key (name (symbol-name prefix)) (short-name nil))
  "Generate the shared convenience API for one foreign struct.

FIELDS is a list of (ACCESSOR-SUFFIX C-REF-KEYWORD).  NAME is the C type name
used in docstrings; SHORT-NAME (defaulting to the downcased PREFIX) names the
individual objects.  C-<PREFIX>/C-<PREFIX>S must already be defined."
  (let ((package (symbol-package prefix))
        (short-name (or short-name (string-downcase (symbol-name prefix)))))
    (flet ((named (control &rest args)
             (intern (apply #'format nil control args) package)))
      (let* ((make (named "MAKE-~A" prefix))
             (copy (named "COPY-~A" prefix))
             (copy-into (named "COPY-INTO-~A" prefix))
             (free (named "FREE-~A" prefix))
             (lets (named "LET-~AS" prefix))
             (with (named "WITH-~AS" prefix))
             (array (named "~AS*" prefix))
             (c-single (named "C-~A" prefix))
             (c-plural (named "C-~AS" prefix))
             (keys (mapcar #'second fields))
             (args (mapcar (lambda (field) (intern (symbol-name (second field))))
                           fields))
             (print-string
               (format nil "~{~A ~A~^ ~}"
                       (loop :for key :in keys
                             :append (list (string-downcase (symbol-name key)) "~A")))))
        `(progn
           (defun ,make ,args
             ,(format nil "Allocate and return a new ~A filled in with the arguments." name)
             (c-let ((,prefix ,foreign-type))
               (setf ,@(loop :for key :in keys
                             :for arg :in args
                             :append `((,prefix ,key) ,arg)))
               ,prefix))
           (define-struct-accessors (,prefix ,foreign-type)
             ,@fields)
           (defmethod print-object ((,prefix ,foreign-type) stream)
             (,c-single (,prefix)
               (print-unreadable-object (,prefix stream :type t :identity t)
                 (format stream ,print-string
                         ,@(loop :for key :in keys :collect `(,prefix ,key))))))
           (defun ,copy (,prefix)
             ,(format nil "Allocate and return a new ~A and make its slots be equal to the passed in ~A."
                      name name)
             (,c-single (,prefix)
               (,make ,@(loop :for key :in keys :collect `(,prefix ,key)))))
           (defun ,copy-into (dest src)
             ,(format nil "Copy the information from the ~A src-~A into the ~A dest-~A. Return the dest-~A."
                      name short-name name short-name short-name)
             (,c-plural (dest src)
               (setf ,@(loop :for key :in keys
                             :append `((dest ,key) (src ,key)))))
             dest)
           (defun ,free (,prefix)
             ,(format nil "Specifically free the ~A structure." name)
             (foreign-free (ptr ,prefix))
             (autowrap:invalidate ,prefix))
           (defmacro ,lets (bindings &body body)
             (expand-let-structs ',foreign-type bindings body))
           (defmacro ,with (bindings &body body)
             ,(format nil "A LET-like convenience binding facility for ~A structures.  A raw symbol is bound to (~A 0 ...)."
                      name make)
             (expand-with-structs ',make ',free ,(length fields) bindings body))
           (defun ,array (&rest items)
             ,(format nil "Return a pointer to ~A and the number of elements in it." name)
             (let ((n (length items)))
               (c-let ((arr ,foreign-type :count n))
                 (loop :for i :from 0
                       :for item :in items
                       :do (,copy-into (arr i) item))
                 (values (arr &) n)))))))))

(defmacro define-struct-predicates ((prefix c-single c-plural) fields
                                    &key (zero 0))
  "Generate <PREFIX>-EMPTY, %<PREFIX>-EQUAL and <PREFIX>-EQUALS for a struct
whose FIELDS are all comparable with =."
  (let* ((package (symbol-package prefix))
         (empty (intern (format nil "~A-EMPTY" prefix) package))
         (%equal (intern (format nil "%~A-EQUAL" prefix) package))
         (equals (intern (format nil "~A-EQUALS" prefix) package))
         (keys (mapcar #'second fields))
         (rest (intern (format nil "~AS" prefix) package)))
    `(progn
       (defun ,empty (&rest ,rest)
         "Return T if the rectangle has no width or height."
         (every (lambda (rect)
                  (,c-single (rect)
                    (and (not (null-pointer-p (ptr rect)))
                         (or (<= (rect :w) ,zero)
                             (<= (rect :h) ,zero)))))
                ,rest))
       (defun ,%equal (a b)
         "Return T if the two rectanges are valid and the slots are equal"
         (,c-plural (a b)
           (and ,@(loop :for key :in keys
                        :collect `(= (a ,key) (b ,key))))))
       (defun ,equals (first &rest rest)
         "Return T if the passed in structures are valid and all slots are equal to each other."
         (dolist (rect rest)
           (when (not (,%equal first rect))
             (return-from ,equals nil)))
         t))))

;;;; SDL_Point

(defmacro c-point ((wrapper-var) &body body)
  `(c-let ((,wrapper-var eikonal.sdl2.ffi:sdl-point :from ,wrapper-var))
     ,@body))

(defmacro c-points ((&rest wrappers) &body body)
  (if wrappers
      `(c-point (,(car wrappers))
         (c-points (,@(cdr wrappers)) ,@body))
      `(progn ,@body)))

(define-struct-family (point eikonal.sdl2.ffi:sdl-point)
    ((x :x) (y :y))
  :name "SDL_Point"
  :short-name "point")

;;;; SDL_Rect

(defmacro c-rect ((r) &body body)
  `(c-let ((,r eikonal.sdl2.ffi:sdl-rect :from ,r))
     ,@body))

(defmacro c-rects ((&rest wrappers) &body body)
  (if wrappers
      `(c-rect (,(car wrappers))
         (c-rects (,@(cdr wrappers)) ,@body))
      `(progn ,@body)))

(define-struct-family (rect eikonal.sdl2.ffi:sdl-rect)
    ((x :x) (y :y) (width :w) (height :h))
  :name "SDL_Rect"
  :short-name "rect")

(define-struct-predicates (rect c-rect c-rects)
    ((x :x) (y :y) (width :w) (height :h))
  :zero 0)

;;;; The rest of SDL_rect.h on SDL_Rect.

(defun has-intersect (first-rect &rest rects)
  "Return T if every SDL_Rect structure intersects every other SDL_Rect structure."
  (loop :for (a b) :in (unique-pairs `(,first-rect ,@rects))
        :do (unless (sdl-true-p (sdl-has-intersection a b))
              (return-from has-intersect nil)))
  t)

(defun intersect-rect (first-rect &rest rects)
  "Return two values. The first one is T if the intersection of ALL rectangles results in a
non-empty intersection. The second value is the SDL_Rect of the intersection rectangle. If an empty
intersection is discovered, then NIL and an empty rectangle at the origin is returned. The second
value is always a newly allocated SDL_Rect structure."
  (let ((empty (make-rect 0 0 0 0))
        (intersect (copy-rect first-rect)))
    (dolist (rect rects)
      (unless (sdl-true-p (sdl-intersect-rect rect intersect intersect))
        (free-rect intersect)
        (return-from intersect-rect (values nil empty))))
    (free-rect empty)
    (values t intersect)))

(defun intersect-rect-and-line (rect x1 y1 x2 y2)
  "Returns five values where the first value is T if the coordinates of the line intersect RECT. The
remaining returned values represent the starting and ending coordinates of the line clipped to the
boundary of the rectangle."
  (c-with ((x1pos :int)
           (y1pos :int)
           (x2pos :int)
           (y2pos :int))
    (setf x1pos x1
          y1pos y1
          x2pos x2
          y2pos y2)
    (let ((intersected (sdl-true-p (sdl-intersect-rect-and-line rect (x1pos &) (y1pos &) (x2pos &) (y2pos &)))))
      (values intersected x1pos y1pos x2pos y2pos))))

(defun union-rect (first-rect &rest rects)
  "Calculate and return the union of all rectangles passed in. The result will be one large
rectangle as a newly allocated SDL_Rect in which all others fit perfectly."
  (let ((union-rect (copy-rect first-rect)))
    (dolist (rect rects)
      (sdl-union-rect rect union-rect union-rect))
    union-rect))

;;;; SDL_FRect

(defmacro c-f-rect ((r) &body body)
  `(c-let ((,r eikonal.sdl2.ffi:sdl-f-rect :from ,r))
     ,@body))

(defmacro c-f-rects ((&rest wrappers) &body body)
  (if wrappers
      `(c-f-rect (,(car wrappers))
         (c-f-rects (,@(cdr wrappers)) ,@body))
      `(progn ,@body)))

(define-struct-family (f-rect eikonal.sdl2.ffi:sdl-f-rect)
    ((x :x) (y :y) (width :w) (height :h))
  :name "SDL_FRect"
  :short-name "f-rect")

(define-struct-predicates (f-rect c-f-rect c-f-rects)
    ((x :x) (y :y) (width :w) (height :h))
  :zero 0.0)
