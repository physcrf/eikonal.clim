(in-package #:eikonal.clim.sdl3)

(defclass resource-manager-mixin ()
  ((clim->resource                      ; clim (obj) -> resource
    :initform (make-hash-table))
   (sdl3->resource                      ; sdl3 (int) -> resource
    :initform (make-hash-table))
   (sdl3->manager                       ; sdl3 (int) -> manager (port)
    :allocation :class
    :initform (make-hash-table))
   ;; The tables are accessed from two threads: the SDL3 loop registers and
   ;; frees the resources (i.e when the pointer enters a sheet and a cursor is
   ;; created), while the application iterates over them (i.e in
   ;; PORT-FORCE-OUTPUT). Every access is serialized with this lock - it is
   ;; class-allocated, because the table of the resource managers is shared by
   ;; all ports.
   (resource-lock
    :allocation :class
    :initform (eikonal.clim.sys:make-lock "SDL3 resources")
    :reader resource-lock)))

(defmacro with-resource-lock ((manager) &body body)
  `(eikonal.clim.sys:with-lock-held ((resource-lock ,manager))
     ,@body))

(defmacro ensure-resource ((manager clim-object) &body body)
  (alx:once-only (manager)
    `(let ((^clim-object ,clim-object))
       (or (find-clim-resource ,manager ^clim-object)
           (register-resource ,manager (progn ,@body))))))

;;; This function must be called with the resource lock held.
(defun %register-resource (manager object)
  (with-slots (clim->resource sdl3->resource sdl3->manager) manager
    (let ((resource-id (sdl3-resource-id object))
          (clim-object (sdl3-resource-clim-object object)))
      (assert (and clim-object (null (gethash clim-object clim->resource))))
      (assert (or (null resource-id) (null (gethash resource-id sdl3->resource))))
      (when resource-id
        (setf (gethash resource-id sdl3->resource) object)
        (setf (gethash resource-id sdl3->manager) manager))
      (setf (gethash clim-object clim->resource) object))))

(defun register-resource (manager object)
  (with-resource-lock (manager)
    (%register-resource manager object)))

;;; This function must be called with the resource lock held.
(defun %deregister-resource (manager object)
  (with-slots (clim->resource sdl3->resource) manager
    (remhash (sdl3-resource-id object) sdl3->resource)
    (remhash (sdl3-resource-clim-object object) clim->resource))
  nil)

(defun deregister-resource (manager object)
  (with-resource-lock (manager)
    (%deregister-resource manager object)))

;;; Note the difference between this and FIND-SDL3-RESOURCE. This function
;;; assumes that the manager we are looking for is always correct, while
;;; FIND-SDL3-RESOURCE does the roundtrip to fetch the real manager port.
(defun find-clim-resource (manager clim-object)
  (with-resource-lock (manager)
    (let ((object (gethash clim-object (slot-value manager 'clim->resource))))
      (if (and object (sdl3-resource-deallocated-p object))
          (%deregister-resource manager object)
          object))))

(defun find-sdl3-resource (manager resource-id)
  (with-resource-lock (manager)
    (alx:when-let*
        ((real-manager (gethash resource-id (slot-value manager 'sdl3->manager)))
         (object (gethash resource-id (slot-value real-manager 'sdl3->resource))))
      (if (sdl3-resource-deallocated-p object)
          (%deregister-resource real-manager object)
          (values object real-manager)))))

(defun map-sdl3-resources (fun manager)
  "Call FUN with the id and the resource for every window resource of MANAGER.

FUN runs without the resource lock held: presenting a frame is expensive and
holding the lock during the pixel copy blocks the SDL3 loop on every event
which looks up a window (FIND-SDL3-RESOURCE). The snapshot may contain a
resource which is deregistered before FUN runs, so callers must tolerate that."
  (let ((resources '()))
    (with-resource-lock (manager)
      (maphash (lambda (id resource)
                 (push (cons id resource) resources))
               (slot-value manager 'sdl3->resource)))
    (dolist (entry (nreverse resources))
      (funcall fun (car entry) (cdr entry)))))

(defun free-resources (manager)
  (log:info "Freeing resources of ~s." manager)
  (with-resource-lock (manager)
    (loop with clim->resource = (slot-value manager 'clim->resource)
          with sdl3->resource = (slot-value manager 'sdl3->resource)
          for resource being each hash-value of clim->resource
          do (free-sdl3-resource resource)
          finally (clrhash clim->resource)
                  (clrhash sdl3->resource))))

(defmacro with-sdl3-window ((window port) id &body body)
  (multiple-value-bind (forms declarations)
      (alx:parse-body body :documentation nil)
    `(multiple-value-bind (,window ,port)
         (find-sdl3-resource *sdl3.port* ,id)
       ,@declarations
       (when ,window
         ,@forms))))


;;; An abstract resource class.

(defclass sdl3.resource ()
  ((deallocated-p :initform nil :accessor sdl3-resource-deallocated-p)
   (resource-id :initarg :resource-id :reader sdl3-resource-id) ;may be null
   (clim-object :initarg :clim-object :reader sdl3-resource-clim-object))
  (:default-initargs
   :resource-id nil
   :clim-object (error ":clim-object is a required argument.")))

(defgeneric free-sdl3-resource (object)
  (:method :around ((object sdl3.resource))
    (unless (sdl3-resource-deallocated-p object)
      (assert-sdl3-thread)
      (call-next-method)
      (setf (sdl3-resource-deallocated-p object) t))
    nil))


;;; Mirror stands for a connection between the SDL3 window and CLIM sheet.
(defclass sdl3.mirror (sdl3.resource)
  ((window :initarg :window :reader sdl3-mirror-window)
   (clim-object :reader sdl3-mirror-sheet)
   ;; Physical pixels per logical window coordinate. 1.0 unless the window is
   ;; high-density (EIKONAL_HIDPI=1) or a scale override is active.
   (pixel-scale :initform 1.0 :accessor sdl3-mirror-pixel-scale)))

(defmethod eikonal.clim.render:mirror-image-scale ((mirror sdl3.mirror))
  (or (sdl3-mirror-pixel-scale mirror) 1.0))

(defun make-sdl3-mirror (class &key window-id window sheet)
  (make-instance class :resource-id window-id
                       :clim-object sheet
                       :window window))

(define-sdl3-request sdl3-create-mirror (class sheet title x y width height flags)
  (let* ((flags (autowrap:mask-apply 'sdl-window-flags flags))
         (window (eikonal.clim.sdl3.ffi.functions:sdl-create-window
                  title (ceiling width) (ceiling height) flags)))
    (when (autowrap:wrapper-null-p window)
      (error "Can't create the SDL3 window: ~a"
             (eikonal.clim.sdl3.ffi.functions:sdl-get-error)))
    ;; The offscreen driver does not support positioning; a window placed by
    ;; the window manager does not need it either.
    (ignore-errors
      (eikonal.clim.sdl3.ffi.functions:sdl-set-window-position
       window (floor x) (floor y)))
    (let ((id (eikonal.clim.sdl3.ffi.functions:sdl-get-window-id window)))
      (let ((mirror (make-sdl3-mirror class :window-id id :window window :sheet sheet)))
        (setf (sdl3-mirror-pixel-scale mirror)
              (sdl3-compute-window-pixel-scale window))
        mirror))))

(defmethod free-sdl3-resource ((object sdl3.mirror))
  (let ((window (sdl3-mirror-window object)))
    (eikonal.clim.sdl3.ffi.functions:sdl-destroy-window window)
    (autowrap:invalidate window)))


;;; Converting designs to SDL3 surfaces is an operation that is required to
;;; produce the window icon, customize the pointer cursor, and in the case of
;;; a software renderer it may be used to draw on the sheet.
;;;
;;; This operation allocates foreign memory that must be freed afterwards. The
;;; caller is responsible for retaining the surface and freeing it when no
;;; longer necessary (i.e when the port or the window is destroyed).
(defclass sdl3.image (sdl3.resource)
  ((clim-object :reader sdl3-image-design)
   (carray :initarg :carray :reader sdl3-image-carray)
   (surface :initarg :surface :reader sdl3-image-surface)))

(defun make-sdl3-image (&key design surface carray)
  (make-instance 'sdl3.image :clim-object design :surface surface :carray carray))

;;; FIXME CLIM should and will have more image formats ranging from
;;; black/white to full RGBA (like here). When we get to it then tthis
;;; function will need to account for other pattern types too.
(define-sdl3-request sdl3-create-rgb-surface-from-image (design)
  (check-type design image-pattern)
  (let* ((array (pattern-array design))
         (width (pattern-width design))
         (height (pattern-height design))
         (pitch (* 4 width))
         (array-type `(:array :uint32 ,height ,width)))
    (let* ((c-array (cffi:foreign-array-alloc array array-type))
           (surface (eikonal.clim.sdl3.ffi.functions:sdl-create-surface-from
                     width height
                     eikonal.clim.sdl3.ffi:+sdl-pixelformat-argb8888+
                     c-array pitch)))
      (make-sdl3-image :design design :surface surface :carray c-array))))

(defmethod free-sdl3-resource ((object sdl3.image))
  (let ((surface (sdl3-image-surface object))
        (carray (sdl3-image-carray object)))
    (eikonal.clim.sdl3.ffi.functions:sdl-destroy-surface surface)
    (cffi:foreign-array-free carray)
    (autowrap:invalidate surface)))


;;; Cursor maintains a image. We could reuse the design cache but it will be
;;; cleaner to have cursors in a separate collection.

(defclass sdl3.cursor (sdl3.resource)
  ((clim-object :reader sdl3-cursor-design)
   (image :initarg :image :reader sdl3-cursor-image)
   (cursor :initarg :cursor :reader sdl3-cursor-ptr)))

(defun make-sdl3-cursor (&key object image cursor)
  (make-instance 'sdl3.cursor :clim-object object :image image :cursor cursor))

;;; SDL3 (unlike CLIM) allows specifying "hot-x" and "hot-y" as a tip of the
;;; pointer. Perhaps this is a good opportunity for adding an extension.
(define-sdl3-request sdl3-create-color-cursor (design)
  (let* ((image (sdl3-create-rgb-surface-from-image design))
         (surface (sdl3-image-surface image)) ;                      x y
         (cursor (eikonal.clim.sdl3.ffi.functions:sdl-create-color-cursor surface 0 0)))
    (make-sdl3-cursor :object (list :cursor design) :image image :cursor cursor)))

(define-sdl3-request sdl3-create-system-cursor (cursor-name)
  (let* ((cur-id (map-system-cursor cursor-name))
         (cursor (eikonal.clim.sdl3.ffi.functions:sdl-create-system-cursor cur-id)))
    (eikonal.clim.sdl3.ffi.functions:sdl-set-cursor cursor)
    (make-sdl3-cursor :object (list :cursor cursor-name) :image nil :cursor cursor)))

#+ (or) ;; black-white-transparent-inverted cursor.
(define-sdl3-request sdl3-create-cursor (data mask w h hot-x hot-y)
  (error "ENOTIMLEMENTED"))

(defmethod free-sdl3-resource ((object sdl3.cursor))
  (let ((cursor (sdl3-cursor-ptr object)))
    (alx:when-let ((image (sdl3-cursor-image object)))
      (free-sdl3-resource image))
    (eikonal.clim.sdl3.ffi.functions:sdl-destroy-cursor cursor)
    (autowrap:invalidate cursor)))
