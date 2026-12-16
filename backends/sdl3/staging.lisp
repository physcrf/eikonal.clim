;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2026 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Staging the frame for the render-based ports (:SDL3-SOFT and :SDL3-HW).
;;;
;;; The frame is drawn by the CLIM thread into the image of the mirror, while
;;; it is presented by the SDL3 loop, i.e by another thread. The loop would
;;; read the image at an arbitrary moment, and that includes the moment when a
;;; sheet has been cleared but not redrawn yet - HANDLE-REPAINT of the
;;; logic-cube example clears the whole sheet before it draws the cube, so
;;; presenting such a frame makes the window flicker.
;;;
;;; To avoid this the frame is copied to a staging buffer when the output is
;;; forced, i.e by the thread which draws it and when the frame is complete.
;;; The loop uploads the staged frame to the presenter (a texture or a window
;;; surface) instead of reading the image.

(in-package #:eikonal.clim.sdl3)

(defclass staging-mirror-mixin ()
  ((staging-region
    ;; NIL - the mirror has no frame at all (i.e the window is shown before
    ;; the sheet geometry is allocated), +NOWHERE+ - there is nothing to
    ;; upload, otherwise the region of the frame held by the buffer.
    :initform nil
    :accessor mirror-staging-region)
   (staging-frame-size
    ;; The size of the staged frame (a cons of the width and the height).
    :initform nil
    :accessor mirror-staging-frame-size)
   (staging-pitch
    ;; The amount of bytes per row of the staged region.
    :initform 0
    :accessor mirror-staging-pitch)
   (staging-buffer
    :initform nil
    :accessor mirror-staging-buffer)
   (staging-buffer-size
    :initform 0
    :accessor mirror-staging-buffer-size)
   (staging-present-pending
    ;; Set while a present request for this mirror has been enqueued and not
    ;; processed yet. While it is set CAPTURE-MIRROR-FRAME merges new damage
    ;; into the staged region instead of enqueueing another request.
    :initform nil
    :accessor mirror-staging-present-pending)
   ;; The staging buffer is filled in by the drawing thread and it is read by
   ;; the SDL3 thread.
   (staging-lock
    :initform (eikonal.clim.sys:make-lock "SDL3 staged frame")
    :reader mirror-staging-lock)))

(defgeneric mirror-frame-valid-p (mirror image)
  (:documentation
   "Does the presenter of MIRROR hold the frame of IMAGE already? When it does
not then the whole frame must be captured (and uploaded)."))

(defmethod mirror-frame-valid-p (mirror image)
  (declare (ignore mirror image))
  t)

(defun ensure-staging-buffer (mirror size)
  "Return a foreign buffer of at least SIZE bytes owned by MIRROR."
  (declare (type fixnum size))
  (when (> size (mirror-staging-buffer-size mirror))
    (alx:when-let ((buffer (mirror-staging-buffer mirror)))
      (cffi:foreign-free buffer))
    (setf (mirror-staging-buffer mirror)
          (cffi:foreign-alloc :uint32 :count (ceiling size 4))
          (mirror-staging-buffer-size mirror) (* 4 (ceiling size 4))))
  (mirror-staging-buffer mirror))

(defun clip-region-to-image (image region)
  "Return the rectangle (values X1 Y1 X2 Y2) of REGION clipped to the bounds of
IMAGE, or NIL when the clipped region is empty."
  ;; NOTE REGION may be +EVERYWHERE+, so it must be intersected with the image
  ;; bounding rectangle before we ask for its bounding rectangle.
  (with-bounding-rectangle* (x1 y1 x2 y2)
      (region-intersection region (bounding-rectangle image))
    (let ((x1 (max 0 (floor x1)))
          (y1 (max 0 (floor y1)))
          (x2 (min (pattern-width image) (ceiling x2)))
          (y2 (min (pattern-height image) (ceiling y2))))
      (when (and (plusp (- x2 x1)) (plusp (- y2 y1)))
        (values x1 y1 x2 y2)))))

(cffi:defcfun ("memcpy" %memcpy) :pointer
  (destination :pointer) (source :pointer) (size :size))

(defun copy-pattern-rows (array x1 y1 x2 y2 destination pitch)
  "Copy the rows [Y1, Y2) of the columns [X1, X2) of ARRAY (a 2D ARGB array)
to the foreign memory at DESTINATION, whose consecutive rows are PITCH bytes
apart. DESTINATION points at the first destination pixel (the one that
corresponds to X1 Y1)."
  (declare (type (simple-array (unsigned-byte 32) (* *)) array)
           (type fixnum x1 y1 x2 y2 pitch))
  (when (or (<= x2 x1) (<= y2 y1))
    (return-from copy-pattern-rows (values)))
  #+sbcl
  ;; A row is a contiguous range of the storage of the array, so it can be
  ;; copied with one memcpy instead of a MEM-REF per pixel.
  (let* ((storage (sb-ext:array-storage-vector array))
         (sap (sb-sys:vector-sap storage))
         (width (array-dimension array 1))
         (row-bytes (* 4 (- x2 x1))))
    (declare (type fixnum width row-bytes))
    (loop for y of-type fixnum from y1 below y2
          for dest = destination then (cffi:inc-pointer dest pitch)
          do (%memcpy dest (sb-sys:sap+ sap (* 4 (+ (* y width) x1)))
                      row-bytes)))
  #-sbcl
  (loop for y of-type fixnum from y1 below y2
        do (loop for x of-type fixnum from x1 below x2
                 for offset of-type fixnum from 0 by 4
                 do (setf (cffi:mem-ref destination :uint32
                                        (+ (* (- y y1) pitch) offset))
                          (aref array y x))))
  (values))

(defun copy-image-region-to-buffer (image buffer x1 y1 x2 y2)
  ;; The image is an instance of the type ARGB-PIXEL-ARRAY (a simple-array of
  ;; (unsigned-byte 32)). The type is not exported from EIKONAL.CLIM.RENDER.
  (declare (type (simple-array (unsigned-byte 32) (* *)) image)
           (type cffi:foreign-pointer buffer)
           (type fixnum x1 y1 x2 y2)
           (optimize (speed 3) (safety 1)))
  (copy-pattern-rows image x1 y1 x2 y2 buffer (* 4 (- x2 x1))))

(defun capture-image-region (mirror image x1 y1 x2 y2)
  "Copy the pixels of the rectangle X1 Y1 X2 Y2 of IMAGE to the staging buffer
of MIRROR and return the region of the copied pixels."
  (let* ((pitch (* 4 (- x2 x1)))
         (height (- y2 y1))
         (buffer (ensure-staging-buffer mirror (* pitch height))))
    (copy-image-region-to-buffer (pattern-array image) buffer x1 y1 x2 y2)
    (setf (mirror-staging-pitch mirror) pitch)
    (make-bounding-rectangle x1 y1 x2 y2)))

(defun %stage-frame (mirror image region)
  "Copy REGION of IMAGE to the staging buffer of MIRROR. The staging lock must
be held by the caller."
  (multiple-value-bind (x1 y1 x2 y2) (clip-region-to-image image region)
    (setf (mirror-staging-region mirror)
          (if x1 (capture-image-region mirror image x1 y1 x2 y2) +nowhere+)
          (mirror-staging-frame-size mirror)
          (cons (pattern-width image) (pattern-height image)))
    t))

(defun stage-frame (mirror image region)
  "Copy REGION of IMAGE to the staging buffer of MIRROR and record it as the
staged frame. A caller which asserts that the frame is complete may use this
function instead of CAPTURE-MIRROR-FRAME (i.e the test suite does)."
  (eikonal.clim.sys:with-lock-held ((mirror-staging-lock mirror))
    (%stage-frame mirror image region)))

(defun staged-whole-frame-p (mirror)
  "Does the staged region cover the whole staged frame? When it does not, then
the staged buffer can't be used to repaint a whole window (i.e after the
presenter has been reallocated and the frame must be uploaded in full)."
  (let ((region (mirror-staging-region mirror))
        (size (mirror-staging-frame-size mirror)))
    (and size
         (regionp region)
         (not (region-equal region +nowhere+))
         (with-bounding-rectangle* (x1 y1 x2 y2) region
           (and (<= x1 0) (<= y1 0)
                (>= (ceiling x2) (car size))
                (>= (ceiling y2) (cdr size)))))))

(defun capture-mirror-frame (mirror)
  "Capture the frame of MIRROR to its staging buffer. This must be called by
the thread which draws the frame (i.e the CLIM thread) when the output is
forced - the frame is complete at that moment.

Returns T when the caller must enqueue a new present request. When a request
is already pending, the new damage is merged into the pending staged region
and NIL is returned - the pending request will upload the merged region."
  (eikonal.clim.sys:with-lock-held ((mirror-staging-lock mirror))
    (eikonal.clim.render:with-image-locked (mirror)
      (let* ((image (eikonal.clim.render:image-mirror-image mirror))
             (dirty (eikonal.clim.render:image-dirty-region mirror))
             (fresh (and image (not (mirror-frame-valid-p mirror image))))
             (pending (mirror-staging-present-pending mirror)))
        (cond
          ((null image)
           ;; The window is shown (and repainted by the window manager) before
           ;; the sheet geometry is allocated, so there may be no frame at all.
           (setf (mirror-staging-region mirror) nil
                 (mirror-staging-frame-size mirror) nil)
           (eikonal.clim.render:note-mirror-paint
            :present mirror nil :staged nil)
           (unless pending
             (setf (mirror-staging-present-pending mirror) t))
           (not pending))
          ((and (region-equal dirty +nowhere+) (not fresh))
           ;; The presenter holds the frame already.
           (eikonal.clim.render:note-mirror-paint
            :present mirror nil :staged nil)
           nil)
          (t
           ;; When the presenter holds no valid frame, then the whole window
           ;; must be repainted, so the whole frame is captured. The same
           ;; applies when a pending request belongs to a frame of another
           ;; size - its staged region cannot be merged with the new frame.
           ;; The dirty region is cleared only after the frame has been
           ;; staged: when staging fails (i.e the buffer can't be allocated)
           ;; then the region must be preserved so the frame is repainted.
           ;; 返回值必须是 T 当且仅当调用方需要入队 present：调用方
           ;; （MEDIUM-FINISH-OUTPUT / PORT-FORCE-OUTPUT）靠它决定要不要真的
           ;; 入队。已有 pending 请求时，本次脏区并入它，返回 NIL，避免重复
           ;; present；记录器只是旁路，不能改变这个值 —— 否则窗口永远不
           ;; present，屏幕停在旧表面（2026-12-14「打开之后蓝屏/青屏」）。
           (let* ((size (cons (pattern-width image) (pattern-height image)))
                  (whole (or fresh
                             (not (equal (mirror-staging-frame-size mirror) size))))
                  (region
                    (cond
                      (whole +everywhere+)
                      ((and pending
                            (regionp (mirror-staging-region mirror))
                            (not (region-equal (mirror-staging-region mirror)
                                               +nowhere+)))
                       ;; An earlier request is waiting for the SDL3 thread.
                       ;; Its staged buffer holds only the earlier region; the
                       ;; image still has both regions, so stage their union
                       ;; and let the pending request upload it.
                       (region-union (mirror-staging-region mirror) dirty))
                      (t dirty))))
             (prog1 (prog1 (%stage-frame mirror image region)
                      (eikonal.clim.render:note-mirror-paint
                       :present mirror (mirror-staging-region mirror)
                       :fresh fresh :staged t))
               (unless pending
                 (setf (mirror-staging-present-pending mirror) t))
               (setf (eikonal.clim.render:image-dirty-region mirror)
                     +nowhere+))
             (not pending))))))))
