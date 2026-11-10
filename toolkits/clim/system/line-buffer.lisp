;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; A small line buffer used by the input editor.
;;;
;;; This replaces the old external buffer dependency with a self-contained
;;; implementation: a buffer is a vector of lines, a line is a gap buffer of
;;; items (usually characters), and cursors are attached to lines at item
;;; positions.  The protocol deliberately mirrors the subset that the Edward
;;; input editor used before this in-tree buffer, so INTERNAL-BUFFER.LISP and
;;; the command layer keep their shape.
;;;
;;; The update protocol is the one the input editing stream expects: each line
;;; carries a creation and a modification timestamp, and UPDATE walks the buffer
;;; calling SKIP for unchanged runs and CREATE / MODIFY for changed lines.

(defpackage #:eikonal.clim.line-buffer
  (:use #:common-lisp)
  (:export
   ;; Classes.
   #:buffer
   #:line
   #:cursor
   ;; Conditions.
   #:buffer-error
   #:beginning-of-line
   #:end-of-line
   #:beginning-of-buffer
   #:end-of-buffer
   #:cursor-attached
   #:cursor-detached
   #:line-detached
   ;; Buffer protocol.
   #:line-count
   #:item-count
   #:find-line
   #:items
   #:update
   #:current-time
   ;; Line protocol.
   #:first-line-p
   #:last-line-p
   #:line-number
   #:item-at-position
   #:insert-item-at-position
   #:delete-item-at-position
   #:split-line-at-position
   #:join-line
   #:buffer
   #:line
   ;; Cursor protocol.
   #:cursor-position
   #:cursor-attached-p
   #:cursor-stickiness
   #:attach-cursor
   #:detach-cursor
   #:beginning-of-line-p
   #:end-of-line-p
   #:beginning-of-line
   #:end-of-line
   #:beginning-of-buffer-p
   #:end-of-buffer-p
   #:forward-item
   #:backward-item
   #:item-before-cursor
   #:item-after-cursor
   #:insert-item
   #:delete-item
   #:erase-item
   #:split-line))

(in-package #:eikonal.clim.line-buffer)

;;; Conditions.

(define-condition buffer-error (error)
  ())

;;; A position before the first item (or a negative line number).
(define-condition beginning-of-line (buffer-error)
  ())

;;; A position beyond the last insertion point, or an item access at the end
;;; of a line.
(define-condition end-of-line (buffer-error)
  ())

(define-condition beginning-of-buffer (buffer-error)
  ())

;;; An operation that needs a following line, or a line number past the end.
(define-condition end-of-buffer (buffer-error)
  ())

(define-condition cursor-attached (buffer-error)
  ())

(define-condition cursor-detached (buffer-error)
  ())

(define-condition line-detached (buffer-error)
  ())

;;; Classes.

(defclass line ()
  ((%contents
    :initarg :contents
    :accessor %contents
    :initform (make-array 0 :adjustable t :fill-pointer 0))
   (%cursors
    :initarg :cursors
    :accessor %cursors
    :initform '())
   (%buffer
    :initform nil
    :accessor %line-buffer)
   ;; An open line stores its items in a gap buffer.
   (%gap-start
    :initform 0
    :accessor %gap-start)
   (%gap-end
    :initform 0
    :accessor %gap-end)
   (%open-line-p
    :initform nil
    :accessor %open-line-p)
   (%create-time
    :initform 0
    :accessor %create-time)
   (%modify-time
    :initform 0
    :accessor %modify-time)))

(defmethod print-object ((object line) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (let ((count (length (%contents object))))
      (format stream "~D item~:P~:[~; open~]"
              (if (%open-line-p object)
                  (item-count object)
                  count)
              (%open-line-p object)))))

(defclass cursor ()
  ((%line
    :initform nil
    :accessor %cursor-line)
   (%cursor-position
    :initform 0
    :accessor %cursor-position)
   (%cursor-stickiness
    :initarg :stickiness
    :reader cursor-stickiness
    :initform :rsticky)))

(defclass buffer ()
  ((%lines
    :initform (make-array 0 :adjustable t :fill-pointer 0)
    :accessor %lines)
   (%current-time
    :initform 0
    :accessor current-time)))

(defmethod initialize-instance :after ((buffer buffer) &key initial-line)
  (when initial-line
    (setf (%line-buffer initial-line) buffer
          (%create-time initial-line) 0
          (%modify-time initial-line) 0)
    (vector-push-extend initial-line (%lines buffer))))

;;; Gap buffer maintenance.  A gap buffer keeps character insertion cheap even
;;; when a large chunk is pasted into the input editor.

(defun ensure-opened-line (line)
  (unless (%open-line-p line)
    (let* ((contents (%contents line))
           (item-count (length contents))
           (new-length (max 32 item-count))
           (new-contents (make-array new-length
                                     :element-type (array-element-type contents))))
      (replace new-contents contents :start1 (- new-length item-count) :start2 0)
      (setf (%contents line) new-contents
            (%gap-start line) 0
            (%gap-end line) (- new-length item-count)
            (%open-line-p line) t)))
  nil)

(defun ensure-closed-line (line)
  (when (%open-line-p line)
    (let* ((item-count (item-count line))
           (contents (%contents line))
           (new-contents (make-array item-count
                                     :element-type (array-element-type contents))))
      (replace new-contents contents :start1 0 :start2 0 :end2 (%gap-start line))
      (replace new-contents contents :start1 (%gap-start line) :start2 (%gap-end line))
      (setf (%contents line) new-contents
            (%open-line-p line) nil)))
  nil)

(defun %touch-line (line)
  (let ((buffer (%line-buffer line)))
    (when buffer
      (setf (%modify-time line) (incf (current-time buffer))))))

;;; Buffer protocol.

(defmethod line-count ((buffer buffer))
  (length (%lines buffer)))

(defmethod item-count ((buffer buffer))
  (loop for line across (%lines buffer)
        sum (item-count line)))

(defmethod find-line ((buffer buffer) line-number)
  (when (minusp line-number)
    (error 'beginning-of-buffer))
  (when (>= line-number (line-count buffer))
    (error 'end-of-buffer))
  (aref (%lines buffer) line-number))

(defmethod items ((line line) &key (start 0) (end nil))
  (ensure-closed-line line)
  (let ((contents (%contents line)))
    (if (and (zerop start) (null end))
        contents
        (subseq contents start end))))

(defmethod item-count ((line line))
  (if (%open-line-p line)
      (- (length (%contents line)) (- (%gap-end line) (%gap-start line)))
      (length (%contents line))))

(defmethod item-at-position ((line line) position)
  (when (minusp position)
    (error 'beginning-of-line))
  (when (>= position (item-count line))
    (error 'end-of-line))
  (if (%open-line-p line)
      (aref (%contents line)
            (if (< position (%gap-start line))
                position
                (+ position (- (%gap-end line) (%gap-start line)))))
      (aref (%contents line) position)))

;;; Line splitting and joining.

(defun %split-line (line position)
  (ensure-closed-line line)
  (let* ((contents (%contents line))
         (new-contents (subseq contents position))
         (new-line (make-instance (class-of line)
                                  :cursors '()
                                  :contents new-contents)))
    (setf (%contents line) (subseq contents 0 position))
    (setf (%cursors new-line)
          (loop for cursor in (%cursors line)
                when (or (and (eq (cursor-stickiness cursor) :rsticky)
                              (>= (%cursor-position cursor) position))
                         (and (eq (cursor-stickiness cursor) :lsticky)
                              (> (%cursor-position cursor) position)))
                  collect cursor))
    (loop for cursor in (%cursors new-line)
          do (setf (%cursor-line cursor) new-line)
             (decf (%cursor-position cursor) position))
    (setf (%cursors line)
          (set-difference (%cursors line) (%cursors new-line)))
    new-line))

(defun %join-lines (line1 line2)
  (ensure-closed-line line1)
  (ensure-closed-line line2)
  (loop with length = (length (%contents line1))
        for cursor in (%cursors line2)
        do (setf (%cursor-line cursor) line1)
           (incf (%cursor-position cursor) length)
           (push cursor (%cursors line1)))
  (setf (%contents line1)
        (concatenate 'vector (%contents line1) (%contents line2))
        (%cursors line2) '()
        (%line-buffer line2) nil)
  nil)

(defun %insert-line-after (buffer line new-line)
  (let* ((lines (%lines buffer))
         (position (position line lines)))
    (unless position
      (error 'line-detached))
    (vector-push-extend new-line lines)
    (loop for index downfrom (1- (length lines)) above (1+ position)
          do (setf (aref lines index) (aref lines (1- index))))
    (setf (aref lines (1+ position)) new-line)
    (setf (%line-buffer new-line) buffer)))

(defun %remove-line (buffer line)
  (let* ((lines (%lines buffer))
         (position (position line lines)))
    (unless position
      (error 'line-detached))
    (loop for index from position below (1- (length lines))
          do (setf (aref lines index) (aref lines (1+ index))))
    (decf (fill-pointer lines))
    (setf (%line-buffer line) nil)
    nil))

;;; Line protocol.

(defmethod buffer ((line line))
  (%line-buffer line))

(defmethod line-number ((line line))
  (let ((buffer (%line-buffer line)))
    (unless buffer
      (error 'line-detached))
    (or (position line (%lines buffer))
        (error 'line-detached))))

(defmethod first-line-p ((line line))
  (and (%line-buffer line)
       (zerop (line-number line))))

(defmethod last-line-p ((line line))
  (let ((buffer (%line-buffer line)))
    (and buffer
         (= (line-number line) (1- (line-count buffer))))))

(defmethod insert-item-at-position ((line line) item position)
  (when (minusp position)
    (error 'beginning-of-line))
  (when (> position (item-count line))
    (error 'end-of-line))
  (ensure-opened-line line)
  (let ((contents (%contents line)))
    (cond ((= (%gap-start line) (%gap-end line))
           (let* ((new-length (* 2 (length contents)))
                  (diff (- new-length (length contents)))
                  (new-contents (make-array new-length)))
             (replace new-contents contents
                      :start2 0 :start1 0 :end2 position)
             (replace new-contents contents
                      :start2 position :start1 (+ position diff))
             (setf (%gap-start line) position)
             (setf (%gap-end line) (+ position diff))
             (setf (%contents line) new-contents)))
          ((< position (%gap-start line))
           (decf (%gap-end line) (- (%gap-start line) position))
           (replace contents contents :start2 position :end2 (%gap-start line)
                                      :start1 (%gap-end line))
           (setf (%gap-start line) position))
          ((> position (%gap-start line))
           (replace contents contents :start2 (%gap-end line)
                                      :start1 (%gap-start line) :end1 position)
           (incf (%gap-end line) (- position (%gap-start line)))
           (setf (%gap-start line) position))
          (t nil))
    (setf (aref (%contents line) (%gap-start line)) item)
    (incf (%gap-start line))
    (loop for cursor in (%cursors line)
          do (when (or (> (%cursor-position cursor) position)
                       (and (= (%cursor-position cursor) position)
                            (eq (cursor-stickiness cursor) :rsticky)))
               (incf (%cursor-position cursor)))))
  (%touch-line line)
  nil)

(defmethod delete-item-at-position ((line line) position)
  (when (minusp position)
    (error 'beginning-of-line))
  (when (>= position (item-count line))
    (error 'end-of-line))
  (ensure-opened-line line)
  (let ((contents (%contents line)))
    (cond ((< position (%gap-start line))
           (decf (%gap-end line) (- (%gap-start line) position))
           (replace contents contents
                    :start2 position :end2 (%gap-start line)
                    :start1 (%gap-end line))
           (setf (%gap-start line) position))
          ((> position (%gap-start line))
           (replace contents contents
                    :start2 (%gap-end line)
                    :start1 (%gap-start line) :end1 position)
           (incf (%gap-end line) (- position (%gap-start line)))
           (setf (%gap-start line) position))
          (t nil))
    (incf (%gap-end line))
    (when (and (> (length contents) 32)
               (> (- (%gap-end line) (%gap-start line))
                  (* 3/4 (length contents))))
      (let* ((new-length (floor (length contents) 2))
             (diff (- (length contents) new-length))
             (new-contents (make-array new-length)))
        (replace new-contents contents
                 :start2 0 :start1 0 :end2 (%gap-start line))
        (replace new-contents contents
                 :start2 (%gap-end line) :start1 (- (%gap-end line) diff))
        (decf (%gap-end line) diff)
        (setf (%contents line) new-contents)))
    (loop for cursor in (%cursors line)
          do (when (> (%cursor-position cursor) position)
               (decf (%cursor-position cursor)))))
  (%touch-line line)
  nil)

(defmethod split-line-at-position ((line line) position)
  (when (minusp position)
    (error 'beginning-of-line))
  (when (> position (item-count line))
    (error 'end-of-line))
  (let* ((buffer (buffer line))
         (new-line (%split-line line position))
         (time (incf (current-time buffer))))
    (setf (%create-time new-line) time
          (%modify-time new-line) time
          (%modify-time line) time)
    (%insert-line-after buffer line new-line)
    nil))

(defmethod join-line ((line line))
  (let* ((buffer (buffer line))
         (line-number (line-number line)))
    (when (= line-number (1- (line-count buffer)))
      (error 'end-of-buffer))
    (let ((next-line (find-line buffer (1+ line-number))))
      (%join-lines line next-line)
      (%remove-line buffer next-line)
      (%touch-line line)))
  nil)

;;; Cursor protocol.

(defmethod cursor-attached-p ((cursor cursor))
  (not (null (%cursor-line cursor))))

(defmethod line ((cursor cursor))
  (or (%cursor-line cursor)
      (error 'cursor-detached)))

(defmethod cursor-position ((cursor cursor))
  (unless (cursor-attached-p cursor)
    (error 'cursor-detached))
  (%cursor-position cursor))

(defmethod (setf cursor-position) :before (new-position (cursor cursor))
  (unless (cursor-attached-p cursor)
    (error 'cursor-detached))
  (when (minusp new-position)
    (error 'beginning-of-line))
  (when (> new-position (item-count (line cursor)))
    (error 'end-of-line)))

(defmethod (setf cursor-position) (new-position (cursor cursor))
  (setf (%cursor-position cursor) new-position))

(defmethod attach-cursor ((cursor cursor) (line line) &optional (position 0))
  (when (cursor-attached-p cursor)
    (error 'cursor-attached))
  (unless (<= 0 position (item-count line))
    (error 'end-of-line))
  (push cursor (%cursors line))
  (setf (%cursor-line cursor) line
        (%cursor-position cursor) position)
  nil)

(defmethod detach-cursor ((cursor cursor))
  (let ((line (line cursor)))
    (setf (%cursors line) (remove cursor (%cursors line)))
    (setf (%cursor-line cursor) nil)
    nil))

(defmethod buffer ((cursor cursor))
  (buffer (line cursor)))

(defmethod line-number ((cursor cursor))
  (line-number (line cursor)))

(defmethod item-count ((cursor cursor))
  (item-count (line cursor)))

(defmethod items ((cursor cursor) &key (start 0) end)
  (items (line cursor) :start start :end end))

(defmethod beginning-of-line-p ((cursor cursor))
  (zerop (cursor-position cursor)))

(defmethod end-of-line-p ((cursor cursor))
  (= (cursor-position cursor) (item-count cursor)))

(defmethod beginning-of-line ((cursor cursor))
  (setf (cursor-position cursor) 0))

(defmethod end-of-line ((cursor cursor))
  (setf (cursor-position cursor) (item-count cursor)))

(defmethod beginning-of-buffer-p ((cursor cursor))
  (and (first-line-p (line cursor))
       (beginning-of-line-p cursor)))

(defmethod end-of-buffer-p ((cursor cursor))
  (and (last-line-p (line cursor))
       (end-of-line-p cursor)))

(defmethod forward-item ((cursor cursor))
  (incf (cursor-position cursor)))

(defmethod backward-item ((cursor cursor))
  (decf (cursor-position cursor)))

(defmethod item-before-cursor ((cursor cursor))
  (item-at-position (line cursor) (1- (cursor-position cursor))))

(defmethod item-after-cursor ((cursor cursor))
  (item-at-position (line cursor) (cursor-position cursor)))

(defmethod insert-item ((cursor cursor) item)
  (insert-item-at-position (line cursor) item (cursor-position cursor)))

(defmethod delete-item ((cursor cursor))
  (delete-item-at-position (line cursor) (cursor-position cursor)))

(defmethod erase-item ((cursor cursor))
  (delete-item-at-position (line cursor) (1- (cursor-position cursor))))

(defmethod split-line ((cursor cursor))
  (split-line-at-position (line cursor) (cursor-position cursor)))

(defmethod join-line ((cursor cursor))
  (join-line (line cursor)))

;;; Update protocol.

(defmethod update ((buffer buffer) time sync skip modify create)
  (let ((time (or time -1))
        (skip-count 0)
        (saw-change nil))
    (flet ((flush-skip ()
             (when (plusp skip-count)
               (funcall skip skip-count)
               (setf skip-count 0))))
      (loop for line across (%lines buffer)
            do (cond ((> (%create-time line) time)
                      (flush-skip)
                      (funcall create line)
                      (setf saw-change t))
                     ((> (%modify-time line) time)
                      (flush-skip)
                      (funcall modify line)
                      (setf saw-change t))
                     (t
                      (when saw-change
                        (funcall sync line))
                      (incf skip-count))))
      (flush-skip)
      (current-time buffer))))
