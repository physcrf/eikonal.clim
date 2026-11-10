;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2020-2024 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; The implementation of the internal buffer. Includes a sub-editor, cursors,
;;; slides and the kill ring. This file contains no "visual" representation
;;; and is not concerned with sheets and streams.


(in-package "EIKONAL.CLIM.INTERNALS")

(defclass internal-buffer (eikonal.clim.line-buffer:buffer)
  ((string-timestamp
    :accessor internal-buffer-string-timestamp
    :initform -1)
   (string
    :reader %internal-buffer-string
    :initform (make-array 0 :element-type 'character
                            :adjustable t
                            :fill-pointer t))
   ;; For convenience each buffer has a "headless" edit cursor. Clients will
   ;; usually define their own cursors that are drawn.
   (headless-cursor
    :reader internal-buffer-cursor
    :initform (make-instance 'eikonal.clim.line-buffer:cursor :stickiness :rsticky)))
  (:default-initargs
   :initial-line (make-instance 'eikonal.clim.line-buffer:line)))

(defmethod initialize-instance :after ((buffer internal-buffer) &key)
  (let ((cursor (internal-buffer-cursor buffer)))
    (eikonal.clim.line-buffer:attach-cursor cursor (eikonal.clim.line-buffer:find-line buffer 0))
    (values buffer cursor)))

(defun make-internal-buffer ()
  (make-instance 'internal-buffer))

(defun internal-buffer-string (buffer)
  (let ((string (%internal-buffer-string buffer))
        (time (eikonal.clim.line-buffer:current-time buffer)))
    (unless (= (internal-buffer-string-timestamp buffer) time)
      (setf (internal-buffer-string-timestamp buffer) time)
      (setf (fill-pointer string) 0)
      (with-output-to-string (stream string)
        (flet ((add-line (line)
                 (princ (line-string line) stream)
                 (unless (eikonal.clim.line-buffer:last-line-p line)
                   (terpri stream))))
          (declare (dynamic-extent (function add-line)))
          (map-over-lines #'add-line buffer))))
    string))

;;; The kill ring buffer has the same representation as the internal buffer so
;;; adding and getting the kill object is just a fancy name for inserting a
;;; fresh line and getting items from a specified line.

;;; This function adds the object in a fresh line of the buffer.
(defun smooth-add-kill-object (buffer object merge)
  ;; The cursor is always located at the end of the line.
  (let ((cursor (internal-buffer-cursor buffer)))
    (ecase merge
      ((nil)
       (eikonal.clim.line-buffer:end-of-line cursor)
       (unless (eikonal.clim.line-buffer:beginning-of-buffer-p cursor)
         (eikonal.clim.line-buffer:split-line cursor)))
      (:front
       (eikonal.clim.line-buffer:beginning-of-line cursor))
      (:back
       (eikonal.clim.line-buffer:end-of-line cursor)))
    (smooth-insert-items cursor object)))

;;; This function moves the cursor in the buffer and returns the line items.
(defun smooth-get-kill-object (buffer &optional (offset 0))
  (let ((cursor (internal-buffer-cursor buffer)))
    (unless (zerop offset)
      (smooth-warp-line (eikonal.clim.line-buffer:buffer cursor) cursor offset)
      (eikonal.clim.line-buffer:end-of-line cursor))
    (eikonal.clim.line-buffer:items cursor)))

#+ (or)
(defun print-killring-buffer (cursor offset)
  (format *debug-io* "---------------------~%")
  (map-over-lines (lambda (p)
                    (cond ((and (zerop offset)
                                (cursor= p cursor))
                           (format *debug-io* "= kill: ~a~%" (line-string p)))
                          ((cursor= p cursor)
                           (format *debug-io* "< kill: ~a~%" (line-string p)))
                          ((= (mod (+ (eikonal.clim.line-buffer:line-number cursor) offset)
                                   (eikonal.clim.line-buffer:line-count (eikonal.clim.line-buffer:buffer cursor)))
                              (eikonal.clim.line-buffer:line-number p))
                           (format *debug-io* "> kill: ~a~%" (line-string p)))
                          ((format *debug-io* "  kill: ~a~%" (line-string p)))))
                  (eikonal.clim.line-buffer:buffer cursor)))

(defun mark-visible-p (mark)
  (and (mark-attached-p mark)
       (mark-visibility mark)))

;;; Mark is a visual object (external to the buffer) that points at one or more
;;; of its elements. Specifically: the superclass of cursors and slides.
(defclass buffer-mark ()
  ((visibility :initarg :visibility :accessor mark-visibility)
   (properties :initarg :properties :accessor mark-properties))
  (:default-initargs :visibility t :properties '()))



;;; Cursors implement behavior of input cursor and a visual object.

(defclass buffer-cursor (buffer-mark standard-text-cursor eikonal.clim.line-buffer:cursor) ())

(defmethod mark-attached-p ((mark eikonal.clim.line-buffer:cursor))
  (eikonal.clim.line-buffer:cursor-attached-p mark))

(defmethod attach-mark ((cursor eikonal.clim.line-buffer:cursor) position)
  (smooth-set-position cursor position))

(defmethod detach-mark ((mark eikonal.clim.line-buffer:cursor))
  (when (mark-attached-p mark)
    (eikonal.clim.line-buffer:detach-cursor mark)))

(defun make-buffer-cursor (stickiness)
  (make-instance 'buffer-cursor :stickiness stickiness))

;;; Slides may represent a pointer selection, last yank, an annotation etc. They
;;; may overlap or span multiple lines.

(defclass buffer-slide (buffer-mark)
  ((lcursor :initarg :lcursor :reader lcursor)
   (rcursor :initarg :rcursor :reader rcursor)
   (%anchor :initarg :%anchor :accessor %anchor)))

(defmethod print-object ((self buffer-slide) stream)
  (print-unreadable-object (self stream :type nil :identity nil)
    (if (mark-attached-p self)
        (let ((lcursor (lcursor self))
              (rcursor (rcursor self)))
          (format stream "SLIDE ~a:~a ~a:~a"
                  (eikonal.clim.line-buffer:line-number (eikonal.clim.line-buffer:line lcursor))
                  (eikonal.clim.line-buffer:cursor-position lcursor)
                  (eikonal.clim.line-buffer:line-number (eikonal.clim.line-buffer:line rcursor))
                  (eikonal.clim.line-buffer:cursor-position rcursor)))
        (format stream "SLIDE (inactive)"))))

(defun make-buffer-slide (&optional anchor)
  (let ((c1 (make-buffer-cursor :lsticky))
        (c2 (make-buffer-cursor :rsticky)))
    (when anchor
      (smooth-set-position c1 anchor)
      (smooth-set-position c2 anchor))
    (make-instance 'buffer-slide :%anchor c1 :lcursor c1 :rcursor c2)))

(defmethod mark-attached-p ((mark buffer-slide))
  (mark-attached-p (%anchor mark)))

(defmethod attach-mark ((slide buffer-slide) position)
  (smooth-set-position (lcursor slide) position)
  (smooth-set-position (rcursor slide) position))

(defmethod detach-mark ((slide buffer-slide))
  (detach-mark (lcursor slide))
  (detach-mark (rcursor slide)))

(defun move-buffer-slide (slide position &optional extension)
  (attach-mark slide position)
  (when extension
    (extend-buffer-slide slide extension)))

(defun extend-buffer-slide (slide position)
  (let ((anchor (%anchor slide))
        (lcursor (lcursor slide))
        (rcursor (rcursor slide)))
    (if (cursor<= position anchor)
        (progn
          (smooth-set-position rcursor anchor)
          (smooth-set-position lcursor position)
          (setf (%anchor slide) rcursor))
        (progn
          (smooth-set-position lcursor anchor)
          (smooth-set-position rcursor position)
          (setf (%anchor slide) lcursor)))))

;;; Line-buffer "smooth" utilities - CLIM spec operates on positions treating
;;; the input buffer as a vector. On the other hand the line buffer keeps each
;;; line as a separate entity, so we need to make things transparent and allow
;;; smooth
;;; transitioning between lines and addressing positions with an integer.

(defun cursor-previous-line (cursor)
  (let ((buf (eikonal.clim.line-buffer:buffer cursor))
        (pos (1- (eikonal.clim.line-buffer:line-number cursor))))
    (eikonal.clim.line-buffer:find-line buf pos)))

(defun cursor-next-line (cursor)
  (let ((buf (eikonal.clim.line-buffer:buffer cursor))
        (pos (1+ (eikonal.clim.line-buffer:line-number cursor))))
    (eikonal.clim.line-buffer:find-line buf pos)))

(defun cursor-linear-position (cursor)
  (loop with buffer = (eikonal.clim.line-buffer:buffer cursor)
        with newlines = (eikonal.clim.line-buffer:line-number cursor)
        with position = (+ newlines (eikonal.clim.line-buffer:cursor-position cursor))
        for linum from 0 below newlines
        for line = (eikonal.clim.line-buffer:find-line buffer linum)
        for count = (eikonal.clim.line-buffer:item-count line)
        do (incf position count)
        finally (return (values position linum count))))

(defun (setf cursor-linear-position) (new-position cursor)
  (loop with buffer = (eikonal.clim.line-buffer:buffer cursor)
        with position = 0
        for linum from 0 below (eikonal.clim.line-buffer:line-count buffer)
        for line = (eikonal.clim.line-buffer:find-line buffer linum)
        when (<= new-position (+ position (eikonal.clim.line-buffer:item-count line))) do
          (eikonal.clim.line-buffer:detach-cursor cursor)
          (eikonal.clim.line-buffer:attach-cursor cursor line (- new-position position))
          (return-from cursor-linear-position
            (eikonal.clim.line-buffer:cursor-position cursor))
        do (incf position (1+ (eikonal.clim.line-buffer:item-count line)))))

;;; Peeking before and after cursor
(defun smooth-item-before-cursor (cursor)
  (cond ((eikonal.clim.line-buffer:beginning-of-buffer-p cursor)
         (beep))
        ((eikonal.clim.line-buffer:beginning-of-line-p cursor)
         #\newline)
        (t
         (eikonal.clim.line-buffer:item-before-cursor cursor))))

(defun smooth-item-after-cursor (cursor)
  (cond ((eikonal.clim.line-buffer:end-of-buffer-p cursor)
         (beep))
        ((eikonal.clim.line-buffer:end-of-line-p cursor)
         #\newline)
        (t
         (eikonal.clim.line-buffer:item-after-cursor cursor))))

;;; "Smooth" operations glide over line boundaries as if we had a linear buffer.

(defun smooth-forward-item (cursor)
  (cond ((eikonal.clim.line-buffer:end-of-buffer-p cursor)
         (beep))
        ((eikonal.clim.line-buffer:end-of-line-p cursor)
         (let ((next (cursor-next-line cursor)))
           (eikonal.clim.line-buffer:detach-cursor cursor)
           (eikonal.clim.line-buffer:attach-cursor cursor next)
           #\newline))
        (t
         (eikonal.clim.line-buffer:forward-item cursor)
         (eikonal.clim.line-buffer:item-before-cursor cursor))))

(defun smooth-backward-item (cursor)
  (cond ((eikonal.clim.line-buffer:beginning-of-buffer-p cursor)
         (beep))
        ((eikonal.clim.line-buffer:beginning-of-line-p cursor)
         (let ((prev (cursor-previous-line cursor)))
           (eikonal.clim.line-buffer:detach-cursor cursor)
           (eikonal.clim.line-buffer:attach-cursor cursor prev)
           (eikonal.clim.line-buffer:end-of-line cursor)
           #\newline))
        (t
         (eikonal.clim.line-buffer:backward-item cursor)
         (eikonal.clim.line-buffer:item-after-cursor cursor))))

(defun smooth-delete-item (cursor)
  (cond ((eikonal.clim.line-buffer:end-of-buffer-p cursor)
         (beep)
         nil)
        ((eikonal.clim.line-buffer:end-of-line-p cursor)
         (eikonal.clim.line-buffer:join-line cursor)
         #\newline)
        (t
         (let ((item (eikonal.clim.line-buffer:item-after-cursor cursor)))
           (eikonal.clim.line-buffer:delete-item cursor)
           item))))

(defun smooth-erase-item (cursor)
  (cond ((eikonal.clim.line-buffer:beginning-of-buffer-p cursor)
         (beep)
         nil)
        ((eikonal.clim.line-buffer:beginning-of-line-p cursor)
         (eikonal.clim.line-buffer:join-line (cursor-previous-line cursor))
         #\newline)
        (t
         (let ((item (eikonal.clim.line-buffer:item-before-cursor cursor)))
           (eikonal.clim.line-buffer:erase-item cursor)
           item))))

(defun smooth-insert-item (cursor item)
  (if (eql item #\newline)
      (eikonal.clim.line-buffer:split-line cursor)
      (eikonal.clim.line-buffer:insert-item cursor item)))

(defun smooth-set-position (cursor destination &optional position)
  (etypecase destination
    (eikonal.clim.line-buffer:line
     (if (eikonal.clim.line-buffer:cursor-attached-p cursor)
         (unless (eq destination (eikonal.clim.line-buffer:line cursor))
           (eikonal.clim.line-buffer:detach-cursor cursor)
           (eikonal.clim.line-buffer:attach-cursor cursor destination))
         (eikonal.clim.line-buffer:attach-cursor cursor destination)))
    (eikonal.clim.line-buffer:cursor
     (smooth-set-position cursor
                          (eikonal.clim.line-buffer:line destination)
                          (eikonal.clim.line-buffer:cursor-position destination)))
    (integer
     (setf (cursor-linear-position cursor) destination))
    (null
     #+ (or) (break "Null destination: ~a ~a." cursor destionation)))
  (when position
    (handler-case (setf (eikonal.clim.line-buffer:cursor-position cursor) position)
      (eikonal.clim.line-buffer:end-of-line ()
        (eikonal.clim.line-buffer:end-of-line cursor)))))

(defun smooth-clean-buffer (buffer cursor)
  (smooth-beg-of-buffer buffer cursor)
  (handler-case (loop (smooth-delete-line cursor))
    (eikonal.clim.line-buffer:end-of-buffer ()))
  (assert (= 1 (eikonal.clim.line-buffer:line-count buffer)))
  (assert (= 0 (eikonal.clim.line-buffer:item-count (eikonal.clim.line-buffer:line cursor)))))

(defun smooth-beg-of-buffer (buffer cursor)
  (symbol-macrolet ((line0 (eikonal.clim.line-buffer:find-line buffer 0)))
    (unless (zerop (eikonal.clim.line-buffer:line-number cursor))
      (eikonal.clim.line-buffer:detach-cursor cursor)
      (eikonal.clim.line-buffer:attach-cursor cursor line0)))
  (eikonal.clim.line-buffer:beginning-of-line cursor))

(defun smooth-end-of-buffer (buffer cursor)
  (let ((cline (eikonal.clim.line-buffer:line cursor))
        (bline (eikonal.clim.line-buffer:find-line buffer (1- (eikonal.clim.line-buffer:line-count buffer)))))
    (unless (eq cline bline)
      (eikonal.clim.line-buffer:detach-cursor cursor)
      (eikonal.clim.line-buffer:attach-cursor cursor bline)))
  (eikonal.clim.line-buffer:end-of-line cursor))

(defun smooth-move-line (buffer cursor offset)
  (let* ((lnum (+ (eikonal.clim.line-buffer:line-number cursor) offset))
         (cpos (eikonal.clim.line-buffer:cursor-position cursor))
         (lmax (1- (eikonal.clim.line-buffer:line-count buffer)))
         (next (eikonal.clim.line-buffer:find-line buffer (clamp lnum 0 lmax))))
    (eikonal.clim.line-buffer:detach-cursor cursor)
    (handler-case (eikonal.clim.line-buffer:attach-cursor cursor next cpos)
      (eikonal.clim.line-buffer:end-of-line ()
        (eikonal.clim.line-buffer:attach-cursor cursor next)
        (eikonal.clim.line-buffer:end-of-line cursor)))))

(defun smooth-warp-line (buffer cursor offset)
  (let* ((lnum (+ (eikonal.clim.line-buffer:line-number cursor) offset))
         (cpos (eikonal.clim.line-buffer:cursor-position cursor))
         (lcnt (eikonal.clim.line-buffer:line-count buffer))
         (next (eikonal.clim.line-buffer:find-line buffer (mod lnum lcnt))))
    (eikonal.clim.line-buffer:detach-cursor cursor)
    (handler-case (eikonal.clim.line-buffer:attach-cursor cursor next cpos)
      (eikonal.clim.line-buffer:end-of-line ()
        (eikonal.clim.line-buffer:attach-cursor cursor next)
        (eikonal.clim.line-buffer:end-of-line cursor)))))

(defun smooth-jump-line (buffer cursor lnum)
  (let* ((lmax (1- (eikonal.clim.line-buffer:line-count buffer)))
         (next (eikonal.clim.line-buffer:find-line buffer (clamp lnum 0 lmax))))
    (eikonal.clim.line-buffer:detach-cursor cursor)
    (eikonal.clim.line-buffer:attach-cursor cursor next 0)))

(defun smooth-delete-line (cursor)
  (if (eikonal.clim.line-buffer:end-of-line-p cursor)
      (eikonal.clim.line-buffer:join-line cursor)
      (handler-case (loop (eikonal.clim.line-buffer:delete-item cursor))
        (eikonal.clim.line-buffer:end-of-line ()))))

(defun smooth-kill-line (cursor)
  (prog1 (if (eikonal.clim.line-buffer:end-of-line-p cursor)
             (vector #\newline)
             (copy-seq (eikonal.clim.line-buffer:items cursor :start (eikonal.clim.line-buffer:cursor-position cursor))))
    (smooth-delete-line cursor)))

(defun smooth-delete-input (slide)
  (loop with lcursor = (lcursor slide)
        with rcursor = (rcursor slide)
          initially (assert (cursor<= lcursor rcursor))
        while (cursor< lcursor rcursor)
        do (smooth-delete-item lcursor)))

(defun smooth-insert-input (cursor items &key start end)
  ;; This "insert" splits the line on a newline character.
  (loop for idx from (or start 0) below (or end (length items))
        for item = (aref items idx)
        do (smooth-insert-item cursor item)))

(defun smooth-insert-items (cursor items &key start end)
  (loop for idx from (or start 0) below (or end (length items))
        for item = (aref items idx)
        do (eikonal.clim.line-buffer:insert-item cursor item)))

(defun smooth-insert-line (cursor items &key start end)
  ;; This "insert" ignores a newline character.
  (loop for idx from (or start 0) below (or end (length items))
        for item = (aref items idx)
        unless (eql item #\newline)
          do (eikonal.clim.line-buffer:insert-item cursor item)))

(defun smooth-replace-input (slide items &rest args &key start end)
  (declare (ignore start end))
  (loop with lcursor = (lcursor slide)
        with rcursor = (rcursor slide)
          initially (assert (cursor<= lcursor rcursor))
        while (cursor< lcursor rcursor)
        do (smooth-delete-item lcursor)
        finally (apply #'smooth-insert-input rcursor items args)))

(defun smooth-replace-line (slide items &rest args &key start end)
  (declare (ignore start end))
  (loop with lcursor = (lcursor slide)
        with rcursor = (rcursor slide)
          initially (assert (cursor<= lcursor rcursor))
        while (cursor< lcursor rcursor)
        do (smooth-delete-item lcursor)
        finally (apply #'smooth-insert-line rcursor items args)))

;;; This DWIM operator compares line and cursor positions. When a cursor is
;;; compared with a line then 0 means "attached to a line". [-1 0 +1]
(defun cursor-compare (c1 c2)
  (let ((l1 (eikonal.clim.line-buffer:line-number c1))
        (l2 (eikonal.clim.line-buffer:line-number c2)))
    (cond ((< l1 l2) -1)
          ((> l1 l2) +1)
          ((or (typep c1 'eikonal.clim.line-buffer:line)
               (typep c2 'eikonal.clim.line-buffer:line))
           0)
          ((let ((p1 (eikonal.clim.line-buffer:cursor-position c1))
                 (p2 (eikonal.clim.line-buffer:cursor-position c2)))
             (cond ((< p1 p2) -1)
                   ((> p1 p2) +1)
                   (t          0)))))))

(macrolet ((defcmp (name cmp val)
             `(defun ,name (c1 c2)
                (,cmp (cursor-compare c1 c2) ,val))))
  (defcmp cursor< = -1)
  (defcmp cursor> = +1)
  (defcmp cursor= =  0)
  (defcmp cursor<= /= +1)
  (defcmp cursor>= /= -1))

;;; Another DWIM operator. A slide may be compared with a cursor, a line or with
;;; an another slide. The result is more nuanced because objects may partially
;;; overlap:
;;;
;;; [-3] - s1 strict before s2
;;; [-2] - s1 starts before s2 and ends inside s2
;;; [-1] - s1 starts before s2 and ends after s2 (contains)
;;; [ 0] - s1 and s2 denote the same region
;;; [+1] - s1 is contained in s2
;;; [+2] - s1 starts inside s2 and ends after s2
;;; [+3] - s1 strict after s2
;;;
;;; This function is used by text gadgets (as of 2025-08-18).
(defun slide-compare (s1 s2 &aux free)
  (flet ((get-position (obj)
           (etypecase obj
             (buffer-slide   (values (lcursor obj) (rcursor obj)))
             (eikonal.clim.line-buffer:cursor (values obj obj))
             (eikonal.clim.line-buffer:line
              (let* ((slide (make-buffer-slide obj))
                     (count (eikonal.clim.line-buffer:item-count obj))
                     (lcursor (lcursor slide))
                     (rcursor (rcursor slide)))
                (push slide free)
                (setf (eikonal.clim.line-buffer:cursor-position lcursor) 0
                      (eikonal.clim.line-buffer:cursor-position rcursor) count)
                (values lcursor rcursor)))))
         (strict= (q x y z)
           (if (and (cursor= q y) (cursor= x z))
               0
               nil))
         (inside= (q x y z)
           (cond ((and (cursor<= q y) (cursor<= z x)) -1) ; [q {y z} x]
                 ((and (cursor<= y q) (cursor<= x z)) +1) ; {y [q x] z}
                 (t nil)))
         (strict< (q x y z)
           (cond ((cursor<= x y) -3)          ; {q x} [y z]
                 ((cursor<= z q) +3)          ; [y z] {q x}
                 (nil)))
         (inside< (q x y z)
           (cond ((and (cursor<= q y) (cursor<= x z)) -2) ; {q [y x} z]
                 ((and (cursor<= y q) (cursor<= z x)) +2) ; [y {q z] x}
                 (nil))))
    (multiple-value-bind   (a b) (get-position s1)
      (multiple-value-bind (c d) (get-position s2)
        (unwind-protect (or (strict= a b c d)
                            (inside= a b c d)
                            (strict< a b c d)
                            (inside< a b c d)
                            (error "It is a miracle!"))
          (mapc #'detach-mark free))))))

#+ (or)
(defun map-over-slides-in-line (function line slides)
  (error "not yet implemented"))

;;; The continuation is expected to accept START and END arguments.
(defun map-over-lines-with-slides (function buffer slides)
  (let ((slides (remove-if-not #'mark-attached-p slides))
        (active '()))
    ;; Activation happens when the left cursor is on the same line as the
    ;; processed line. Deactivation happens similarily for the right cursor.
    (labels ((reactivate (op slide)
               (ecase op
                 (:add (push slide active))
                 (:del (setf active (delete slide active)
                             slides (delete slide slides)))))
             (butcher-line (line)
               ;; Why does it remind me a polygon triangulation? Ah, because
               ;; we compute monotonous segments. How cool is that?
               (loop for slide in slides
                     for lcursor = (lcursor slide)
                     for rcursor = (rcursor slide)
                     when (cursor= lcursor line)
                       collect (list (eikonal.clim.line-buffer:cursor-position lcursor)
                                     :add slide lcursor)
                     when (cursor= rcursor line)
                       collect (list (eikonal.clim.line-buffer:cursor-position rcursor)
                                     :del slide rcursor)))
             (process-line (line)
               (loop with start = 0
                     with end = (eikonal.clim.line-buffer:item-count line)
                     for (pos op sel cur) in (butcher-line line)
                     do (cond
                          ((= pos start)
                           (reactivate op sel))
                          ((> pos start)
                           (funcall function line start pos active)
                           (setf start pos)
                           (reactivate op sel)))
                     finally
                        ;; - (zerop start) means "function not called yet"
                        ;; - (/= start end) implies the line reminder
                        (when (or (zerop start) (/= start end))
                          (funcall function line start end active)))))
      (map-over-lines #'process-line buffer))))

;;; Operations on the line buffer's buffer and line instances.

(defun map-over-items (function slice)
  (flet ((map-line (line)
           (loop for item across (eikonal.clim.line-buffer:items line) do
             (funcall function item))
           (unless (eikonal.clim.line-buffer:last-line-p line)
             (funcall function #\newline)))
         (map-slide (line &key start (end nil endp))
           (orf start 0)
           (orf end (eikonal.clim.line-buffer:item-count line))
           (loop with items = (eikonal.clim.line-buffer:items line)
                 for index from start below end
                 for item = (aref items index) do
                   (funcall function item))
           (unless endp
             (funcall function #\newline))))
    (etypecase slice
      (eikonal.clim.line-buffer:buffer
       (map-over-lines #'map-line slice))
      (eikonal.clim.line-buffer:line
       (map-line slice))
      (buffer-slide
       (map-over-slide #'map-slide slice)))))

(defun map-over-lines (function buffer)
  (loop with length = (eikonal.clim.line-buffer:line-count buffer)
        for lineno from 0 below length
        for line = (eikonal.clim.line-buffer:find-line buffer lineno)
        do (funcall function line)))

(defun map-over-slide (function slide)
  (when (mark-attached-p slide)
    (loop with lcursor = (lcursor slide)
          with llineno = (eikonal.clim.line-buffer:line-number lcursor)
          with lcurpos = (eikonal.clim.line-buffer:cursor-position lcursor)
          with rcursor = (rcursor slide)
          with rlineno = (eikonal.clim.line-buffer:line-number rcursor)
          with rcurpos = (eikonal.clim.line-buffer:cursor-position rcursor)
          with buffer = (eikonal.clim.line-buffer:buffer lcursor)
          for lineno from llineno upto rlineno
          for args = `(,@(and (= lineno llineno) `(:start ,lcurpos))
                       ,@(and (= lineno rlineno) `(:end   ,rcurpos)))
          do (apply function (eikonal.clim.line-buffer:find-line buffer lineno) args))))

(defun string-from-items (items &key start end)
  (with-output-to-string (str)
    (loop for index from (or start 0) below (or end (length items))
          for item = (aref items index) do
            (typecase item
              (character
               (princ item str))
              (accept-result
               (princ (accept-result-string item) str))
              (noise-string
               nil)
              (otherwise
               (format str "#<??? ~s>" item))))))

(defun line-string (line &rest args &key start end)
  (declare (ignore start end))
  (apply #'string-from-items (eikonal.clim.line-buffer:items line) args))

(defun slide-string (slide)
  (when (mark-attached-p slide)
    (with-output-to-string (stream)
      (flet ((add-line (line &rest args &key start end)
               (declare (ignore start))
               (princ (apply #'line-string line args) stream)
               (unless end
                 (terpri stream))))
        (declare (dynamic-extent (function add-line)))
        (map-over-slide #'add-line slide)))))

(defun slide-items (slide)
  (if (and (mark-attached-p slide)
           (not (cursor= (lcursor slide) (rcursor slide))))
      (let ((vector (make-array 0 :fill-pointer t :adjustable t)))
        (flet ((vec-push (item) (vector-push-extend item vector)))
          (map-over-items #'vec-push slide))
        vector)
      #()))

;;; Like slide-items, but skips noise strings and unpacks accept results.
(defun slide-items* (slide)
  (if (and (mark-attached-p slide)
           (not (cursor= (lcursor slide) (rcursor slide))))
      (let ((vector (make-array 0 :fill-pointer t :adjustable t)))
        (labels ((vec-insert (item)
                   (typecase item
                     (character
                      (vector-push-extend item vector))
                     (vector
                      (map nil #'vec-insert item))
                     (accept-result
                      (vec-insert (accept-result-items item))))))
          (map-over-items #'vec-insert slide))
        vector)
      #()))
