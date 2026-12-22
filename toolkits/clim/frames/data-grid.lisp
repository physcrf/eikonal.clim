;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.3b: a column/row model and a small virtual-window pane.
;;;
;;; The model does not use FORMATTING-TABLE.  It owns column definitions,
;;; stable sorting, row selection, and a cell-editing hook.  The pane draws
;;; only the rows in its viewport; rows are already materialized (no lazy data
;;; source), and a visual inline editor for cells is left to a later slice.

(in-package #:eikonal.clim.internals)

(defparameter *data-grid-row-height* 20)
(defparameter *data-grid-header-height* 24)
(defparameter *data-grid-max-visible-rows* 10)
(defparameter *data-grid-cell-padding* 4)
(defparameter *data-grid-selection-ink*
  (make-rgb-color 0.88 0.90 0.94))
(defparameter *data-grid-header-ink*
  (make-rgb-color 0.94 0.95 0.97))
(defparameter *data-grid-line-ink*
  (make-rgb-color 0.80 0.82 0.85))

;;; ---------------------------------------------------------------------------
;;; Columns
;;; ---------------------------------------------------------------------------

(defclass data-grid-column ()
  ((title :initarg :title :initform "" :reader data-grid-column-title)
   (key :initarg :key :initform nil :reader data-grid-column-key)
   (width :initarg :width :initform 120 :reader data-grid-column-width)
   (alignment :initarg :alignment :initform :left
              :reader data-grid-column-alignment)
   (value-function :initarg :value-function :initform nil
                   :reader data-grid-column-value-function)
   (sort-key :initarg :sort-key :initform nil
             :reader data-grid-column-sort-key)
   (editable-p :initarg :editable-p :initform nil
               :reader data-grid-column-editable-p)
   (set-value :initarg :set-value :initform nil
              :reader data-grid-column-set-value))
  (:documentation
   "Column metadata: display title, accessor, width, sort key, and edit hook."))

;;; ---------------------------------------------------------------------------
;;; Grid model
;;; ---------------------------------------------------------------------------

(defclass data-grid ()
  ((columns :initarg :columns :initform nil :accessor data-grid-columns)
   (rows :initarg :rows :initform nil :accessor data-grid-rows)
   (row-key-function :initarg :row-key :initform nil
                     :accessor data-grid-row-key-function)
   (selected-row :initform nil :accessor data-grid-selected-row)
   (sort-column :initform nil :accessor data-grid-sort-column)
   (sort-direction :initform :ascending
                   :accessor data-grid-sort-direction)
   (on-change :initarg :on-change :initform nil
              :accessor data-grid-on-change)
   (on-activate :initarg :on-activate :initform nil
                :accessor data-grid-on-activate)
   (error :initform nil :accessor data-grid-error))
  (:documentation
   "A materialized row list with columns, stable sorting, and row selection."))

(defgeneric data-grid-cell-value (grid row column))

(defmethod data-grid-cell-value ((grid data-grid) row
                                 (column data-grid-column))
  (let ((value-function (data-grid-column-value-function column)))
    (if value-function
        (funcall value-function row)
        (let ((key (data-grid-column-key column)))
          (cond
            ((null key) nil)
            ((listp row) (getf row key))
            ((typep row 'standard-object)
             (ignore-errors (slot-value row key)))
            (t nil))))))

(defun data-grid-row-key (grid row)
  (let ((function (data-grid-row-key-function grid)))
    (if function
        (funcall function row)
        row)))

(defun data-grid-row-count (grid)
  (length (data-grid-rows grid)))

(defun data-grid-row-at (grid index)
  (nth index (data-grid-rows grid)))

(defun %data-grid-notify (grid)
  (let ((callback (data-grid-on-change grid)))
    (when callback
      (funcall callback grid))))

(defun data-grid-selected-index (grid)
  (let ((selected (data-grid-selected-row grid)))
    (when selected
      (position selected (data-grid-rows grid) :test #'eq))))

(defun data-grid-select-row (grid row)
  (when (member row (data-grid-rows grid) :test #'eq)
    (let ((current (data-grid-selected-row grid)))
      (setf (data-grid-selected-row grid) row)
      (unless (eq current row)
        (%data-grid-notify grid)))
    row))

(defun data-grid-select-index (grid index)
  (let ((row (and (integerp index) (>= index 0)
                  (data-grid-row-at grid index))))
    (when row
      (data-grid-select-row grid row))))

(defun data-grid-select-next (grid)
  (let* ((rows (data-grid-rows grid))
         (selected (data-grid-selected-row grid))
         (index (position selected rows :test #'eq)))
    (when (and rows (or (null index) (< (1+ index) (length rows))))
      (data-grid-select-index grid (if index (1+ index) 0)))))

(defun data-grid-select-previous (grid)
  (let* ((rows (data-grid-rows grid))
         (selected (data-grid-selected-row grid))
         (index (position selected rows :test #'eq)))
    (when (and rows (or (null index) (plusp index)))
      (data-grid-select-index grid (if index (1- index)
                                       (1- (length rows)))))))

(defun data-grid-select-first (grid)
  (data-grid-select-index grid 0))

(defun data-grid-select-last (grid)
  (when (data-grid-rows grid)
    (data-grid-select-index grid (1- (length (data-grid-rows grid))))))

(defun data-grid-activate (grid)
  (let ((row (data-grid-selected-row grid))
        (callback (data-grid-on-activate grid)))
    (when (and row callback)
      (funcall callback row))))

(defun %data-grid-sort-value (grid row column)
  (let ((sort-key (data-grid-column-sort-key column)))
    (if sort-key
        (funcall sort-key row)
        (data-grid-cell-value grid row column))))

(defun %data-grid-compare (a b)
  (cond ((and (numberp a) (numberp b)) (< a b))
        ((and (stringp a) (stringp b)) (string< a b))
        ((and (symbolp a) (symbolp b))
         (string< (symbol-name a) (symbol-name b)))
        (t (string< (princ-to-string a) (princ-to-string b)))))

(defun data-grid-sort-by-column (grid column &optional direction)
  "Stable-sort ROWS by COLUMN.  Without DIRECTION toggle the same column."
  (unless (member column (data-grid-columns grid) :test #'eq)
    (return-from data-grid-sort-by-column nil))
  (let* ((same (eq column (data-grid-sort-column grid)))
         (direction
           (or direction
               (if same
                   (if (eq (data-grid-sort-direction grid) :ascending)
                       :descending
                       :ascending)
                   :ascending))))
    (setf (data-grid-sort-column grid) column
          (data-grid-sort-direction grid) direction
          (data-grid-rows grid)
          (stable-sort
           (copy-list (data-grid-rows grid))
           (lambda (a b)
             (let ((va (%data-grid-sort-value grid a column))
                   (vb (%data-grid-sort-value grid b column)))
               (if (eq direction :descending)
                   (%data-grid-compare vb va)
                   (%data-grid-compare va vb))))))
    (%data-grid-notify grid)
    grid))

(defun data-grid-set-cell (grid row column value)
  "Call COLUMN's edit hook when it is editable.  No visual editor is implied."
  (let ((setter (data-grid-column-set-value column)))
    (when (and (data-grid-column-editable-p column) setter)
      (funcall setter grid row value)
      (%data-grid-notify grid)
      value)))

;;; ---------------------------------------------------------------------------
;;; Pane
;;; ---------------------------------------------------------------------------

(defclass data-grid-pane (application-pane)
  ((grid :initarg :grid :initform nil :accessor data-grid-pane-grid)
   (row-height :initarg :row-height :initform *data-grid-row-height*
               :accessor data-grid-pane-row-height)
   (header-height :initarg :header-height :initform *data-grid-header-height*
                  :accessor data-grid-pane-header-height)
   (max-visible-rows :initarg :max-visible-rows
                     :initform *data-grid-max-visible-rows*
                     :accessor data-grid-pane-max-visible-rows)
   (scroll-offset :initform 0 :accessor data-grid-pane-scroll-offset)
   (last-row-count :initform -1 :accessor data-grid-pane-last-row-count))
  (:default-initargs :background +white+ :foreground +black+)
  (:documentation
   "A header + fixed-row viewport over a DATA-GRID.  The header sorts; rows
are selected by keyboard/pointer; only the viewport slice is drawn."))

(defun %data-grid-pane-refresh (pane)
  (let* ((grid (data-grid-pane-grid pane))
         (count (data-grid-row-count grid))
         (max-rows (max 1 (data-grid-pane-max-visible-rows pane)))
         (selected-index (data-grid-selected-index grid))
         (offset (data-grid-pane-scroll-offset pane)))
    (when selected-index
      (when (< selected-index offset)
        (setf offset selected-index))
      (when (>= selected-index (+ offset max-rows))
        (setf offset (max 0 (- (1+ selected-index) max-rows)))))
    (setf (data-grid-pane-scroll-offset pane)
          (max 0 (min offset (max 0 (- count max-rows)))))
    (unless (eql count (data-grid-pane-last-row-count pane))
      (setf (data-grid-pane-last-row-count pane) count)
      (change-space-requirements pane)))
  (dispatch-repaint pane (sheet-region pane)))

(defun %data-grid-pane-column-at-x (pane x)
  (let ((left 0))
    (dolist (column (data-grid-columns (data-grid-pane-grid pane)))
      (let ((right (+ left (data-grid-column-width column))))
        (when (and (<= left x) (< x right))
          (return column))
        (setf left right)))))

(defmethod compose-space ((pane data-grid-pane) &key width height)
  (declare (ignore width height))
  (let* ((grid (data-grid-pane-grid pane))
         (count (data-grid-row-count grid))
         (rows (min count (max 1 (data-grid-pane-max-visible-rows pane))))
         (height (+ (data-grid-pane-header-height pane)
                    (* rows (data-grid-pane-row-height pane))))
         (width (reduce #'+ (data-grid-columns grid)
                        :key #'data-grid-column-width
                        :initial-value 0)))
    (make-space-requirement
     :width (max 100 width) :min-width 80 :max-width +fill+
     :height height :min-height height :max-height height)))

(defmethod handle-repaint ((pane data-grid-pane) region)
  (declare (ignore region))
  (let* ((grid (data-grid-pane-grid pane))
         (columns (data-grid-columns grid))
         (row-height (max 1 (data-grid-pane-row-height pane)))
         (header-height (data-grid-pane-header-height pane))
         (width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (visible (max 0 (floor (- height header-height) row-height)))
         (rows (data-grid-rows grid))
         (offset (min (data-grid-pane-scroll-offset pane)
                      (max 0 (- (length rows) visible))))
         (foreground (pane-foreground pane))
         (selected (data-grid-selected-row grid))
         (sort-column (data-grid-sort-column grid))
         (sort-direction (data-grid-sort-direction grid)))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (draw-rectangle* pane 0 0 width header-height :filled t
                     :ink *data-grid-header-ink*)
    (let ((left 0))
      (dolist (column columns)
        (let* ((column-width (data-grid-column-width column))
               (right (+ left column-width))
               (title (data-grid-column-title column))
               (title (if (eq column sort-column)
                          (concatenate
                           'string title
                           (if (eq sort-direction :ascending) " ^" " v"))
                          title)))
          (draw-text* pane title
                      (ecase (data-grid-column-alignment column)
                        (:left (+ left *data-grid-cell-padding*))
                        (:right (- right *data-grid-cell-padding*))
                        (:center (round (+ left right) 2)))
                      (round header-height 2)
                      :align-x (data-grid-column-alignment column)
                      :align-y :center
                      :ink foreground)
          (draw-line* pane right 0 right header-height
                      :ink *data-grid-line-ink*)
          (setf left right))))
    (draw-line* pane 0 header-height width header-height
                :ink *data-grid-line-ink*)
    (loop for index from offset below (min (length rows) (+ offset visible))
          for row = (nth index rows)
          for y = (+ header-height (* (- index offset) row-height))
          do (when (eq row selected)
               (draw-rectangle* pane 0 y width (+ y row-height)
                                :filled t
                                :ink *data-grid-selection-ink*))
             (let ((left 0))
               (dolist (column columns)
                 (let* ((column-width (data-grid-column-width column))
                        (right (+ left column-width))
                        (value (data-grid-cell-value grid row column))
                        (text (if (null value) "" (princ-to-string value))))
                   (draw-text* pane text
                               (ecase (data-grid-column-alignment column)
                                 (:left (+ left *data-grid-cell-padding*))
                                 (:right (- right *data-grid-cell-padding*))
                                 (:center (round (+ left right) 2)))
                               (round (+ y (/ row-height 2)))
                               :align-x (data-grid-column-alignment column)
                               :align-y :center
                               :ink foreground)
                   (draw-line* pane right y right (+ y row-height)
                               :ink *data-grid-line-ink*)
                   (setf left right)))))
    (draw-line* pane 0 0 0 height :ink *data-grid-line-ink*)))

(defmethod handle-event ((pane data-grid-pane) (event key-press-event))
  (let* ((grid (data-grid-pane-grid pane))
         (name (ignore-errors (keyboard-event-key-name event)))
         (rows (max 1 (data-grid-pane-max-visible-rows pane)))
         (selected-index (data-grid-selected-index grid))
         (handled t))
    (cond
      ((eq name :up) (data-grid-select-previous grid))
      ((eq name :down) (data-grid-select-next grid))
      ((eq name :home) (data-grid-select-first grid))
      ((eq name :end) (data-grid-select-last grid))
      ((member name '(:page-up :prior))
       (when (data-grid-row-count grid)
         (data-grid-select-index
          grid
          (max 0 (- (or selected-index 0) rows)))))
      ((member name '(:page-down :next))
       (when (data-grid-row-count grid)
         (data-grid-select-index
          grid
          (min (1- (data-grid-row-count grid))
               (+ (or selected-index 0) rows)))))
      ((member name '(:return :enter))
       (data-grid-activate grid))
      (t (setf handled nil)))
    (if handled
        (progn
          (%data-grid-pane-refresh pane)
          t)
        (call-next-method))))

(defmethod handle-event ((pane data-grid-pane)
                         (event eikonal.clim.extensions:pointer-scroll-event))
  (let* ((grid (data-grid-pane-grid pane))
         (count (data-grid-row-count grid))
         (visible (max 1 (min (data-grid-pane-max-visible-rows pane) count)))
         (button (pointer-event-button event))
         (delta (cond ((= button +pointer-wheel-up+) -3)
                      ((= button +pointer-wheel-down+) 3)
                      (t 0))))
    (setf (data-grid-pane-scroll-offset pane)
          (max 0 (min (+ (data-grid-pane-scroll-offset pane) delta)
                      (max 0 (- count visible)))))
    (dispatch-repaint pane (sheet-region pane))
    t))

(defmethod handle-event ((pane data-grid-pane)
                         (event pointer-button-press-event))
  (let* ((grid (data-grid-pane-grid pane))
         (x (pointer-event-x event))
         (y (pointer-event-y event))
         (header-height (data-grid-pane-header-height pane)))
    (if (< y header-height)
        (let ((column (%data-grid-pane-column-at-x pane x)))
          (when column
            (data-grid-sort-by-column grid column)))
        (let* ((row-height (max 1 (data-grid-pane-row-height pane)))
               (index (+ (data-grid-pane-scroll-offset pane)
                         (floor (- y header-height) row-height))))
          (data-grid-select-index grid index)))
    (when (sheet-grafted-p pane)
      (activate-sheet-input-focus pane))
    t))

(defmethod initialize-instance :after ((pane data-grid-pane)
                                       &key grid columns rows &allow-other-keys)
  (let* ((grid (or grid
                   (make-instance 'data-grid
                                  :columns columns :rows rows)))
         (existing (data-grid-on-change grid)))
    (setf (data-grid-pane-grid pane) grid
          (data-grid-on-change grid)
          (lambda (changed-grid)
            (when existing
              (funcall existing changed-grid))
            (%data-grid-pane-refresh pane)))))

(defun data-grid-pane-refresh (pane)
  (check-type pane data-grid-pane)
  (%data-grid-pane-refresh pane)
  pane)
