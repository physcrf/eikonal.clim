;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CL2.3a: a caller-owned node protocol and a flat view over an expanded tree.
;;;
;;; Expansion state belongs to TREE-VIEW, not to the node objects: several
;;; views may share nodes and expand them independently.  A node only supplies
;;; its label, children/loader, disabled flag, and identity key.  Visibility is
;;; derived on demand by TREE-VIEW-VISIBLE-ROWS.

(in-package #:eikonal.clim.internals)

(defparameter *tree-view-row-height* 20)
(defparameter *tree-view-indent* 16)
(defparameter *tree-view-max-visible-rows* 10)
(defparameter *tree-view-selection-ink*
  (make-rgb-color 0.88 0.90 0.94))
(defparameter *tree-view-muted-ink*
  (make-rgb-color 0.42 0.42 0.42))

;;; ---------------------------------------------------------------------------
;;; Node protocol
;;; ---------------------------------------------------------------------------

(defclass tree-node ()
  ((label :initarg :label :initform "" :reader tree-node-label)
   (children :initarg :children :initform nil :accessor tree-node-children)
   (children-known-p :initarg :children-known-p :initform t
                     :accessor tree-node-children-known-p)
   (loader :initarg :loader :initform nil :accessor tree-node-loader)
   (key :initarg :key :initform nil :accessor tree-node-key-slot)
   (disabled-p :initarg :disabled-p :initform nil
               :reader tree-node-disabled-p)
   (data :initarg :data :initform nil :reader tree-node-data))
  (:documentation
   "A node with a label, optional children, an optional lazy loader, and a
stable key.  A loader without an explicit CHILDREN-KNOWN-P leaves children
unknown until first expansion."))

(defmethod initialize-instance :after ((node tree-node)
                                       &key loader
                                         (children-known-p nil children-known-p-p)
                                       &allow-other-keys)
  (when (and loader (not children-known-p-p))
    (setf (tree-node-children-known-p node) nil)))

(defgeneric tree-node-label (node))
(defgeneric tree-node-children (node))
(defgeneric tree-node-children-known-p (node))
(defgeneric tree-node-expandable-p (node))
(defgeneric tree-node-disabled-p (node))
(defgeneric tree-node-key (node))
(defgeneric tree-node-data (node))
(defgeneric tree-node-load-children (node))

(defmethod tree-node-label ((node tree-node)) (slot-value node 'label))
(defmethod tree-node-children ((node tree-node)) (slot-value node 'children))
(defmethod tree-node-children-known-p ((node tree-node))
  (slot-value node 'children-known-p))
(defmethod tree-node-disabled-p ((node tree-node))
  (slot-value node 'disabled-p))
(defmethod tree-node-data ((node tree-node)) (slot-value node 'data))
(defmethod tree-node-key ((node tree-node))
  (or (tree-node-key-slot node) node))
(defmethod tree-node-expandable-p ((node tree-node))
  (if (tree-node-children-known-p node)
      (not (null (tree-node-children node)))
      t))

(defmethod tree-node-load-children ((node tree-node))
  (unless (tree-node-children-known-p node)
    (let ((loader (tree-node-loader node)))
      (setf (tree-node-children node)
            (if loader (funcall loader node) nil)
            (tree-node-children-known-p node) t)))
  (tree-node-children node))

(defmethod tree-node-label ((node string)) node)
(defmethod tree-node-children ((node string)) nil)
(defmethod tree-node-children-known-p ((node string)) t)
(defmethod tree-node-expandable-p ((node string)) nil)
(defmethod tree-node-disabled-p ((node string)) nil)
(defmethod tree-node-key ((node string)) node)
(defmethod tree-node-data ((node string)) node)
(defmethod tree-node-load-children ((node string)) nil)

(defmethod tree-node-label ((node t)) (princ-to-string node))
(defmethod tree-node-children ((node t)) nil)
(defmethod tree-node-children-known-p ((node t)) t)
(defmethod tree-node-expandable-p ((node t)) nil)
(defmethod tree-node-disabled-p ((node t)) nil)
(defmethod tree-node-key ((node t)) node)
(defmethod tree-node-data ((node t)) node)
(defmethod tree-node-load-children ((node t)) nil)

;;; ---------------------------------------------------------------------------
;;; View model
;;; ---------------------------------------------------------------------------

(defclass tree-view-row ()
  ((node :initarg :node :reader tree-view-row-node)
   (depth :initarg :depth :initform 0 :reader tree-view-row-depth)
   (parent :initarg :parent :initform nil :reader tree-view-row-parent)))

(defclass tree-view ()
  ((roots :initarg :roots :initform nil :accessor tree-view-roots)
   (expanded :initform (make-hash-table :test #'equal)
             :accessor tree-view-expanded-table)
   (selected-node :initform nil :accessor tree-view-selected-node)
   (disabled-p :initarg :disabled-p :initform nil
               :accessor tree-view-disabled-p)
   (on-activate :initarg :on-activate :initform nil
                :accessor tree-view-on-activate)
   (on-change :initarg :on-change :initform nil
              :accessor tree-view-on-change)
   (error :initform nil :accessor tree-view-error))
  (:documentation
   "Expansion, selection, and errors for one view over a set of roots."))

(defun %tree-view-notify (view)
  (let ((callback (tree-view-on-change view)))
    (when callback
      (funcall callback view))))

(defun tree-view-expanded-p (view node)
  (not (null (gethash (tree-node-key node)
                      (tree-view-expanded-table view)))))

(defun tree-view-expand (view node)
  "Load children if needed and mark NODE expanded.  Returns T on change."
  (when (or (tree-view-disabled-p view) (tree-node-disabled-p node))
    (return-from tree-view-expand nil))
  (unless (tree-node-expandable-p node)
    (return-from tree-view-expand nil))
  (let ((children
          (handler-case
              (tree-node-load-children node)
            (error (condition)
              (setf (tree-view-error view) condition)
              (return-from tree-view-expand nil)))))
    (setf (tree-view-error view) nil)
    (when children
      (let ((key (tree-node-key node)))
        (unless (gethash key (tree-view-expanded-table view))
          (setf (gethash key (tree-view-expanded-table view)) t)
          (%tree-view-notify view)
          t)))))

(defun tree-view-collapse (view node)
  "Mark NODE collapsed and keep the selection visible if it was inside."
  (when (tree-view-disabled-p view)
    (return-from tree-view-collapse nil))
  (let ((key (tree-node-key node)))
    (when (gethash key (tree-view-expanded-table view))
      (remhash key (tree-view-expanded-table view))
      (let ((selected (tree-view-selected-node view)))
        (when (and selected
                   (not (eq selected node))
                   (not (find selected (tree-view-visible-rows view)
                              :key #'tree-view-row-node
                              :test #'eq)))
          (setf (tree-view-selected-node view)
                (unless (tree-node-disabled-p node) node))))
      (%tree-view-notify view)
      t)))

(defun tree-view-toggle (view node)
  (if (tree-view-expanded-p view node)
      (tree-view-collapse view node)
      (tree-view-expand view node)))

(defun tree-view-visible-rows (view)
  "Return the flattened visible TREE-VIEW-ROW list in display order."
  (let ((rows nil)
        (visited (make-hash-table :test #'eq)))
    (labels ((walk (node depth parent)
               (unless (gethash node visited)
                 (setf (gethash node visited) t)
                 (push (make-instance 'tree-view-row
                                      :node node :depth depth :parent parent)
                       rows)
                 (when (and (tree-view-expanded-p view node)
                            (not (tree-node-disabled-p node)))
                   (dolist (child (tree-node-children node))
                     (walk child (1+ depth) node))))))
      (dolist (root (tree-view-roots view))
        (walk root 0 nil))
      (nreverse rows))))

(defun %tree-view-select (view node)
  (when (and node (not (tree-node-disabled-p node)))
    (let ((current (tree-view-selected-node view)))
      (setf (tree-view-selected-node view) node)
      (unless (eq current node)
        (%tree-view-notify view)))
    node))

(defun tree-view-select-node (view node)
  "Select NODE only when it is currently visible and enabled."
  (let ((row (find node (tree-view-visible-rows view)
                   :key #'tree-view-row-node
                   :test #'eq)))
    (when row
      (%tree-view-select view node))))

(defun tree-view-selected-index (view)
  (position (tree-view-selected-node view)
            (tree-view-visible-rows view)
            :key #'tree-view-row-node
            :test #'eq))

(defun tree-view-select-next (view)
  (let* ((rows (tree-view-visible-rows view))
         (current (tree-view-selected-node view))
         (index (position current rows :key #'tree-view-row-node :test #'eq))
         (start (if index (1+ index) 0)))
    (loop for row in (nthcdr start rows)
          for node = (tree-view-row-node row)
          unless (tree-node-disabled-p node)
            do (return (%tree-view-select view node)))))

(defun tree-view-select-previous (view)
  (let* ((rows (tree-view-visible-rows view))
         (current (tree-view-selected-node view))
         (index (position current rows :key #'tree-view-row-node :test #'eq))
         (start (if index (1- index) (1- (length rows)))))
    (loop for i from start downto 0
          for row = (nth i rows)
          for node = (tree-view-row-node row)
          unless (tree-node-disabled-p node)
            do (return (%tree-view-select view node)))))

(defun tree-view-select-first (view)
  (let ((row (find-if (lambda (row)
                        (not (tree-node-disabled-p
                              (tree-view-row-node row))))
                      (tree-view-visible-rows view))))
    (when row
      (%tree-view-select view (tree-view-row-node row)))))

(defun tree-view-select-last (view)
  (let ((row (find-if (lambda (row)
                        (not (tree-node-disabled-p
                              (tree-view-row-node row))))
                      (reverse (tree-view-visible-rows view)))))
    (when row
      (%tree-view-select view (tree-view-row-node row)))))

(defun tree-view-selected-row (view)
  (find (tree-view-selected-node view)
        (tree-view-visible-rows view)
        :key #'tree-view-row-node
        :test #'eq))

(defun tree-view-select-parent (view)
  (let* ((row (tree-view-selected-row view))
         (parent (and row (tree-view-row-parent row))))
    (when parent
      (%tree-view-select view parent))))

(defun tree-view-select-first-child (view)
  (let* ((row (tree-view-selected-row view))
         (node (and row (tree-view-row-node row))))
    (when (and node (tree-view-expanded-p view node))
      (let ((child (find-if (lambda (child)
                              (not (tree-node-disabled-p child)))
                            (tree-node-children node))))
        (when child
          (%tree-view-select view child))))))

(defun tree-view-activate (view)
  "Call ON-ACTIVATE for the selection, or toggle it when no callback is set."
  (let ((node (tree-view-selected-node view)))
    (when node
      (let ((callback (tree-view-on-activate view)))
        (if callback
            (funcall callback node)
            (tree-view-toggle view node))))))

;;; ---------------------------------------------------------------------------
;;; Pane
;;; ---------------------------------------------------------------------------

(defclass tree-view-pane (application-pane)
  ((view :initarg :view :initform nil :accessor tree-view-pane-view)
   (row-height :initarg :row-height :initform *tree-view-row-height*
               :accessor tree-view-pane-row-height)
   (indent :initarg :indent :initform *tree-view-indent*
           :accessor tree-view-pane-indent)
   (max-visible-rows :initarg :max-visible-rows
                     :initform *tree-view-max-visible-rows*
                     :accessor tree-view-pane-max-visible-rows)
   (scroll-offset :initform 0 :accessor tree-view-pane-scroll-offset)
   (last-row-count :initform -1 :accessor tree-view-pane-last-row-count))
  (:default-initargs :background +white+ :foreground +black+)
  (:documentation
   "A keyboard/pointer tree view over a TREE-VIEW.  It renders only the rows
that fit, keeps the selection in view, and delegates expansion to the view."))

(defun %tree-view-pane-refresh (pane)
  (let* ((view (tree-view-pane-view pane))
         (rows (tree-view-visible-rows view))
         (count (length rows))
         (max-rows (max 1 (tree-view-pane-max-visible-rows pane)))
         (selected-index (tree-view-selected-index view))
         (offset (tree-view-pane-scroll-offset pane)))
    (when selected-index
      (when (< selected-index offset)
        (setf offset selected-index))
      (when (>= selected-index (+ offset max-rows))
        (setf offset (max 0 (- (1+ selected-index) max-rows)))))
    (setf (tree-view-pane-scroll-offset pane)
          (max 0 (min offset (max 0 (- count max-rows)))))
    (unless (eql count (tree-view-pane-last-row-count pane))
      (setf (tree-view-pane-last-row-count pane) count)
      (change-space-requirements pane)))
  (dispatch-repaint pane (sheet-region pane)))

(defun %tree-view-pane-row-at (pane y)
  (let* ((view (tree-view-pane-view pane))
         (rows (tree-view-visible-rows view))
         (index (+ (tree-view-pane-scroll-offset pane)
                   (floor y (max 1 (tree-view-pane-row-height pane))))))
    (nth index rows)))

(defmethod compose-space ((pane tree-view-pane) &key width height)
  (declare (ignore width height))
  (let* ((count (length (tree-view-visible-rows (tree-view-pane-view pane))))
         (rows (min count (max 1 (tree-view-pane-max-visible-rows pane))))
         (height (* rows (tree-view-pane-row-height pane))))
    (make-space-requirement
     :width 200 :min-width 80 :max-width +fill+
     :height height :min-height height :max-height height)))

(defmethod handle-repaint ((pane tree-view-pane) region)
  (declare (ignore region))
  (let* ((view (tree-view-pane-view pane))
         (rows (tree-view-visible-rows view))
         (row-height (max 1 (tree-view-pane-row-height pane)))
         (indent (tree-view-pane-indent pane))
         (width (max 0 (round (bounding-rectangle-width pane))))
         (height (max 0 (round (bounding-rectangle-height pane))))
         (visible (floor height row-height))
         (offset (min (tree-view-pane-scroll-offset pane)
                      (max 0 (- (length rows) visible)))))
    (draw-rectangle* pane 0 0 width height :filled t
                     :ink (pane-background pane))
    (loop for index from offset below (min (length rows) (+ offset visible))
          for row = (nth index rows)
          for node = (tree-view-row-node row)
          for depth = (tree-view-row-depth row)
          for y = (* (- index offset) row-height)
          do (when (eql node (tree-view-selected-node view))
               (draw-rectangle* pane 0 y width (+ y row-height)
                                :filled t
                                :ink *tree-view-selection-ink*))
             (let ((x (+ (* depth indent) 2))
                   (label-x (+ (* depth indent) indent)))
               (when (tree-node-expandable-p node)
                 (draw-text* pane
                             (if (tree-view-expanded-p view node) "-" "+")
                             x (round (+ y (/ row-height 2)))
                             :align-x :left :align-y :center
                             :ink (if (tree-node-disabled-p node)
                                      *tree-view-muted-ink*
                                      (pane-foreground pane))))
               (draw-text* pane (tree-node-label node)
                           label-x (round (+ y (/ row-height 2)))
                           :align-x :left :align-y :center
                           :ink (if (tree-node-disabled-p node)
                                    *tree-view-muted-ink*
                                    (pane-foreground pane)))))))

(defmethod handle-event ((pane tree-view-pane) (event key-press-event))
  (let* ((view (tree-view-pane-view pane))
         (name (ignore-errors (keyboard-event-key-name event)))
         (node (tree-view-selected-node view))
         (handled t))
    (cond
      ((eq name :up) (tree-view-select-previous view))
      ((eq name :down) (tree-view-select-next view))
      ((eq name :home) (tree-view-select-first view))
      ((eq name :end) (tree-view-select-last view))
      ((eq name :left)
       (cond ((null node) nil)
             ((tree-view-expanded-p view node) (tree-view-collapse view node))
             (t (tree-view-select-parent view))))
      ((eq name :right)
       (cond ((null node) nil)
             ((and (tree-node-expandable-p node)
                   (not (tree-view-expanded-p view node)))
              (tree-view-expand view node))
             ((tree-view-expanded-p view node)
              (tree-view-select-first-child view))))
      ((or (eq name :return) (eq name :enter))
       (tree-view-activate view))
      ((or (eq name :space)
           (eql (ignore-errors (keyboard-event-character event)) #\Space))
       (when node
         (tree-view-toggle view node)))
      (t (setf handled nil)))
    (if handled
        (progn
          (%tree-view-pane-refresh pane)
          t)
        (call-next-method))))

(defmethod handle-event ((pane tree-view-pane)
                         (event eikonal.clim.extensions:pointer-scroll-event))
  (let* ((view (tree-view-pane-view pane))
         (rows (length (tree-view-visible-rows view)))
         (visible (max 1 (min (tree-view-pane-max-visible-rows pane) rows)))
         (button (pointer-event-button event))
         (delta (cond ((= button +pointer-wheel-up+) -3)
                      ((= button +pointer-wheel-down+) 3)
                      (t 0))))
    (setf (tree-view-pane-scroll-offset pane)
          (max 0 (min (+ (tree-view-pane-scroll-offset pane) delta)
                      (max 0 (- rows visible)))))
    (dispatch-repaint pane (sheet-region pane))
    t))

(defmethod handle-event ((pane tree-view-pane)
                         (event pointer-button-press-event))
  (let* ((view (tree-view-pane-view pane))
         (row (%tree-view-pane-row-at pane (pointer-event-y event)))
         (x (pointer-event-x event)))
    (when row
      (let* ((node (tree-view-row-node row))
             (marker-end (* (1+ (tree-view-row-depth row))
                            (tree-view-pane-indent pane))))
        (unless (tree-node-disabled-p node)
          (if (and (< x marker-end) (tree-node-expandable-p node))
              (tree-view-toggle view node)
              (tree-view-select-node view node)))))
    (when (sheet-grafted-p pane)
      (activate-sheet-input-focus pane))
    t))

(defmethod initialize-instance :after ((pane tree-view-pane)
                                       &key view roots &allow-other-keys)
  (let* ((view (or view (make-instance 'tree-view :roots roots)))
         (existing (tree-view-on-change view)))
    (setf (tree-view-pane-view pane) view
          (tree-view-on-change view)
          (lambda (changed-view)
            (when existing
              (funcall existing changed-view))
            (%tree-view-pane-refresh pane)))))

(defun tree-view-pane-refresh (pane)
  (check-type pane tree-view-pane)
  (%tree-view-pane-refresh pane)
  pane)
