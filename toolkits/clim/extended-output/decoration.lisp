;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;; CG6.3: pane-local decoration records (caret / selection / preedit / hover).
;;;
;;; A decoration is not a presentation and not part of the content output
;;; history: it is a transient layer painted over the content, ordered by
;;; role, and damage is always "old rectangle + new rectangle".  The content
;;; underneath is repainted first (REPAINT-REGION), then the decoration layer
;;; is replayed; erasing alone would leave holes where the caret used to be.
;;;
;;; The pane owns one ordered list of decorations.  CLIM does not know what
;;; the decoration means; the application supplies the record (or a drawer
;;; function) and the role.
;;; ---------------------------------------------------------------------------

(in-package #:eikonal.clim.internals)

(defclass display-role-mixin ()
  ((role :initarg :role :initform nil :accessor decoration-role)))

(defclass decoration-record (display-role-mixin)
  ((region :initarg :region :initform +nowhere+
           :accessor decoration-region)
   (revision :initarg :revision :initform nil
             :accessor decoration-revision)
   (object :initarg :object :initform nil
           :reader decoration-object)
   (drawer :initarg :drawer :initform nil
           :accessor decoration-drawer))
  (:documentation "A transient pane decoration.

REGION is pane-local.  DRAWER, when supplied, is called as (DRAWER PANE) and
must paint the decoration; otherwise DECORATION-REPLAY is used (an output
record can be replayed).  The layer never enters the content history."))

(defgeneric decoration-replay (pane decoration)
  (:documentation "Paint DECORATION on PANE; the pane may pass its stream."))

(defmethod decoration-replay ((pane sheet) (decoration decoration-record))
  (let ((drawer (decoration-drawer decoration)))
    (if drawer
        (funcall drawer pane)
        (replay-output-record decoration pane))))

;;; Role order: content < selection < hover < preedit < caret < inactive.
(defparameter +decoration-role-order+
  '(:selection :hover :preedit :caret :preview-caret :caret-inactive))

(defun decoration-layer (decoration)
  "Which side of the content DECORATION belongs to.

:SELECTION is background (under the text); caret/preedit/hover are foreground.
The damage queue paints the under layer after erase and before the content, and
the over layer after the content."
  (if (eq (decoration-role decoration) :selection) :under :over))

(defun decoration-role-rank (role)
  (or (position role +decoration-role-order+ :test #'eq)
      most-positive-fixnum))

(defvar *pane-decorations* (make-hash-table :test #'eq :weakness :key)
  "PANE -> ordered list of decorations (an internal layer, not history).")

(defvar *pane-decorations-lock*
  (eikonal.clim.sys:make-lock "CLIM pane decorations"))

(defun pane-decorations (pane)
  "PANE's decoration layer, ordered by role.  Do not mutate the result."
  (eikonal.clim.sys:with-lock-held (*pane-decorations-lock*)
    (let ((list (copy-list (gethash pane *pane-decorations*))))
      (sort list #'< :key (lambda (d) (decoration-role-rank (decoration-role d)))))))

(defun %decoration-role-values (pane role)
  (eikonal.clim.sys:with-lock-held (*pane-decorations-lock*)
    (remove-if-not (lambda (d) (eq (decoration-role d) role))
                   (gethash pane *pane-decorations*))))

(defun %damage-decoration (pane decoration &optional old-region)
  (let ((region (decoration-region decoration)))
    (let ((region (if old-region
                      (region-union old-region region)
                      region)))
      (unless (region-equal region +nowhere+)
        (damage-sheet pane region
                      :role (decoration-role decoration)
                      :revision (decoration-revision decoration)
                      :source :decoration)))))

(defun note-decoration (pane decoration)
  "Add or replace DECORATION in PANE's layer and damage old/new rectangles.

A decoration of the same role and object replaces the previous one; this is
what keeps the layer at exactly one :CARET.  The content under both the old
and the new rectangle is damaged (a caret that only erases leaves a hole)."
  (let ((old-region nil))
    (eikonal.clim.sys:with-lock-held (*pane-decorations-lock*)
      (let* ((list (gethash pane *pane-decorations*))
             (old (find-if (lambda (d)
                             (and (eq (decoration-role d)
                                      (decoration-role decoration))
                                  (or (null (decoration-object decoration))
                                      (eq (decoration-object d)
                                          (decoration-object decoration)))))
                           list)))
        (when old
          (setf old-region (decoration-region old)
                list (remove old list)))
        (setf (gethash pane *pane-decorations*)
              (cons decoration list))))
    (%damage-decoration pane decoration old-region)
    (%note-decoration-ime pane decoration)
    decoration))

(defun %note-decoration-ime (pane decoration)
  "A caret decoration is the IME anchor.

The pane may implement PROJECTION-CARET-REGION to override the decoration's
own region.  Only the active caret reports; inactive/preview do not."
  (when (eq (decoration-role decoration) :caret)
    (let ((region (or (ignore-errors (projection-caret-region pane))
                      (decoration-region decoration)))
          (port (ignore-errors (port pane))))
      (when (and port region)
        (multiple-value-bind (x1 y1 x2 y2)
            (bounding-rectangle* region)
          (ignore-errors
            (note-text-input-position port pane
                                      (round x1) (round y1)
                                      (round (- x2 x1))
                                      (round (- y2 y1)))))))))

(defun clear-decoration (pane decoration)
  "Remove DECORATION from PANE's layer and damage the rectangle it occupied."
  (let ((old-region (decoration-region decoration)))
    (eikonal.clim.sys:with-lock-held (*pane-decorations-lock*)
      (setf (gethash pane *pane-decorations*)
            (remove decoration (gethash pane *pane-decorations*))))
    (%damage-decoration pane decoration old-region)
    t))

(defun set-pane-decorations (pane decorations &key (damage t))
  "Replace PANE's whole decoration layer with DECORATIONS.

Unlike NOTE-DECORATION this is for a view that recomputes its whole transient
layer in one go (selection rects + one caret).  With DAMAGE true the union of
the old and new regions is queued once; with DAMAGE false the caller is
already repainting that area."
  (let ((old (pane-decorations pane))
        (new (remove nil decorations)))
    (eikonal.clim.sys:with-lock-held (*pane-decorations-lock*)
      (setf (gethash pane *pane-decorations*) (copy-list new)))
    (when damage
      (let ((region +nowhere+))
        (dolist (decoration old)
          (setf region (region-union region (decoration-region decoration))))
        (dolist (decoration new)
          (setf region (region-union region (decoration-region decoration))))
        (unless (region-equal region +nowhere+)
          (damage-sheet pane region :source :decorations))))
    (let ((caret (find :caret new :key #'decoration-role :test #'eq)))
      (when caret
        (%note-decoration-ime pane caret)))
    new))

(defun invalidate-decoration (pane decoration &key (region nil region-p))
  "Recompute DECORATION's damage; optionally move it to a new REGION."
  (let ((old-region (decoration-region decoration)))
    (when region-p
      (setf (decoration-region decoration) region))
    (%damage-decoration pane decoration
                        (unless (region-equal old-region
                                              (decoration-region decoration))
                          old-region))
    decoration))

;;; REPAINT-DECORATION-LAYER is declared in the damage module (SILEX) so the
;;; damage queue can call it without depending on this file; this module only
;;; provides the real method.
(defmethod repaint-decoration-layer ((pane sheet) region &key (layer :over))
  (labels ((paint ()
             (dolist (decoration (pane-decorations pane))
               (when (eq (decoration-layer decoration) layer)
                 (let ((dregion (decoration-region decoration)))
                   (unless (region-equal
                            (region-intersection dregion region) +nowhere+)
                     (decoration-replay pane decoration)))))))
    ;; Decorations are transient: never let a direct-display caller record
    ;; them into the content history.  The damage path already runs with
    ;; recording off; nesting is harmless.
    (if (typep pane 'output-recording-stream)
        (with-output-recording-options (pane :record nil :draw t)
          (paint))
        (paint))))

(defgeneric repaint-overlay-layer (pane region)
  (:documentation "Paint PANE's viewport-level overlay after decorations.

The damage queue calls this after the over-decoration layer; the application
owns the overlay content (question box, scrollbar, ...).  Default is empty."))

(defmethod repaint-overlay-layer ((pane t) region)
  (declare (ignore pane region))
  nil)

(defun clear-pane-decorations (pane &key (damage t))
  "Drop all decorations of PANE; damage their union unless DAMAGE is NIL."
  (let ((decorations (pane-decorations pane)))
    (when decorations
      (eikonal.clim.sys:with-lock-held (*pane-decorations-lock*)
        (remhash pane *pane-decorations*))
      (when damage
        (dolist (decoration decorations)
          (%damage-decoration pane decoration)))
      t)))

;;; An expose/replay of a pane must paint its decorations on top of the content
;;; too.  The primary HANDLE-REPAINT methods replay history; this :after method
;;; adds the transient layer.  A projection pane's :around method calls
;;; REPAINT-DECORATION-LAYER explicitly (see projection.lisp).
(defmethod handle-repaint :before ((pane sheet) region)
  (when (pane-decorations pane)
    (repaint-decoration-layer pane region :layer :under)))

(defmethod handle-repaint :after ((pane sheet) region)
  (when (pane-decorations pane)
    (repaint-decoration-layer pane region :layer :over)))
