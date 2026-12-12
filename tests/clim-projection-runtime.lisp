;;; CG6: CLIM projection runtime unit tests (damage/decoration/projection/interaction).
;;;
;;; These are headless: no port, no frame, no medium.  They pin the generic
;;; protocol shapes and the queue/layer/routing invariants; the visual and
;;; frame-thread behaviour lives in eikonal's dev/probes/check-clim-*.lisp.

(in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.cg6
  :in :eikonal.clim)

(in-suite :eikonal.clim.cg6)

(defclass cg6-damage-sheet
    (eikonal.clim:standard-repainting-mixin eikonal.clim:basic-sheet)
  ())

(defclass cg6-projection-pane
    (eikonal.clim:projection-pane-mixin
     eikonal.clim:sheet-identity-transformation-mixin
     eikonal.clim:basic-sheet)
  ((revision :initform :v1 :accessor cg6-projection-revision)
   (layout-calls :initform 0 :accessor cg6-projection-layout-calls)))

(defmethod eikonal.clim:projection-revision ((pane cg6-projection-pane))
  (cg6-projection-revision pane))

(defmethod eikonal.clim:projection-layout ((pane cg6-projection-pane) width height)
  (declare (ignore width height))
  (incf (cg6-projection-layout-calls pane))
  (intern (format nil "~a-LAYOUT" (symbol-name (cg6-projection-revision pane)))
          :keyword))

(defmethod eikonal.clim:resize-sheet
    ((pane cg6-projection-pane) width height)
  (setf (eikonal.clim:sheet-region pane)
        (eikonal.clim:make-bounding-rectangle 0 0 width height)))

(defclass cg6-hit-pane ()
  ((target :initarg :target :initform nil :accessor cg6-hit-target)))

(defmethod eikonal.clim:projection-hit-test ((pane cg6-hit-pane) x y)
  (let ((target (cg6-hit-target pane)))
    (when (and target
               (multiple-value-bind (x1 y1 x2 y2)
                   (eikonal.clim:bounding-rectangle*
                    (eikonal.clim:interaction-target-region target))
                 (and (<= x1 x x2) (<= y1 y y2))))
      target)))

(defmethod eikonal.clim:dispatch-target-gesture
    ((pane cg6-hit-pane) target gesture)
  (declare (ignore pane target))
  (if (eq gesture :left-press) :handled :passthrough))

(test cg6-damage-queue-coalesces
  "QUEUE-REPAINT and DAMAGE-SHEET feed one queue and one region."
  (let* ((sheet (make-instance 'cg6-damage-sheet
                               :region (eikonal.clim:make-bounding-rectangle 0 0 100 100)))
         (a (eikonal.clim:make-bounding-rectangle 10 10 20 20))
         (b (eikonal.clim:make-bounding-rectangle 30 30 40 40)))
    (eikonal.clim:queue-repaint sheet a)
    (eikonal.clim:damage-sheet sheet b)
    (is (eikonal.clim:region-equal
         (eikonal.clim:sheet-damage-region sheet)
         (eikonal.clim:region-union a b)))
    (eikonal.clim:flush-damage sheet)
    (is (eikonal.clim:region-equal
         (eikonal.clim:sheet-damage-region sheet)
         eikonal.clim:+nowhere+))))

(test cg6-decoration-layer
  "Decorations are ordered by role, replace one :CARET, and stay out of history."
  (let* ((sheet (make-instance 'cg6-damage-sheet
                               :region (eikonal.clim:make-bounding-rectangle 0 0 100 100)))
         (selection (make-instance 'eikonal.clim:decoration-record
                                   :role :selection
                                   :region (eikonal.clim:make-bounding-rectangle 1 1 9 9)))
         (caret (make-instance 'eikonal.clim:decoration-record
                               :role :caret
                               :region (eikonal.clim:make-bounding-rectangle 20 1 22 9)))
         (caret2 (make-instance 'eikonal.clim:decoration-record
                                :role :caret
                                :region (eikonal.clim:make-bounding-rectangle 40 1 42 9))))
    (eikonal.clim:note-decoration sheet selection)
    (eikonal.clim:note-decoration sheet caret)
    (is (equal (mapcar #'eikonal.clim:decoration-role
                       (eikonal.clim:pane-decorations sheet))
               '(:selection :caret)))
    (eikonal.clim:note-decoration sheet caret2)
    (let ((carets (remove-if-not (lambda (d)
                                   (eq (eikonal.clim:decoration-role d) :caret))
                                 (eikonal.clim:pane-decorations sheet))))
      (is (= 1 (length carets)))
      (is (eikonal.clim:region-equal
           (eikonal.clim:decoration-region (first carets))
           (eikonal.clim:decoration-region caret2))))
    (eikonal.clim:clear-pane-decorations sheet)
    (is (null (eikonal.clim:pane-decorations sheet)))))

(test cg6-decoration-under-over-layers
  "SET-PANE-DECORATIONS replaces the layer; selection is under, caret over."
  (let* ((sheet (make-instance 'cg6-damage-sheet
                               :region (eikonal.clim:make-bounding-rectangle 0 0 100 100)))
         (selection (make-instance 'eikonal.clim:decoration-record
                                   :role :selection
                                   :region (eikonal.clim:make-bounding-rectangle 1 1 9 9)))
         (caret (make-instance 'eikonal.clim:decoration-record
                               :role :caret
                               :region (eikonal.clim:make-bounding-rectangle 20 1 22 9))))
    (eikonal.clim:set-pane-decorations sheet (list selection caret) :damage t)
    (is (equal (mapcar #'eikonal.clim:decoration-role
                       (eikonal.clim:pane-decorations sheet))
               '(:selection :caret)))
    (is (eq (eikonal.clim:decoration-layer selection) :under))
    (is (eq (eikonal.clim:decoration-layer caret) :over))
    (is (not (eikonal.clim:region-equal
              (eikonal.clim:sheet-damage-region sheet)
              eikonal.clim:+nowhere+)))
    (eikonal.clim:set-pane-decorations sheet nil :damage nil)
    (is (null (eikonal.clim:pane-decorations sheet)))))

(test cg6-projection-layout-cache
  "ENSURE-PROJECTION-LAYOUT recomputes on revision or size change only."
  (let ((pane (make-instance 'cg6-projection-pane
                             :region (eikonal.clim:make-bounding-rectangle 0 0 80 60))))
    (setf (cg6-projection-revision pane) :v1)
    (is (eql (eikonal.clim:ensure-projection-layout pane) :v1-layout))
    (is (= 1 (cg6-projection-layout-calls pane)))
    (eikonal.clim:ensure-projection-layout pane)
    (is (= 1 (cg6-projection-layout-calls pane)))
    (setf (cg6-projection-revision pane) :v2)
    (eikonal.clim:ensure-projection-layout pane)
    (is (= 2 (cg6-projection-layout-calls pane)))
    (eikonal.clim:resize-sheet pane 100 70)
    (eikonal.clim:ensure-projection-layout pane)
    (is (= 3 (cg6-projection-layout-calls pane)))))

(test cg6-interaction-routing
  "Presentation wins over the pane gesture handler; no target is :PASSTHROUGH."
  (let* ((region (eikonal.clim:make-bounding-rectangle 0 0 10 10))
         (plain (eikonal.clim:make-interaction-target :type :gap :region region))
         (with-presentation
           (eikonal.clim:make-interaction-target
            :type :link :region region :presentation :link))
         (pane (make-instance 'cg6-hit-pane :target plain)))
    (is (eikonal.clim:interaction-target-p plain))
    (is (eq (eikonal.clim:dispatch-interaction-target pane plain :left-press)
            :handled))
    (is (eq (eikonal.clim:dispatch-interaction-target pane plain :wheel)
            :passthrough))
    (is (eq (eikonal.clim:dispatch-interaction-target
             pane with-presentation :left-press)
            :presentation))
    (is (eq (eikonal.clim:dispatch-interaction-target pane nil :left-press)
            :passthrough))
    (is (eq (eikonal.clim:interaction-target-at pane 5 5) plain))
    (is (null (eikonal.clim:interaction-target-at pane 50 50)))))
