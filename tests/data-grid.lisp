;;;; CL2.3b data grid column/row model.

(cl:in-package #:eikonal.clim.tests)

(defclass grid-test-row ()
  ((name :initarg :name :reader grid-test-row-name)
   (value :initarg :value :reader grid-test-row-value)))

(def-suite* :eikonal.clim.data-grid
  :in :eikonal.clim)

(test grid.columns-and-cells
  "Columns resolve plist and CLOS rows and honor custom value functions."
  (let* ((name (make-instance 'data-grid-column
                              :title "Name" :key :name :width 100))
         (value (make-instance 'data-grid-column
                               :title "Value" :key :value :width 80
                               :alignment :right))
         (rows (list (list :name "b" :value 2)
                     (list :name "a" :value 3)
                     (list :name "c" :value 1)))
         (grid (make-instance 'data-grid :columns (list name value)
                                           :rows rows)))
    (is (equal "Name" (data-grid-column-title name)))
    (is (equal 100 (data-grid-column-width name)))
    (is (eq :name (data-grid-column-key name)))
    (is (eq :right (data-grid-column-alignment value)))
    (is (= 3 (data-grid-row-count grid)))
    (is (eq (first rows) (data-grid-row-at grid 0)))
    (is (equal "b" (data-grid-cell-value grid (first rows) name)))
    (is (= 2 (data-grid-cell-value grid (first rows) value)))
    (let ((upper (make-instance
                  'data-grid-column
                  :title "Upper"
                  :value-function (lambda (row)
                                    (string-upcase (getf row :name))))))
      (is (equal "B" (data-grid-cell-value grid (first rows) upper))))
    (let* ((rows (list (make-instance 'grid-test-row :name "x" :value 7)))
           (grid (make-instance 'data-grid :rows rows))
           (name (make-instance 'data-grid-column :key 'name))
           (value (make-instance 'data-grid-column :key 'value)))
      (is (equal "x" (data-grid-cell-value grid (first rows) name)))
      (is (= 7 (data-grid-cell-value grid (first rows) value))))))

(test grid.row-key
  "The row-key hook can identify rows independently of identity."
  (let* ((rows (list (list :name "b") (list :name "a")))
         (grid (make-instance 'data-grid
                              :rows rows
                              :row-key (lambda (row) (getf row :name)))))
    (is (equal "b" (data-grid-row-key grid (first rows))))
    (is (equal "a" (data-grid-row-key grid (second rows)))))
  (let* ((rows (list (list :name "b")))
         (grid (make-instance 'data-grid :rows rows)))
    (is (eq (first rows) (data-grid-row-key grid (first rows))))))

(test grid.selection
  "Selection walks the row list and rejects non-members/out of range."
  (let* ((rows (list (list :id 1) (list :id 2) (list :id 3)))
         (grid (make-instance 'data-grid :rows rows)))
    (is (null (data-grid-selected-row grid)))
    (is (eq (first rows) (data-grid-select-next grid)))
    (is (eq (second rows) (data-grid-select-next grid)))
    (is (= 1 (data-grid-selected-index grid)))
    (is (eq (first rows) (data-grid-select-previous grid)))
    (is (eq (third rows) (data-grid-select-last grid)))
    (is (eq (first rows) (data-grid-select-first grid)))
    (is (null (data-grid-select-row grid (list :id 9))))
    (is (null (data-grid-select-index grid 99)))
    (is (null (data-grid-select-index grid -1)))
    (is (eq (second rows) (data-grid-select-index grid 1)))
    (is (eq (second rows) (data-grid-selected-row grid)))
    (is (= 1 (data-grid-selected-index grid)))))

(test grid.sorting
  "Sorting is stable, toggles, and preserves the selected row."
  (let* ((name (make-instance 'data-grid-column :key :name))
         (value (make-instance 'data-grid-column :key :value))
         (rows (list (list :name "b" :value 2)
                     (list :name "a" :value 3)
                     (list :name "c" :value 1)))
         (grid (make-instance 'data-grid :columns (list name value)
                                           :rows rows)))
    (data-grid-select-index grid 1)
    (let ((selected (data-grid-selected-row grid)))
      (data-grid-sort-by-column grid name)
      (is (eq selected (data-grid-selected-row grid)))
      (is (eq name (data-grid-sort-column grid)))
      (is (eq :ascending (data-grid-sort-direction grid)))
      (is (equal '("a" "b" "c")
                 (mapcar (lambda (row) (getf row :name))
                         (data-grid-rows grid))))
      (data-grid-sort-by-column grid name)
      (is (eq :descending (data-grid-sort-direction grid)))
      (is (equal '("c" "b" "a")
                 (mapcar (lambda (row) (getf row :name))
                         (data-grid-rows grid))))
      (data-grid-sort-by-column grid value :ascending)
      (is (equal '(1 2 3)
                 (mapcar (lambda (row) (getf row :value))
                         (data-grid-rows grid))))
      (is (null (data-grid-sort-by-column grid
                                          (make-instance
                                           'data-grid-column
                                           :key :other))))))
  (let* ((name (make-instance 'data-grid-column :key :name))
         (rows (list (list :name "a" :id 1)
                     (list :name "a" :id 2)
                     (list :name "b" :id 3)))
         (grid (make-instance 'data-grid :columns (list name) :rows rows)))
    (data-grid-sort-by-column grid name)
    (is (equal '(1 2 3)
               (mapcar (lambda (row) (getf row :id))
                       (data-grid-rows grid))))))

(test grid.callbacks-and-editing
  "Change/activate callbacks and the editable cell hook are explicit."
  (let* ((changes 0)
         (activated nil)
         (name (make-instance 'data-grid-column :key :name))
         (value (make-instance
                 'data-grid-column
                 :key :value :editable-p t
                 :set-value (lambda (grid row value)
                              (declare (ignore grid))
                              (setf (getf row :value) value))))
         (rows (list (list :name "b" :value 2)
                     (list :name "a" :value 3)))
         (grid (make-instance
                'data-grid
                :columns (list name value)
                :rows rows
                :on-change (lambda (grid)
                             (declare (ignore grid))
                             (incf changes))
                :on-activate (lambda (row)
                               (setf activated row)
                               :activated))))
    (data-grid-select-index grid 0)
    (data-grid-select-index grid 1)
    (is (>= changes 2))
    (is (eq :activated (data-grid-activate grid)))
    (is (eq (second rows) activated))
    (is (= 9 (data-grid-set-cell grid (first rows) value 9)))
    (is (= 9 (getf (first rows) :value)))
    (is (> changes 2))
    (is (null (data-grid-set-cell grid (first rows) name "x")))
    (is (null (data-grid-activate
               (make-instance 'data-grid :rows rows))))
    (is (null (data-grid-set-cell
               grid (first rows)
               (make-instance 'data-grid-column
                              :key :value :editable-p t)
               11)))))

(test grid.empty-and-edge
  "Empty grids and missing selections stay safe."
  (let ((grid (make-instance 'data-grid)))
    (is (zerop (data-grid-row-count grid)))
    (is (null (data-grid-row-at grid 0)))
    (is (null (data-grid-select-next grid)))
    (is (null (data-grid-select-previous grid)))
    (is (null (data-grid-select-first grid)))
    (is (null (data-grid-select-last grid)))
    (is (null (data-grid-selected-index grid)))))
