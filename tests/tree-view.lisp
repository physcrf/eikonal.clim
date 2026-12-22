;;;; CL2.3a tree node protocol and tree-view model.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.tree-view
  :in :eikonal.clim)

(test tree.node-protocol
  "Nodes and strings expose the default protocol."
  (let ((node (make-instance 'tree-node
                             :label "A" :children (list "x")
                             :data 1 :key :a)))
    (is (equal "A" (tree-node-label node)))
    (is (equal '("x") (tree-node-children node)))
    (is (tree-node-children-known-p node))
    (is (tree-node-expandable-p node))
    (is (not (tree-node-disabled-p node)))
    (is (eq :a (tree-node-key node)))
    (is (= 1 (tree-node-data node))))
  (let ((leaf "text"))
    (is (equal "text" (tree-node-label leaf)))
    (is (null (tree-node-children leaf)))
    (is (not (tree-node-expandable-p leaf)))
    (is (equal "text" (tree-node-key leaf)))))

(test tree.visible-rows-and-parent
  "Visible rows flatten only expanded branches and retain depth/parent."
  (let* ((a1 (make-instance 'tree-node :label "A1"))
         (a2 (make-instance 'tree-node :label "A2" :disabled-p t))
         (b1 (make-instance 'tree-node :label "B1"))
         (a (make-instance 'tree-node :label "A" :children (list a1 a2)))
         (b (make-instance 'tree-node :label "B" :children (list b1)))
         (view (make-instance 'tree-view :roots (list a b))))
    (let ((rows (tree-view-visible-rows view)))
      (is (= 2 (length rows)))
      (is (equal '("A" "B")
                 (mapcar (lambda (row)
                           (tree-node-label (tree-view-row-node row)))
                         rows)))
      (is (every (lambda (row) (= 0 (tree-view-row-depth row))) rows)))
    (is (eq t (tree-view-expand view a)))
    (is (tree-view-expanded-p view a))
    (let ((rows (tree-view-visible-rows view)))
      (is (= 4 (length rows)))
      (is (equal '("A" "A1" "A2" "B")
                 (mapcar (lambda (row)
                           (tree-node-label (tree-view-row-node row)))
                         rows)))
      (is (= 1 (tree-view-row-depth (nth 1 rows))))
      (is (eq a (tree-view-row-parent (nth 1 rows)))))
    (is (tree-view-expand view b))
    (is (= 5 (length (tree-view-visible-rows view))))
    (is (tree-view-collapse view a))
    (is (not (tree-view-expanded-p view a)))
    (is (= 3 (length (tree-view-visible-rows view))))))

(test tree.selection-and-collapse
  "Selection skips disabled nodes and collapse never leaves it hidden."
  (let* ((a1 (make-instance 'tree-node :label "A1"))
         (a2 (make-instance 'tree-node :label "A2" :disabled-p t))
         (b1 (make-instance 'tree-node :label "B1"))
         (a (make-instance 'tree-node :label "A" :children (list a1 a2)))
         (b (make-instance 'tree-node :label "B" :children (list b1)))
         (view (make-instance 'tree-view :roots (list a b))))
    (tree-view-expand view a)
    (is (eq a1 (tree-view-select-node view a1)))
    (is (eq b (tree-view-select-next view)))
    (is (eq a1 (tree-view-select-previous view)))
    (is (eq a (tree-view-select-first view)))
    (is (eq b (tree-view-select-last view)))
    (is (null (tree-view-select-node view a2)))
    (is (null (tree-view-select-node view b1)))
    (tree-view-select-node view a1)
    (tree-view-collapse view a)
    (is (eq a (tree-view-selected-node view)))
    (tree-view-expand view a)
    (is (eq a1 (tree-view-select-node view a1)))
    (is (eq a (tree-view-select-parent view)))
    (is (eq a1 (tree-view-select-first-child view)))
    (tree-view-collapse view a)
    (tree-view-select-node view a)
    (is (null (tree-view-select-first-child view)))))

(test tree.lazy-loading
  "A loader runs once and unknown/empty children stay safe."
  (let* ((loads 0)
         (root (make-instance
                'tree-node
                :label "lazy"
                :loader (lambda (node)
                          (declare (ignore node))
                          (incf loads)
                          (list "l1" "l2"))))
         (view (make-instance 'tree-view :roots (list root))))
    (is (not (tree-node-children-known-p root)))
    (is (tree-node-expandable-p root))
    (is (tree-view-expand view root))
    (is (= 1 loads))
    (is (equal '("l1" "l2") (tree-node-children root)))
    (is (tree-node-children-known-p root))
    (tree-view-collapse view root)
    (is (tree-view-expand view root))
    (is (= 1 loads))
    (is (= 3 (length (tree-view-visible-rows view)))))
  (let* ((root (make-instance
                'tree-node
                :label "empty"
                :loader (lambda (node)
                          (declare (ignore node))
                          nil)))
         (view (make-instance 'tree-view :roots (list root))))
    (is (tree-node-expandable-p root))
    (is (null (tree-view-expand view root)))
    (is (not (tree-view-expanded-p view root)))
    (is (not (tree-node-expandable-p root))))
  (let* ((root (make-instance
                'tree-node
                :label "boom"
                :loader (lambda (node)
                          (declare (ignore node))
                          (error "boom"))))
         (view (make-instance 'tree-view :roots (list root))))
    (is (null (tree-view-expand view root)))
    (is (typep (tree-view-error view) 'error))
    (is (not (tree-node-children-known-p root)))))

(test tree.views-and-callbacks
  "Views own independent expansion; change and activate callbacks fire."
  (let* ((activated nil)
         (changes 0)
         (child (make-instance 'tree-node :label "child"))
         (root (make-instance 'tree-node :label "root"
                              :children (list child)))
         (view1 (make-instance 'tree-view :roots (list root)))
         (view2 (make-instance 'tree-view :roots (list root))))
    (is (tree-view-expand view1 root))
    (is (tree-view-expanded-p view1 root))
    (is (not (tree-view-expanded-p view2 root)))
    (is (= 2 (length (tree-view-visible-rows view1))))
    (is (= 1 (length (tree-view-visible-rows view2))))
    (let ((callbacks
            (make-instance
             'tree-view
             :roots (list root)
             :on-change (lambda (view)
                          (declare (ignore view))
                          (incf changes))
             :on-activate (lambda (node)
                            (setf activated node)
                            :activated))))
      (is (tree-view-expand callbacks root))
      (is (tree-view-select-node callbacks root))
      (is (eq :activated (tree-view-activate callbacks)))
      (is (eq root activated))
      (is (>= changes 2))
      (tree-view-toggle callbacks root)
      (is (>= changes 3)))))

(test tree.disabled-and-leaves
  "Disabled nodes cannot expand/select; activation on a leaf is a no-op."
  (let* ((root (make-instance 'tree-node
                              :label "root" :disabled-p t
                              :children (list "child")))
         (view (make-instance 'tree-view :roots (list root))))
    (is (null (tree-view-expand view root)))
    (is (null (tree-view-select-node view root)))
    (is (= 1 (length (tree-view-visible-rows view)))))
  (let* ((leaf "leaf")
         (view (make-instance 'tree-view :roots (list leaf))))
    (is (eq leaf (tree-view-select-node view leaf)))
    (is (null (tree-view-activate view)))))
