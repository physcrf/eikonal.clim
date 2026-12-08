(cl:in-package #:eikonal.esclados.command-table-manipulation)

;;; Helper to avoid calling find-keystroke-item at load time. In
;;; Classic CLIM that function doesn't work if not connected to a
;;; port.

(defun compare-gestures (g1 g2)
  (and (eql (car g1) (car g2))
       (eql (apply #'eikonal.clim:make-modifier-state (cdr g1))
            (apply #'eikonal.clim:make-modifier-state (cdr g2)))))

(defun find-gesture-item (table gesture)
  (eikonal.clim:map-over-command-table-keystrokes
   (lambda (name gest item)
     (declare (ignore name))
     (when (compare-gestures gesture gest)
       (return-from find-gesture-item item)))
   table)
  nil)

(defun ensure-subtable (table gesture)
  ;; Not having a sheet here is not conforming.
  (let* ((modifier-state (apply #'eikonal.clim:make-modifier-state (cdr gesture)))
         (eikonal.clim:event (make-instance 'eikonal.clim:key-press-event
                       :sheet nil
                       :x 0 :y 0
                       :key-name nil
                       :key-character (car gesture)
                       :modifier-state modifier-state))
         (item (eikonal.clim:find-keystroke-item eikonal.clim:event table :errorp nil)))
    (when (or (null item)
              (not (eq (eikonal.clim:command-menu-item-type item) :menu)))
      (let ((name (gensym)))
        (eikonal.clim:make-command-table name :errorp nil)
        ;; 这个手势可能已经绑了直接命令（重新加载、或先单键后序列）：先摘掉再挂
        ;; subtable。ADD-MENU-ITEM 默认 errorp t，重绑会报 COMMAND-ALREADY-PRESENT。
        (when item
          (eikonal.clim:remove-keystroke-from-command-table
           table gesture :errorp nil))
        (eikonal.clim:add-menu-item-to-command-table
         table (symbol-name name)
         :menu name
         :keystroke gesture
         :errorp nil)))
    (eikonal.clim:command-menu-item-value
     (eikonal.clim:find-keystroke-item eikonal.clim:event table :errorp nil))))

(defun set-key (eikonal.clim:command table gestures)
  (unless (consp eikonal.clim:command)
    (setf eikonal.clim:command (list eikonal.clim:command)))
  (let ((gesture (car gestures)))
    (cond ((null (cdr gestures))
           (eikonal.clim:add-keystroke-to-command-table
            table gesture :command eikonal.clim:command :errorp nil)
           (when (and (listp gesture)
                      (find :meta gesture))
             ;; KLUDGE: this is a workaround for poor CLIM
             ;; behaviour; really this canonization should happen in
             ;; CLIM's input layer.
             ;;
             ;; Local change: CLIM's trimmed fork (and this CLIM in
             ;; general) spells the escape key as the character #\ESCAPE;
             ;; the keyword :ESCAPE is rejected by
             ;; ADD-KEYSTROKE-TO-COMMAND-TABLE with "not of type CHARACTER".
             (set-key eikonal.clim:command table
                      (list (list #\escape)
                            (let ((esc-list (remove :meta gesture)))
                              (if (and (= (length esc-list) 2)
                                       (find :shift esc-list))
                                  (remove :shift esc-list)
                                  esc-list))))))
          (t (set-key eikonal.clim:command
                      (ensure-subtable table gesture)
                      (cdr gestures))))))
