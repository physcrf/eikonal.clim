(cl:in-package #:eikonal.clim.esa.pane)

(defgeneric previous-command (pane-mixin))

(defgeneric (setf previous-command) (command pane-mixin))

(defgeneric command-table (pane-mixin))

(defgeneric (setf command-table) (command-table pane-mixin))

(defclass pane-mixin ()
  (;; allows a certain number of commands to have some minimal memory
   (%previous-command
    :initform nil
    :accessor previous-command)
   (%command-table
    :initarg :command-table
    :accessor command-table)))

(defmethod previous-command ((pane eikonal.clim:pane))
  nil)
