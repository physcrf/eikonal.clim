(cl:in-package #:eikonal.clim.esa.info-pane)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Info pane, a pane that displays some information about another pane

(defclass info-pane (eikonal.clim:application-pane)
  ;; :MASTER-PANE 是可选的：这个 app 把它当作**独立的** frame pane（排在 :LAYOUTS 里），
  ;; 而不是塞进别的窗格的 VERTICALLY 里——塞进去的话它会被摆到那些窗格**上面**（实测
  ;; modeline 拿到 y=29、窗格被放到 y=66），把第一块窗格盖住。
  ((%master-pane :initarg :master-pane :reader master-pane :initform nil))
  (:default-initargs
   :background eikonal.clim:+gray85+))
