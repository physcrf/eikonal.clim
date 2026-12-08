(cl:in-package #:eikonal.esclados.utils)

;;; This definition of gesture-name is not great.  It gives a strange
;;; result for gestures like (<char> :control).

(defgeneric gesture-name (gesture))

(defmethod gesture-name ((char character))
  ;; KN1 K1：字符的写法也只剩一处（SPC/RET/TAB/ESC/BS/DEL）。
  (eikonal.clim:single-key-description char))

(defparameter +gesture-modifier-order+
  (list (cons :control eikonal.clim:+control-key+)
        (cons :meta eikonal.clim:+meta-key+)
        (cons :shift eikonal.clim:+shift-key+)
        (cons :super eikonal.clim:+super-key+)
        (cons :hyper eikonal.clim:+hyper-key+))
  "修饰位与序；KN1 K1 起与 eikonal.clim 的描述器同一张表/同一顺序。")

(defun translate-name-and-modifiers (key-name modifiers)
  "KEY-NAME + 修饰位 → 规范键名（KN1 K1 起交给 eikonal.clim 的单一描述器）。"
  (eikonal.clim:single-key-description
   (cons key-name
         (loop for (keyword . bit) in +gesture-modifier-order+
               when (and modifiers (plusp (logand modifiers bit)))
                 collect keyword))))

(defmethod gesture-name ((ev eikonal.clim:keyboard-event))
  ;; 事件归一（含 Shift 被字符吸收的规则）只在 eikonal.clim 一处；这里不重算。
  (eikonal.clim:single-key-description ev))

(defmethod gesture-name ((gesture list))
  (cond ((eq (car gesture) :keyboard)
         (translate-name-and-modifiers (second gesture) (third gesture)))
        ;; 单手势 spec `(#\x :control)`：交给同一描述器；多个手势则拼序列。
        ((or (characterp (first gesture)) (symbolp (first gesture)))
         (eikonal.clim:single-key-description gesture))
        (t (eikonal.clim:key-description gesture))))

;;; GESTURE might be something like :CONTROL or :META.
(defmethod gesture-name ((gesture symbol))
  gesture)
