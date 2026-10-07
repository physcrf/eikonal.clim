(defpackage "EIKONAL.CLIM.DEMO.DINGUS" (:nicknames "CLIM-DEMO.DINGUS")
  (:use "EIKONAL.CLIM.LISP")
  (:export "DINGUS"))
(in-package "EIKONAL.CLIM.DEMO.DINGUS")

;;; Dingus example originates in Genera documentation that was later
;;; incorporated in LW CLIM documentation here:
;;; https://www.lispworks.com/documentation/lw80/clim/clim-ch9-7.htm

(eikonal.clim:define-application-frame dingus () 
  ((pathname :initform #p"foo") 
   (integer :initform 10) 
   (member :initform :one)) 
  (:geometry :width 400 :height 400)
  (:pointer-documentation t)
  (:panes 
   (avv :accept-values 
        :display-function '(clime:accept-values-pane-displayer 
                            :displayer display-avv)) 
   (display :application :display-function 'draw-display 
            :display-after-commands :no-clear))
  (:command-table (dingus :inherit-from (clime:accept-values-pane))))

(defmethod draw-display ((frame dingus) stream) 
  (with-slots (pathname integer member) frame 
    (fresh-line stream) 
    (eikonal.clim:present pathname 'pathname :stream stream) 
    (write-string ", " stream) 
    (eikonal.clim:present integer 'integer :stream stream) 
    (write-string ", " stream)
    (eikonal.clim:present member '(member :one :two :three) 
                  :stream stream)
    (write-string "." stream)))

(defmethod display-avv ((frame dingus) stream) 
  (with-slots (pathname integer member) frame
    (fresh-line stream) 
    (setq pathname
          (eikonal.clim:accept 'pathname :prompt "A pathname" 
                                 :default pathname :stream stream)) 
    (fresh-line stream) 
    (setq integer
          (eikonal.clim:accept 'integer :prompt "An integer" 
                                :default integer :stream stream)) 
    (fresh-line stream) 
    (setq member 
          (eikonal.clim:accept '(member :one :two :three) 
                       :prompt "One, Two, or Three" 
                       :default member :stream stream)) 
    (fresh-line stream) 
    (eikonal.clim:accept-values-command-button 
        (stream :documentation "You wolf" :resynchronize t)
        "Wolf whistle"
      (format *debug-io* "Woof~%"))))

(defun run-dingus () 
  (let ((dingus (eikonal.clim:make-application-frame 'dingus :width 400 :height 400))) 
    (eikonal.clim:run-frame-top-level dingus)))

;; (run-dingus)


