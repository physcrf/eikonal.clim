(in-package #:eikonal.clim.raster-image)

;;; Units

(defparameter *dot-per-millimeter* 2)

(defun unit-factor (unit graft)
  (ecase unit
    (:device       1)
    (:inches       (/ 0.0393701 *dot-per-millimeter*))
    (:millimeters  (/ *dot-per-millimeter*))
    (:screen-sized (/ (raster-image-graft-width graft)))))

;;; Text metrics on a raster medium
;;;
;;; 导出后端把 raster medium 当 stream 用（eikonal.export 的 PNG 后端就是，
;;; eikonal.math 画公式时 `draw-char` 也靠它把「借来的 TeX 宽度」和实际字形宽度对齐）。
;;; 但 CLIM 只给 STANDARD-EXTENDED-OUTPUT-STREAM 实现了 STREAM-STRING-WIDTH，
;;; medium 上没有方法 → 公式一进 PNG 就 NO-APPLICABLE-METHOD（2026-11-27）。
;;; TTF medium 有 TEXT-SIZE，包一层即可。

(defmethod stream-string-width ((medium render-medium-mixin) string
                                &key (start 0) end text-style)
  ;; STREAM-STRING-WIDTH 的契约是**游标前进量**（FINAL-X，第三值），不是墨迹
  ;; 包围盒宽度（TEXT-SIZE 的第一值）。取错第一值会让 "Ag" 这类带右侧伸出部的
  ;; 串多量 2px（20pt 实测 21 vs 19），公式的字形居中随之偏。
  (nth-value 2
             (text-size medium string :start start :end end
                        :text-style text-style)))

;;; Graft

(defclass raster-image-graft (graft)
  ((width  :initarg :width :reader raster-image-graft-width)
   (height :initarg :height :reader raster-image-graft-height)))

(defmethod graft-orientation ((graft raster-image-graft))
  :graphics)

(defmethod graft-width ((graft raster-image-graft) &key (units :device))
  (* (raster-image-graft-width graft) (unit-factor units graft)))

(defmethod graft-height ((graft raster-image-graft) &key (units :device))
  (* (raster-image-graft-height graft) (unit-factor units graft)))

;;; Top level sheet

(defclass raster-image-top-level-pane (;;sheet-mute-input-mixin
                                       sheet-mute-repainting-mixin
                                       climi::unmanaged-top-level-sheet-pane)
  ())

(defun make-raster-top-level-sheet (port)
  (check-type port raster-image-port)
  (make-instance 'raster-image-top-level-pane :enabled-p nil :port port))

;;; Stream pane

(defclass raster-image-stream (sheet-leaf-mixin
                               sheet-mute-input-mixin
                               sheet-mute-repainting-mixin
                               clim.stream-pane)
  ())

(defmethod initialize-instance :after ((sheet raster-image-stream)
                                       &key &allow-other-keys))

(defun make-raster-image-stream (port &rest args)
  (apply #'make-instance 'raster-image-stream :port port args))
