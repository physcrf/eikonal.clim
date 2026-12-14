(in-package #:eikonal.clim.render)

;;; Port

(defclass render-port-mixin (ttf-port-mixin basic-port)
  ((all-font-families :initform nil :accessor all-font-families)))

;;; change geometry

(defmethod put-mirror-geometry :after
    ((port render-port-mixin) (sheet mirrored-sheet-mixin) region)
  (when-let ((mirror (sheet-direct-mirror sheet)))
    (with-image-locked (mirror)
      (with-bounding-rectangle* (:width w :height h) region
        (%set-image-region mirror (make-rectangle* 0 0 w h))))))

(defmethod set-mirror-geometry :after
    ((port render-port-mixin) (sheet mirrored-sheet-mixin) region)
  (when-let ((mirror (sheet-direct-mirror sheet)))
    (with-image-locked (mirror)
      (with-bounding-rectangle* (:width w :height h) region
        (%set-image-region mirror (make-rectangle* 0 0 w h))))))

(defmethod realize-mirror ((port render-port-mixin) (sheet mirrored-sheet-mixin))
  (let ((mirror (make-instance 'image-mirror-mixin)))
    ;; We need to update the mirror geometry to initialize the sheet native
    ;; region. Normally this is triggered by the WINDOW-CONFIGURATION-EVENT.
    ;; -- jd 2022-04-28
    (setf (sheet-direct-mirror sheet) mirror)
    (climi::update-mirror-geometry sheet)
    (dispatch-repaint sheet +everywhere+)
    mirror))

(defmethod destroy-mirror ((port render-port-mixin) (sheet mirrored-sheet-mixin))
  (let ((mirror (sheet-direct-mirror sheet)))
    (setf (image-mirror-image mirror) nil)))

;;; ---------------------------------------------------------------------------
;;; Announcing pixels that were painted without reporting
;;;
;;; The presenter pushes only what the renderer reported as dirty: the SDL2
;;; backend captures IMAGE-DIRTY-REGION and presents that rectangle, then clears
;;; it (backends/sdl2/staging.lisp).  Every image operation updates the region
;;; itself, but a client which paints through a medium whose clipping region it
;;; set by hand - the editor's document surface does that for every repaint, so
;;; that only the damaged band is drawn - ends up with pixels in the image and
;;; an empty report; the window keeps the previous frame and the screen shows a
;;; patchwork of frames painted at different times.
;;;
;;; Applications that paint that way announce the painted rectangle with this
;;; function.  REGION is in SHEET coordinates.
;;;
;;; 名字不能叫 NOTE-SHEET-REGION-CHANGED：本包 USE 了 EIKONAL.CLIM，那个名字在
;;; EIKONAL.CLIM 里已经是一元 generic（Silex 的几何通知，`(setf sheet-region)` 的
;;; :after 方法就用一元调用它）。在这里 DEFUN 同名会把那个 generic 覆盖成这个二元
;;; 函数，随后 `(setf sheet-region)` 一跑就是 "invalid number of arguments: 1"，
;;; 启动造聊天窗格时整个编辑器退出（2026-12-14）。语义也不同：那边是「几何变了」，
;;; 这边是「像素画上去了、但没上报」，所以另起一个名字。

(defun note-sheet-region-painted (sheet region)
  "Announce that REGION of SHEET (sheet coordinates) holds new pixels.

Use it after painting through a path that does not report to the image (i.e a
medium clip set by hand, or a buffered medium): otherwise the pixels are in the
mirror but the window is never presented with them."
  (when (and sheet region)
    (let* ((mirrored (or (sheet-mirrored-ancestor sheet) sheet))
           (mirror (and mirrored (sheet-direct-mirror mirrored))))
      (when mirror
        (let ((region (if (eq sheet mirrored)
                          region
                          (transform-region (sheet-native-transformation sheet)
                                            region))))
          (with-image-locked (mirror)
            (%notify-image-updated mirror region)))))))


