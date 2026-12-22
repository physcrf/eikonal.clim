;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) copyright 2002 by Alexey Dejneka (adejneka@comail.ru)
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Implementation of the MENU-CHOOSE function and surrounding
;;; machinery.
;;;

;;; Long time TODO (if someone wants to implement them - you are welcome):
;;;
;;; - Menu item options: :items, :type.
;;;
;;; - VIEW.
;;;
;;; - Caching.
;;;
;;; - Default item.

;;; Mid time TODO:
;;;
;;; - Documentation.
;;;
;;; - Empty menu.
;;;
;;; - :DIVIDER type menu items.

(in-package #:eikonal.clim.internals)

;; Spec function.
(defgeneric menu-choose
    (items
     &key associated-window printer presentation-type default-item filter
     text-style label description cache unique-id id-test cache-value cache-test
     max-width max-height n-rows n-columns x-spacing y-spacing row-wise
     cell-align-x cell-align-y scroll-bars pointer-documentation))

;; Spec function.
(defgeneric frame-manager-menu-choose
    (frame-manager items
     &key associated-window printer presentation-type default-item filter
     text-style label description cache unique-id id-test cache-value cache-test
     max-width max-height n-rows n-columns x-spacing y-spacing row-wise
     cell-align-x cell-align-y scroll-bars pointer-documentation))

;; Spec function.
(defgeneric menu-choose-from-drawer
    (menu presentation-type drawer
     &key x-position y-position cache unique-id id-test cache-value cache-test
     default-presentation pointer-documentation))

(defgeneric adjust-menu-size-and-position (menu &key x-position y-position)
  (:documentation "Adjust the size of the menu so it fits
  properly on the screen with regards to the menu entries. `menu'
  should be the menu pane. This is an internal,
  non-specification-defined function."))

(defun menu-item-value (menu-item)
  (cond ((atom menu-item)
         menu-item)
        ((atom (cdr menu-item))
         (cdr menu-item))
        (t (getf (cdr menu-item) :value (car menu-item)))))

(defun menu-item-display (menu-item)
  (if (atom menu-item)
      menu-item
      (car menu-item)))

(defun menu-item-options (menu-item)
  (if (and (consp menu-item)
           (consp (cdr menu-item)))
      (cdr menu-item) ; XXX Remove :VALUE?
      nil))

(defun menu-item-option (menu-item option &optional default)
  (if (listp menu-item)
      (getf (menu-item-options menu-item) option default)
      default))

(defun print-menu-item (menu-item &optional (stream *standard-output*))
  "打印一个菜单项。

只有条目显式给了 :STYLE 才套 WITH-TEXT-STYLE；没有就沿用调用方（DRAW-STANDARD-MENU）
设好的样式。原来这里用 `(NIL NIL NIL)` 兜底，等于把菜单项**重置**回菜单 frame 的
默认字号（26px），外层设的 UI 字号全被冲掉，菜单文字因此一直偏大。"
  (let ((style (getf (menu-item-options menu-item) :style)))
    (flet ((print-text ()
             (if (menu-item-option menu-item :active t)
                 (princ (menu-item-display menu-item) stream)
                 (with-drawing-options
                     (stream :ink (compose-over
                                   (compose-in
                                    (medium-foreground stream)
                                    (make-opacity 0.5))
                                   (medium-background stream)))
                   (princ (menu-item-display menu-item) stream)))))
      (if style
          (with-text-style (stream style)
            (print-text))
          (print-text)))))

;; Spec function.
(defun menu-foreground-for (background)
  "按背景亮度挑一个对比色（深底浅字/浅底深字）。

不能直接信打开菜单那个窗口的 MEDIUM-FOREGROUND：深色主题下它可能还是黑色（正文
颜色是绘制时用主题墨覆盖的，不写回 medium）。"
  (or (ignore-errors
        (multiple-value-bind (red green blue) (color-rgb background)
          (if (< (+ (* 0.299 red) (* 0.587 green) (* 0.114 blue)) 0.5)
              (make-gray-color 0.88)
              (make-gray-color 0.12))))
      (make-gray-color 0.12)))

(defvar *menu-item-font-size* 14
  "菜单项字号；INVOKE-WITH-MENU 会按打开它的窗口正文字号的 0.8 倍重新绑定。")

(defun menu-item-text-style (stream item)
  "ITEM 的文字样式：显式 :STYLE 优先，否则用 *MENU-ITEM-FONT-SIZE*。

不能拿 STREAM 的 medium 字号：FORMAT-ITEMS 的临时流是菜单 frame 自己的默认样式
（26px），比正文大得多；WITH-TEXT-STYLE 也只吃样式说明，传 TEXT-STYLE 对象会被
忽略成默认字号。"
  (declare (ignore stream))
  (or (menu-item-option item :style)
      (list :sans-serif :roman *menu-item-font-size*)))

(defun draw-standard-menu
    (stream presentation-type items default-item
     &key item-printer description
     max-width max-height n-rows n-columns x-spacing y-spacing row-wise
     cell-align-x cell-align-y)
  (orf item-printer #'print-menu-item)
  (when description
    (with-text-style (stream '(:sans-serif :roman 14))
      (write-string description stream)
      (terpri stream)
      (terpri stream)))
  (format-items items
                :stream stream
                :printer
                (lambda (item stream)
                  (ecase (menu-item-option item :type :item)
                    (:item
                     ;; This is a normal item, just output.
                     (let ((activep (menu-item-option item :active t))
                           (defaultp (and default-item
                                          (or (eq item default-item)
                                              (equal (menu-item-value item)
                                                     default-item)))))
                       (with-presentation-type-decoded (name params options)
                           presentation-type
                         (let ((*allow-sensitive-inferiors* activep))
                           ;; 没有显式 :STYLE 的条目用 MENU-PANE 的 medium 样式
                           ;; （UI 族、随 UI 缩放），不再写死 :sans-serif/:normal。
                           (with-text-style
                               (stream (menu-item-text-style stream item))
                             (let ((record
                                     (with-output-as-presentation
                                         (stream
                                          item
                                          `((,name ,@params)
                                            :description ,(getf (menu-item-options item) :documentation)
                                            ,@options)
                                          :single-box t)
                                       (funcall item-printer item stream))))
                               (when (and defaultp record)
                                 (setf (menu-pane-default-bbox stream)
                                       (multiple-value-list
                                        (bounding-rectangle* record)))
                                 (setf *menu-default-record* record))))))))
                    (:label
                     ;; This is a static label, it should not be
                     ;; mouse-sensitive, but not grayed out either.
                     (with-text-style
                         (stream (menu-item-text-style stream item))
                       (funcall item-printer item stream)))
                    (:divider
                     ;; FIXME: Should draw a line instead.
                     (with-text-style (stream (menu-item-option
                                               item :style
                                               '(:sans-serif :italic nil)))
                       (funcall item-printer item stream)))))
                :presentation-type nil
                :x-spacing (or x-spacing 14)
                :y-spacing (or y-spacing
                               (clim-theme-size stream :spacing-xs
                                                +menu-item-spacing+))
                :n-columns n-columns
                :n-rows n-rows
                :max-width max-width
                :max-height max-height
                :cell-align-x cell-align-x
                :cell-align-y (or cell-align-y :top)
                :row-wise row-wise)
  (finish-output stream))

(defparameter +menu-padding+ 10
  "菜单内容到窗口边的留白（像素）。")

(defparameter +menu-item-spacing+ 4
  "菜单项之间的纵向间距（像素）。")

(defclass menu-pane (clim.stream-pane)
  ((menu-frame)
   ;; 悬停重画需要记住「怎么画」：drawer 闭包 + presentation 类型 + 当前悬停区域。
   (drawer :initform nil :accessor menu-pane-drawer)
   (presentation-type :initform nil :accessor menu-pane-presentation-type)
   (hover-bbox :initform nil :accessor menu-pane-hover-bbox)
   ;; WINDOW-CLEAR 会把 medium 的前景重置成 pane 的黑色前景；悬停重画要用的墨色
   ;; 单独存一份，否则深色菜单一悬停文字就变黑。
   (ink :initform nil :accessor menu-pane-ink)
   ;; CG1.2：:DEFAULT-ITEM 的包围盒；没有指针悬停时用它画默认高亮。
   (default-bbox :initform nil :accessor menu-pane-default-bbox)
   ;; GM2.4：标题直接画进菜单卡片 header（不再用 label-pane 的 groove 边框）。
   (label :initform nil :accessor menu-pane-label))
  (:default-initargs :background +white+))

(defun menu-background-dark-p (color)
  (ignore-errors
    (multiple-value-bind (red green blue) (color-rgb color)
      (< (+ (* 0.299 red) (* 0.587 green) (* 0.114 blue)) 0.5))))

(defun menu-highlight-ink (pane)
  "悬停药丸的底色：它画在菜单项**下面**。

浅色主题铺浅蓝（深字可见）；深色主题要铺**更深的蓝**，否则浅色文字落在浅蓝药丸
上看不清。透明度按背景亮度挑。"
  ;; 用 PANE-BACKGROUND，不用 MEDIUM-BACKGROUND：WINDOW-CLEAR 之后后者可能还是
  ;; 菜单 frame 默认的白色，深色主题会因此挑成浅蓝药丸。PANe-BACKGROUND 才是开场
  ;; 时从打开窗口抄过来的主题底色。
  (let ((background (or (ignore-errors (pane-background pane))
                        (medium-background pane)))
        (theme (theme-for-pane pane)))
    (if (menu-background-dark-p background)
        (compose-over
         (compose-in (clim-theme-token theme :accent +blue+)
                     (make-opacity 0.42))
         background)
        (clim-theme-token theme :selection-bg
                          (compose-over (compose-in +blue+ (make-opacity 0.20))
                                        background)))))

(defparameter +menu-label-gap+ 6
  "菜单卡片 header 标题与第一行条目的间距（像素）。")
(defparameter +menu-shadow-offset+ 3
  "GM2.4：菜单卡片的右下伪阴影偏移。")

(defvar *menu-default-record* nil
  "DRAW-MENU-BODY 绘制期间记下 :DEFAULT-ITEM 的 presentation record。

菜单条目嵌在 item-list / cell 输出记录里，`with-output-as-presentation` 当时的
包围盒是相对父记录的变化坐标；等 drawer 完成后要用父链累加才得到菜单坐标里的
绝对位置。
")

(defun menu-record-absolute-bbox (record)
  "RECORD 在 drawer 布局完成后的菜单坐标包围盒。

item-list/cell 的格式化会在插入 stream 时整体平移记录树；等 DRAWER 返回后
presentation record 已被移到最终位置，直接读它的包围盒即可。此前在
WITH-OUTPUT-AS-PRESENTATION 返回时立刻读到的只是布局前的局部坐标（GM2.4 抓到
高亮药丸落在菜单左上角）。
"
  (bounding-rectangle* record))

(defun menu-label-text-style ()
  "菜单标题所用的粗体字样式；与条目同字号，避免标题比菜单本身还大。"
  (list :sans-serif :bold *menu-item-font-size*))

(defun menu-shadow-ink (pane)
  "GM2.4：按菜单背景生成预混合伪阴影（对应主题 overlay-shadow 的语义）。

MENU-CHOOSE 在 eikonal.clim 里，不直接依赖 eikonal.theme；这里用同一套
「黑色半透明预混到底色」的做法，深浅主题都成立。
"
  (let ((background (or (ignore-errors (pane-background pane))
                        (medium-background pane)))
        (theme (theme-for-pane pane)))
    (if (menu-background-dark-p background)
        (compose-over (compose-in +black+ (make-opacity 0.65)) background)
        (clim-theme-token theme :shadow
                          (compose-over (compose-in +black+ (make-opacity 0.16))
                                        background)))))

(defun menu-draw-label (pane)
  "把 MENU-PANE 的标题画进卡片 header；返回标题下沿/下一行 y。"
  (let ((label (menu-pane-label pane)))
    (when (and label (plusp (length label)))
      (let* ((style (menu-label-text-style))
             (ink (or (menu-pane-ink pane) (medium-foreground pane))))
        (multiple-value-bind (label-width label-height)
            (text-size pane label :text-style style)
          (declare (ignore label-width))
          (eikonal.clim:with-drawing-options (pane :ink ink)
            (eikonal.clim:draw-text* pane label +menu-padding+ +menu-padding+
                                     :text-style style :align-y :top))
          (+ +menu-padding+ label-height +menu-label-gap+))))))

(defun draw-menu-body (pane &key highlight)
  "清空并重画整个菜单；HIGHLIGHT 是 (X1 Y1 X2 Y2) 时先铺药丸再画字。

没有显式 HIGHLIGHT 时用 :DEFAULT-ITEM 的包围盒（指针移出后恢复默认高亮）。
GM2.4：标题画在卡片 header 内，不再经过 label-pane 的 groove 边框；卡片右下
画 3px 预混合伪阴影。
"
  (let ((drawer (menu-pane-drawer pane))
        (type (menu-pane-presentation-type pane))
        (highlight (or highlight (menu-pane-default-bbox pane))))
    (when (and drawer type)
      (eikonal.clim:window-clear pane)
      (setf (stream-cursor-position pane)
            (values +menu-padding+ +menu-padding+))
      (let ((label-bottom (menu-draw-label pane)))
        (when label-bottom
          (setf (stream-cursor-position pane)
                (values +menu-padding+ label-bottom))))
      (when highlight
        (destructuring-bind (x1 y1 x2 y2) highlight
          (let ((radius (max 1 (min (clim-theme-size pane :radius-control 6)
                                    (floor (min (- x2 x1) (- y2 y1)) 2)))))
            (eikonal.clim.extensions:draw-rounded-rectangle*
             pane x1 y1 x2 y2
             :radius radius :filled t
             :ink (menu-highlight-ink pane)))))
      (let ((ink (or (menu-pane-ink pane) (medium-foreground pane)))
            (*menu-default-record* nil))
        (eikonal.clim:with-drawing-options (pane :ink ink)
          (funcall drawer pane type))
        ;; drawer 完成后 item-list/cell 的位置才定；用父链累计默认项的绝对包围盒，
        ;; 否则高亮药丸会画在 (1,0) 附近的菜单左上角（GM2.4 抓到）。
        (when *menu-default-record*
          (setf (menu-pane-default-bbox pane)
                (multiple-value-list
                 (menu-record-absolute-bbox *menu-default-record*)))))
      ;; 圆角外框：内容包围盒加上四边留白。
      (multiple-value-bind (x1 y1 x2 y2)
          (bounding-rectangle* (stream-output-history pane))
        (declare (ignore x1 y1))
        (let* ((width (+ x2 +menu-padding+))
               (height (+ y2 +menu-padding+))
               (radius (max 1 (min (clim-theme-size pane :radius-surface 10)
                                   (floor (min width height) 2))))
               (background (or (ignore-errors (pane-background pane))
                               (medium-background pane)))
               (theme (theme-for-pane pane))
               (border (if (menu-background-dark-p background)
                           (compose-over
                            (compose-in (or (menu-pane-ink pane)
                                            (medium-foreground pane))
                                        (make-opacity 0.18))
                            background)
                           (clim-theme-token theme :border *flat-border-color*))))
          (eikonal.clim.extensions:draw-rounded-rectangle*
           pane 0 0 width height
           :radius radius :filled nil :ink border :line-thickness 1)
          ;; 伪阴影：只画卡片矩形之外的那一截，不覆盖标题/条目。
          (let* ((shadow-offset (clim-theme-size pane
                                                 :overlay-shadow-offset 3))
                 (shadow-left shadow-offset)
                 (shadow-top shadow-offset)
                 (shadow-right (+ width shadow-offset))
                 (shadow-bottom (+ height shadow-offset))
                 (clip (region-difference
                        (make-rectangle* shadow-left shadow-top
                                         shadow-right shadow-bottom)
                        (make-rectangle* 0 0 width height))))
            (unless (region-equal clip +nowhere+)
              (eikonal.clim:with-drawing-options (pane :clipping-region clip)
                (eikonal.clim.extensions:draw-rounded-rectangle*
                 pane shadow-left shadow-top shadow-right shadow-bottom
                 :radius radius :filled t :ink (menu-shadow-ink pane)))))))
      (finish-output pane))))

(defun menu-hover-at (pane x y)
  "指针在 (X, Y) 时更新悬停药丸；返回当前 presentation（没有给 NIL）。"
  (let ((record (menu-presentation-at pane x y)))
    (let ((bbox (and record
                     (multiple-value-list (bounding-rectangle* record)))))
      (unless (equal bbox (menu-pane-hover-bbox pane))
        (setf (menu-pane-hover-bbox pane) bbox)
        (draw-menu-body pane :highlight bbox)))
    record))

;;; ---------------------------------------------------------------------------
;;; 悬停高亮
;;; ---------------------------------------------------------------------------

(defun menu-presentation-at (pane x y)
  "PANE 的输出历史里盖住 (X, Y) 的 presentation 记录；没有给 NIL。"
  (let ((found nil))
    (labels ((walk (record)
               (map-over-output-records-containing-position
                (lambda (child)
                  (cond ((typep child 'standard-presentation)
                         (setf found child))
                        (t (walk child))))
                record x y)))
      (walk (stream-output-history pane)))
    found))

(defun menu-pane-live-p (pane)
  "PANE 还接在窗口树上吗；菜单 frame 被 DISOWN 之后事件队列里可能还排着
POINTER-MOTION/EXIT，这时重画会报 `Sheet ... is not grafted`。"
  (and (sheet-grafted-p pane)
       (ignore-errors (port pane))
       t))

(defmethod handle-event :around ((pane menu-pane) event)
  "菜单已经摘掉就丢掉后续事件。

DISOWN 之后事件队列里还可能排着指针事件；默认的 presentation 处理或悬停重画
都会碰 medium，报 `Sheet ... is not grafted`。"
  (when (menu-pane-live-p pane)
    (call-next-method)))

(defmethod handle-event ((pane menu-pane) (event pointer-motion-event))
  "鼠标移动时重画菜单并给药丸高亮。

CLIM 的 SET-HIGHLIGHTED-PRESENTATION 在菜单的 WITH-INPUT-FOCUS 下不会触发重绘
（实测外部调 set 后屏幕没变化），所以这里清空输出历史、把药丸画在字**下面**再重画
条目 —— 文字不会被盖住。"
  (menu-hover-at pane (pointer-event-x event) (pointer-event-y event)))

(defmethod handle-event ((pane menu-pane) (event pointer-exit-event))
  (when (menu-pane-hover-bbox pane)
    (setf (menu-pane-hover-bbox pane) nil)
    (draw-menu-body pane)))


;; When the menu frame is created it is disabled.
;; To make the menu visible it is required to call enable-menu.
(defgeneric enable-menu (pane))

(defmethod enable-menu ((pane menu-pane))
  (enable-frame (slot-value pane 'menu-frame)))

;; Spec macro.
;; The menu is not visible.
(defmacro with-menu ((menu &optional associated-window
                           &key (deexpose t) label scroll-bars)
                     &body body)
  #+sbcl (declare (sb-ext:muffle-conditions sb-kernel:&optional-and-&key-in-lambda-list))
  (check-type menu symbol)
  (with-gensyms (with-menu-cont)
    `(flet ((,with-menu-cont (,menu)
              ,@body))
       (invoke-with-menu #',with-menu-cont
                         ,associated-window ; XXX
                         ',deexpose         ; XXX!!!
                         ,label
                         ,scroll-bars))))

(defun invoke-with-menu (continuation associated-window deexpose
                         label scroll-bars)
  (let* ((associated-frame (if associated-window
                               (pane-frame associated-window)
                               *application-frame*))
         (fm (frame-manager associated-frame)))
    (with-look-and-feel-realization (fm associated-frame) ; hmm... checkme
      (let* ((menu-stream (make-pane-1 fm associated-frame 'menu-pane))
             (container (scrolling (:scroll-bar scroll-bars)
                          menu-stream))
             (frame (make-menu-frame container
                     ;; 不再用 RAISING 的 3D 斜面：卡片由 MENU-PANE 自己的留白 +
                     ;; 圆角描边表达；GM2.4 起 label 也画进同一张卡片，不再用
                     ;; label-pane 的 groove 边框包一层。
                     :left nil
                     :top nil)))
        (setf (menu-pane-label menu-stream) label)
        (adopt-frame fm frame)
        (setf (slot-value menu-stream 'menu-frame) frame)
        ;; 菜单跟随打开它的窗口的底色/前景/字号：深色主题下不再是白底黑字的一块，
        ;; 字号按正文字号的 0.8 取（正文 18 时菜单 14），仍随 UI 缩放变。
        (let* ((background (ignore-errors (pane-background associated-window)))
               (foreground (ignore-errors (medium-foreground associated-window)))
               (medium-style (ignore-errors (medium-text-style associated-window)))
               (size (and medium-style (text-style-size medium-style)))
               (menu-style (make-text-style
                            :sans-serif :roman
                            (if (numberp size) (max 12 (round (* size 0.8))) 14))))
          (when background
            (setf (pane-background menu-stream) background
                  (medium-background menu-stream) background))
          ;; 两处都要设：PANE-FOREGROUND 决定新 medium 的默认墨色，
          ;; MEDIUM-FOREGROUND 是当前这块 medium 的。只设后者时，深色主题下菜单
          ;; 仍然用 pane 的黑色前景画字（深底深字）。
          (let ((ink (if background
                         (menu-foreground-for background)
                         foreground)))
            (when ink
              (setf (menu-pane-ink menu-stream) ink
                    (medium-foreground menu-stream) ink)))
          (setf (medium-text-style menu-stream) menu-style))
        (unwind-protect
             (progn
               (setf (stream-end-of-line-action menu-stream) :allow
                     (stream-end-of-page-action menu-stream) :allow)
               (let* ((style (ignore-errors
                               (medium-text-style associated-window)))
                      (size (and style (text-style-size style)))
                      (*menu-item-font-size*
                        (max 12 (round (* (if (numberp size) size 18) 0.8)))))
                 (funcall continuation menu-stream)))
          (when deexpose ; Checkme as well.
            (disown-frame fm frame)))))))

(defmethod menu-choose
    (items &rest args &key associated-window &allow-other-keys)
  (let* ((associated-frame (if associated-window
                               (pane-frame associated-window)
                               *application-frame*))
         (frame-manager (frame-manager associated-frame)))
    (apply #'frame-manager-menu-choose frame-manager items args)))

(defun menu-filter-items (items filter)
  "Apply FILTER to ITEMS for MENU-CHOOSE; NIL keeps everything.

FILTER receives each item as the caller supplied it (symbol, string, or menu
item plist) and decides whether it is shown.
"
  (if filter
      (remove-if-not filter items)
      items))

(defmethod frame-manager-menu-choose
    (frame-manager items    ; XXX specialize on STANDARD-FRAME-MANAGER
     &rest options
     &key associated-window printer presentation-type filter
     (default-item nil default-item-p)
     text-style label description cache unique-id id-test cache-value cache-test
     max-width max-height n-rows (n-columns 1) x-spacing y-spacing row-wise
     cell-align-x cell-align-y (scroll-bars :vertical)
     ;; We provide pointer documentation by default.
     (pointer-documentation *pointer-documentation-output*))
  (let ((items (menu-filter-items items filter)))
   (flet ((drawer (stream type)
           (draw-standard-menu stream type items
                               (if default-item-p
                                   default-item
                                   (first items))
                               :description description
                               :item-printer
                               (cond
                                 (presentation-type
                                  (lambda (menu-item stream)
                                    (present menu-item presentation-type :stream stream)))
                                 (printer printer)
                                 (t #'print-menu-item))
                               :max-width max-width
                               :max-height max-height
                               :n-rows n-rows
                               :n-columns n-columns
                               :x-spacing x-spacing
                               :y-spacing y-spacing
                               :row-wise row-wise
                               :cell-align-x cell-align-x
                               :cell-align-y cell-align-y)))
    (multiple-value-bind (object event)
        (with-menu (menu associated-window
                         :label label
                         :scroll-bars scroll-bars)
          (when text-style
            (setf (medium-text-style menu) text-style))
          (letf (((stream-default-view menu) +textual-menu-view+))
            (menu-choose-from-drawer menu (or presentation-type 'menu-item)
                                     #'drawer
                                     :cache cache
                                     :unique-id unique-id
                                     :id-test id-test
                                     :cache-value cache-value
                                     :cache-test cache-test
                                     :pointer-documentation pointer-documentation)))
      (unless (null event)              ; Event is NIL if user aborted.
        (let ((subitems (menu-item-option object :items 'menu-item-no-items)))
          (if (eq subitems 'menu-item-no-items)
              (values (menu-item-value object) object event)
              ;; A submenu is a fresh menu: it must not inherit the parent's
              ;; header, item filter or default item.
              (with-keywords-removed (options (:description :filter :default-item))
                (apply #'frame-manager-menu-choose
                       frame-manager subitems
                       options)))))))))

(defun max-x-y (frame)
  "Return the maximum X and Y coordinate values for a menu for
`frame' (essentially, the screen resolution with a slight
padding.)"
  ;; FIXME? There may be a better way.
  (let* ((port (port (frame-manager frame)))
         (graft (find-graft :port port)))
    (values (- (graft-width graft) 50)
            (- (graft-height graft) 50))))

(defun menu-size (menu frame)
  "Return two values, the height and width of MENU (adjusted for
maximum size according to `frame')."
  (multiple-value-bind (max-width max-height) (max-x-y frame)
    (with-bounding-rectangle* (:x2 x2 :y2 y2) menu
      (values (min x2 max-width)
              (min y2 max-height)))))

(defmethod adjust-menu-size-and-position ((menu menu-pane)
                                          &key x-position y-position)
  ;; Make sure the menu isn't higher or wider than the screen.
  (multiple-value-bind (menu-width menu-height)
      (menu-size (stream-output-history menu) *application-frame*)
    (change-space-requirements menu
                               :width menu-width
                               :height menu-height
                               :resize-frame t)
    ;; If we have scroll-bars, we need to do some calibration of the size of
    ;; the viewport.
    (when-let ((viewport (pane-viewport menu))
               (scroller (pane-scroller menu)))
      (multiple-value-bind (viewport-width viewport-height)
          (menu-size viewport *application-frame*)
        (multiple-value-bind (scroller-width scroller-height)
            (bounding-rectangle-size scroller)
          (let ((width (+ menu-width (- scroller-width viewport-width)))
                (height (+ menu-height (- scroller-height viewport-height))))
            ;; HACK: How are you supposed to change the size of the viewport?
            ;; I could only find this way, where I calculate the size
            ;; difference between the viewport and the scroller pane, and set
            ;; the scroller pane to the desired size of the viewport, plus the
            ;; difference (to make room for scroll bars).
            (change-space-requirements scroller
                                       :width width
                                       :height height
                                       :resize-frame t)))))
    ;; Modify the size and location of the frame as well.
    (let ((top-level-pane (get-top-level-sheet menu)))
      (multiple-value-bind (frame-width frame-height)
          (menu-size top-level-pane *application-frame*)
        (multiple-value-bind (res-max-x res-max-y) (max-x-y *application-frame*)
          ;; Move the menu frame so that no entries are outside the visible
          ;; part of the screen.
          (let ((max-left (- res-max-x frame-width))
                (max-top (- res-max-y frame-height)))
            (multiple-value-bind (left top)
                (transform-position (sheet-transformation top-level-pane) 0 0)
              (when x-position
                (setf left x-position))
              (when y-position
                (setf top y-position))
              ;; Adjust for maximum position if the programmer has not
              ;; explicitly provided coordinates.
              (when (and (null x-position) (> left max-left))
                (setf left max-left))
              (when (and (null y-position) (> top max-top))
                (setf top max-top))
              (move-sheet top-level-pane
                          (max left 0) (max top 0)))))))))

(defmethod adjust-menu-size-and-position (menu &key &allow-other-keys)
  (declare (ignore menu))
  ;; Nothing.
  nil)

(define-gesture-name menu-choose-exit :keyboard :escape)

(defvar *menu-choose-abort-gestures*
  (list 'menu-choose-exit)
  "A list of gesture names that serve as additional abort gestures for
`menu-choose-from-drawer'.")

;;; Spec function.
;;;
;;; FIXME we wrap the body in WITH-POINTER-GRABBED to ensure that another menu
;;; is not opened until we exit this one. that effectively prevents highlight
;;; for selected options in the popup menu. -- jd 2025-02-11
(defmethod menu-choose-from-drawer
    (menu presentation-type drawer
     &key x-position y-position cache unique-id id-test cache-value cache-test
     default-presentation pointer-documentation)
  (declare (ignore cache unique-id
                   id-test cache-value cache-test default-presentation))
  (setf (menu-pane-drawer menu) drawer
        (menu-pane-presentation-type menu) presentation-type
        (menu-pane-hover-bbox menu) nil)
  (with-identity-transformation (menu)
    (draw-menu-body menu)
    ;; 第一遍画完才知道 :DEFAULT-ITEM 的包围盒；再画一遍把它高亮出来。
    (when (menu-pane-default-bbox menu)
      (draw-menu-body menu :highlight (menu-pane-default-bbox menu))))
  (adjust-menu-size-and-position menu :x-position x-position
                                      :y-position y-position)
  ;; The menu is enabled (make visible) after the size is adjusted.
  (enable-menu menu)
  (let ((*pointer-documentation-output* pointer-documentation)
        (*abort-gestures* (append *menu-choose-abort-gestures* *abort-gestures*)))
    (handler-case
        (with-input-focus (menu)
          (with-input-context (`(or ,presentation-type blank-area) :override t)
              (object type event)
              (prog1 nil (loop (read-gesture :stream menu)))
            (blank-area nil)
            (t (values object event))))
      (abort-gesture () nil))))

;;; Spec function
;;; FIXME write a decent implementation -- this is just to have it done. -- jd
(defun menu-choose-command-from-command-table (command-table &rest args)
  (collect (tab cmd)
    (map-over-command-table-menu-items
     #'(lambda (item-name accelerator item)
         (declare (ignore item-name accelerator))
         (case (command-menu-item-type item)
           (:menu    (tab item))
           (:command (cmd item))))
     command-table)
    (flet ((printer (item &optional (stream *standard-output*))
             (if (stringp item)
                 (print-menu-item (list item :active nil) stream)
                 (print-menu-item (command-menu-item-name item) stream))))
      (let ((item
              (apply #'menu-choose (append
                                    (list* "Commands" (cmd))
                                    (list* "SubMenus" (tab)))
                     :printer #'printer
                     args)))
        (when (typep item '%menu-item)
          (case (command-menu-item-type item)
            (:menu (apply #'menu-choose-command-from-command-table
                          (find-command-table (command-menu-item-value item))
                          args))
            (:command (command-menu-item-value item))))))))
