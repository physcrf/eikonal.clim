(in-package "ASDF-USER")

(defsystem "eikonal.clim.core"
  :depends-on ("eikonal.silex"
               "eikonal.clim.core/streams"
               "eikonal.clim.core/frames"))

(defsystem "eikonal.clim.core/streams"
  :depends-on ("eikonal.silex" "trivial-garbage")
  :components
  ((:module "system"
    :components ((:file "protocol")
                 (:file "encapsulating-streams")
                 (:file "line-buffer")
                 (:file "internal-buffer" :depends-on ("line-buffer"))))
   (:module "extended-output"
    :components ((:file "protocol")
                 (:file "utilities"        :depends-on ("protocol"))
                 (:file "views"            :depends-on ("protocol"))
                 (:file "text-cursor"      :depends-on ("protocol"))
                 ;; Output streams and records:
                 (:file "output-record"    :depends-on ("protocol" "utilities" "text-cursor"))
                 (:file "output-buffer"    :depends-on ("protocol" "utilities" "text-cursor" "output-record"))
                 (:file "record-stream"    :depends-on ("protocol" "output-record" "output-buffer"))
                 (:file "redisplay"        :depends-on ("protocol" "output-record" "record-stream"))
                 ;; CG6.3: the pane-local decoration layer (caret/selection/preedit).
                 (:file "decoration"       :depends-on ("redisplay" "record-stream"))
                 (:file "output-stream"    :depends-on ("protocol" "utilities" "views" "text-cursor" "record-stream"))
                 ;; Formatting:
                 (:file "text-formatting"  :depends-on ("protocol" "record-stream" "utilities"))
                 (:file "graph-formatting" :depends-on ("protocol" "record-stream"))
                 (:file "bordered-output"  :depends-on ("utilities" "protocol" "record-stream"))
                 (:file "table-formatting" :depends-on ("utilities" "protocol" "record-stream"))))
   (:module "extended-input"
    :depends-on ("system" "extended-output")
    :components ((:file "protocol")
                 (:file "gestures")
                 (:file "standard-gestures" :depends-on ("gestures"))
                 (:file "dead-keys")    ; dead-key merging
                 (:file "stream-input"      :depends-on ("dead-keys" "standard-gestures"))
                 (:file "pointer-tracking"  :depends-on ("stream-input"))
                 ;; CG6.4: transient positional interaction targets.
                 (:file "interaction"       :depends-on ("stream-input"))))))

;;; TODO separate modules, move directories toplevel aftwards.
(defsystem "eikonal.clim.core/frames"
  :depends-on ("eikonal.clim.core/streams" (:feature :sbcl "sb-introspect"))
  :components
  ((:module "system"
    :components ((:file "protocol-classes")
                 (:file "declarations")
                 (:file "utilities")
                 (:file "describe")
                 (:file "encapsulate")))
   (:module "presentations"
    :serial t
    :components ((:file "presentation-types")
                 (:file "presentation-functions")
                 (:file "presentation-type-functions")
                 (:file "presentation-histories")
                 (:file "typed-output")
                 (:file "typed-input")
                 (:file "translators")
                 (:file "drag-and-drop")
                 (:file "selection-object")
                 (:file "standard-presentations")))
   (:module "input-editor" :depends-on ("presentations")
    :serial t
    :components ((:file "parsing-conditions")
                 (:file "input-editing")
                 (:file "complete-input")
                 (:file "edward")
                 (:file "gadgets")
                 (:file "searchable-input")
                 (:file "editing-stream")
                 (:file "editor")
                 (:file "accept")))
   (:module "commands"
    :depends-on ("input-editor" "presentations")
    :serial t
    :components ((:file "parsers")
                 (:file "commands")
                 (:file "tables")
                 (:file "ptypes")
                 (:file "processor")))
   (:module "panes"
    :depends-on ("presentations" "input-editor")
    :serial t
    :components ((:file "theming")
                 (:file "construction")
                 (:file "layout-protocol")
                 (:file "composition")
                 (:file "stream-panes")
                 ;; CG6.2: projection pane lifecycle (revision/layout/draw).
                 (:file "projection" :depends-on ("stream-panes"))))
   (:module "frames"
    :depends-on ("commands" "presentations" "panes")
    :serial t
    :components ((:file "frames")
                 (:file "pointer-documentation")
                 (:file "menu-frame")
                 (:file "frame-managers")
                 (:file "define-application-frame")
                 (:file "window-stream")
                 (:file "default-frame")
                 ;; CG1.0：公共队列辅助（应用不再碰 internals）。
                 (:file "public-api")
                 ;; CL2.1：通用 overlay 定位协议与最小壳生命周期。
                 (:file "overlay-shell")
                 ;; CL2.2b：text-field + candidate dropdown 的搜索式输入 pane。
                 (:file "searchable-input-pane")
                 ;; CL2.2b：chip strip + text-field 的标签输入 pane。
                 (:file "tag-input-pane")
                 ;; CL2.3a：caller-owned node protocol + 树形披露 pane。
                 (:file "tree-view")
                 ;; CL2.3b：column/row model + 虚拟窗口 data grid pane。
                 (:file "data-grid")
                 ;; CL2.4a：badge/alert/empty-state/spinner/skeleton。
                 (:file "feedback")
                 ;; CL2.4b：可拖动 divider 的最小 splitter 协议。
                 (:file "splitter")
                 ;; CL2.4b：固定侧栏尺寸的最小 dock 布局协议。
                 (:file "dock")))
   (:module "gadgets"
    :depends-on ("commands" "input-editor" "frames" "panes" "presentations")
    :serial t
    :components ((:file "base")
                 (:file "abstract")
                 (:file "mixins")
                 (:file "drawing-utilities")
                 (:file "concrete")
                 (:file "menu")))
   (:module "dialogs"
    :depends-on ("panes" "frames" "input-editor" "commands" "presentations" "gadgets")
    :serial t
    :components ((:file "accept-values-mixin")
                 (:file "accept-values-macro")
                 (:file "accept-values-pane")
                 (:file "dialog-views")
                 (:file "notify-user")
                 (:file "menu-choose")))
   (:module "builtin"                   ;
    :description "CLIM goodies in global command table"
    :depends-on ("commands" "presentations" "input-editor")
    :components ((:file "global-commands")
                 (:file "output-selection")))))
