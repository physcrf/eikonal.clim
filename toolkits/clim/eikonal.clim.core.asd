(in-package "ASDF-USER")

(defsystem "eikonal.clim.core"
  :depends-on ("eikonal.silex"
               "eikonal.clim.core/streams"
               "eikonal.clim.core/frames"))

;;; These two systems are provided only for backward compatibility.
(defsystem "eikonal.clim.core/system")
(defsystem "eikonal.clim.core/silex")

(defsystem "eikonal.clim.core/streams"
  :depends-on ("eikonal.silex" "spatial-trees" "trivial-garbage" "eikonal.cluffer")
  :components
  ((:module "system"
    :components ((:file "protocol")
                 (:file "encapsulating-streams")
                 (:file "cluffer-clim")
                 (:file "internal-buffer" :depends-on ("cluffer-clim"))))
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
                 (:file "pointer-tracking"  :depends-on ("stream-input"))))))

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
                 (:file "stream-panes")))
   (:module "frames"
    :depends-on ("commands" "presentations" "panes")
    :serial t
    :components ((:file "frames")
                 (:file "pointer-documentation")
                 (:file "menu-frame")
                 (:file "frame-managers")
                 (:file "define-application-frame")
                 (:file "window-stream")
                 (:file "default-frame")))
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
    :description "McCLIM goodies in global command table"
    :depends-on ("commands" "presentations" "input-editor")
    :components ((:file "global-commands")
                 (:file "output-selection")))))
