
;;; Silex is a reusable system and windowing substrate used by CLIM. While
;;; independent from CLIM overall, some package names and features are common to
;;; avoid unnecessary duplication.

(in-package "ASDF-USER")

(defsystem "eikonal.silex"
  :license "LGPL-2.1+"
  :version "0.0.0"
  :description "Silex is a system and windowing substrate."
  :long-description "
Silex is a reusable system and windowing substrate derived from the CLIM 2.0
specification. Its purpose is to provide portable set of utilities, backends and
specializable abstractions that may be used as a base for building Graphical
User Interface toolkits in Common Lisp.

It is a derived from the CLIM 2.0 specificaiton and resembles in spirit Genera's
windowing abstraction Silica."
  :depends-on ("eikonal.silex/system"
               "eikonal.silex/geometry"
               "eikonal.silex/graphics"
               "eikonal.silex/windowing")
  :in-order-to ((test-op (test-op "eikonal.silex/tests"))))

(defsystem "eikonal.silex/tests"
  :pathname "tests"
  :depends-on ("eikonal.silex" "eikonal.clim.null" "fiveam")
  :components
  ((:file "common")
   (:file "selections"))
  :perform (test-op (operation component)
             (uiop:symbol-call "SILEX/TESTS" "RUN-TESTS")))

;;; Curbed from bordeaux-threads.asd
(eval-when (:compile-toplevel :load-toplevel :execute)
  #+(or armedbear
        (and allegro multiprocessing)
        (and clasp threads)
        (and clisp mt)
        (and openmcl openmcl-native-threads)
        (and cmu mp)
        corman
        (and ecl threads)
        genera
        mezzano
        mkcl
        lispworks
        (and digitool ccl-5.1)
        (and sbcl sb-thread)
        scl)
  (unless (member :eikonal.clim-no-threads *features*)
    (pushnew :clim-mp *features*)))

;;; silex/system is a base abstraction that provides a portability layer between
;;; implementations, operating system integration, system-wide utilities and
;;; abstract data types.
(defsystem "eikonal.silex/system"
  :depends-on ((:feature :clim-mp "bordeaux-threads")
               "alexandria"
               "trivial-gray-streams"
               "trivial-features"
               "trivial-garbage"
               "closer-mop")
  :components
  ((:module "system"
    :serial t
    :components
    ((:file "patch")                    ;first possible patches
     (:file "fix-impl")
     (:file "packages")
     (:file "multiprocessing" :if-feature :clim-mp)
     (:file "singleprocessing" :if-feature (:not :clim-mp))
     (:file "setf-star")
     (:file "dynamic-vars")
     (:file "os")))
   (:module "utilities"
    :components
    ((:file "utilities")
     (:file "protocol")
     (:file "resources")))))

(defsystem "eikonal.silex/geometry"
  :depends-on ("eikonal.silex/system")
  :components
  ((:module "geometry"
    :serial t
    :components ((:file "protocol")
                 (:file "coordinates")
                 (:file "transforms")
                 (:file "bounding-rectangle")
                 (:file "space-requirements")
                 (:file "regions")
                 (:file "region-utilities")
                 (:file "3.2.1-points")
                 (:file "3.2.2-polygons-and-polylines")
                 (:file "3.2.3-lines")
                 (:file "3.2.4-rectangles")
                 (:file "3.2.5-ellipses-and-elliptical-arcs")
                 (:file "3.2.6-bezigons-and-bezier-curves")
                 (:file "region-predicates")
                 (:file "region-composition")
                 (:file "region-set-composition")))))

(defsystem "eikonal.silex/graphics"
  :depends-on ("eikonal.silex/system" "eikonal.silex/geometry" "trivial-garbage")
  :components
  ((:module "drawing"
    :components ((:file "protocol")
                 (:file "utilities")
                 (:file "design")
                 (:file "text-style")
                 (:file "line-style")
                 (:file "colors"   :depends-on ("design"))
                 (:file "pattern"  :depends-on ("design"))
                 (:file "medium"   :depends-on ("design" "text-style" "colors"))
                 (:file "graphics" :depends-on ("design" "text-style" "medium"))
                 ;; CD1 WP6: the thin device protocol (begin/end, clear,
                 ;; pixel access, scale, optional recording).
                 (:file "device" :depends-on ("protocol" "medium" "graphics"))))))

(defsystem "eikonal.silex/windowing"
  :depends-on ("eikonal.silex/system" "eikonal.silex/geometry" "eikonal.silex/graphics")
  :components
  ((:module "windowing"
    :components ((:file "protocol")
                 (:file "standard-keys")
                 (:file "queues")
                 (:file "events" :depends-on ("queues"))
                 ;; KN1 K1: one key-description table/formatter for the whole stack.
                 (:file "key-description" :depends-on ("standard-keys" "events"))
                 (:file "output")
                 (:file "pointer")
                 (:file "sheets")
                 (:file "pixmaps" :depends-on ("output"))
                 (:file "mirrors" :depends-on ("sheets"))
                 (:file "ports"   :depends-on ("sheets" "events"))
                 (:file "fonts"   :depends-on ("ports"))
                 (:file "input"   :depends-on ("sheets" "ports"))
                 (:file "grafts"  :depends-on ("sheets" "ports"))
                 (:file "repaint" :depends-on ("sheets" "ports" "grafts" "events" "output"))
                 ;; CG6.1: the pane-level damage queue (queued repaint).
                 (:file "damage" :depends-on ("repaint" "sheets" "ports" "events" "output"))
                 (:file "selections" :depends-on ("sheets" "ports" "events"))
                 (:file "with-output-to-drawing-stream" :depends-on ("ports"))))))
