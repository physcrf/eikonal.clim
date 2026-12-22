;;;  (c) copyright 1998,1999,2000 by Michael McDonald (mikemac@mikemac.com)
;;;  (c) copyright 2000, 2014 by
;;;           Robert Strandh (robert.strandh@gmail.com)
;;;  (c) copyright 2005 by
;;;           Andreas Fuchs (asf@boinkor.net)
;;;
;;; This library is free software; you can redistribute it and/or
;;; modify it under the terms of the GNU Library General Public
;;; License as published by the Free Software Foundation; either
;;; version 2 of the License, or (at your option) any later version.
;;;
;;; This library is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;;; Library General Public License for more details.
;;;
;;; You should have received a copy of the GNU Library General Public
;;; License along with this library; if not, write to the
;;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;;; Boston, MA  02111-1307  USA.

;;; The actual CLIM system that people should to use in their ASDF
;;; package dependency lists.
(in-package #:asdf-user)

(defsystem "eikonal.clim"
  :author ("Alessandro Serra"
           "Alexey Dejneka"
           "Andrea Demichele"
           "Andreas Fuchs"
           "Andy Hefner"
           "Arnaud Rouanet"
           "Brian Mastenbrook"
           "Brian Spilsbury"
           "Christophe Rhodes"
           "Clemens Fruhwirth"
           "Cyrus Harmon"
           "Daniel Barlow"
           "Daniel Kochmański"
           "Duncan Rose"
           "Edena Pixel"
           "Elias Mårtenson"
           "Frank Buss"
           "Gilbert Baumann"
           "Iban Hatchondo"
           "Julien Boninfan"
           "Jan Moringen"
           "Lionel Salabartan"
           "Max-Gerd Retzlaff"
           "Mike McDonald"
           "Nisar Ahmad"
           "Peter Mechleborg"
           "Rainer Joswig"
           "Robert Goldman"
           "Robert Strandh"
           "Rudi Schlatte"
           "Timothy Moore")
  :license "LGPL-2.1+"
  :version "1.0.0"
  :description "CLIM is an implementation of the CLIM 2.0 specification."
  :long-description "CLIM is an implementation of the CLIM 2.0 specification.

CLIM (Common Lisp Interface Manager) is an advanced graphical user
interface management system."
  :depends-on ("eikonal.clim.core"
               "eikonal.clim.sdl3")
  :in-order-to ((test-op (test-op "eikonal.clim/test"))))

(defsystem "eikonal.clim/extensions"
  :depends-on ("eikonal.clim.render"
               "eikonal.clim.fonts/truetype"
               "eikonal.clim.bitmaps"
               "eikonal.clim.layouts/tab"))

(defmethod perform :after ((op load-op) (c (eql (find-system :eikonal.clim))))
  (pushnew :eikonal.clim *features*)) ; The fact that CLIM itself is available is true when all is loaded.

(defsystem "eikonal.clim/test"
  :depends-on ("eikonal.clim"
               "eikonal.clim.fonts/truetype"
               "fiveam"
               "eikonal.clim/test.util")
  :components ((:module "tests"
                :serial t
                :components ((:file "package")
                             (:file "utils")
                             ;; CG6: damage/decoration/projection/interaction.
                             (:file "clim-projection-runtime")
                             (:file "input-editing")
                             (:file "commands")
                             (:file "keyboard")
                             (:file "text-selection")
                             (:file "text-formatting")
                             (:file "text-styles")
                             (:file "fonts")
                             (:file "themes")
                             (:file "overlay-shell")
                             (:file "searchable-input")
                             (:file "tree-view")
                             (:file "data-grid")
                             (:file "feedback")
                             (:file "splitter")
                             (:file "dock")
                             (:file "setf-star")
                             (:file "dynamic-vars")
                             (:module "geometry"
                              :depends-on ("package")
                              :serial t
                              :components ((:file "transforms")
                                           (:file "regions")
                                           (:file "bounding-rectangles")
                                           (:file "algebra")))
                             (:module "drawing"
                              :depends-on ("package")
                              :components ((:file "medium")
                                           (:file "design")
                                           (:file "image")))
                             (:module "extended-streams"
                              :depends-on ("package")
                              :components ((:file "stream-input")
                                           (:file "gestures")
                                           (:file "recording")))
                             (:module "presentations"
                              :depends-on ("package")
                              :components ((:file "presentation-types")
                                           (:file "presentation-functions")
                                           (:file "presentation-inheritance")
                                           (:file "translators")
                                           (:file "standard-presentations")))
                             (:module "frames"
                              :depends-on ("package")
                              :components ((:file "define-application-frame"))))))
  :perform (test-op (operation component)
             (uiop:symbol-call '#:clim-tests '#:run-tests)))

(defsystem "eikonal.clim/test.util"
  :depends-on ("eikonal.clim"
               "fiveam")
  :components ((:module "tests/util"
                :serial t
                :components ((:file "package")
                             (:file "test-page")))))

;;; The fact that our CLIM implementation is CLIM is already true now.
;;; This feature is notably used by ESA and DREI, in cases where they need to
;;; know whether they are compiled with CLIM or another CLIM implementation.
(pushnew :eikonal.clim *features*)
