;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2008 Troels Henriksen <athas@sigkill.dk>
;;;  (c) Copyright 2009 Samium Gromoff <_deepfire@feelingofgreen.ru>
;;;  (c) Copyright 2009 Cyrus Harmon <ch-lisp@bobobeach.com>
;;;  (c) Copyright 2016 Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;

(in-package #:asdf-user)

(defsystem "eikonal.clim.bitmaps"
  :description "Support for various image formats in CLIM."
  :long-description "Support for various image formats in CLIM
bitmap reading functions.

Currently supported formats are the formats covered by opticl
library and XPM format."
  :depends-on ("eikonal.clim.core" "opticl")
  :components ((:file "xpm")
               (:file "bitmaps" :depends-on ("xpm"))))
