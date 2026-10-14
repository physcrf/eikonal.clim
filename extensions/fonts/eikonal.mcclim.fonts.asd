(in-package #:asdf-user)

#| dummy system to make Quicklisp happy |#
(defsystem "eikonal.mcclim.fonts"
  :depends-on ("eikonal.clim.core")
  :components ((:file "common")))

(defsystem "eikonal.mcclim.fonts/truetype"
  :depends-on ("eikonal.clim.core" "cl-dejavu" "zpb-ttf" "cl-vectors" "cl-paths-ttf" "cl-aa" "alexandria" "flexi-streams" "cffi")
  :components ((:static-file "README.md")
               (:file "truetype-package")
               (:file "fontconfig" :depends-on ("truetype-package"))
               (:file "mcclim-native-ttf" :depends-on ("truetype-package"))
               (:file "freetype-font" :depends-on ("truetype-package" "mcclim-native-ttf"))))
