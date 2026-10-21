(in-package #:asdf-user)

(defsystem "eikonal.clim.fonts"
  :depends-on ("eikonal.clim.core")
  :components ((:file "common")))

(defsystem "eikonal.clim.fonts/truetype"
  :depends-on ("eikonal.clim.core" "cl-dejavu" "zpb-ttf" "cl-vectors" "cl-paths-ttf" "cl-aa" "alexandria" "flexi-streams" "cffi")
  :components ((:static-file "README.md")
               (:file "truetype-package")
               (:file "fontconfig" :depends-on ("truetype-package"))
               (:file "clim-native-ttf" :depends-on ("truetype-package"))
               (:file "freetype-font" :depends-on ("truetype-package" "clim-native-ttf"))))
