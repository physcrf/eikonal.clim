;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2008 by Andy Hefner <ahefner@gmail.com>
;;;  (c) Copyright 2016-2021 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; This file configures TTF paths and maps them to the standard text styles.
;;;

(in-package #:eikonal.clim.truetype)

;;; This path may be used by clime:port-all-font-familes by the
;;; port-specific implementation to list "system" fonts.
(defparameter *truetype-font-path*
  (or (find-if #'uiop:directory-exists-p
               '(#p"/usr/share/fonts/truetype/ttf-dejavu/"
                 #p"/usr/share/fonts/truetype/dejavu/"
                 #p"/usr/share/fonts/dejavu/"
                 #p"/usr/share/fonts/truetype/"
                 #p"/usr/share/fonts/TTF/"
                 #p"/usr/share/fonts/"
                 #p"/usr/local/share/fonts/dejavu/"
                 #p"/usr/X11R6/lib/X11/fonts/TTF/"
                 #p"/usr/X11R7/lib/X11/fonts/TTF/"
                 #p"/opt/X11/share/fonts/TTF/"
                 #p"/opt/X11/share/fonts/"
                 #p"~/.guix-profile/share/fonts/truetype/"
                 #p"/Library/Fonts/"
                 #p"/System/Library/Fonts/"
                 #p"~/Library/Fonts/"
                 #p"C:/Windows/Fonts/"))
      ""))

(defvar *families/faces* nil)

(defvar *fontconfig-freetype-faces* nil
  "Fontconfig faces with CFF/PostScript outlines, in the shape of
*FREETYPE-FAMILIES/FACES*; CLIM-NATIVE-TTF merges this after it loads.")

(defun postscript-outline-font-p (path)
  "True when PATH's sfnt header is OTTO (OpenType/CFF, not TrueType glyf).
ZPB-TTF cannot open those; they must go through FreeType."
  (handler-case
      (with-open-file (stream path :direction :input
                                   :element-type '(unsigned-byte 8))
        (let ((header (make-array 4 :element-type '(unsigned-byte 8))))
          (and (= (read-sequence header stream) 4)
               (string= "OTTO"
                        (map 'string #'code-char header)))))
    (error () nil)))

(defun invoke-with-truetype-path-restart (continuation)
  (restart-case (funcall continuation)
    (change-font-path (new-path)
      :report (lambda (stream)
                (format stream "Retry with alternate truetype font path"))
      :interactive (lambda ()
                     (format *query-io* "Enter new value: ")
                     (list (read-line)))
      (setf *truetype-font-path* new-path)
      (invoke-with-truetype-path-restart continuation))))

(defun default-font/family-map ()
  (flet ((try-ttf (name)
           (or (cl-dejavu:font-pathname name)
               (error "Can't find the pathname for the font ~s." name))))
    `(((:fix :roman)                 . ,(try-ttf "DejaVuSansMono.ttf" ))
      ((:fix :italic)                . ,(try-ttf "DejaVuSansMono-Oblique.ttf"))
      ((:fix (:bold :italic))        . ,(try-ttf "DejaVuSansMono-BoldOblique.ttf"))
      ((:fix (:italic :bold))        . ,(try-ttf "DejaVuSansMono-BoldOblique.ttf"))
      ((:fix :bold-italic)           . ,(try-ttf "DejaVuSansMono-BoldOblique.ttf"))
      ((:fix :bold)                  . ,(try-ttf "DejaVuSansMono-Bold.ttf"))
      ((:serif :roman)               . ,(try-ttf "DejaVuSerif.ttf"))
      ((:serif :italic)              . ,(try-ttf "DejaVuSerif-Italic.ttf"))
      ((:serif (:bold :italic))      . ,(try-ttf "DejaVuSerif-BoldItalic.ttf"))
      ((:serif (:italic :bold))      . ,(try-ttf "DejaVuSerif-BoldItalic.ttf"))
      ((:serif :bold-italic)         . ,(try-ttf "DejaVuSerif-BoldItalic.ttf"))
      ((:serif :bold)                . ,(try-ttf "DejaVuSerif-Bold.ttf"))
      ((:sans-serif :roman)          . ,(try-ttf "DejaVuSans.ttf"))
      ((:sans-serif :italic)         . ,(try-ttf "DejaVuSans-Oblique.ttf"))
      ((:sans-serif (:bold :italic)) . ,(try-ttf "DejaVuSans-BoldOblique.ttf"))
      ((:sans-serif (:italic :bold)) . ,(try-ttf "DejaVuSans-BoldOblique.ttf"))
      ((:sans-serif :bold-italic)    . ,(try-ttf "DejaVuSans-BoldOblique.ttf"))
      ((:sans-serif :bold)           . ,(try-ttf "DejaVuSans-Bold.ttf"))
      ;; One optional family for what DejaVu does not have: the Mathematical
      ;; Alphanumeric block (Fraktur, script, bold math letters) and most of the
      ;; AMS symbols, which FreeSerif carries.  A machine without it simply has
      ;; no :FREE-SERIF family -- ask for it and you get the usual "can't map the
      ;; text style" error, so a caller that needs one should check first.
      ;; FreeSerif is an OpenType/CFF file on this system, not a TrueType
      ;; `glyf' face.  Register it for FreeType; handing it to ZPB-TTF raises
      ;; "OpenType font with PostScript outlines not supported" and every retry
      ;; reopens the file.
      ,@(let ((free (ignore-errors (find-fontconfig-font "FreeSerif"))))
          (when free
            (if (postscript-outline-font-p free)
                (progn
                  (pushnew (cons '(:free-serif :roman)
                                 (list :path free :index 0))
                           *fontconfig-freetype-faces*
                           :test #'equal :key #'car)
                  nil)
                `(((:free-serif :roman) . ,free))))))))

(defun register-math-faces ()
  "Register the Latin Modern text faces used by formula glyphs.

Formula boxes carry Computer Modern metrics, but the glyphs used to be drawn
with the default :SERIF/:ITALIC text families -- DejaVu Serif -- so a formula
looked unlike the same formula in LaTeX.  LM Roman is CM's own successor (same
metrics, same shapes), and these entries let FORMULA-DRAW ask for :MATH-SERIF /
:MATH-ITALIC without changing the application's normal text fonts."
  (let ((directory #p"/usr/share/texmf/fonts/opentype/public/lm/"))
    (dolist (entry '(((:math-serif :roman) . "lmroman10-regular.otf")
                     ((:math-serif :italic) . "lmroman10-italic.otf")
                     ((:math-italic :roman) . "lmroman10-italic.otf")
                     ((:math-italic :italic) . "lmroman10-italic.otf")))
      (let ((path (probe-file (merge-pathnames (cdr entry) directory))))
        (when (and path (postscript-outline-font-p path))
          (pushnew (cons (car entry) (list :path path :index 0))
                   *fontconfig-freetype-faces*
                   :test #'equal :key #'car)))))
  ;; Greek has to come from a math font: LM Roman's Greek looks like the Latin
  ;; letter (alpha was literally drawn as "a").  LM Math's Mathematical Italic
  ;; block (U+1D6E2..) has the shapes TeX uses; DRAW-CHAR maps the codepoint.
  (let ((path (probe-file #p"/usr/share/texmf/fonts/opentype/public/lm-math/latinmodern-math.otf")))
    (when (and path (postscript-outline-font-p path))
      (dolist (style '((:math-greek :roman) (:math-greek :italic)))
        (pushnew (cons style (list :path path :index 0))
                 *fontconfig-freetype-faces*
                 :test #'equal :key #'car)))))

(defun autoconfigure-fonts ()
  (setf *families/faces* (default-font/family-map))
  (register-math-faces)
  ;; FONTCONFIG is loaded before CLIM-NATIVE-TTF, so the initial CFF entry is
  ;; merged by that file.  On a later reconfiguration, update the live map too.
  (when (boundp '*freetype-families/faces*)
    (dolist (entry *fontconfig-freetype-faces*)
      (pushnew entry *freetype-families/faces*
               :test #'equal :key #'car))))


;;; `fc-match' implementation

(defun parse-fontconfig-output (s)
  (let* ((match-string (concatenate 'string (string #\Tab) "file:"))
         (matching-line
          (loop for l = (read-line s nil nil)
                while l
                if (= (mismatch l match-string) (length match-string))
                   do (return l)))
         (filename (when matching-line
                     (probe-file
                      (subseq matching-line
                              (1+ (position #\" matching-line :from-end nil :test #'char=))
                              (position #\" matching-line :from-end t   :test #'char=))))))
    (when filename
      (parse-namestring filename))))

(defun find-fontconfig-font (font-fc-name)
  (multiple-value-bind (output errors code)
      (uiop:run-program (list "fc-match" "-v" font-fc-name)
                        :output :string :input nil :error-output nil
                        :force-shell t :ignore-error-status t)
    (declare (ignore errors))
    (if (not (zerop code))
        (warn "~&fc-match failed with code ~D.~%" code)
        (with-input-from-string (stream output)
          (parse-fontconfig-output stream)))))

;;; 家族表里有一个可选项（FreeSerif），要等 FIND-FONTCONFIG-FONT 定义完才能建。
(eval-when (:load-toplevel :execute)
  (autoconfigure-fonts))
