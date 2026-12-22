;;; ---------------------------------------------------------------------------
;;;   License: LGPL-2.1+ (See file 'Copyright' for details).
;;; ---------------------------------------------------------------------------
;;;
;;;  (c) Copyright 2008 by Andy Hefner <ahefner@gmail.com>
;;;  (c) Copyright 2016 by Daniel Kochmański <daniel@turtleware.eu>
;;;
;;; ---------------------------------------------------------------------------
;;;
;;; Glyph rendering via zpb-ttf and cl-vectors.
;;;

(in-package #:eikonal.clim.truetype)

;;; TODO:
;;;  * Implement fixed-font-width-p for zpb-ttf.
;;;  * Implement text direction for font-text-extents

;;; Wish-list:
;;;  * Subpixel antialiasing. It would be straightforward to generate the
;;;    glyphs by tripling the width as passed to cl-vectors and compressing
;;;    triplets of pixels together ourselves. I'm not certain how to draw
;;;    the result through xrender. I've seen hints on Google that there is
;;;    subpixel AA support in xrender, which isn't obvious from CLX or the
;;;    spec. Failing that, we could use a 24bpp mask with component-alpha.
;;;    That might even be how you're supposed to do it. I'm skeptical as to
;;;    whether this would be accelerated for most people.

;;;  * Subpixel positioning. Not hard in principle - render multiple versions
;;;    of each glyph, offset by fractions of a pixel. Horizontal positioning
;;;    is more important than vertical, so 1/4 pixel horizontal resolution
;;;    and 1 pixel vertical resolution should suffice. Given how ugly most
;;;    CLIM apps are, and the lack of WYSIWYG document editors crying out
;;;    for perfect text spacing in small fonts, we don't really need this.


(defvar *zpb-font-lock* (eikonal.clim.sys:make-lock "zpb-font"))

;;; Fonts loaded through FreeType instead of zpb-ttf (see freetype-font.lisp).
;;; zpb-ttf only understands TrueType `glyf' outlines; a modern desktop's CJK
;;; faces (Noto Sans CJK and friends) are OpenType/PostScript (CFF) collections
;;; it refuses to open.  This map has the same shape as *FAMILIES/FACES* except
;;; that the value is a plist (:PATH PATH :INDEX N), so a collection face can be
;;; selected.  The functions are defined in freetype-font.lisp, loaded after
;;; this file.
(defvar *freetype-families/faces* nil
  "Text styles mapped to FreeType faces.  See FREETYPE-FONT.LISP.")
(defvar *fontconfig-freetype-faces* nil
  "Fontconfig faces with CFF/PostScript outlines, registered by FONTCONFIG
before this file loads.  Merged into *FREETYPE-FAMILIES/FACES* below.")

(setf *freetype-families/faces* (append *fontconfig-freetype-faces*
                                       *freetype-families/faces*))
(declaim (ftype (function (t t t &key (:index t) (:family t) (:fallback t)) t)
                ensure-freetype-font))
(declaim (ftype (function (t) t) freetype-font-close))

(defclass truetype-font-family (font-family)
  ((all-faces :initform nil
              :accessor all-faces
              :reader font-family-all-faces)))

(defclass truetype-face (font-face)
  ((all-fonts :initform nil :accessor all-fonts)
   (preloaded :initarg :preloaded :reader preloadedp)
   (font-loader :initarg :loader :reader zpb-ttf-font-loader)))

(defmethod initialize-instance :after ((face truetype-face) &key &allow-other-keys)
  (let ((family (font-face-family face)))
    (pushnew face (all-faces family))))

(defmethod print-object ((object truetype-face) stream)
  (print-unreadable-object (object stream :type t :identity nil)
    (format stream "~A, ~A, preloaded: ~a"
            (font-family-name (font-face-family object))
            (font-face-name object)
            (if (preloadedp object) "yes" "no"))))

(defclass truetype-font ()
  ((face          :initarg :face     :reader font-face)
   (size          :initarg :size     :reader font-size)
   ;; Kerning is a customized advance-dx between different pairs of letters
   ;; specified in a separate kerning-table.
   (kerning-p     :initarg :kerning  :reader font-kerning-p)
   ;; Generalized boolean. If the font character width is fixed it is returned,
   ;; otherwise returns NIL.
   (fixed-width   :initarg :fixed    :reader font-fixed-width :type (or fixnum null))
   ;; Horizontal line metrics
   (ascent                           :reader font-ascent)
   (descent                          :reader font-descent)
   ;; Vertical line metrics
   (vascent                          :reader font-vascent)
   (vdescent                         :reader font-vdescent)
   ;;
   (units->pixels                    :reader zpb-ttf-font-units->pixels)
   ;; R-font-scopes P4: this font's own per-character fallback chain.  NIL means
   ;; "use the port/global chain" (old behaviour).
   (fallback-sources :initarg :fallback-sources :initform nil
                     :reader font-fallback-sources))
  (:default-initargs :fixed nil :dpi 72 :kerning t))

(defgeneric font-port (font)
  (:method ((font truetype-font))
    (font-family-port (font-face-family (font-face font)))))

(defmethod initialize-instance :after
    ((font truetype-font) &key dpi &allow-other-keys)
  (with-slots (face size ascent descent vascent vdescent font-loader) font
    (let* ((loader (zpb-ttf-font-loader face))
           (em->units (zpb-ttf:units/em loader))
           (dpi-factor (/ dpi 72))
           (units->pixels (/ (* size dpi-factor) em->units)))
      (setf ascent       (+ (* units->pixels (zpb-ttf:ascender loader)))
            descent      (- (* units->pixels (zpb-ttf:descender loader)))
            vascent      (+ (* units->pixels (slot-value loader 'zpb-ttf:vascender)))
            vdescent     (- (* units->pixels (slot-value loader 'zpb-ttf:vdescender)))
            (slot-value font 'units->pixels) units->pixels))
    (pushnew font (all-fonts face))))

(defmethod zpb-ttf:kerning-offset ((left character) (right character) (font truetype-font))
  (if (null (font-kerning-p font))
      0
      (zpb-ttf:kerning-offset left right (zpb-ttf-font-loader (font-face font)))))

(defmethod font-face-all-sizes ((face truetype-face))
  (sort (mapcar #'font-size (all-fonts face)) #'<))

(defmethod font-face-text-style ((face truetype-face) &optional size)
  (make-text-style (font-family-name (font-face-family face))
                   (font-face-name face)
                   size))

(defmethod print-object ((object truetype-font) stream)
  (print-unreadable-object (object stream :type t :identity nil)
    (with-slots (size ascent descent units->pixels) object
      (format stream ":size ~a :ascent ~,2f :descent ~,2f :units->pixels ~,2f"
              size ascent descent units->pixels))))

;;; Derived from CL-VECTORS library function PATHS-TTF:PATHS-FROM-GLYPH.
(defun paths-from-glyph* (glyph tr)
  "Extract paths from a glyph."
  (flet ((point (p) (multiple-value-call #'net.tuxee.paths:make-point
                      (transform-position tr (zpb-ttf:x p) (zpb-ttf:y p)))))
    (let (result)
      (zpb-ttf:do-contours (contour glyph)
        (let ((path (net.tuxee.paths:create-path :polygon))
              (last-point nil))
          (zpb-ttf:do-contour-segments (a b c) contour
            (let ((pa (point a))
                  (pb (when b (point b)))
                  (pc (point c)))
              (unless last-point
                (net.tuxee.paths:path-reset path pa))
              (net.tuxee.paths:path-extend path
                                           (if b
                                               (net.tuxee.paths:make-bezier-curve (list pb))
                                               (net.tuxee.paths:make-straight-line))
                                           pc)
              (setq last-point pc)))
          (push path result)))
      (setq result (nreverse result))
      result)))

;;; This long explanation is because I've confused myself with font coordinates
;;; and origins too many times and decided to go step by step with explanations.
;;; -- jd 2024-06-19
;;; 
;;;
;;; The glyph bounding rectangle MN is specified in graphics coordinates
;;; (y grows upwards) relative to [0 0].
;;; M=[x1 y1], N=[x2 y2], O=[x1 y2], P=[x2 y1].
;;;
;;;    ^     
;;;  y2|     O...........N
;;;    |     :           :
;;;    |     :           :
;;;    |     :           :
;;;    |     :           : 
;;;  --L-----:-----------:-----R--
;;;    |     :           :
;;;  y1|     M...........P     dx
;;;    |      
;;; 
;;; 
;;; Depending on the text direction the glyph origin (the cursor position when
;;; drawing a glyph) differs. We need to compute the origin now and transform it
;;; along with the glyph. L=[0 0], R=[dx 0], T=[cx, ascent], B=[cx, -descent].
;;;
;;;
;;;    ^           T
;;;    |
;;;    |
;;;  y2|     O...........N
;;;    |     :           :
;;;    |     :           :
;;;    |     :           :
;;;    |     :           : 
;;;  --L-----:-----------:-----R--
;;;    |     :           :
;;;  y1|     M...........P     dx
;;;    |      
;;;    |           B
;;;
;;; Internally glyphs are represented as bitmaps in screen coordinates in [em]
;;; units, so we need to flip the coordinate system, scale it and then align the
;;; bounding box with axes so X and Y are positive.
;;;
;;; This step may seem not intuitive. For me it is easier to imagine that
;;; the glyph stays at place, and that we rotate y-axis. For clarity I'm
;;; leaving the same labels, but all points are transformed.
;;; 
;;;    |           T                ;;          |     T              
;;;    |                            ;;          |                    
;;;    |                            ;;          |                    
;;; -y2|     O...........N          ;;  --------O-----------N--------
;;;    |     :           :          ;;          |           :        
;;;    |     :           :          ;;          |           :        
;;;    |     :           :          ;;          |           :        
;;;    |     :           :          ;;          |           :        
;;;  --L-----:-----------:-----R--  ;;    L     |           :     R  
;;;    |     :           :          ;;          |           :        
;;; -y1|     M...........P     dx   ;;          M...........P     dx
;;;    |                            ;;          |                    
;;;    v           B                ;;          v     B              
;;;
;;; In other words the transformation is scaling by [dpi, -dpi] and
;;; transformation by [-x1 +y2].
;;;
;;; Characters the primary font does not have.
;;;
;;; DejaVu carries no ideographs, and ZPB-TTF:FIND-GLYPH answers with glyph 0
;;; for a code the font has no glyph for -- glyph 0 being the .notdef box.  So
;;; every Chinese character in the interface came out as an empty box.  Asking a
;;; second font for that character is a matter of choosing the glyph here: the
;;; software renderer takes the pixarray, the origin and the advance out of
;;; GLYPH-INFO, so nothing downstream needs to know which font a glyph came
;;; from.
;;;
;;; The file below is only a default.  It is picked because it carries Latin
;;; beside the ideographs (a fallback glyph then sits on the same baseline as
;;; the text around it) and because it is a plain TrueType `glyf' .ttf.  The
;;; Noto CJK families are OpenType/PostScript (CFF) outlines -- often inside a
;;; collection -- and ZPB-TTF parses only `glyf'; those faces go through
;;; FreeType instead (see freetype-font.lisp and *FREETYPE-FAMILIES/FACES*).
(defvar *fallback-font-pathname*
  #p"/usr/share/fonts/truetype/arphic-gbsn00lp/gbsn00lp.ttf"
  "Second font, for the characters the primary one does not have.  NIL, or a
file that is not there, means no fallback.")

;;; The same idea one step earlier, for the faces ZPB-TTF cannot open at all.
;;; The system's Chinese sans (Noto Sans CJK, a.k.a. Source Han Sans) is
;;; OpenType/PostScript (CFF) outlines, usually inside a collection, so it never
;;; reaches the zpb-ttf fallback above.  When the primary font has no glyph for
;;; a character and this is set, the character is drawn by that FreeType face
;;; instead -- see FREETYPE-FONT.LISP, which implements the glyph and should be
;;; the only place that reads this.  A cons (PATH . INDEX) names PATH's face
;;; INDEX inside an OpenType collection; NIL, or a file that is not there,
;;; keeps the old behaviour.
(defvar *freetype-fallback-font-source* nil)

(defvar *fallback-font-pathnames* nil
  "Further zpb-ttf fallback files, tried in order after *FALLBACK-FONT-PATHNAME*.

CD1 WP5: a script chain instead of a single fallback.  The first font that has
the character wins; metrics still come from the primary font, and the fallback
glyph is scaled by the units/em ratio so it sits on the same baseline.")

(defvar *family-fallbacks* (make-hash-table :test #'eq)
  "CLIM family keyword -> ordered per-character fallback sources.

Sources are (PATH . INDEX) or PATH; eikonal's font profiles register their chain
here (R-font-scopes P4).  Families without an entry keep the global lists.")

(defun register-font-fallback (family sources)
  "Set FAMILY's fallback SOURCES (list of PATH or (PATH . INDEX))."
  (setf (gethash family *family-fallbacks*) (copy-list sources))
  sources)

;;; ---------------------------------------------------------------------------
;;; FreeType family/face registration
;;; ---------------------------------------------------------------------------

(defun register-font-face (key path &optional (index 0))
  "Point the FreeType family/face KEY at PATH's collection face INDEX.
Existing entries are replaced in place rather than accumulating duplicates."
  (let ((entry (assoc key *freetype-families/faces* :test #'equal)))
    (if entry
        (setf (cdr entry) (list :path path :index index))
        (push (cons key (list :path path :index index))
              *freetype-families/faces*)))
  key)

(defun unregister-font-face (key)
  "Remove KEY's FreeType mapping; other faces and families are untouched."
  (setf *freetype-families/faces*
        (remove key *freetype-families/faces* :key #'car :test #'equal))
  key)

(defun uninstall-font-family (family-key)
  "Remove every face variant of FAMILY-KEY from the FreeType table."
  (dolist (face '(:roman :bold :italic :bold-italic
                  (:bold :italic) (:italic :bold)))
    (unregister-font-face (list family-key face)))
  family-key)

(defun install-font-family (family-key family)
  "Resolve FAMILY's four faces through fontconfig and register FAMILY-KEY.

FAMILY is an fc-match family/query string.  Returns the number of distinct
files registered (0 when nothing was found).  If the italic query falls back
to the regular face, bold italic uses the bold face instead.  Old mappings
for FAMILY-KEY are removed first so a partial install never mixes families."
  (let* ((bold-query (format nil "~a:weight=bold" family))
         (italic-query (format nil "~a:style=Italic" family))
         (bold-italic-query (format nil "~a:style=Bold Italic" family)))
    (uninstall-font-family family-key)
    (multiple-value-bind (roman-path roman-index)
        (find-fontconfig-face family)
      (multiple-value-bind (bold-path bold-index)
          (find-fontconfig-face bold-query)
        (multiple-value-bind (italic-path italic-index)
            (find-fontconfig-face italic-query)
          (multiple-value-bind (bold-italic-path bold-italic-index)
              (find-fontconfig-face bold-italic-query)
            (when (and bold-italic-path roman-path bold-path
                       (equal (cons bold-italic-path bold-italic-index)
                              (cons roman-path roman-index)))
              (setf bold-italic-path bold-path
                    bold-italic-index bold-index))
            (let ((faces (list (cons :roman (list roman-path roman-index))
                               (cons :bold (list bold-path bold-index))
                               (cons :italic (list italic-path italic-index))
                               (cons :bold-italic
                                     (list bold-italic-path bold-italic-index))))
                  (count 0)
                  (seen '()))
              (dolist (entry faces)
                (destructuring-bind (path index) (cdr entry)
                  (when (and path (probe-file path))
                    (register-font-face (list family-key (car entry))
                                        path index)
                    (unless (member path seen :test #'equal)
                      (push path seen)
                      (incf count)))))
              (let ((bold-italic (assoc :bold-italic faces)))
                (when (and bold-italic
                           (first (cdr bold-italic))
                           (probe-file (first (cdr bold-italic))))
                  (register-font-face (list family-key '(:bold :italic))
                                      (first (cdr bold-italic))
                                      (second (cdr bold-italic)))
                  (register-font-face (list family-key '(:italic :bold))
                                      (first (cdr bold-italic))
                                      (second (cdr bold-italic)))))
              count)))))))

(defun font-family-fallback-sources (family)
  (gethash family *family-fallbacks*))

(defvar *fallback-font-loaders* nil)
(defvar *fallback-font-loaders-key* nil)

(defun %fallback-source-path (source)
  (if (consp source) (car source) source))

(defun fallback-font-loaders (&optional sources)
  "ZPB-TTF loaders for SOURCES (or the global chain), in order.

The list is cached; changing the source list (or the files' existence) rebuilds
it on the next call.  Non-zpb files (CFF/collections) simply fail to open and
are skipped; the FreeType half handles them."
  (let ((paths (remove-duplicates
                (remove nil
                        (mapcar #'%fallback-source-path
                                (or sources
                                    (cons *fallback-font-pathname*
                                          *fallback-font-pathnames*))))
                :test #'equal)))
    (unless (equal paths *fallback-font-loaders-key*)
      (setf *fallback-font-loaders-key* paths
            *fallback-font-loaders*
            (loop for path in paths
                  when (probe-file path)
                    collect (handler-case (zpb-ttf:open-font-loader path)
                              (error () nil)))))
    (remove nil *fallback-font-loaders*)))

(defun glyph-source (font char units->pixels)
  "Which glyph, at which scale, draws CHAR for FONT: FONT's own font when it has
the character, otherwise the first font in the fallback chain that has it.
Returns (GLYPH . SCALE).  Each side is scaled by its own units/em, so an
ideograph comes out as tall as the Latin text beside it, in the full width its
design asks for."
  (let* ((loader (zpb-ttf-font-loader (font-face font)))
         (sources (font-fallback-sources font))
         (fallback (and (not (zpb-ttf:glyph-exists-p char loader))
                        (find-if (lambda (candidate)
                                   (zpb-ttf:glyph-exists-p char candidate))
                                 (fallback-font-loaders sources)))))
    (if fallback
        (cons (zpb-ttf:find-glyph char fallback)
              (* units->pixels (/ (zpb-ttf:units/em loader)
                                  (zpb-ttf:units/em fallback))))
        (cons (zpb-ttf:find-glyph char loader) units->pixels))))

;;; To avoid rounding errors we compute and round coordiantes by hand and use
;;; the transformation to draw this array.
;;; 
(defun make-glyph-pixarray (font char next direction)
  "Render a character of 'face', returning a 2D (unsigned-byte 8) array suitable
   as an alpha mask, and dimensions. This function returns seven values: alpha
   mask byte array, x-origin, y-origin (subtracted from position before
   rendering), glyph width and height, horizontal and vertical advances."
  (eikonal.clim.sys:with-lock-held (*zpb-font-lock*)
    (with-slots (units->pixels ascent descent vascent vdescent) font
      (let* ((source (glyph-source font char units->pixels))
             ;; The character may have come from the fallback font, and then the
             ;; scale is that font's (see GLYPH-SOURCE).
             (glyph (car source))
             (scale (cdr source))
             (glyf-bbox (zpb-ttf:bounding-box glyph))
             (x1 (* scale (elt glyf-bbox 0)))
             (y1 (* scale (elt glyf-bbox 1)))
             (x2 (* scale (elt glyf-bbox 2)))
             (y2 (* scale (elt glyf-bbox 3)))
             ;;
             (dx (- (floor x1)))
             (dy (ceiling y2))
             (ws (- (ceiling x2) (floor x1)))
             (hs (- (ceiling y2) (floor y1)))
             (array (make-array (list hs ws) :initial-element 0
                                             :element-type '(unsigned-byte 8)))
             (transf (compose-transformations
                      (make-translation-transformation dx dy)
                      (make-scaling-transformation scale (- scale)))))
        (flet ((set-pixel (x y alpha)
                 (when (array-in-bounds-p array y x) ;unnecessary test?
                   (setf alpha (min 255 (abs alpha))
                         (aref array y x) (climi::clamp
                                           (floor (+ (* (- 256 alpha) (aref array y x))
                                                     (* alpha 255))
                                                  256)
                                           0 255)))))
          (declare (dynamic-extent #'set-pixel))
          (let ((paths (paths-from-glyph* glyph transf))
                (state (aa:make-state)))
            (dolist (path paths)
              (vectors:update-state state path))
            (aa:cells-sweep state #'set-pixel)))
        #+ (or) ;; draw delicate border around each glyph (for testing)
        (let ((height (array-dimension array 0))
              (width (array-dimension array 1)))
          (loop for j from 0 below height do (setf (aref array j 0)
                                                   (logior #x40 (aref array j 0))
                                                   (aref array j (1- width))
                                                   (logior #x40 (aref array j (1- width)))))
          (loop for i from 0 below width do (setf (aref array 0 i)
                                                  (logior #x40 (aref array 0 i))
                                                  (aref array (1- height) i)
                                                  (logior #x40 (aref array (1- height) i)))))
        (let* ((hx (climi::round-coordinate (* scale (zpb-ttf:advance-width glyph))))
               (vy (climi::round-coordinate (* scale (zpb-ttf:advance-height glyph))))
               (cx (climi::round-coordinate (/ hx 2.0)))
               (kr (climi::round-coordinate
                    (ecase direction
                      (:left-to-right (* scale (zpb-ttf:kerning-offset char next font)))
                      (:right-to-left (* scale (zpb-ttf:kerning-offset next char font)))
                      ((:top-to-bottom :bottom-to-top) 0))))
               ;; Mind the flip please.
               (ymin (- ascent))
               (ymax (+ descent))
               (xmin (- cx vascent))
               (xmax (+ cx vdescent))
               origin-x origin-y advance-x advance-y)
          (case direction
            ;; 1) vascent and vdescent fallback values are too big (full-width/2)
            ;; 2) usually when we align to :left and :right we expect baseline
            ((:left-to-right :right-to-left)
             (setf xmin (- x1) xmax (- hx xmin))))
          (ecase direction
            (:left-to-right
             (setf origin-x 0
                   origin-y 0
                   advance-x (+ hx kr)
                   advance-y 0))
            (:right-to-left
             (setf origin-x (ceiling x2)
                   origin-y 0
                   advance-x (- (+ hx kr))
                   advance-y 0))
            (:top-to-bottom
             (setf origin-x cx
                   origin-y (- (ceiling ascent))
                   advance-x 0
                   advance-y vy))
            (:bottom-to-top
             (setf origin-x cx
                   origin-y (ceiling descent)
                   advance-x 0
                   advance-y (- vy))))
          (setf x1 (floor (- x1 origin-x))
                y1 (floor (- (- y2) origin-y))
                x2 (+ x1 ws)
                y2 (+ y1 hs))
          ;; Make the bounding box relative to the new origin.
          (setf xmin (floor (- xmin origin-x))
                ymin (floor (- ymin origin-y))
                xmax (ceiling (- xmax origin-x))
                ymax (ceiling (- ymax origin-y)))
          ;; Finaly, _after_ adjusting the bounding rectangle, move origin to
          ;; conform to the bitmap coordinates.
          (incf origin-x dx)
          (incf origin-y dy)
          ;; Let there be light.
          (values array origin-x origin-y advance-x advance-y
                  xmin ymin xmax ymax x1 y1 x2 y2))))))

(declaim (inline char-glyph-code))
(defun char-glyph-code (char next)
  (declare (optimize (speed 3) (safety 0)))
  ;; Instead of an error we present [] character.
  #+ (or)
  (assert (and (char/= char #\newline)
               (not (eql next #\newline))))
  (if next
      (dpb (char-code next)
           (byte #.(ceiling (log char-code-limit 2))
                 #.(ceiling (log char-code-limit 2)))
           (char-code char))
      (char-code char)))

(declaim (inline glyph-code-char))
(defun glyph-code-char (code)
  (values (code-char (ldb (byte #.(ceiling (log char-code-limit 2)) 0) code))
          (code-char (ldb (byte #.(ceiling (log char-code-limit 2))
                                #.(ceiling (log char-code-limit 2)))
                          code))))

(defun map-over-string-glyph-codes (fun string start end)
  (loop with len = (length string)
        for i from start below end
        for j from (1+ start)
        for char = (char string i)
        for next = (and (< j len) (char string j))
        for code = (if (eql next #\newline)
                       (char-glyph-code char nil)
                       (char-glyph-code char next))
        do (funcall fun code)))

(deftype glyph-code ()
  `(unsigned-byte ,(* 2 (ceiling (log char-code-limit 2)))))

(defun string-glyph-codes (string &key (start 0) (end (length string)))
  "Converts string to a sequence of glyph codes. Some characters are composed of
many codepoints – it is not guaranteed that length of the string and the length
of resulting sequence are equal."
  (alexandria:minf end (length string))
  (when (>= start end)
    (return-from string-glyph-codes #()))
  (let ((index 0)
        (array (make-array (- end start) :fill-pointer nil
                                         :adjustable nil
                                         :element-type 'glyph-code)))
    (flet ((doit (code)
             (setf (aref array index) code)
             (incf index)))
      (declare (dynamic-extent #'doit))
      (map-over-string-glyph-codes #'doit string start end))
    array))


(deftype glyph-pixarray () '(simple-array (unsigned-byte 8) (* *)))

(defstruct (glyph-info (:constructor make-glyph-info
                           (id pixarray
                            origin-x origin-y advance-dx advance-dy
                            xmin ymin xmax ymax x1 y1 x2 y2)))
  (id 0                      :type fixnum)
  (pixarray nil :read-only t :type (or null glyph-pixarray))
  ;; Metrics configured for the particular direction.
  (origin-x 0 :type fixnum)
  (origin-y 0 :type fixnum)
  (advance-dx 0 :type fixnum)
  (advance-dy 0 :type fixnum)
  ;; Maximal bounding rectangle of the glyph.
  (xmin 0 :type fixnum)
  (ymin 0 :type fixnum)
  (xmax 0 :type fixnum)
  (ymax 0 :type fixnum)
  ;; Cached stencil object for the software renderer, see
  ;; SOFT-RENDER-COMPOSITE-GLYPHS.
  (stencil nil)
  ;; Minimal bounding rectangle of the glyph (for stencil ops).
  (x1 0 :type fixnum)
  (y1 0 :type fixnum)
  (x2 0 :type fixnum)
  (y2 0 :type fixnum))

(defclass cached-truetype-font (truetype-font)
  ;; FIXME cache pixarrays.
  (;(all-glyph-data :initform (make-hash-table :size ))
   ;; Glyph facts are filled lazily during drawing.  A font object is shared by
   ;; every medium that maps to it, and 2026-12-11 a live probe drawing from a
   ;; worker thread corrupted the LINE-METRICS memo; the same class of thread
   ;; would corrupt these tables.  Synchronize them: drawing still belongs on the
   ;; frame thread, but a concurrent reader/writer must not take the process down.
   (ltr-glyph-info :initform (make-hash-table :size 512 :synchronized t))
   (rtl-glyph-info :initform (make-hash-table :size 512 :synchronized t))
   (ttb-glyph-info :initform (make-hash-table :size 512 :synchronized t))
   (btt-glyph-info :initform (make-hash-table :size 512 :synchronized t))))

(defun font-glyph-info (font code direction)
  (ensure-gethash code (ecase direction
                         (:left-to-right (slot-value font 'ltr-glyph-info))
                         (:right-to-left (slot-value font 'rtl-glyph-info))
                         (:top-to-bottom (slot-value font 'ttb-glyph-info))
                         (:bottom-to-top (slot-value font 'btt-glyph-info)))
    (font-generate-glyph (font-port font) font code direction)))

(defgeneric font-at-scale (font scale)
  (:documentation
   "Return FONT rasterized at SCALE times its normal pixel size.

The result is used for drawing at a scaled device resolution and therefore
reports metrics in device pixels; the unscaled FONT must still be used for
layout.  Backends that can rasterize at high resolution implement this.")
  (:method (font scale)
    (declare (ignore scale))
    font))

(defgeneric font-glyph-outline (font character)
  (:documentation
   "CHARACTER's vector outline from FONT, or NIL.

Returns (values segments advance): SEGMENTS is a list of
(:move x y) / (:line x y) / (:quad cx cy x y) /
(:cubic c1x c1y c2x c2y x y) / (:close) in page pixels with y up; ADVANCE is
the glyph advance in the same units.  EX3.1: the zpb-ttf path reads `glyf'
outlines, the FreeType path (freetype-font.lisp) reads CFF/TrueType through
FT-Outline-Decompose, so SVG can emit <path> for both."))

(defmethod font-glyph-outline ((font truetype-font) character)
  (let* ((loader (zpb-ttf-font-loader (font-face font)))
         (units (zpb-ttf-font-units->pixels font))
         (glyph (ignore-errors (zpb-ttf:find-glyph character loader))))
    (when glyph
      (let ((segments '()))
        (zpb-ttf:do-contours (contour glyph)
          (let ((first-p t))
            (zpb-ttf:do-contour-segments (p0 p1 p2) contour
              (when first-p
                (push (list :move
                            (* units (zpb-ttf:x p0))
                            (* units (zpb-ttf:y p0)))
                      segments)
                (setf first-p nil))
              (push (if p1
                        (list :quad
                              (* units (zpb-ttf:x p1))
                              (* units (zpb-ttf:y p1))
                              (* units (zpb-ttf:x p2))
                              (* units (zpb-ttf:y p2)))
                        (list :line
                              (* units (zpb-ttf:x p2))
                              (* units (zpb-ttf:y p2))))
                    segments)))
          (push '(:close) segments))
        (values (nreverse segments)
                (* units (zpb-ttf:advance-width glyph)))))))

(defgeneric font-generate-glyph (port font code direction)
  (:documentation "Truetype TTF renderer internal interface.")
  (:method (port (font cached-truetype-font) code direction)
    (declare (ignore port))
    (multiple-value-bind (char next) (glyph-code-char code)
      (multiple-value-bind (arr origin-x origin-y advance-x advance-y
                            xmin ymin xmax ymax x1 y1 x2 y2)
          (make-glyph-pixarray font char next direction)
        (make-glyph-info code arr
                         origin-x origin-y advance-x advance-y
                         xmin ymin xmax ymax x1 y1 x2 y2)))))


(deftype index () `(integer 0 #.array-dimension-limit))

;; A line of text is measured several times while it is recorded: for the
;; width of the string being written, for the cursor motion that decides where
;; the line has to be broken, and once per chunk when the text is displayed.
;; The measurement walks every glyph of the line, so the result is memoized on
;; the medium; one entry is enough because the measurements of a line are
;; consecutive.
(defparameter *line-metrics-cache-size* 64
  "How many measurements the per-medium memo of LINE-METRICS holds.")

(defun line-metrics (medium font string start end)
  (let* ((direction (medium-line-direction medium))
         (key (list string start end font direction))
         (cache (%line-metrics-cache medium))
         (cached (gethash key cache)))
    (if cached
        (values (svref cached 0) (svref cached 1) (svref cached 2)
                (svref cached 3) (svref cached 4) (svref cached 5)
                (svref cached 6) (svref cached 7) (svref cached 8)
                (svref cached 9))
        (multiple-value-bind (c-dx c-dy xmin ymin xmax ymax x1 y1 x2 y2)
            (%compute-line-metrics medium font string start end direction)
          (when (> (hash-table-count cache) *line-metrics-cache-size*)
            (clrhash cache))
          (setf (gethash key cache)
                (vector c-dx c-dy xmin ymin xmax ymax x1 y1 x2 y2))
          (values c-dx c-dy xmin ymin xmax ymax x1 y1 x2 y2)))))

(defun %compute-line-metrics (medium font string start end direction)
  (declare (ignore medium))
  (let ((cursor-dx 0)
        (cursor-dy 0)
        (x1 0) (y1 0) (x2 0) (y2 0)
        (xmin 0) (ymin 0) (xmax 0) (ymax 0))
    (ecase direction
      ((:left-to-right :right-to-left)
       (setf ymin (- (font-ascent font)))
       (setf ymax (+ (font-descent font))))
      ((:top-to-bottom :bottom-to-top)
       (setf xmin (- (font-vdescent font)))
       (setf xmax (+ (font-vascent font)))))
    (labels ((process-code (code)
               (let ((glyph (font-glyph-info font code direction)))
                 ;; Minimal bounding box (stencil ops)
                 (minf x1 (+ cursor-dx (glyph-info-x1 glyph)))
                 (minf y1 (+ cursor-dy (glyph-info-y1 glyph)))
                 (maxf x2 (+ cursor-dx (glyph-info-x2 glyph)))
                 (maxf y2 (+ cursor-dy (glyph-info-y2 glyph)))
                 ;; Maximal bounding box (alignment)
                 (minf xmin (+ cursor-dx (glyph-info-xmin glyph)))
                 (minf ymin (+ cursor-dy (glyph-info-ymin glyph)))
                 (maxf xmax (+ cursor-dx (glyph-info-xmax glyph)))
                 (maxf ymax (+ cursor-dy (glyph-info-ymax glyph)))
                 ;; Cursor advancement
                 (incf cursor-dx (glyph-info-advance-dx glyph))
                 (incf cursor-dy (glyph-info-advance-dy glyph)))))
      (map-over-string-glyph-codes #'process-code string start end)
      (ecase direction
        ((:left-to-right :right-to-left))
        ((:top-to-bottom :bottom-to-top)
         (rotatef xmin ymin)
         (rotatef xmax ymax)
         (rotatef cursor-dx cursor-dy)))
      (values cursor-dx cursor-dy xmin ymin xmax ymax x1 y1 x2 y2))))

(defun fill-glyph-indexes (medium font string start end glyph-ids)
  (let ((idx 0)
        (direction (medium-line-direction medium)))
    (flet ((process (code)
             (let ((info (font-glyph-info font code direction)))
               (setf (aref glyph-ids idx) (glyph-info-id info))
               (incf idx))))
      (map-over-string-glyph-codes #'process string start end))))

(defun font-prepare-glyphs (medium font string start end align-x align-y)
  (declare ;(optimize (speed 3))
           (type index start end)
           (type string string))
  (when (>= start end)
    (return-from font-prepare-glyphs (values 0 0 0 0 0 0)))
  (multiple-value-bind (cursor-dx cursor-dy xmin ymin xmax ymax x1 y1 x2 y2)
      (line-metrics medium font string start end)
    (ecase (medium-line-direction medium)
      ((:left-to-right :right-to-left))
      ((:top-to-bottom :bottom-to-top)
       ;; Vertical metric natural orientation is top-to-bottom while alignment
       ;; values are specified in terms of left-to-right. Thus:
       (rotatef cursor-dx cursor-dy)
       (rotatef xmin ymin)
       (rotatef xmax ymax)
       (psetf align-x (ecase align-y
                        ((:baseline :center) align-y)
                        (:top :right)
                        (:bottom :left))
              align-y (ecase align-x
                        ((:baseline :center) align-x)
                        (:left :top)
                        (:right :bottom)))))
    (let* ((after xmax)
           (below ymax)
           (sw (- after xmin))
           (sh (- below ymin)))
      (case align-x
        (:left   (setf after sw))
        (:right  (setf after 0))
        (:center (setf after (/ sw 2.0))))
      (case align-y
        (:top    (setf below sh))
        (:bottom (setf below 0))
        (:center (setf below (/ sh 2.0))))
      (let* ((prior (- after sw))
             (above (- below sh))
             (dx (- prior xmin))
             (dy (- above ymin)))
        #+ (or)                         ; maximal
        (values (- prior xmin)
                (- above ymin)
                prior above
                after below)
        #- (or)                         ; minimal
        (values dx dy
                (+ x1 dx) (+ y1 dy)
                (+ x2 dx) (+ y2 dy))))))


;;; ttf-port-mixin

(defparameter *dpi* nil
  "The value of DPI used to overwrite the default font scaling.")

(defclass ttf-port-mixin ()
  ;; These caches are filled lazily while mapping text styles, i.e. during
  ;; drawing.  A caller that draws off the frame thread must not corrupt them;
  ;; see the 2026-12-11 LINE-METRICS crash note in TTF-MEDIUM-MIXIN.
  ((back-memory-cache :initform (make-hash-table :test #'equal :synchronized t)
                      :allocation :class)
   ;; source -> loader (the source may be a filename or a memory block)
   (font-loader-cache :initform (make-hash-table :test #'equal :synchronized t))
   ;; Loaders closed by the previous INVALIDATE-PORT-FONT-CACHE.  They stay open
   ;; for one generation because a font resolved just before the invalidation may
   ;; still be drawing in another thread (2026-12-13: chat time label read a
   ;; closed DejaVuSans stream).  DESTROY-PORT closes them immediately.
   (retired-font-loaders :initform '())
   (font-family-cache :initform (make-hash-table :test #'equal :synchronized t))
   ;; Cache loader -> (face fonts) - fonts is a ht keyed wit hthe size.
   (font-direct-cache :initform (make-hash-table :synchronized t))
   ;; Cache for the extended standard text styles (see the manual).
   (text-style-cache  :initform (make-hash-table :synchronized t))
   ;; Fonts rasterized for a scaled device image, keyed by (FONT SCALE).
   (scaled-font-cache :initform (make-hash-table :test #'equal :synchronized t))
   ;; (FILE INDEX SIZE) -> FreeType font (see freetype-font.lisp).  Kept apart
   ;; from the zpb-ttf caches because those fonts come from another library and
   ;; are keyed differently.
   (freetype-font-cache :initform (make-hash-table :test #'equal :synchronized t))
   ;; All registered families. Populated by ensure-truetype-font.
   (font-families :initform '() :accessor font-families)
   ;; DPI (for font scaling)
   (font-dpi :initarg :dpi :accessor font-dpi)))

;;; We can't initialize FONT-DPI in INITIALIZE-INSTANCE :AFTER method, because
;;; some ports can create grafts only after their own initialization.
(defmethod slot-unbound (class (port ttf-port-mixin) (slot (eql 'font-dpi)))
  (let ((dpi (or *dpi*
                 (ignore-errors
                  (eikonal.clim:graft-pixels-per-inch (eikonal.clim:find-graft :port port)))
                 72)))
    ;; Issue a warning when DPI is suspiciously small. The value is arbitrary.
    (when (< dpi 10)
      (warn "~s: DPI ~s is suspiciously small." (class-name class) dpi))
    (setf (slot-value port 'font-dpi) dpi)))

(defun invalidate-port-font-cache (port &key (close-all nil))
  "Drop the port's font caches.  Loaders are closed one generation late.

Immediate close is a use-after-free for an in-flight paint: TEXT-STYLE-MAPPING
opens/resolves a font, then the frame thread reads glyphs from that font's
loader; if another thread invalidates the cache in between, the loader's stream
is closed under it (2026-12-13: the chat time label read a closed
DejaVuSans.ttf).  The current generation therefore stays open until the next
invalidation; DESTROY-PORT passes :CLOSE-ALL T.

TEXT-STYLE-MAPPING's :AROUND cache (PORT-TEXT-STYLE-MAPPINGS) is part of the
font cache too: it keys the interned text-style object straight to a font and
bypasses the tables below.  It has to be cleared here as well, or the next draw
with that style keeps the pre-invalidation font, whose loader is retired and
then closed (2026-12-13: the same DejaVuSans.ttf closed-stream error came back
through chat-presentation-paint / document-surface-paint)."
  (with-slots (font-loader-cache font-family-cache font-direct-cache text-style-cache
               scaled-font-cache freetype-font-cache retired-font-loaders) port
    (dolist (loader retired-font-loaders)
      (ignore-errors (zpb-ttf:close-font-loader loader)))
    (let ((current (loop for loader being the hash-values of font-loader-cache
                         collect loader)))
      (if close-all
          (progn
            (dolist (loader current)
              (ignore-errors (zpb-ttf:close-font-loader loader)))
            (setf retired-font-loaders nil))
          (setf retired-font-loaders current)))
    (clrhash font-loader-cache)
    (clrhash font-family-cache)
    (clrhash font-direct-cache)
    (clrhash text-style-cache)
    (clrhash scaled-font-cache)
    (maphash-values (lambda (font) (freetype-font-close font)) freetype-font-cache)
    (clrhash freetype-font-cache)
    ;; Drop the mappings last: a thread resolving between the clrhash calls
    ;; above may re-add an entry that still points at the old generation, and
    ;; this clear makes the next lookup re-resolve through the fresh caches.
    (clrhash (climi::port-text-style-mappings port)))
  (setf (font-families port) nil))

(defmethod font-at-scale ((font cached-truetype-font) scale)
  (if (<= (float scale 1.0) 1.000001)
      font
      (let* ((port (font-port font))
             (cache (slot-value port 'scaled-font-cache))
             (key (list font scale)))
        (or (gethash key cache)
            (setf (gethash key cache)
                  (make-instance 'cached-truetype-font
                                 :face (font-face font)
                                 :size (font-size font)
                                 :dpi (* (float (font-dpi port) 1.0) scale)
                                 :kerning (font-kerning-p font)
                                 :fixed (font-fixed-width font)
                                 :fallback-sources (font-fallback-sources font)))))))

(defmethod destroy-port :before ((port ttf-port-mixin))
  (invalidate-port-font-cache port :close-all t))

(defmethod port-all-font-families ((port ttf-port-mixin) &key invalidate-cache preload)
  (when (or (null (font-families port)) invalidate-cache)
    (invalidate-port-font-cache port)
    (register-all-ttf-fonts port :preload preload)
    (register-standard-fonts port :preload preload))
  (font-families port))

(defun ensure-truetype-font (port filename source size &optional preload
                             &key family fallback)
  (setf size (climb:normalize-font-size size))
  ;; A .otf with OTTO outlines cannot go through ZPB-TTF.  The family map now
  ;; routes known CFF faces to FreeType, but a device text style or a stale
  ;; fontconfig entry can still arrive here; route by the sfnt header so the
  ;; error ("PostScript outlines not supported") is not retried on every
  ;; layout/repaint.
  (when (and (pathnamep source)
             (fboundp 'postscript-outline-font-p)
             (postscript-outline-font-p source)
             (fboundp 'ensure-freetype-font))
    (return-from ensure-truetype-font
      (ensure-freetype-font port source size :index 0
                            :family family :fallback fallback)))
  (with-slots (font-loader-cache font-family-cache font-direct-cache text-style-cache) port
    (multiple-value-bind (loader loader-foundp) (gethash filename font-loader-cache)
      (let* ((opened-stream-p (not (or loader-foundp (streamp source))))
             (loader (progn
                       ;; The stream opened here is only ours to close while
                       ;; ZPB-TTF has not taken it over.  If opening the loader
                       ;; fails (a CFF/collection file that slipped through),
                       ;; close it instead of leaking one fd per attempt.
                       (when opened-stream-p
                         (setf source (open source
                                            :direction :input
                                            :element-type '(unsigned-byte 8)
                                            #+ccl :sharing #+ccl nil)))
                       (or loader
                           (handler-case (zpb-ttf:open-font-loader source)
                             (error (condition)
                               (when opened-stream-p
                                 (ignore-errors (close source)))
                               (error condition))))))
             (f1-name (zpb-ttf:family-name loader))
             (f2-name (zpb-ttf:subfamily-name loader))
             (text-style (make-text-style f1-name f2-name size))
             (font-dpi (font-dpi port)))
        (flet ((make-family ()
                 (make-instance 'truetype-font-family :name f1-name :port port))
               (make-face (family)
                 (make-instance 'truetype-face :family family :name f2-name
                                               :loader loader :preloaded preload))
               (make-font (face size)
                 (make-instance 'cached-truetype-font
                                :face face :size size :dpi font-dpi
                                :fallback-sources fallback)))
          (when loader-foundp
            (return-from ensure-truetype-font
              (destructuring-bind (face fonts) (gethash loader font-direct-cache)
                (setf (gethash text-style text-style-cache)
                      (ensure-gethash (list size family fallback) fonts
                                      (make-font face size))))))
          (let* ((family (ensure-gethash f1-name font-family-cache (make-family)))
                 (face   (make-face family))
                 (fonts  (make-hash-table :test #'eql :synchronized t))
                 (font   (make-font face size)))
            (setf (gethash filename font-loader-cache) loader
                  (gethash loader font-direct-cache) (list face fonts)
                  (gethash (list size family fallback) fonts) font
                  (gethash text-style text-style-cache) font)
            (pushnew family (font-families port))
            font))))))

(defun register-ttf-font (port filename preload)
  (eikonal.clim.sys:with-lock-held (*zpb-font-lock*)
    (let* ((vector (gethash filename (slot-value port 'back-memory-cache)))
           (source (if (and (not preload) (not vector))
                       filename
                       (flexi-streams:make-in-memory-input-stream
                        (ensure-gethash filename
                                        (slot-value port 'back-memory-cache)
                                        (read-file-into-byte-vector filename))))))
      (handler-case (dolist (size '(8 10 12 14 18 24 48 72))
                      (ensure-truetype-font port filename source size preload))
        (error ()
          (ignore-errors (and (streamp source) (close source)))
          (remhash filename (slot-value port 'back-memory-cache)))))))

(defun register-all-ttf-fonts (port &key (dir *truetype-font-path*) (preload nil))
  (with-port-locked (port)
    (dolist (source (directory (merge-pathnames "*.ttf" dir)))
      (register-ttf-font port source preload))))

(defun register-standard-fonts (port &key (preload nil))
  (with-port-locked (port)
    (dolist (source (mapcar #'cdr *families/faces*))
      (register-ttf-font port source preload))))

(defmethod text-style-mapping ((port ttf-port-mixin) (text-style standard-text-style) &optional charset)
  (declare (ignore charset))
  (setf text-style (parse-text-style* text-style))
  (or (gethash text-style (slot-value port 'text-style-cache))
      (multiple-value-bind (family face size) (text-style-components text-style)
        (let* ((fallback (font-family-fallback-sources family))
               (cached (gethash text-style (slot-value port 'text-style-cache))))
          (or (and cached
                   (equal (font-fallback-sources cached) fallback)
                   cached)
              (when-let ((source (assoc-value *freetype-families/faces*
                                              (list family face) :test #'equal)))
                (ensure-freetype-font port (getf source :path) size
                                      :index (getf source :index 0)
                                      :family family :fallback fallback))
              (when-let ((source (assoc-value *families/faces*
                                              (list family face) :test #'equal)))
                (eikonal.clim.sys:with-lock-held (*zpb-font-lock*)
                  (ensure-truetype-font port source source size nil
                                        :family family :fallback fallback))))))
      (error "~s can't map the text style ~s." port text-style)))

(defclass ttf-device-text-style (climi::device-font-text-style)
  ((path :initarg :path :reader device-font-path)
   (size :initarg :size :reader device-font-size :reader text-style-size)
   (preload :initarg :preload :reader device-font-preload)))

(defmethod text-style-components ((style ttf-device-text-style))
  (with-slots (size) style
    (values :device :device size)))

(defmethod make-device-font-text-style ((port ttf-port-mixin) font)
  (destructuring-bind (path &key (size :normal) (preload nil) &allow-other-keys)
      (if (listp font) font (list font))
    (make-instance 'ttf-device-text-style
                   :path path :size size :preload preload
                   :display-device port :device-font-name font)))

(defmethod text-style-mapping ((port ttf-port-mixin)
                               (text-style ttf-device-text-style)
                               &optional charset)
  (declare (ignore charset))
  (let* ((path (device-font-path text-style))
         (size (device-font-size text-style))
         (preload (device-font-preload text-style)))
    (if-let ((file (and path (probe-file path))))
      (eikonal.clim.sys:with-lock-held (*zpb-font-lock*)
        (ensure-truetype-font port file file size preload))
      (error "~s can't map the text style ~s." port text-style))))



;;; ttf-medium-mixin

(defclass ttf-medium-mixin ()
  ;; Same reasoning as the glyph tables: these are written while a line is
  ;; measured/drawn, and 2026-12-11 a worker-thread probe crashed the process on
  ;; the LINE-METRICS table ("Unsafe concurrent operations").  Sync both so the
  ;; caches cannot be corrupted even when a caller ignores the frame-thread rule.
  ((naive-atlas :accessor naive-atlas
                :initform (make-hash-table :test #'equal :synchronized t))
   ;; Memo of the LINE-METRICS results, see the function of that name. Several
   ;; strings of the same line are measured in turn (the whole line, the space
   ;; that opens the text record, an empty slice), so a single entry would keep
   ;; evicting the others.
   (%line-metrics-cache
    :initform (make-hash-table :test #'equal :size 16 :synchronized t)
    :reader %line-metrics-cache))
  (:documentation "Mixed in when the medium text-style-mapping returns
a font implementing the protocol defined below."))

(defun text-local-transformation (x0 y0 x1 y1 line-direction)
  "Glyph-local transformation of a text run: translation plus optional rotation.

Coordinates are user coordinates; the medium matrix is not included.  This is
what an affine glyph renderer needs to compose with its own matrix."
  (labels ((draw-text-rotation (fx fy tx ty)
             ;; Rounding here is important to ensure a numerical stability of rotation.
             (let* ((dx (- (round-coordinate tx) (round-coordinate fx)))
                    (dy (- (round-coordinate ty) (round-coordinate fy)))
                    (angle (ecase line-direction
                             ((:left-to-right :right-to-left) (find-angle 1 0 dx dy))
                             ((:top-to-bottom :bottom-to-top) (find-angle 0 1 dx dy)))))
               (make-rotation-transformation* angle 0 0)))
           (text-transformation (fx fy tx ty)
             (if (ecase line-direction
                   ((:left-to-right :right-to-left) (and (= fy ty) (< fx tx)))
                   ((:top-to-bottom :bottom-to-top) (and (< fy ty) (= fx tx))))
                 (make-translation-transformation fx fy)
                 (compose-transformations
                  (make-translation-transformation fx fy)
                  (draw-text-rotation fx fy tx ty)))))
    (text-transformation x0 y0 x1 y1)))

(defun text-transformation (medium x0 y0 x1 y1 line-direction transform-glyphs)
  (if transform-glyphs
      (compose-transformations (medium-device-transformation medium)
                               (text-local-transformation x0 y0 x1 y1 line-direction))
      (with-transformed-positions* ((medium-transformation medium) x0 y0 x1 y1)
        (compose-transformations (medium-native-transformation medium)
                                 (text-local-transformation x0 y0 x1 y1 line-direction)))))

(defmethod text-style-ascent (text-style (medium ttf-medium-mixin))
  (let ((font (text-style-mapping (port medium) text-style)))
    (font-ascent font)))

(defmethod text-style-descent (text-style (medium ttf-medium-mixin))
  (let ((font (text-style-mapping (port medium) text-style)))
    (font-descent font)))

(defmethod text-style-character-width (text-style (medium ttf-medium-mixin) char)
  (let* ((font (text-style-mapping (port medium) text-style))
         (info (font-glyph-info font (char-code char) :left-to-right)))
    (abs (- (glyph-info-advance-dx info) (glyph-info-origin-x info)))))

(defmethod text-bounding-rectangle* ((medium ttf-medium-mixin) string
                                     &key text-style (start 0) end)
  (setf string (string string)
        end (or end (length string)))
  (let ((font (text-style-mapping (port medium)
                                  (merge-text-styles
                                   text-style
                                   (medium-merged-text-style medium)))))
    (multiple-value-bind (cursor-dx cursor-dy xmin ymin xmax ymax)
        (line-metrics medium font string start end)
      (values xmin ymin xmax ymax
              cursor-dx cursor-dy))))

(defmethod text-size ((medium ttf-medium-mixin) string &key text-style (start 0) end)
  (setf string (string string)
        end (or end (length string))
        text-style (merge-text-styles text-style (medium-merged-text-style medium)))
  (let* ((font (text-style-mapping (port medium) text-style))
         (baseline (ecase (medium-line-direction medium)
                     ((:left-to-right :right-to-left)
                      (font-ascent font))
                     ((:top-to-bottom :bottom-to-top)
                      (font-vascent font)))))
    (multiple-value-bind (cursor-dx cursor-dy xmin ymin xmax ymax)
        (line-metrics medium font string start end)
      (values (- xmax xmin) (- ymax ymin)
              cursor-dx cursor-dy
              baseline))))

(defun compute-polygon (medium loader code)
  (ensure-gethash (cons loader code) (naive-atlas medium)
    (let* ((char (glyph-code-char code))
           (glyf (zpb-ttf:find-glyph char loader)))
      (climi::collect (polygons)
        (zpb-ttf:do-contours (contour glyf)
          (climi::collect (result)
            (labels ((collect-coords (&rest coords)
                       (climi::do-sequence ((px py) coords)
                         (result px py)))
                     (process-segment (p0 p1 p2)
                       (multiple-value-bind (x0 y0 x1 y1 x2 y2 x3 y3)
                           (climi::bezier-segment/quadric-to-cubic
                            (zpb-ttf:x p0) (zpb-ttf:y p0)
                            (zpb-ttf:x p1) (zpb-ttf:y p1)
                            (zpb-ttf:x p2) (zpb-ttf:y p2))
                         (apply #'collect-coords
                                (climi::polygonalize-bezigon
                                 (list x0 y0 x1 y1 x2 y2 x3 y3)))))
                     (process-contour (contour)
                       (zpb-ttf:do-contour-segments (p0 p1 p2) contour
                         (if (null p1)
                             (collect-coords
                              (zpb-ttf:x p0) (zpb-ttf:y p0)
                              (zpb-ttf:x p2) (zpb-ttf:y p2))
                             (process-segment p0 p1 p2)))))
              (process-contour contour)
              (polygons (result)))))
        (let ((splits (climi::polygon-op-inner*
                       (loop for coords in (polygons)
                             for polygon = (make-polygon* coords)
                             appending (climi::polygon->pg-edges
                                        polygon nil))
                       :non-zero)))
          (climi::pg-splitters->polygons splits))))))

;;; Alternative version could take pixmaps from font-glyph-info, convert them to
;;; patterns and call draw-design on that. This would be faster than consing new
;;; polygons each time, but our goal is to go straight from paths.
;;;
;;; ORIGIN-X and ORIGIN-Y are relative to glyph pixmap, while polygons are
;;; specified relative to the drawing origin, that's why we compute offset.
;;; Compare with the function GLYPH-INFO-ADVANCE.
(defun naive-render-composite-glyphs (font glyph-codes
                                      medium x y transformation direction)
  (with-drawing-options (medium :transformation transformation)
    (loop with loader = (zpb-ttf-font-loader (clime:font-face font))
          with units->pixels = (slot-value font 'units->pixels)
          for x0 = x then (+ x0 (glyph-info-advance-dx info))
          for y0 = y then (+ y0 (glyph-info-advance-dy info))
          for code across glyph-codes
          for info = (font-glyph-info font code direction)
          ;; for char = (glyph-code-char code)
          ;; for glyf = (zpb-ttf:find-glyph char loader)
          ;; The glyph origin may be different than (0 0). Moreover glyphs are
          ;; specified in graphics coordinate system.
          ;; for x1 = (- x0 (glyph-info-origin-x info))
          ;; for y1 = y0;(- y0 (glyph-info-origin-y info))
          for region = (compute-polygon medium loader code)
          for updown = (compose-transformations
                        (make-translation-transformation x0 y0)
                        (make-scaling-transformation* units->pixels (- units->pixels) 0 0))
          do (with-drawing-options (medium :transformation updown)
               (map-over-region-set-regions
                (lambda (polygon)
                  (draw-design medium polygon))
                region)))))



(defmethod medium-draw-text* ((medium ttf-medium-mixin) string x y start end
                              align-x align-y
                              toward-x toward-y transform-glyphs)

  (let* ((start (or start 0))
         (end (or end (length string)))
         (direction (climi::medium-line-direction medium))
         ;; DRAW-DESIGN doesn't operate in native coordinates. This is why we
         ;; need to "cancel" the device transformation.
         (base (compose-transformations
                (invert-transformation (medium-device-transformation medium))
                (text-transformation medium x y toward-x toward-y direction transform-glyphs)))
         ;; Glyph things.
         (font (text-style-mapping (port medium)
                                   (medium-text-style medium)))
         (glyph-codes (string-glyph-codes string :start start :end end)))
    (multiple-value-bind (x y xmin ymin xmax ymax)
        (font-prepare-glyphs medium font string start end align-x align-y)
      (declare (ignore xmin ymin xmax ymax))
      (naive-render-composite-glyphs
       font glyph-codes medium x y base direction))))
