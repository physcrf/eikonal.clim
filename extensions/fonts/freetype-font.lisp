;;;; freetype-font.lisp -- fonts rendered through the system FreeType library.
;;;;
;;;; CLIM's native TrueType code path parses `glyf' outlines itself with
;;;; zpb-ttf.  That covers DejaVu, LXGW and the arphic families, but not what a
;;;; modern desktop actually uses for CJK: Noto Sans CJK (and Fandol, and Source
;;;; Han) are OpenType/PostScript -- CFF outlines, often in an OpenType
;;;; collection -- and zpb-ttf refuses those with "PostScript outlines not
;;;; supported".  The old conclusion "the system has no bold Chinese font" was
;;;; wrong: the fonts are there, this renderer just could not read them.
;;;;
;;;; This file loads such a face through libfreetype and implements the same
;;;; glyph protocol as the zpb-ttf path (FONT-PORT, FONT-GLYPH-INFO,
;;;; FONT-ASCENT and friends), so a text style mapped here measures and draws
;;;; exactly like any other font.  Text styles are routed here through
;;;; *FREETYPE-FAMILIES/FACES* (see TEXT-STYLE-MAPPING).

(in-package #:eikonal.clim.truetype)

;;; ---------------------------------------------------------------------------
;;; libfreetype bindings (the subset we need)
;;; ---------------------------------------------------------------------------
;;;
;;; The structs are declared only as far as the fields we read (FONT-GLYPH-INFO
;;; uses the glyph slot and FaceRec's ascender/descender).  CFFI lays nested
;;; structs out with the platform ABI, so the offsets match the C headers.

(cffi:define-foreign-library libfreetype
  (:unix (:or "libfreetype.so.6" "libfreetype.so"))
  (t (:default "libfreetype")))

(cffi:defcstruct ft-generic
  (data :pointer)
  (finalizer :pointer))

(cffi:defcstruct ft-vector
  (x :long)
  (y :long))

(cffi:defcstruct ft-bbox
  (x-min :long)
  (y-min :long)
  (x-max :long)
  (y-max :long))

(cffi:defcstruct ft-glyph-metrics
  (width :long)
  (height :long)
  (hori-bearing-x :long)
  (hori-bearing-y :long)
  (hori-advance :long)
  (vert-bearing-x :long)
  (vert-bearing-y :long)
  (vert-advance :long))

(cffi:defcstruct ft-bitmap
  (rows :unsigned-int)
  (width :unsigned-int)
  (pitch :int)
  (buffer :pointer)
  (num-grays :unsigned-short)
  (pixel-mode :unsigned-char)
  (palette-mode :unsigned-char)
  (palette :pointer))

(cffi:defcstruct ft-face-rec
  (num-faces :long)
  (face-index :long)
  (face-flags :long)
  (style-flags :long)
  (num-glyphs :long)
  (family-name :pointer)
  (style-name :pointer)
  (num-fixed-sizes :int)
  (available-sizes :pointer)
  (num-charmaps :int)
  (charmaps :pointer)
  (generic (:struct ft-generic))
  (bbox (:struct ft-bbox))
  (units-per-em :unsigned-short)
  (ascender :short)
  (descender :short)
  (height :short)
  (max-advance-width :short)
  (max-advance-height :short)
  (underline-position :short)
  (underline-thickness :short)
  (glyph :pointer))

(cffi:defcstruct ft-outline
  (n-contours :short)
  (n-points :short)
  (points :pointer)
  (tags :pointer)
  (contours :pointer)
  (flags :int))

(cffi:defcstruct ft-outline-funcs
  (move-to :pointer)
  (line-to :pointer)
  (conic-to :pointer)
  (cubic-to :pointer)
  (shift :int)
  (delta :long))

(cffi:defcstruct ft-glyph-slot-rec
  (library :pointer)
  (face :pointer)
  (next :pointer)
  (glyph-index :unsigned-int)
  (generic (:struct ft-generic))
  (metrics (:struct ft-glyph-metrics))
  (linear-hori-advance :long)
  (linear-vert-advance :long)
  (advance (:struct ft-vector))
  (format :unsigned-int)
  (bitmap (:struct ft-bitmap))
  (bitmap-left :int)
  (bitmap-top :int)
  ;; FT_GlyphSlotRec.outline follows bitmap_top in the C layout.  Keeping the
  ;; whole struct (not a dangling pointer) means slot offsets stay ABI-correct
  ;; and FreeType can be read without a second allocation.
  (outline (:struct ft-outline)))

(cffi:defcfun ("FT_Init_FreeType" %ft-init-free-type) :int
  (library :pointer))

(cffi:defcfun ("FT_New_Face" %ft-new-face) :int
  (library :pointer)
  (filepathname :string)
  (face-index :long)
  (aface :pointer))

(cffi:defcfun ("FT_Done_Face" %ft-done-face) :int
  (face :pointer))

(cffi:defcfun ("FT_Set_Pixel_Sizes" %ft-set-pixel-sizes) :int
  (face :pointer)
  (pixel-width :unsigned-int)
  (pixel-height :unsigned-int))

(cffi:defcfun ("FT_Get_Char_Index" %ft-get-char-index) :unsigned-int
  (face :pointer)
  (char-code :unsigned-long))

(cffi:defcfun ("FT_Load_Glyph" %ft-load-glyph) :int
  (face :pointer)
  (glyph-index :unsigned-int)
  (load-flags :int))

(cffi:defcfun ("FT_Get_Kerning" %ft-get-kerning) :int
  (face :pointer)
  (left-glyph :unsigned-int)
  (right-glyph :unsigned-int)
  (kern-mode :unsigned-int)
  (akerning :pointer))

(cffi:defcfun ("FT_Outline_Decompose" %ft-outline-decompose) :int
  (outline :pointer)
  (funcs :pointer)
  (user :pointer))

(defconstant +ft-load-render+ #x4
  "FT_LOAD_RENDER: load the glyph and render it into FACE's glyph slot bitmap.")

(defconstant +ft-kerning-default+ 0
  "FT_KERNING_DEFAULT.")

(defconstant +ft-pixel-mode-gray+ 2
  "FT_PIXEL_MODE_GRAY: one byte of coverage per pixel.")

;;; ---------------------------------------------------------------------------
;;; The FreeType library, shared by every port
;;; ---------------------------------------------------------------------------

(defvar *freetype-lock* (eikonal.clim.sys:make-lock "freetype")
  "Serializes FreeType.  An FT_Face is not thread safe, and a face is also
where the just-rendered bitmap lives, so load-and-copy has to be one step.")

(defvar *freetype-library* nil)

(defun freetype-library ()
  "The FreeType library, initialized on first use.  Call under *FREETYPE-LOCK*."
  (unless *freetype-library*
    (cffi:use-foreign-library libfreetype)
    (cffi:with-foreign-object (library :pointer)
      (let ((code (%ft-init-free-type library)))
        (when (/= code 0)
          (error "Can't initialize the FreeType library (error ~d)." code)))
      (setf *freetype-library* (cffi:mem-ref library :pointer))))
  *freetype-library*)

;;; ---------------------------------------------------------------------------
;;; The font
;;; ---------------------------------------------------------------------------

(defclass freetype-font ()
  ((port :initarg :port :reader font-port)
   (path :initarg :path :reader freetype-font-path)
   (index :initarg :index :reader freetype-font-index)
   (face :initarg :face :reader freetype-font-face)
   (size :initarg :size :reader font-size)
   ;; R-font-scopes P4: this font's own fallback chain (NIL = global lists).
   (fallback-sources :initarg :fallback-sources :initform nil
                     :reader font-fallback-sources)
   (ascent :initarg :ascent :reader font-ascent)
   (descent :initarg :descent :reader font-descent)
   (vascent :initarg :vascent :reader font-vascent)
   (vdescent :initarg :vdescent :reader font-vdescent)
   ;; Same shape as CACHED-TRUETYPE-FONT: FONT-GLYPH-INFO keeps the per
   ;; direction masks here (the slot names are the ones that generic uses).
   (ltr-glyph-info :initform (make-hash-table :size 512))
   (rtl-glyph-info :initform (make-hash-table :size 512))
   (ttb-glyph-info :initform (make-hash-table :size 512))
   (btt-glyph-info :initform (make-hash-table :size 512))))

(defmethod print-object ((object freetype-font) stream)
  (print-unreadable-object (object stream :type t :identity nil)
    (with-slots (path index size ascent descent) object
      (format stream "~a~@[ #~d~] :size ~a :ascent ~,2f :descent ~,2f"
              path index size ascent descent))))

(defun freetype-font-close (font)
  "Release FONT's FT_Face.  Idempotent."
  (when (freetype-font-face font)
    (eikonal.clim.sys:with-lock-held (*freetype-lock*)
      (when-let ((face (freetype-font-face font)))
        (%ft-done-face face)
        (setf (slot-value font 'face) nil))))
  nil)

(defun ensure-freetype-font (port path size &key (index 0) family fallback)
  "Load PATH (face INDEX of an OpenType collection) at SIZE through FreeType
and return a FREETYPE-FONT.  Cached on PORT by (PATH INDEX SIZE)."
  (setf size (climb:normalize-font-size size))
  (let ((key (list (pathname path) index size family fallback)))
    (eikonal.clim.sys:with-lock-held (*freetype-lock*)
      (or (gethash key (slot-value port 'freetype-font-cache))
          (let ((library (freetype-library)))
            (cffi:with-foreign-object (face-pointer :pointer)
              (let ((code (%ft-new-face library (namestring (pathname path))
                                        index face-pointer)))
                (when (/= code 0)
                  (error "Can't open the FreeType font ~a (face ~d): error ~d."
                         path index code)))
              (let* ((face (cffi:mem-ref face-pointer :pointer))
                     (pixels (max 1 (round size)))
                     (code (%ft-set-pixel-sizes face 0 pixels)))
                (when (/= code 0)
                  (%ft-done-face face)
                  (error "Can't set ~a pixels for ~a: error ~d." pixels path code))
                (let* ((units-per-em (cffi:foreign-slot-value face '(:struct ft-face-rec)
                                                         'units-per-em))
                       (ascender (cffi:foreign-slot-value face '(:struct ft-face-rec)
                                                     'ascender))
                       (descender (cffi:foreign-slot-value face '(:struct ft-face-rec)
                                                      'descender))
                       (units->pixels (/ (float size) units-per-em))
                       (ascent (* units->pixels ascender))
                       (descent (- (* units->pixels descender)))
                       (font (make-instance 'freetype-font
                                            :port port :path (pathname path)
                                            :index index :face face :size size
                                            :fallback-sources fallback
                                            :ascent ascent :descent descent
                                            :vascent ascent :vdescent descent)))
                  (setf (gethash key (slot-value port 'freetype-font-cache)) font)
                  font))))))))

(defmethod font-at-scale ((font freetype-font) scale)
  (if (<= (float scale 1.0) 1.000001)
      font
      (ensure-freetype-font (font-port font)
                            (freetype-font-path font)
                            (* (float (font-size font) 1.0) scale)
                            :index (freetype-font-index font)
                            :fallback (font-fallback-sources font))))

;;; ---------------------------------------------------------------------------
;;; Glyph rendering
;;; ---------------------------------------------------------------------------
;;;
;;; The metric arithmetic below mirrors MAKE-GLYPH-PIXARRAY in
;;; clim-native-ttf.lisp on purpose: the medium and the layout code only see
;;; ORIGIN-X/Y, ADVANCE-DX/DY and the bounding rectangles, so a pixarray built
;;; from a FreeType bitmap has to describe itself in exactly the same way.

(defun freetype-kerning (face left right)
  "Kerning between two glyph indices, in whole pixels (0 when there is none or
the face has no kern table)."
  (if (and left right)
      (cffi:with-foreign-object (vector '(:struct ft-vector))
        (%ft-get-kerning face left right +ft-kerning-default+ vector)
        (round (* (cffi:foreign-slot-value vector '(:struct ft-vector) 'x) 1/64)))
      0))

;;; ---------------------------------------------------------------------------
;;; Vector outlines (EX3.1): CFF faces have no zpb-ttf loader, so the SVG
;;; exporter cannot read them; FreeType already has the decomposed outline.
;;; ---------------------------------------------------------------------------

(defvar *outline-segments* nil
  "Collector for FT-Outline-Decompose callbacks; dynamically bound per glyph.")

(defun %outline-point-x (pointer)
  (/ (cffi:foreign-slot-value pointer '(:struct ft-vector) 'x) 64.0))

(defun %outline-point-y (pointer)
  (/ (cffi:foreign-slot-value pointer '(:struct ft-vector) 'y) 64.0))

(cffi:defcallback %outline-move-to :int ((to :pointer) (user :pointer))
  (declare (ignore user))
  (when *outline-segments*
    (push '(:close) *outline-segments*))
  (push (list :move (%outline-point-x to) (%outline-point-y to))
        *outline-segments*)
  0)

(cffi:defcallback %outline-line-to :int ((to :pointer) (user :pointer))
  (declare (ignore user))
  (push (list :line (%outline-point-x to) (%outline-point-y to))
        *outline-segments*)
  0)

(cffi:defcallback %outline-conic-to :int ((control :pointer) (to :pointer)
                                          (user :pointer))
  (declare (ignore user))
  (push (list :quad
              (%outline-point-x control) (%outline-point-y control)
              (%outline-point-x to) (%outline-point-y to))
        *outline-segments*)
  0)

(cffi:defcallback %outline-cubic-to :int ((control-1 :pointer) (control-2 :pointer)
                                          (to :pointer) (user :pointer))
  (declare (ignore user))
  (push (list :cubic
              (%outline-point-x control-1) (%outline-point-y control-1)
              (%outline-point-x control-2) (%outline-point-y control-2)
              (%outline-point-x to) (%outline-point-y to))
        *outline-segments*)
  0)

(defun freetype-glyph-outline (font character)
  "CHARACTER's outline from FONT: (values segments advance).

Segments are (:move x y) / (:line x y) / (:quad cx cy x y) /
(:cubic c1x c1y c2x c2y x y) / (:close), in page pixels with y up.
FT-Outline-Decompose does the conic/cubic and implied-point work, so CFF and
TrueType faces both work and no tag decoding is duplicated here."
  (eikonal.clim.sys:with-lock-held (*freetype-lock*)
    (with-slots (face size) font
      (let* ((code (char-code character))
             (glyph-index (%ft-get-char-index face code)))
        (when (plusp glyph-index)
          (when (/= 0 (%ft-load-glyph face glyph-index 0))
            (return-from freetype-glyph-outline nil))
          (let* ((slot (cffi:foreign-slot-value face '(:struct ft-face-rec) 'glyph))
                 (outline (cffi:foreign-slot-pointer
                           slot '(:struct ft-glyph-slot-rec) 'outline))
                 (points (cffi:foreign-slot-value outline '(:struct ft-outline)
                                                  'n-points))
                 (scale (/ (float size) (max 1 (round size))))
                 (*outline-segments* nil))
            (when (plusp points)
              (cffi:with-foreign-object (funcs '(:struct ft-outline-funcs))
                (setf (cffi:foreign-slot-value funcs '(:struct ft-outline-funcs)
                                               'move-to)
                      (cffi:callback %outline-move-to)
                      (cffi:foreign-slot-value funcs '(:struct ft-outline-funcs)
                                               'line-to)
                      (cffi:callback %outline-line-to)
                      (cffi:foreign-slot-value funcs '(:struct ft-outline-funcs)
                                               'conic-to)
                      (cffi:callback %outline-conic-to)
                      (cffi:foreign-slot-value funcs '(:struct ft-outline-funcs)
                                               'cubic-to)
                      (cffi:callback %outline-cubic-to)
                      (cffi:foreign-slot-value funcs '(:struct ft-outline-funcs)
                                               'shift)
                      0
                      (cffi:foreign-slot-value funcs '(:struct ft-outline-funcs)
                                               'delta)
                      0)
                (%ft-outline-decompose outline funcs (cffi:null-pointer)))
              (when *outline-segments*
                (push '(:close) *outline-segments*))
              (let* ((metrics (cffi:foreign-slot-pointer
                               slot '(:struct ft-glyph-slot-rec) 'metrics))
                     (advance (/ (cffi:foreign-slot-value
                                  metrics '(:struct ft-glyph-metrics) 'hori-advance)
                                 64.0)))
                (values (mapcar (lambda (segment)
                                  (cons (first segment)
                                        (mapcar (lambda (value)
                                                  (* scale value))
                                                (rest segment))))
                                (nreverse *outline-segments*))
                        (* scale advance))))))))))

(defmethod font-glyph-outline ((font freetype-font) character)
  (freetype-glyph-outline font character))

(defun freetype-glyph-pixarray (font char next direction)
  "Render CHAR with FONT and return the same values as MAKE-GLYPH-PIXARRAY:
the alpha mask, the origin, the advance and the bounding rectangles."
  (eikonal.clim.sys:with-lock-held (*freetype-lock*)
    (with-slots (face ascent descent vascent vdescent) font
      (let* ((code (char-code char))
             (glyph-index (%ft-get-char-index face code)))
        (when (/= 0 (%ft-load-glyph face glyph-index +ft-load-render+))
          (error "FreeType can't load ~s from ~a." char (freetype-font-path font)))
        (let* ((slot (cffi:foreign-slot-value face '(:struct ft-face-rec) 'glyph))
               (bitmap (cffi:foreign-slot-pointer slot '(:struct ft-glyph-slot-rec) 'bitmap))
               (metrics (cffi:foreign-slot-pointer slot '(:struct ft-glyph-slot-rec) 'metrics))
               (bitmap-left (cffi:foreign-slot-value slot '(:struct ft-glyph-slot-rec)
                                                'bitmap-left))
               (bitmap-top (cffi:foreign-slot-value slot '(:struct ft-glyph-slot-rec)
                                               'bitmap-top))
               (rows (cffi:foreign-slot-value bitmap '(:struct ft-bitmap) 'rows))
               (width (cffi:foreign-slot-value bitmap '(:struct ft-bitmap) 'width))
               (pitch (cffi:foreign-slot-value bitmap '(:struct ft-bitmap) 'pitch))
               (buffer (cffi:foreign-slot-value bitmap '(:struct ft-bitmap) 'buffer))
               (hx (round (* (cffi:foreign-slot-value metrics '(:struct ft-glyph-metrics)
                                                 'hori-advance)
                             1/64)))
               (vy (round (* (cffi:foreign-slot-value metrics '(:struct ft-glyph-metrics)
                                                 'vert-advance)
                             1/64)))
               (kr (ecase direction
                     (:left-to-right
                      (freetype-kerning face glyph-index
                                        (and next (%ft-get-char-index face (char-code next)))))
                     (:right-to-left
                      (freetype-kerning face
                                        (and next (%ft-get-char-index face (char-code next)))
                                        glyph-index))
                     ((:top-to-bottom :bottom-to-top) 0)))
               (array (make-array (list rows width) :element-type '(unsigned-byte 8)
                                                  :initial-element 0)))
          (copy-freetype-bitmap array buffer pitch rows width)
          ;; x1/y1/x2/y2 describe the bitmap in glyph coordinates (y up).
          (let* ((x1 bitmap-left)
                 (y2 bitmap-top)
                 (x2 (+ x1 width))
                 (y1 (- y2 rows))
                 (dx (- (floor x1)))
                 (dy (ceiling y2))
                 (ws (- (ceiling x2) (floor x1)))
                 (hs (- (ceiling y2) (floor y1)))
                 (cx (climi::round-coordinate (/ hx 2.0)))
                 (ymin (- ascent))
                 (ymax (+ descent))
                 (xmin (- cx vascent))
                 (xmax (+ cx vdescent))
                 (origin-x 0) (origin-y 0) (advance-x 0) (advance-y 0))
            (when (or (/= ws width) (/= hs rows))
              (error "FreeType bitmap/metrics disagree for ~s: ~d x ~d vs ~d x ~d."
                     char width rows ws hs))
            (when (member direction '(:left-to-right :right-to-left))
              (setf xmin (- x1) xmax (- hx xmin)))
            (ecase direction
              (:left-to-right
               (setf origin-x 0 origin-y 0
                     advance-x (+ hx kr) advance-y 0))
              (:right-to-left
               (setf origin-x (ceiling x2) origin-y 0
                     advance-x (- (+ hx kr)) advance-y 0))
              (:top-to-bottom
               (setf origin-x cx origin-y (- (ceiling ascent))
                     advance-x 0 advance-y vy))
              (:bottom-to-top
               (setf origin-x cx origin-y (ceiling descent)
                     advance-x 0 advance-y (- vy))))
            (setf x1 (floor (- x1 origin-x))
                  y1 (floor (- (- y2) origin-y))
                  x2 (+ x1 ws)
                  y2 (+ y1 hs))
            (setf xmin (floor (- xmin origin-x))
                  ymin (floor (- ymin origin-y))
                  xmax (ceiling (- xmax origin-x))
                  ymax (ceiling (- ymax origin-y)))
            (incf origin-x dx)
            (incf origin-y dy)
            (values array origin-x origin-y advance-x advance-y
                    xmin ymin xmax ymax x1 y1 x2 y2)))))))

(defun copy-freetype-bitmap (array buffer pitch rows width)
  "Copy the 8-bit FreeType coverage bitmap into ARRAY (ROWS x WIDTH)."
  (when (and (plusp rows) (plusp width) (not (cffi:null-pointer-p buffer)))
    (let* ((stride (abs pitch))
           ;; A negative pitch walks the buffer from the bottom row up; the
           ;; pixarray is top-down, so start at the last row.
           (base (if (minusp pitch)
                     (cffi:inc-pointer buffer (* stride (1- rows)))
                     buffer)))
      (dotimes (row rows)
        (let ((source (cffi:inc-pointer base (* row (if (minusp pitch) (- stride) stride)))))
          (dotimes (column width)
            (setf (aref array row column)
                  (cffi:mem-aref source :unsigned-char column))))))))

(defmethod font-generate-glyph (port (font freetype-font) code direction)
  "Build the glyph info for CODE from FONT.  PORT is ignored; it is part of the
FONT-GENERATE-GLYPH signature shared with the zpb-ttf path."
  (declare (ignore port))
  (multiple-value-bind (char next) (glyph-code-char code)
    (multiple-value-bind (array origin-x origin-y advance-x advance-y
                          xmin ymin xmax ymax x1 y1 x2 y2)
        (freetype-glyph-pixarray font char next direction)
      (make-glyph-info code array origin-x origin-y advance-x advance-y
                       xmin ymin xmax ymax x1 y1 x2 y2))))

;;; ---------------------------------------------------------------------------
;;; The FreeType half of the per-character fallback
;;; ---------------------------------------------------------------------------
;;;
;;; ZPB-TTF cannot parse the CFF outlines (or the collections) the system's CJK
;;; fonts come in, so *FALLBACK-FONT-PATHNAME* in clim-native-ttf.lisp never
;;; reaches them.  When *FREETYPE-FALLBACK-FONT-SOURCE* names such a face, the
;;; characters the primary zpb-ttf font lacks are drawn by it, at the primary
;;; font's own size and in exactly the shape FONT-GENERATE-GLYPH promises.

(defvar *freetype-fallback-font-sources* nil
  "Further FreeType fallback faces, tried in order after
*FREETYPE-FALLBACK-FONT-SOURCE*.  Each entry is a pathname or a cons
(PATHNAME . INDEX) for an OpenType collection face.")

(defun freetype-fallback-fonts (port size &optional sources)
  "FreeType fallback faces at SIZE for SOURCES (or the global chain), in order.

SOURCES is a list of PATH or (PATH . INDEX)."
  (loop for source in (remove-duplicates
                       (remove nil
                               (or sources
                                   (cons *freetype-fallback-font-source*
                                         *freetype-fallback-font-sources*)))
                       :test #'equal)
        for path = (if (consp source) (car source) source)
        when (and path (probe-file path))
          collect (or (ignore-errors
                        (ensure-freetype-font port path size
                                              :index (if (consp source)
                                                         (or (cdr source) 0)
                                                         0)))
                      ;; A fallback that cannot be opened at this size (a bitmap-only
                      ;; color emoji, for instance) must not break the whole text
                      ;; run: skip it and try the next source.
                      (progn
                        (warn "Skipping fallback font ~a at size ~a" path size)
                        nil))))

(defun freetype-font-has-char-p (font char)
  "Whether FONT has a real glyph for CHAR (FT_Get_Char_Index gives 0 for the
.notdef box)."
  (let ((face (freetype-font-face font)))
    (and face (plusp (%ft-get-char-index face (char-code char))))))

(defun font-glyph-drawable-p (font char)
  "Whether FONT actually DRAWS something for CHAR, not just claims it.

DejaVu Sans Mono maps many emoji codepoints to an empty glyph (advance 0, an
empty bitmap).  A fallback chain that only asks HAS-CHAR picks that empty
glyph and never reaches Symbola / Noto Emoji, so the emoji came out blank.
Accept a glyph when it advances the cursor or has a non-empty pixmap."
  (let ((info (ignore-errors (font-glyph-info font (char-code char)
                                              :left-to-right))))
    (and info
         (or (plusp (glyph-info-advance-dx info))
             (let ((pixels (glyph-info-pixarray info)))
               (and pixels (plusp (array-total-size pixels)))))))) 



(defmethod font-generate-glyph :around
    (port (font cached-truetype-font) code direction)
  "Draw CODE with the configured FreeType fallback when FONT has no glyph for it.

Characters the fallback lacks as well fall through to the primary method and
its own, older zpb-ttf fallback (*FALLBACK-FONT-PATHNAME*)."
  (multiple-value-bind (char next) (glyph-code-char code)
    (declare (ignore next))
    (let ((fallback
            (and (not (zpb-ttf:glyph-exists-p
                       char (zpb-ttf-font-loader (font-face font))))
                 (find-if (lambda (candidate)
                            (and (freetype-font-has-char-p candidate char)
                                 (font-glyph-drawable-p candidate char)))
                          (freetype-fallback-fonts
                           port (font-size font)
                           (font-fallback-sources font))))))
      (if fallback
          (font-glyph-info fallback code direction)
          (call-next-method)))))

;;; ---------------------------------------------------------------------------
;;; The zpb-ttf half of the per-character fallback (the reverse direction)
;;; ---------------------------------------------------------------------------
;;;
;;; The method above gives a zpb-ttf primary face the ideographs its zpb-ttf
;;; fallback cannot carry.  When the PRIMARY font is itself a FreeType face
;;; (see *FREETYPE-FAMILIES/FACES*) it carries the ideographs, but not the
;;; pictographs a UI draws beside them (the panel's category icons, emoji).
;;; When the file below is set, those characters are drawn by it, at the
;;; primary font's own size and in exactly the shape FONT-GENERATE-GLYPH
;;; promises -- the mirror image of *FREETYPE-FALLBACK-FONT-SOURCE*, which
;;; serves a zpb-ttf primary with FreeType faces.

(defvar *truetype-fallback-font-pathname* nil
  "Font for the characters the primary font does not have when that primary is
a FreeType face (see *FREETYPE-FAMILIES/FACES*): a plain TrueType `glyf' .ttf
that zpb-ttf can open.  NIL, or a file that is not there, means no fallback and
the .notdef box is drawn as before.")

(defvar *truetype-fallback-font-pathnames* nil
  "Further zpb-ttf fallback files, tried in order after
*TRUETYPE-FALLBACK-FONT-PATHNAME* when the primary face is FreeType.")

(defun truetype-fallback-fonts (port size &optional sources)
  "zpb-ttf fallback faces at SIZE for SOURCES (or the global chain), in order.
Sources that zpb-ttf cannot open (CFF/collections) are skipped."
  (loop for source in (remove-duplicates
                       (remove nil
                               (or sources
                                   (cons *truetype-fallback-font-pathname*
                                         *truetype-fallback-font-pathnames*)))
                       :test #'equal)
        for path = (%fallback-source-path source)
        when (and (probe-file path)
                  ;; ZPB-TTF cannot open OpenType collections (.ttc/.otc): it opens
                  ;; the file first and then signals "PostScript outlines not
                  ;; supported".  Retrying one per missing glyph leaked one file
                  ;; descriptor per attempt (2026-12-17: a 3277-message chat
                  ;; transcript hit the 1024 fd limit halfway through layout).
                  ;; Collections are handled by the FreeType half of the chain,
                  ;; which opens (PATH . INDEX) with the right face.
                  (not (member (pathname-type (pathname path)) '("ttc" "otc")
                               :test #'string-equal)))
          collect (or (ignore-errors
                        (ensure-truetype-font port path path size))
                      nil)))

(defun truetype-font-has-char-p (font char)
  "Whether FONT has a real glyph for CHAR."
  (zpb-ttf:glyph-exists-p char (zpb-ttf-font-loader (font-face font))))

;;; A FreeType primary may itself be a Latin-only face (the editor's UI font,
;;; Inter).  Its own fallback chain therefore has to carry the ideographs as
;;; well, and those come from the FreeType CJK faces -- the zpb-ttf fallback
;;; (DejaVu) has no CJK glyphs at all.  Both halves are tried, zpb-ttf first so
;;; the pictographs the panels draw (⚛ ⌕ ❯ ✎ ✦) keep coming from the face they
;;; always came from.

(defun configured-fallback-fonts (port size &optional sources)
  "Fallback faces for a FreeType primary at SIZE, in trial order."
  (append (truetype-fallback-fonts port size sources)
          (freetype-fallback-fonts port size sources)))

(defun fallback-font-has-char-p (font char)
  "Whether the zpb-ttf or FreeType fallback FONT has a real glyph for CHAR."
  (cond ((typep font 'freetype-font)
         (freetype-font-has-char-p font char))
        ((typep font 'cached-truetype-font)
         (truetype-font-has-char-p font char))
        (t nil)))

(defmethod font-generate-glyph :around
    (port (font freetype-font) code direction)
  "Draw CODE with a configured fallback when the FreeType primary has no glyph
for it: the panel's icon characters and emoji from the zpb-ttf face, then the
ideographs from the FreeType CJK faces.

Characters the fallbacks lack as well fall through to the primary method (the
.notdef box)."
  (multiple-value-bind (char next) (glyph-code-char code)
    (declare (ignore next))
    (let ((fallback
            (and (not (freetype-font-has-char-p font char))
                 (find-if (lambda (candidate)
                            (and (fallback-font-has-char-p candidate char)
                                 (font-glyph-drawable-p candidate char)))
                          (configured-fallback-fonts
                           port (font-size font)
                           (font-fallback-sources font))))))
      (if fallback
          (font-glyph-info fallback code direction)
          (call-next-method)))))
