;;;; Font extension tests: fontconfig face cache and FreeType face registry.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.fonts
  :in :eikonal.clim)

(defmacro with-preserved-fontconfig-face-cache (&body body)
  (let ((saved (gensym "CACHE")))
    `(let ((,saved (eikonal.clim.truetype:fontconfig-face-cache-entries)))
       (unwind-protect (progn ,@body)
         (eikonal.clim.truetype:clear-fontconfig-face-cache)
         (dolist (entry ,saved)
           (eikonal.clim.truetype:fontconfig-face-cache-store
            (first entry) (second entry) (third entry)))))))

(defun font-test-path (name)
  (merge-pathnames
   (format nil "clim-font-~a-~a.ttf" name (gensym))
   (uiop:temporary-directory)))

(defun make-font-test-file (path)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :if-does-not-exist :create)
    (write-string "font-test" out))
  path)

(defun face-entry (key)
  (assoc key eikonal.clim.truetype:*freetype-families/faces* :test #'equal))

(test fontconfig-face-cache.store-and-lookup
  "A stored face entry is returned without asking fc-match, with its index."
  (with-preserved-fontconfig-face-cache
    (let* ((query (format nil "CLIM-FONT-TEST-~a" (gensym)))
           (path (make-font-test-file (font-test-path "cache"))))
      (unwind-protect
           (progn
             (eikonal.clim.truetype:fontconfig-face-cache-store query path 7)
             (multiple-value-bind (got-path got-index)
                 (eikonal.clim.truetype:find-fontconfig-face query)
               (is (equal path got-path))
               (is (= 7 got-index)))
             (is (find query
                       (eikonal.clim.truetype:fontconfig-face-cache-entries)
                       :key #'first :test #'string=)))
        (uiop:delete-file-if-exists path)))))

(test fontconfig-face-cache.write-hook
  "A successful query calls the application's persistence hook."
  (with-preserved-fontconfig-face-cache
    (let* ((query (format nil "CLIM-FONT-HOOK-~a" (gensym)))
           (old-hook eikonal.clim.truetype:*fontconfig-face-cache-write-hook*)
           (calls 0))
      (setf eikonal.clim.truetype:*fontconfig-face-cache-write-hook*
            (lambda () (incf calls)))
      (unwind-protect
           (multiple-value-bind (path index)
               (eikonal.clim.truetype:find-fontconfig-face query)
             (declare (ignore index))
             (if path
                 (is (= 1 calls))
                 (is (zerop calls))))
        (setf eikonal.clim.truetype:*fontconfig-face-cache-write-hook*
              old-hook)))))

(test font-face.register-and-unregister
  "Registering the same face key replaces it in place; unregister removes it."
  (let* ((key (list :clim-test-face :roman))
         (before (length eikonal.clim.truetype:*freetype-families/faces*))
         (path1 (make-font-test-file (font-test-path "face1")))
         (path2 (make-font-test-file (font-test-path "face2"))))
    (unwind-protect
         (progn
           (eikonal.clim.truetype:register-font-face key path1 2)
           (let ((entry (face-entry key)))
             (is (equal path1 (getf (cdr entry) :path)))
             (is (= 2 (getf (cdr entry) :index))))
           (eikonal.clim.truetype:register-font-face key path2 5)
           (let ((matches (count key
                                 eikonal.clim.truetype:*freetype-families/faces*
                                 :key #'car :test #'equal)))
             (is (= 1 matches))
             (is (= (1+ before)
                    (length eikonal.clim.truetype:*freetype-families/faces*))))
           (eikonal.clim.truetype:unregister-font-face key)
           (is (null (face-entry key))))
      (eikonal.clim.truetype:unregister-font-face key)
      (uiop:delete-file-if-exists path1)
      (uiop:delete-file-if-exists path2))))

(test font-family.install-and-italic-fallback
  "Installing a family seeds all face spellings; missing italic uses bold."
  (with-preserved-fontconfig-face-cache
    (let* ((family (format nil "CLIM-FONT-FAMILY-TEST-~a" (gensym)))
           (regular (make-font-test-file (font-test-path "regular")))
           (bold (make-font-test-file (font-test-path "bold")))
           (key :clim-test-installed-family)
           (queries (list family
                          (format nil "~a:weight=bold" family)
                          (format nil "~a:style=Italic" family)
                          (format nil "~a:style=Bold Italic" family))))
      (unwind-protect
           (progn
             ;; Italic and bold-italic queries fall back to regular.
             (eikonal.clim.truetype:fontconfig-face-cache-store
              (first queries) regular 2)
             (eikonal.clim.truetype:fontconfig-face-cache-store
              (second queries) bold 1)
             (eikonal.clim.truetype:fontconfig-face-cache-store
              (third queries) regular 2)
             (eikonal.clim.truetype:fontconfig-face-cache-store
              (fourth queries) regular 2)
             (is (= 2 (eikonal.clim.truetype:install-font-family key family)))
             (is (equal regular
                        (getf (cdr (face-entry (list key :roman))) :path)))
             (is (equal bold
                        (getf (cdr (face-entry (list key :bold))) :path)))
             ;; Bold-italic fell back to regular, so it keeps bold instead.
             (let ((entry (face-entry (list key :bold-italic))))
               (is (equal bold (getf (cdr entry) :path)))
               (is (= 1 (getf (cdr entry) :index))))
             (dolist (face '((:bold :italic) (:italic :bold)))
               (is (equal bold
                          (getf (cdr (face-entry (list key face))) :path))))
             (eikonal.clim.truetype:uninstall-font-family key)
             (dolist (face '(:roman :bold :italic :bold-italic
                             (:bold :italic) (:italic :bold)))
               (is (null (face-entry (list key face))))))
        (eikonal.clim.truetype:uninstall-font-family key)
        (uiop:delete-file-if-exists regular)
        (uiop:delete-file-if-exists bold)))))
