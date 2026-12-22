;;;; CL3.1 theme registry and token fallback tests.

(cl:in-package #:eikonal.clim.tests)

(def-suite* :eikonal.clim.themes
  :in :eikonal.clim)

(test theme.registry-and-token-fallback
  "A theme can be registered and queried; missing tokens fall back to light."
  (let* ((accent (make-rgb-color .70 .20 .30))
         (theme (define-theme :clim-test-theme :accent accent)))
    (is (theme-p theme))
    (is (eq theme (find-theme :clim-test-theme)))
    (is (equal accent (theme-value theme :accent)))
    (is (equal (theme-value (find-theme :light) :surface)
               (theme-value theme :surface)))
    (is (eq :fallback (theme-value theme :no-such-token :fallback)))))

(test theme.missing-name-is-an-error
  "Looking up an unknown theme name signals an error."
  (signals error (find-theme :no-such-clim-theme)))

(test theme.dark-and-contrast-are-registered
  "Dark and contrast themes carry their own tokens."
  (let ((light (find-theme :light))
        (dark (find-theme :dark))
        (contrast (find-theme :contrast)))
    (is (theme-p dark))
    (is (theme-p contrast))
    (is (not (equal (theme-value light :surface)
                    (theme-value dark :surface))))
    (is (not (equal (theme-value light :text)
                    (theme-value contrast :text))))))
