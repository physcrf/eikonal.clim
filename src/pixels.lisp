(in-package #:eikonal.sdl2)

(autowrap:define-enum-from-constants (sdl-pixel-format)
  eikonal.sdl2.ffi:+sdl-pixelformat-unknown+
  eikonal.sdl2.ffi:+sdl-pixelformat-index1lsb+
  eikonal.sdl2.ffi:+sdl-pixelformat-index1msb+
  eikonal.sdl2.ffi:+sdl-pixelformat-index4lsb+
  eikonal.sdl2.ffi:+sdl-pixelformat-index4msb+
  eikonal.sdl2.ffi:+sdl-pixelformat-index8+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgb332+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgb444+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgb555+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgr555+
  eikonal.sdl2.ffi:+sdl-pixelformat-argb4444+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgba4444+
  eikonal.sdl2.ffi:+sdl-pixelformat-abgr4444+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgra4444+
  eikonal.sdl2.ffi:+sdl-pixelformat-argb1555+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgba5551+
  eikonal.sdl2.ffi:+sdl-pixelformat-abgr1555+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgra5551+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgb565+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgr565+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgb24+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgr24+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgb888+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgbx8888+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgr888+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgrx8888+
  eikonal.sdl2.ffi:+sdl-pixelformat-argb8888+
  eikonal.sdl2.ffi:+sdl-pixelformat-rgba8888+
  eikonal.sdl2.ffi:+sdl-pixelformat-abgr8888+
  eikonal.sdl2.ffi:+sdl-pixelformat-bgra8888+
  eikonal.sdl2.ffi:+sdl-pixelformat-argb2101010+
  eikonal.sdl2.ffi:+sdl-pixelformat-yv12+
  eikonal.sdl2.ffi:+sdl-pixelformat-iyuv+
  eikonal.sdl2.ffi:+sdl-pixelformat-yuy2+
  eikonal.sdl2.ffi:+sdl-pixelformat-uyvy+
  eikonal.sdl2.ffi:+sdl-pixelformat-yvyu+)

(autowrap:define-enum-from-constants (sdl-pixel-type)
  eikonal.sdl2.ffi:+sdl-pixeltype-unknown+
  eikonal.sdl2.ffi:+sdl-pixeltype-index1+
  eikonal.sdl2.ffi:+sdl-pixeltype-index4+
  eikonal.sdl2.ffi:+sdl-pixeltype-index8+
  eikonal.sdl2.ffi:+sdl-pixeltype-packed8+
  eikonal.sdl2.ffi:+sdl-pixeltype-packed16+
  eikonal.sdl2.ffi:+sdl-pixeltype-packed32+
  eikonal.sdl2.ffi:+sdl-pixeltype-arrayu8+
  eikonal.sdl2.ffi:+sdl-pixeltype-arrayu16+
  eikonal.sdl2.ffi:+sdl-pixeltype-arrayu32+
  eikonal.sdl2.ffi:+sdl-pixeltype-arrayf16+
  eikonal.sdl2.ffi:+sdl-pixeltype-arrayf32+)

(autowrap:define-enum-from-constants (sdl-bitmap-order)
  eikonal.sdl2.ffi:+sdl-bitmaporder-none+
  eikonal.sdl2.ffi:+sdl-bitmaporder-4321+
  eikonal.sdl2.ffi:+sdl-bitmaporder-1234+)

(autowrap:define-enum-from-constants (sdl-packed-order)
  eikonal.sdl2.ffi:+sdl-packedorder-none+
  eikonal.sdl2.ffi:+sdl-packedorder-xrgb+
  eikonal.sdl2.ffi:+sdl-packedorder-rgbx+
  eikonal.sdl2.ffi:+sdl-packedorder-argb+
  eikonal.sdl2.ffi:+sdl-packedorder-rgba+
  eikonal.sdl2.ffi:+sdl-packedorder-xbgr+
  eikonal.sdl2.ffi:+sdl-packedorder-bgrx+
  eikonal.sdl2.ffi:+sdl-packedorder-abgr+
  eikonal.sdl2.ffi:+sdl-packedorder-bgra+)

(autowrap:define-enum-from-constants (sdl-array-order)
  eikonal.sdl2.ffi:+sdl-arrayorder-none+
  eikonal.sdl2.ffi:+sdl-arrayorder-rgb+
  eikonal.sdl2.ffi:+sdl-arrayorder-rgba+
  eikonal.sdl2.ffi:+sdl-arrayorder-argb+
  eikonal.sdl2.ffi:+sdl-arrayorder-bgr+
  eikonal.sdl2.ffi:+sdl-arrayorder-bgra+
  eikonal.sdl2.ffi:+sdl-arrayorder-abgr+)

(autowrap:define-enum-from-constants (sdl-packed-layout)
  eikonal.sdl2.ffi:+sdl-packedlayout-none+
  eikonal.sdl2.ffi:+sdl-packedlayout-332+
  eikonal.sdl2.ffi:+sdl-packedlayout-4444+
  eikonal.sdl2.ffi:+sdl-packedlayout-1555+
  eikonal.sdl2.ffi:+sdl-packedlayout-5551+
  eikonal.sdl2.ffi:+sdl-packedlayout-565+
  eikonal.sdl2.ffi:+sdl-packedlayout-8888+
  eikonal.sdl2.ffi:+sdl-packedlayout-2101010+
  eikonal.sdl2.ffi:+sdl-packedlayout-1010102+)

(defun map-rgb (pixel-format r g b)
  (sdl-map-rgb pixel-format r g b))

(defun get-pixel-format-name (format-integer)
  "Returns the human readable name for a surface's pixel format, useful for debugging."
  (eikonal.sdl2.ffi.functions:sdl-get-pixel-format-name format-integer))
