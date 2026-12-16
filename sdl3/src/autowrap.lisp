(in-package #:eikonal.clim.sdl3.ffi)

(autowrap:c-include
 '(eikonal.clim.sdl3.ffi autowrap-spec "SDL3.h")
 :accessor-package :eikonal.clim.sdl3.ffi.accessors
 :function-package :eikonal.clim.sdl3.ffi.functions
 :spec-path '(eikonal.clim.sdl3.ffi autowrap-spec)
 :exclude-sources ("/usr/lib/llvm-[^/]*/lib/clang/[^/]*/include/(?!stddef\\.h)"
                   "/usr/include/")
 :include-sources ("stdint.h"
                   "stddef.h"
                   "bits/types.h"
                   "sys/types.h"
                   "bits/stdint"
                   "machine/_types.h"
                   "SDL3")
 :exclude-definitions ("SDL_main"
                       "SDL_LogMessageV"
                       "SDL_vsnprintf"
                       "_inline$"
                       "^_mm_")
 :symbol-exceptions (("SDL_Log" . "SDL-LOGGER")
                     ("SDL_log" . "SDL-LOGN"))
 :no-accessors cl:t
 :release-p cl:t)
