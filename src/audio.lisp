(in-package :eikonal.sdl2)

;; A start to the SDL2 audio interface.

;; These are #defines, but really should have been enums....

(autowrap:define-enum-from-constants (sdl-audio-mask)
  eikonal.sdl2.ffi:+sdl-audio-mask-bitsize+
  eikonal.sdl2.ffi:+sdl-audio-mask-datatype+
  eikonal.sdl2.ffi:+sdl-audio-mask-endian+
  eikonal.sdl2.ffi:+sdl-audio-mask-signed+)

(autowrap:define-enum-from-constants (sdl-audio)
  eikonal.sdl2.ffi:+audio-u8+
  eikonal.sdl2.ffi:+audio-s8+
  eikonal.sdl2.ffi:+audio-u16lsb+
  eikonal.sdl2.ffi:+audio-s16lsb+
  eikonal.sdl2.ffi:+audio-u16msb+
  eikonal.sdl2.ffi:+audio-s16msb+
  eikonal.sdl2.ffi:+audio-u16+
  eikonal.sdl2.ffi:+audio-s16+
  eikonal.sdl2.ffi:+audio-s32lsb+
  eikonal.sdl2.ffi:+audio-s32msb+
  eikonal.sdl2.ffi:+audio-s32+
  eikonal.sdl2.ffi:+audio-f32lsb+
  eikonal.sdl2.ffi:+audio-f32msb+
  eikonal.sdl2.ffi:+audio-f32+
  eikonal.sdl2.ffi:+audio-u16sys+
  eikonal.sdl2.ffi:+audio-s16sys+
  eikonal.sdl2.ffi:+audio-s32sys+
  eikonal.sdl2.ffi:+audio-f32sys+)

(autowrap:define-enum-from-constants (sdl-audio-allow)
  eikonal.sdl2.ffi:+sdl-audio-allow-frequency-change+
  eikonal.sdl2.ffi:+sdl-audio-allow-format-change+
  eikonal.sdl2.ffi:+sdl-audio-allow-channels-change+
  eikonal.sdl2.ffi:+sdl-audio-allow-any-change+)


(defun audio-bitsize (x)
  (logand x (enum-value 'sdl-audio-mask :bitsize)))

(defun audio-float-p (x)
  (logand x (enum-value 'sdl-audio-mask :datatype)))

(defun audio-big-endian-p (x)
  (logand x (enum-value 'sdl-audio-mask :endian)))

(defun audio-signed-p (x)
  (logand x (enum-value 'sdl-audio-mask :signed)))

(defun audio-int-p (x)
  (not (audio-float-p x)))

(defun audio-little-endian-p (x)
  (not (audio-big-endian-p x)))

(defun audio-unsigned-p (x)
  (not (audio-signed-p x)))

;; TODO, everything else. :)
