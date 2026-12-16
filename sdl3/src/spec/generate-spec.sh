#!/bin/sh
# Regenerate the SDL3 spec for one architecture.
# Usage: generate-spec.sh [arch], default x86_64-pc-linux-gnu.
set -eu

arch=${1:-x86_64-pc-linux-gnu}
here=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
c2ffi=${C2FFI:-c2ffi}
gen="$here/.specgen"
rm -rf "$gen"
mkdir -p "$gen"
trap 'rm -rf "$gen"' EXIT

"$c2ffi" "$here/SDL3.h" -D null -M "$gen/macros.h" -A "$arch" >/dev/null
grep -E '__c2ffi_(SDLK_|SDL_(BUTTON_|KMOD_|WINDOW_|INIT_|BLENDMODE_|TOUCH_|MOUSEWHEEL_|MAJOR_VERSION|MINOR_VERSION|MICRO_VERSION))' \
     "$gen/macros.h" > "$gen/macros-sdl.h"
printf '#include "%s"\n#include "%s"\n' "$here/SDL3.h" "$gen/macros-sdl.h" > "$gen/all.c"
"$c2ffi" "$gen/all.c" --lang c --output "$here/SDL3.$arch.spec" \
  -A "$arch" --error-limit=0
