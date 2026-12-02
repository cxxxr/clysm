#!/bin/sh
# native/build.sh [-O LEVEL] [-j JOBS] [-k] IN.wasm OUT
# (JOBS: CLYSM_NATIVE_JOBS, or the number of processors; each cc of a large
# program takes a few GB, so a machine with little memory to spare sets it lower)
# native/build.sh [-O LEVEL] -r      (only the translator and the runtime)
# Translates the Clysm module IN.wasm to C (native/translate.lisp), compiles
# it with the runtime (native/rt/) and links the program OUT.  The C files
# are in OUT.c/ (kept with -k).  CC names the C compiler (cc), CFLAGS more
# flags.
set -e
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
RT="$ROOT/native/rt"
OPT=-O2; JOBS=${CLYSM_NATIVE_JOBS:-$(nproc 2>/dev/null || echo 4)}; KEEP=
RUNTIME_ONLY=
while [ $# -gt 0 ]; do
  case "$1" in
    -r) RUNTIME_ONLY=1; shift ;;
    -O) OPT="-O$2"; shift 2 ;;
    -O*) OPT="$1"; shift ;;
    -j) JOBS="$2"; shift 2 ;;
    -k) KEEP=1; shift ;;
    *) break ;;
  esac
done
IN="$1"; OUT="$2"
CC=${CC:-cc}
# (-pipe: the assembler reads the compiler's output from a pipe, not from a
# file of tens of megabytes in /tmp for each part)
FLAGS="-pipe -fno-strict-aliasing -fwrapv -w"
# GCC folds identical functions into one (-fipa-icf): the other becomes a
# call of it, and a musttail call (RT_MUSTTAIL) in them is then refused
# ("cannot tail-call: call and return value are different", GCC 15)
if $CC --version 2>/dev/null | grep -q "Free Software Foundation"; then
  FLAGS="$FLAGS -fno-ipa-icf"
fi
FLAGS="$FLAGS $CFLAGS"
# the runtime, compiled once for each compiler and CFLAGS
RTO="$ROOT/build/native-rt/$(basename "$CC")-$(printf '%s' "$CFLAGS" | cksum | cut -d' ' -f1)"
mkdir -p "$RTO"
for f in gc rt host posix process net coro os; do
  if [ ! -f "$RTO/$f.o" ] || [ "$RT/$f.c" -nt "$RTO/$f.o" ] || [ "$RT/clysm-rt.h" -nt "$RTO/$f.o" ]; then
    $CC -O2 -g $FLAGS -I"$RT" -c "$RT/$f.c" -o "$RTO/$f.o.tmp$$" && mv "$RTO/$f.o.tmp$$" "$RTO/$f.o" || exit 1
  fi
done
if [ -n "$RUNTIME_ONLY" ]; then sbcl --script "$ROOT/native/translate.lisp"; exit; fi
DIR="$OUT.c"
rm -rf "$DIR"; mkdir -p "$DIR"
sbcl --dynamic-space-size "${CLYSM_TRANSLATE_HEAP_MB:-8192}" --script "$ROOT/native/translate.lisp" "$IN" "$DIR" > "$DIR/translate.log" 2>&1 || { cat "$DIR/translate.log" >&2; exit 1; }
cd "$DIR"
ls *.c | xargs -P "$JOBS" -I{} $CC $OPT $FLAGS -I"$RT" -c {} -o {}.o
cd - > /dev/null
$CC -o "$OUT" "$DIR"/*.o "$RTO/gc.o" "$RTO/rt.o" "$RTO/host.o" "$RTO/posix.o" "$RTO/process.o" "$RTO/net.o" "$RTO/coro.o" "$RTO/os.o" -lm -lpthread $( [ "$(uname -s)" = Linux ] && echo -ldl )
[ -n "$KEEP" ] || rm -rf "$DIR"
