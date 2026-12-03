#!/bin/sh
# native/build.sh [-O LEVEL] [-j JOBS] [-k] IN.wasm OUT
# (LEVEL: CLYSM_NATIVE_OPT, or -O2; a development build can take -O1, which
# compiles in about half the time.  JOBS: CLYSM_NATIVE_JOBS, or the number
# of processors, but at most one for each GB of available memory: each cc
# of a part of about 2 MB takes up to about 1 GB)
# native/build.sh [-O LEVEL] -r      (only the translator and the runtime)
# Translates the Clysm module IN.wasm to C (native/translate.lisp), compiles
# it with the runtime (native/rt/) and links the program OUT.  The C files
# are in OUT.c/ (kept with -k).  CC names the C compiler (cc), CFLAGS more
# flags.
set -e
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
RT="$ROOT/native/rt"
OPT=${CLYSM_NATIVE_OPT:--O2}; KEEP=
JOBS=$CLYSM_NATIVE_JOBS
if [ -z "$JOBS" ]; then
  JOBS=$(nproc 2>/dev/null || echo 4)
  # (only Linux has /proc/meminfo; elsewhere awk fails, which set -e must not
  # take for a failure of the build)
  MEM=$(awk '/^MemAvailable:/ { print int($2 / 1048576) }' /proc/meminfo 2>/dev/null || true)
  if [ -n "$MEM" ] && [ "$MEM" -lt "$JOBS" ]; then JOBS=$((MEM > 1 ? MEM : 1)); fi
fi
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
# the largest files first, so that a large one does not start last; the
# code that runs once at -O0, where optimizing it takes long and gains
# little: the initializers of the globals and the cold files
# (native/wasm-c.lisp: huge functions without loops).  (For Clairn's tests,
# the globals take 90 s of CPU at -O0 and 340 s at -O2, and at -O0 the
# program starts in 6 ms more, of 75.)
export CC OPT FLAGS RT
ls -S *.c | xargs -P "$JOBS" -I{} sh -c 'case "$1" in cold-*|globals-*) o=-O0 ;; *) o=$OPT ;; esac; exec $CC $o $FLAGS -I"$RT" -c "$1" -o "$1.o"' sh {}
cd - > /dev/null
$CC -o "$OUT" "$DIR"/*.o "$RTO/gc.o" "$RTO/rt.o" "$RTO/host.o" "$RTO/posix.o" "$RTO/process.o" "$RTO/net.o" "$RTO/coro.o" "$RTO/os.o" -lm -lpthread $( [ "$(uname -s)" = Linux ] && echo -ldl )
[ -n "$KEEP" ] || rm -rf "$DIR"
