#!/bin/sh
# native/build.sh [-O LEVEL] [-j JOBS] [-k] [--single-thread] [--profile-generate DIR | --profile-use DIR] IN.wasm OUT
# (LEVEL: CLYSM_NATIVE_OPT, or -O2; a development build can take -O1, which
# compiles in about half the time.  JOBS: CLYSM_NATIVE_JOBS, or the number
# of processors, but at most one for each GB of available memory: each cc
# of a part of about 2 MB takes up to about 1 GB)
# native/build.sh [-O LEVEL] -r      (only the translator and the runtime)
# Translates the Clysm module IN.wasm to C (native/translate.lisp), compiles
# it with the runtime (native/rt/) and links the program OUT.  The C files
# are in OUT.c/ (kept with -k).  CC names the C compiler (cc), CFLAGS more
# flags.
# On Linux, the object files of the parts are kept in a cache
# (CLYSM_NATIVE_CACHE, or ~/.cache/clysm/native; "off": none), by the hash
# of their text: the translator writes parts that do not depend on the
# numbers of the functions (CLYSM_NATIVE_STABLE=1, native/wasm-c.lisp), so
# that after a small change of the program, the next build compiles only
# the parts that changed.  The files not used for CLYSM_NATIVE_CACHE_DAYS
# (14) days are removed.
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
SINGLE_THREAD=${CLYSM_NATIVE_SINGLE_THREAD:-0}
PROFILE_MODE=
PROFILE_DIR=
while [ $# -gt 0 ]; do
  case "$1" in
    -r) RUNTIME_ONLY=1; shift ;;
    -O) OPT="-O$2"; shift 2 ;;
    -O*) OPT="$1"; shift ;;
    -j) JOBS="$2"; shift 2 ;;
    -k) KEEP=1; shift ;;
    --single-thread) SINGLE_THREAD=1; shift ;;
    --profile-generate|--profile-use)
      [ "$#" -ge 2 ] && [ -z "$PROFILE_MODE" ] || { echo "expected a single profile option and directory" >&2; exit 2; }
      PROFILE_MODE=${1#--profile-}
      if [ "$PROFILE_MODE" = generate ]; then mkdir -p "$2"; fi
      PROFILE_DIR=$(cd "$2" && pwd) || exit 1
      shift 2 ;;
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
if [ "$SINGLE_THREAD" = 1 ]; then CFLAGS="$CFLAGS -DCLYSM_SINGLE_THREAD"; fi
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
# the cache (GNU ld and LLD read aliases.ld, the names of the parts; not
# Apple's linker)
CACHE=
if [ "$(uname -s)" = Linux ] && [ "${CLYSM_NATIVE_CACHE:-}" != off ]; then
  CACHE_ROOT=${CLYSM_NATIVE_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/clysm/native}
  # (a directory for each compiler, flags and header of the runtime)
  KEY=$( { $CC --version 2>&1; echo "$FLAGS"; cat "$RT"/*.h; } | cksum | cut -d' ' -f1)
  CACHE=$CACHE_ROOT/$KEY
  mkdir -p "$CACHE" || CACHE=
fi
if [ -n "$CACHE" ]; then export CLYSM_NATIVE_STABLE=1; fi
sbcl --dynamic-space-size "${CLYSM_TRANSLATE_HEAP_MB:-8192}" --script "$ROOT/native/translate.lisp" "$IN" "$DIR" > "$DIR/translate.log" 2>&1 || { cat "$DIR/translate.log" >&2; exit 1; }
unset CLYSM_NATIVE_STABLE
cd "$DIR"
# the largest files first, so that a large one does not start last; the
# code that runs once at -O0, where optimizing it takes long and gains
# little: the initializers of the globals and the cold files
# (native/wasm-c.lisp: huge functions without loops).  (For Clairn's tests,
# the globals take 90 s of CPU at -O0 and 340 s at -O2, and at -O0 the
# program starts in 6 ms more, of 75.)
# (with the cache: a part's object file is CACHE/HASH-LEVEL.o, HASH that of
# its text and module.h)
export CC OPT FLAGS RT CACHE PROFILE_MODE PROFILE_DIR
[ -z "$CACHE" ] || MODULE_SUM=$(sha256sum < module.h | cut -c1-16)
export MODULE_SUM
ls -S *.c | xargs -P "$JOBS" -I{} sh -c '
  case "$1" in cold-*|globals-*) o=-O0 ;; *) o=$OPT ;; esac
  case "$1" in part-*.c)
    if [ -n "$PROFILE_MODE" ]; then
      # Counters for each generated translation unit. Keep their names
      # independent of the executable name and bypass the object cache.
      if [ "$PROFILE_MODE" = generate ]; then
        set -- "$1" "-fprofile-generate=$PROFILE_DIR"
      else
        [ -s "$PROFILE_DIR/$1.gcda" ] || { echo "missing profile for $1 in $PROFILE_DIR" >&2; exit 1; }
        set -- "$1" "-fprofile-use=$PROFILE_DIR" -fprofile-partial-training -fprofile-correction
      fi
      $CC $o $FLAGS "-fprofile-prefix-path=$PWD" -I"$RT" -c "$@" -o "$1.o"
      exit $?
    fi ;;
  esac
  c=
  case "$1" in part-*|cold-*)
    if [ -n "$CACHE" ]; then
      c=$CACHE/$(sha256sum < "$1" | cut -c1-32)-$MODULE_SUM$o.o
      if [ -f "$c" ] && cp "$c" "$1.o" 2>/dev/null; then touch "$c"; echo "$1" >> cached.txt; exit 0; fi
    fi ;;
  esac
  $CC $o $FLAGS -I"$RT" -c "$1" -o "$1.o" || exit 1
  if [ -n "$c" ]; then cp "$1.o" "$c.tmp$$" && mv "$c.tmp$$" "$c" || rm -f "$c.tmp$$"; fi' sh {}
if [ -n "$CACHE" ]; then
  echo "native/build.sh: $(cat cached.txt 2>/dev/null | wc -l | tr -d " ") of $(ls part-*.c cold-*.c | wc -l | tr -d " ") parts from the cache ($CACHE)" >&2
  find "$CACHE_ROOT" -type f -name "*.o" -mtime +"${CLYSM_NATIVE_CACHE_DAYS:-14}" -exec rm -f {} + 2>/dev/null || true
fi
cd - > /dev/null
PROFILE_LIB=
[ "$PROFILE_MODE" != generate ] || PROFILE_LIB=-lgcov
set --
if [ -f "$DIR/aliases.ld" ]; then set -- -Xlinker -T -Xlinker "$DIR/aliases.ld"; fi
$CC -o "$OUT" "$DIR"/*.o "$@" "$RTO/gc.o" "$RTO/rt.o" "$RTO/host.o" "$RTO/posix.o" "$RTO/process.o" "$RTO/net.o" "$RTO/coro.o" "$RTO/os.o" $PROFILE_LIB -lm -lpthread $( [ "$(uname -s)" = Linux ] && echo -ldl )
# (the names of the parts, a tenth of the executable: the functions keep
# their names wN, names.txt)
if [ -f "$DIR/aliases.ld" ] && command -v objcopy > /dev/null; then
  objcopy --wildcard --strip-symbol='p[0-9a-f]*_[fgr][0-9]*' "$OUT"
fi
[ -n "$KEEP" ] || rm -rf "$DIR"
