#!/bin/sh
# The programs of tests/native, built with `clysm build --target native`
# (docs/NATIVE.md) and run: each prints what its NAME.expected has.  The
# line ";;; build: ARGS" of a file gives the arguments of the build (before
# the file itself), the line ";;; run: ARGS" the arguments of the program;
# a file with the line ";;; network" needs the network and runs only with
# CLYSM_TEST_NETWORK=1.
#   tests/native/run.sh [FILE...]
cd "$(dirname "$0")/../.." || exit 1
mkdir -p build/tests-native
pass=0; fail=0; failed=""
for f in ${@:-tests/native/*.lisp}; do
  name=$(basename "$f" .lisp)
  if grep -qx ';;; network' "$f" && [ "$CLYSM_TEST_NETWORK" != 1 ]; then
    echo "(skipped $name: CLYSM_TEST_NETWORK=1 runs it)"; continue
  fi
  args=$(sed -n 's/^;;; build: //p' "$f" | head -1)
  runargs=$(sed -n 's/^;;; run: //p' "$f" | head -1)
  out=build/tests-native/$name
  rm -f "$out" "$out.out"
  # (ARGS is split into words: a form in it has no spaces of its own; so
  # are the arguments of the program)
  # shellcheck disable=SC2086
  if bin/clysm build --target native $args -o "$out" "$f" > "$out.log" 2>&1 \
     && timeout 60 "$out" $runargs > "$out.out" 2> "$out.err" \
     && cmp -s "tests/native/$name.expected" "$out.out"; then
    pass=$((pass + 1))
  else
    echo "FAIL $name"; tail -5 "$out.log"; [ -f "$out.out" ] && diff "tests/native/$name.expected" "$out.out" | head -20
    fail=$((fail + 1)); failed="$failed $name"
  fi
done
# the stack is only reserved: a program starts on a machine with less memory
# than its stack (CLYSM_STACK_MB)
if [ -r /proc/meminfo ] && [ -x build/tests-native/env-exit ]; then
  mb=$(awk '/^(MemTotal|SwapTotal):/ { kb += $2 } END { print int(kb / 1024) * 2 }' /proc/meminfo)
  if CLYSM_STACK_MB=$mb timeout 60 build/tests-native/env-exit 2>&1 | grep -q "^clysm:"; then
    echo "FAIL stack-reserved ($mb MB)"; fail=$((fail + 1)); failed="$failed stack-reserved"
  else
    pass=$((pass + 1))
  fi
fi
# --preinit-through, an option of tools/build.lisp (tests/native/preinit-through/)
if [ $# -eq 0 ]; then
  d=tests/native/preinit-through; out=build/tests-native/preinit-through
  rm -f "$out" "$out.wasm"
  if sbcl --script tools/build.lisp --native --shake --preinit-through $d/defs.lisp "$out.wasm" $d/defs.lisp $d/main.lisp > "$out.log" 2>&1 \
     && native/build.sh "$out.wasm" "$out" >> "$out.log" 2>&1 \
     && [ "$(CLYSM_THREAD_STACK_MB=32 timeout 60 "$out" one)" = ':WHEN-COMPILING 16 ("one")' ]; then
    pass=$((pass + 1))
  else
    echo "FAIL preinit-through"; tail -5 "$out.log"
    fail=$((fail + 1)); failed="$failed preinit-through"
  fi
fi
echo "native programs: passed: $pass  failed: $fail"
[ $fail -eq 0 ]
