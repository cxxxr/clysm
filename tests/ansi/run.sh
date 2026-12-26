#!/bin/bash
# Run the ANSI test suite (third_party/ansi-test) on Clysm.
#   tests/ansi/run.sh [CATEGORY...]
# Each category runs in its own process; if a test crashes the process (a Wasm
# trap, out of memory, or a timeout), it is recorded as CRASH and the run
# resumes with the next test.  Results go to $OUT/.
cd "$(dirname "$0")/../.." || exit 1
[ -f third_party/ansi-test/rt.lsp ] || git submodule update --init third_party/ansi-test
if [ -n "$ANSI_NATIVE" ]; then
  # (natively, docs/NATIVE.md: a program that loads the driver, whose tests
  # are evaluated, as rt evaluates them; results in build/ansi-native/)
  OUT=build/ansi-native
  mkdir -p $OUT
  if [ ! -x $OUT/load ] || [ tests/ansi/native-load.lisp -nt $OUT/load ]; then
    sbcl --script tools/build.lisp --native $OUT/load.wasm tests/ansi/native-load.lisp > $OUT/build.log 2>&1 &&
      native/build.sh -O1 $OUT/load.wasm $OUT/load >> $OUT/build.log 2>&1 || { cat $OUT/build.log; exit 1; }
  fi
  RUN="$OUT/load"
else
  OUT=build/ansi
  IMAGE=$(bin/clysm image-native) || exit 1
  NURSERY="--max-semi-space-size=${CLYSM_NURSERY_MB:-256}"   # as bin/clysm starts the image
  RUN="node $NURSERY host/run.mjs $IMAGE"
fi
CATS=${*:-"symbols eval-and-compile data-and-control-flow iteration objects conditions cons arrays hash-tables packages numbers sequences structures types-and-classes strings characters pathnames files streams printer reader system-construction environment misc"}
TIMEOUT=${ANSI_TIMEOUT:-1800}   # whole process
STALL=${ANSI_STALL:-30}          # seconds without progress before a test is considered hung
# start from a pristine sandbox
git -C third_party/ansi-test checkout -q -- sandbox 2>/dev/null
git -C third_party/ansi-test clean -qfdx sandbox 2>/dev/null
JOB_SLOT_LIBRARY=1; . tools/job-slot.sh; JOB_SLOT_LIBRARY=
JOBS=${ANSI_JOBS:-$(slot_count test)}   # categories run in parallel
mkdir -p $OUT
: > $OUT/summary.txt
run_category() {
  take_slot test
  cat=$1
  log="$OUT/$cat.log"; : > "$log"
  start=0
  while :; do
    base=$(wc -c < "$log")
    timeout "$TIMEOUT" $RUN tests/ansi/driver.lisp "$cat" "$start" >> "$log" 2>&1 &
    pid=$!
    # watchdog: kill the run when the log stops growing (a hung test) for
    # STALL seconds (IDLE counts half seconds)
    size=-1; idle=0
    while kill -0 $pid 2>/dev/null; do
      sleep 0.5
      new=$(wc -c < "$log")
      if [ "$new" = "$size" ]; then idle=$((idle + 1)); else idle=0; size=$new; fi
      if [ $idle -ge $((STALL * 2)) ] && tail -c +$((base + 1)) "$log" | grep -aq "^@@TOTAL"; then
        kill $pid 2>/dev/null; break
      fi
    done
    wait $pid 2>/dev/null
    if grep -aq "^@@DONE" "$log"; then break; fi
    # the process died: the last started test crashed
    last=$(grep -a "^@@START" "$log" | tail -1 | awk '{print $2}')
    if [ -z "$last" ] || [ "$last" -lt "$start" ]; then echo "@@LOADFAIL" >> "$log"; break; fi
    name=$(grep -a "^@@START $last " "$log" | tail -1 | cut -d' ' -f3-)
    echo "@@ $last CRASH $name" >> "$log"
    start=$((last + 1))
  done
  total=$(grep -a "^@@TOTAL" "$log" | head -1 | awk '{print $2}')
  pass=$(grep -ac "^@@ [0-9]* PASS" "$log")
  fail=$(grep -ac "^@@ [0-9]* FAIL" "$log")
  crash=$(grep -ac "^@@ [0-9]* CRASH" "$log")
  if grep -aq "^@@LOADFAIL" "$log"; then status="(load failed)"; else status=""; fi
  printf "%-24s total %5s  pass %5s  fail %5s  crash %4s %s\n" "$cat" "${total:-0}" "$pass" "$fail" "$crash" "$status" > "$OUT/$cat.sum"
}
# the streams tests use sandbox/scratch/, which the files tests create (the
# suite normally runs every category in one process, files before streams)
case " $CATS " in *" files "*) rm -f $OUT/files.sum; run_category files;; esac
running=0
for cat in $CATS; do
  [ -f "third_party/ansi-test/$cat/load.lsp" ] || { echo "no category $cat"; continue; }
  [ "$cat" = files ] && continue
  rm -f "$OUT/$cat.sum"
  run_category "$cat" &
  running=$((running + 1))
  if [ $running -ge $JOBS ]; then wait -n 2>/dev/null || wait; running=$((running - 1)); fi
done
wait
for cat in $CATS; do [ -f "$OUT/$cat.sum" ] && cat "$OUT/$cat.sum"; done | tee $OUT/summary.txt
awk '{t+=$3; p+=$5; f+=$7; c+=$9} END {printf "%-24s total %5d  pass %5d  fail %5d  crash %4d  (%.1f%%)\n", "ALL", t, p, f, c, (t ? 100*p/t : 0)}' $OUT/summary.txt | tee -a $OUT/summary.txt
# the tests create and delete files in the suite's sandbox: restore the submodule
git -C third_party/ansi-test checkout -q -- sandbox 2>/dev/null
git -C third_party/ansi-test clean -qfdx sandbox 2>/dev/null
true
