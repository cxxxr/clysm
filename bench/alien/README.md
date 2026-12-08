# alien native checker benchmark

[Issue 184](https://github.com/cxxxr/clysm/issues/184) compares the wall time
and verdicts of the alien Lean checker on single-threaded SBCL and Clysm.
The latest completed three-input comparison is in
[the large-run discard comparison](#full-large-run-discard-and-single-fill-comparison).
The individual runs include per-process peak RSS and both phase times.

Use a clean checkout of [tani/alien](https://github.com/tani/alien) at
`13cd627417c91985ff593a705c3945602a09f19d` for each compiler.
Build the reference executable in the clean alien checkout with its original
Makefile. Set `SBCL_2610` to the SBCL 2.6.10 runtime built with arena support,
and `SBCL_2610_HOME` to its matching core directory.

```sh
SBCL_HOME="$SBCL_2610_HOME" GC_THREADS=0 make build SBCL="$SBCL_2610"
SBCL_ALIEN="$PWD/build/alien"
```

In the separate Clysm checkout of alien, set `CLYSM` to the absolute path
of the Clysm repository and run

```sh
git apply "$CLYSM/bench/alien/13cd627.patch"
"$CLYSM/bin/clysm" build --target native --asdf --asd "$PWD/alien.asd" \
  --system alien --main alien/src/cli/main:toplevel -o "$PWD/alien-native"
CLYSM_HEAP_GB=26 /usr/bin/time -f '%e %M' ./alien-native /path/to/mathlib.ndjson
```

The patch includes the single-threaded compatibility port and connects its
allocation counter to the native runtime. The checker uses process-wide
allocated bytes since its last worker reset as an estimate for its existing
arena budget. Memory is reclaimed by the GC. Compare the declaration counts,
failed checks and exit status as well as elapsed time and peak RSS.

## Measurements

Single-threaded wall time on an AMD Ryzen AI Max+ 395, with Lean 4.36.0
exports and SBCL 2.6.10 (`GC_THREADS=0`). The Init and Std times below are
medians of three interleaved runs pinned to the same core. Both Clysm
builds used the original compatibility port for this comparison.

| Export | Clysm at `77a99ea` | Optimized Clysm | SBCL |
| --- | ---: | ---: | ---: |
| Init | 37.36 s | 21.16 s | 5.09 s |
| Std | 72.79 s | 37.75 s | 8.74 s |

With the allocation counter enabled as in the patch above, one Mathlib
run took 962.12 s and 22.20 GiB peak RSS. SBCL took 113.65 s and 10.66 GiB.
Both checked all 721,845 declarations (739,167 constants), with zero
failures. The patched Clysm checker and SBCL also accepted all 140 valid
small tests and rejected all 98 invalid ones.

For a paired comparison on Linux, run the following from the Clysm tree
with Python 3.11 or later. Set `SBCL_HOME` if required by the SBCL binary.
The output directory must be new. Each run records the full checker log,
elapsed wall time and peak RSS. The report includes the hashes of the
executables and inputs, the base revision and the Clysm source diff.
Match the source tree to the binary before running.

```sh
CLYSM_HEAP_GB=26 python3 bench/alien/measure.py \
  --clysm /path/to/alien-native --sbcl /path/to/original/alien/build/alien \
  --exports /path/to/alien-bench/exports --cpu 10 --runs 3 --output /path/to/run
```

To reproduce the GC snapshot experiment, apply `snapshot.patch` after
`13cd627.patch` before building the native checker. The extra port patch
connects the existing checking headroom request and worker arena rewind
to the Clysm runtime. At the start of checking, it records the reachable
imported environment. At each rewind, the GC traces escaping references
before reclaiming temporary objects. The kernel and import parser are
identical in the two ports.
Pass `--snapshot-port` to the timing harness when measuring that build so
the report records both applied patches.

The Linux timing harness watches for the first open of the input file and
timestamps receipt of the checker summary using the monotonic clock. Keep
other readers off the measured file until the run finishes. This interval
includes the transition between loading and checking. Both time boundaries
have operating-system notification and scheduling latency. The report also
records process wall time from GNU time, peak RSS in KiB, and the checker's
two separately reported phase times.

## Intermediate results for GC snapshots and unsigned arithmetic

The `bitwords` build combines the explicit snapshot and nursery hooks,
batched marking, unsigned machine-word locals, arithmetic-tree lowering,
and bitwise operations on 64-bit inputs. Development timings used CPU 12
for Init and Std and CPU 10 for Mathlib, with each SBCL comparison on the
same CPU as Clysm. Other compiler and diagnostic work ran on other cores.
Individual process wall times, import/check reports, and peak RSS are in
[intermediate.tsv](intermediate.tsv).

| Export | Clysm wall | SBCL wall | Clysm peak RSS | SBCL peak RSS | Runs per checker |
| --- | ---: | ---: | ---: | ---: | ---: |
| Init | 21.61 s | 11.43 s | 2,840,476 KiB | 2,621,860 KiB | 3 |
| Std | 25.49 s | 12.78 s | 3,318,752 KiB | 2,939,968 KiB | 3 |
| Mathlib | 356.58 s | 115.93 s | 12,971,916 KiB | 11,228,324 KiB | 1 |

Times and RSS for Init and Std are medians. Both Mathlib runs checked
721,845 declarations (739,167 constants) with zero failures. A separate
CPU sampling run of the Clysm build reported 50.55 s for import and
243.32 s for checking. Sampling switched phases on the import summary.
The printed phase times exclude the snapshot between them.

During checking, tracing and mark-stack insertion fell from 32.7% of CPU
samples to 9.6%. EVAL-OPEN-APP, MK-APP, and INFER-APP-LONG-SPINE accounted
for 35.2% together on the updated build. During import, FAST-LINES accounted
for 28.3%, tracing and mark-stack insertion for 30.1%, and finding the next
free run for 3.1% (previously 17.9%). These are shares of sampled CPU time.

The Clysm base revision for this series was
`77a99eaa3657629e16c02e96d35243d84f484770` plus the native/runtime/compiler
changes in progress. The SHA-256 of the measured `bitwords` executable is
`ff36053831bbe7cefc2ee93fd6a6716b433835ebf27d8a28548cf6f476450b4f`.
The original SBCL executable at alien `13cd627` had SHA-256
`9cffaeebeabcc954d6c12a895f2ee92e4ae047b69d3e27ca548a3f0661e6b7e9`.

## Serial comparison with unsigned structure slots

Local revision `0494457db3651662868f485fc06dadc78e99f0dc` pins the Clysm
compiler and runtime used here and includes both alien port patches. This
build adds unsigned 64-bit structure fields and bounded low-word extraction
from bignums to the preceding experiment. A serial comparison pinned both
checkers to CPU 10, with three alternating rounds. No other benchmark or
compiler jobs ran during the series. Times are medians from input open to
verdict summary, including the GC snapshot. RSS values are median process
peaks. The same binaries subsequently ran Mathlib once each on the same core.
See [the individual observations](serial-unsigned.tsv).

| Export | Clysm | SBCL 2.6.10 | Clysm RSS | SBCL RSS |
| --- | ---: | ---: | ---: | ---: |
| Init | 10.864 s | 5.020 s | 2,852,192 KiB | 2,623,504 KiB |
| Std | 18.920 s | 8.643 s | 3,308,084 KiB | 2,941,836 KiB |
| Mathlib (single pair) | 312.418 s | 111.251 s | 12,811,280 KiB | 11,237,024 KiB |

Reproduce this series with the build commands above on the pinned revision,
using the original SBCL binary and adding `--snapshot-port --inputs init std`
to the timing command. For a repeated Mathlib series, use `--snapshot-port
--inputs mathlib --runs 3` with a fresh output directory. In the single
Mathlib pair, Clysm reported 33.24 s importing and 273.28 s checking, and
SBCL reported 8.47 s and 102.78 s. Both checked 721,845 declarations
(739,167 constants) with zero failures.

The same Clysm executable accepted all 140 valid Arena inputs and returned
the checker's rejection status on all 98 invalid inputs. To repeat these
verdict checks on a Linux checkout of the smalltests corpus, set `checker`
to the absolute native executable path and `arena` to the smalltests directory.

```sh
python3 - "$checker" "$arena" <<'PYTHON'
import os
from pathlib import Path
import subprocess
import sys

checker, arena = map(Path, sys.argv[1:])
env = {**os.environ, "CLYSM_HEAP_GB": "26", "GC_THREADS": "0"}
for group, count, expected in [("good", 140, 0), ("bad", 98, 1)]:
    paths = sorted((arena / group).rglob("*.ndjson"))
    if len(paths) != count:
        sys.exit(f"{group}: found {len(paths)} inputs, expected {count}")
    for path in paths:
        status = subprocess.run([checker.resolve(), path], env=env).returncode
        if status != expected:
            sys.exit(f"{path}: exit {status}, expected {expected}")
    print(f"{group}: {count}/{count}", flush=True)
PYTHON
```

## Isolated 64-bit integer conversion experiment

The native translator can inline a short helper into other C translation
units. Revision `78c50a8d5722a6bcb9bfb6c5c6247bd2cbcecc74` splits the
arbitrary-precision limb case out of the signed unboxing helper and
constructs nonnegative boxed integers directly in the unsigned boxing
helper. Its parent `90564ae4e312135005e90ff1f7a066a869a62d9c` is the
control. Both use the same alien port. On three complete Init checks per
binary on CPU 10, median reported import fell from 1.88 s to 1.77 s.
Median checking times were 8.73 s and 8.75 s, and the whole-process time
ranges overlapped. The experiment passed 155 compiler cases and two native
wide-integer cases. See [the six measurements](word-box-init.tsv).

Revision `a7545863a14ac9f50d0bf9db50e85693424b7ee7` takes a different
approach on the same parent (`90564ae4`). When a safety-zero THE declaration
bounds the result of integer ring arithmetic to a machine word, the
compiler computes only that word. The inputs and intermediate mathematical
results can exceed 64 bits. In three alternating full Init runs, median
import time was 1.62 s versus 1.87 s, check time was 8.67 s versus 8.71 s,
and whole-process wall time was 10.66 s versus 10.94 s. The unsigned
conversion and trusted arithmetic experiments above are independent.
See [the individual trusted-arithmetic runs](trusted-word-init.tsv).

A separate GC experiment prefetched mark words before tracing references.
On a full Mathlib import followed by checking one declaration, median import
was 32.57 s versus 32.73 s for the same generated code with the original
marker. The observed ranges overlap. The experiment did not establish a
speedup on the full checker. See [the individual import runs](bitmap-import.tsv).

A GCC profile-guided pilot trained on the separate 36 valid Arena
performance cases. It rebuilt the four translation units containing
FAST-LINES, EVAL-OPEN-APP, MK-APP and INFER-APP-LONG-SPINE, keeping
the remaining objects and the runtime identical. The control in this
experiment includes branch hints. On Init, median checking time went
from 8.64 s to 8.11 s, and process wall time from 10.82 s to 10.26 s.
The pilot uses three complete checks per build. See [all six timings](pgo-parts-init.tsv).

To train all generated program translation units on the same independent
training corpus, use the profile options in local native builder revision
`1e4ddc3d87474d7f636c527c91250dab9b24376b`. The Wasm input is the native
target module emitted when building alien. The benchmark corpus includes
the smalltests directory alongside the Lean exports.

```sh
native/build.sh --profile-generate "$PWD/alien-profile" alien-native.wasm alien-train
for input in ../alien-bench/smalltests/good/perf/*.ndjson; do
  GC_THREADS=0 CLYSM_HEAP_GB=26 taskset -c 10 ./alien-train "$input" || exit 1
done
native/build.sh --profile-use "$PWD/alien-profile" alien-native.wasm alien-pgo
```

Passing unsigned 64-bit arguments and return values in machine registers
was tested separately in revision `a5fa8aae688a4d4a6c8b3f498d56e76e6f458055`.
The median input-open to summary interval for its parent and candidate
was 11.180 and 10.810 s for Init, and 18.333 and 18.373 s for Std.
The Init ranges overlap and Std showed no gain. The main compiler keeps
the previous calling convention. See [all 18 timings, including the separate
16 KiB allocator trial](raw-words.tsv).

## Full-program profile-guided native build

On Clysm `1e4ddc3d87474d7f636c527c91250dab9b24376b`, GCC 15.2.0
used profiles from the 36 Arena training cases for all 31 generated program
translation units. The native Wasm module had SHA-256
`6fd1c0a241598fb1fc964f0e92b28152d2adcf988307f64a87dd7fbaaa16e918`.
The executable accepted all 140 valid Arena inputs and rejected all 98
invalid inputs. The comparison used the original arena-enabled checker
on SBCL 2.6.10, pinned to CPU 10. One thread executes Lisp and GC. The
Clysm launcher creates that thread with its configured stack size, then
waits in `pthread_join`. During the last Mathlib run both threads were
pinned to CPU 10 and only the checker thread accumulated CPU time during
checking. Times measure input open to verdict summary. Each RSS is the median of per-process peaks.

| Export | Clysm median | SBCL median | Clysm RSS (KiB) | SBCL RSS (KiB) |
| --- | ---: | ---: | ---: | ---: |
| Init | 10.074926 s | 5.032981 s | 2,854,576 | 2,624,032 |
| Std | 16.947273 s | 8.690608 s | 3,455,608 | 2,939,404 |
| Mathlib | 282.874579 s | 111.071505 s | 13,018,056 | 11,232,200 |

All six Mathlib checks completed 721,845 declarations (739,167 constants)
with zero failures. Median phase timers for Clysm and SBCL were 28.57 s
and 8.50 s for import, and 248.23 s and 102.54 s for checking. The
remaining time includes the snapshot between phases. The checker phase
accounts for about 146 s of the 172 s overall gap.

See [the 18 individual timings and peak RSS values](trusted-pgo.tsv),
[the medians](trusted-pgo-medians.tsv) and
[the revision, commands and SHA-256 manifest](trusted-pgo-run.json).

The measured Wasm was compiled with trusted word arithmetic. The separate
revision `d84a0bcb7d7dcf83bfe3e7701ac668a42e550413` combines this change
with the word conversion helper split. It passed all 155 compiler cases
and two targeted native integer cases. The table uses `1e4ddc3`.

```sh
SBCL_HOME="$SBCL_2610_HOME" GC_THREADS=0 CLYSM_HEAP_GB=26 python3 bench/alien/measure.py \
  --snapshot-port --sbcl "$SBCL_ALIEN" --clysm "$PWD/alien-pgo" \
  --exports ../alien-bench/exports --inputs init std mathlib \
  --runs 3 --cpu 10 --output "$PWD/full-trusted-pgo"
```

## Array indexing with a full machine word

The native compiler compares a signed or unsigned word index with the length
of a simple array in a typed local before narrowing to the storage index.
The generic error path receives the original index. On three alternating
complete checks, the input-open to summary median fell from 10.620 s to
10.557 s for Init and from 18.261 s to 17.990 s for Std. The Std import
times varied. The checker phase fell from 15.15 s to 14.95 s with no overlap
in those phase measurements. A separate change to the integer tag encoding
gave 10.739 s and 18.295 s, respectively. See [all 18 runs](index-and-tags.tsv).

## Mathlib allocation profile

An instrumented native build of the trusted-word compiler (`a7545863`)
counted allocation requests by runtime type and return address. The
counter switched phases at the GC snapshot. Import requested 18,054,188,728
bytes in 493,735,164 allocations. Of those, 7,324,908,320 bytes went to
80-byte application structures and 3,294,466,944 bytes to signed integer boxes.

Checking requested 103,147,811,104 bytes in 1,635,971,465 allocations.
Reference vectors accounted for 53,543,188,728 bytes and signed integer
boxes for 13,139,455,184 bytes. Creating and growing the application memo
table accounted for 7,178,551,824 bytes across 66 allocation requests.
These totals count every allocation over the phase. Peak resident memory
is recorded separately in the timings. The run checked all 721,845
declarations and 739,167 constants with zero failed checks.
[Counts and bytes by type and allocation site](trusted-word-allocation.txt)

## Native integer and allocator experiments

On CPU 10, three alternating complete runs per build gave these median
input-open to summary times. Each candidate changes the same non-PGO
control. The individual effects below cannot be added together.

| Change | Revision | Init | Std |
| --- | --- | ---: | ---: |
| Control | `a7545863` | 10.747 s | 18.081 s |
| Store bounded integer intersections directly in structure slots | `d3832016` | 10.052 s | 17.695 s |
| Keep signed 63-bit integers in immediate native references | `75c62f34` | 10.203 s | 17.590 s |
| Reserve allocation budget per size-class run | `91e2b859` | 10.263 s | 18.002 s |

The structure change reduced Init import from 1.63 to 1.24 s. The
63-bit encoding reduced the Std checking phase from 15.02 to 14.66 s.
The per-run allocator budget reduced Init import to 1.28 s. Its Std
end-to-end times overlapped the control. None of these comparisons used
changes to the alien compatibility port.
[All 48 timings and peak RSS](native-word-gc.tsv) ·
[Phase, wall-time and RSS medians](native-word-gc-medians.tsv)

Build the native checker at each revision using the two port patches
above, with distinct executable names. To compare the four builds in
this table on the same exports, run

```sh
CLYSM_HEAP_GB=26 python3 bench/alien/compare-native.py \
  --cpu 10 --exports ../alien-bench/exports --output ./word-gc-run \
  ./trusted-word ./word63 ./intersect-slots ./run-budget
```

## Mathlib operation counts

Both separately instrumented checkers completed all 721,845 declarations
and 739,167 constants with zero failures. The Clysm diagnostic used the
earlier bitwords compiler. Turning on the checker's NbE counters affects
allocation and timing. The timings in the performance tables use other,
uninstrumented binaries.

The diagnostic counted 57 sessions on Clysm and 28 on SBCL. Applications
increased from 218,506,050 to 225,129,711 (+3.0%), inference calls from
183,191,260 to 186,019,372 (+1.5%), and closed evaluation misses from
37,389,822 to 43,423,202 (+16.1%). Session resets can add work, especially
on memoized closed terms. The main operation counts grew much less than
the observed time ratio. [Full operation counts](mathlib-operation-counts.tsv)

The original SBCL checker's separate import-only CPU profile attributed
57.7% of 4,641 samples to FAST-LINES and 9.8% to MK-NAME-WITH-HASH.
Across the whole check, INFER-APP-LONG-SPINE, MK-APP and EVAL-OPEN-APP
accounted for 50.3% of 59,838 samples. SBCL's 2 ms statistical profiler
and Clysm's sampler attribute inlined functions differently. These data
identify hot code within each implementation. [SBCL sample counts](mathlib-sbcl-samples.tsv)

## Full signed 63-bit native comparison

The compiled revision `f2dfd0ed7d098f4e55bdfa1fcf463e23d7ffff8b` combines word arithmetic, full-width indexing, raw bounded-intersection slots, signed 63-bit immediate integers and per-run nursery charging. The PGO build used all 36 separate Arena performance cases for training. It accepted 140 valid inputs and rejected 98 invalid inputs with exit code 1. All six Mathlib runs checked 721,845 declarations and 739,167 constants with zero failures.

| Input | Clysm median (s) | SBCL median (s) | Clysm median peak RSS (KiB) | SBCL median peak RSS (KiB) |
| --- | ---: | ---: | ---: | ---: |
| init | 9.085950 | 5.024579 | 2,805,948 | 2,623,504 |
| std | 15.863584 | 8.671986 | 3,258,704 | 2,943,476 |
| mathlib | 264.487493 | 111.453586 | 12,564,552 | 11,219,644 |

Reproduce with the full-program PGO and paired timing commands above, using this revision and both port patches. [All 18 runs](combined63-pgo.tsv) · [Medians](combined63-pgo-medians.tsv) · [Exact command, inputs, binary hashes and machine](combined63-pgo-run.json)

## Bounded integer operations in the parser

Native builds without PGO ran the unchanged checker three times each on
CPU 10. Relative to `f2dfd0e`, `f2ba8d5` emits word operations for
unsigned bit counting and sign and parity tests. It also lowers bounded
left shifts and negation when only the low 64 bits of the result are
needed. Mathlib's decimal reader uses these operations to find the first
nondigit. The changes apply to any expression with the required types.

| Native build | Init total | Init import | Std total | Std import |
| --- | ---: | ---: | ---: | ---: |
| Control | 9.835 s | 1.46 s | 17.318 s | 2.32 s |
| Bounded word operations | 9.357 s | 1.03 s | 16.132 s | 1.56 s |
| Immediate arithmetic helper entries, `97ad0bc6` | 9.996 s | 1.47 s | 17.008 s | 2.30 s |

The first Init control overlapped a native test compilation and took
13.228 s. The other two controls took 9.769 and 9.835 s. All three
bounded-word runs finished sooner. Every run checked all declarations
with zero failures. The changes passed the wide-integer regression on
both WebAssembly and native. The full regression suite passed all 156
cases. The non-PGO checker accepted all 140 valid Arena inputs and
rejected all 98 invalid inputs with exit code 1. Reproduce with the variant comparison
command above, substituting the binaries at these three revisions.
[All 18 runs](word-bits-arithmetic.tsv) · [Medians and peak RSS](word-bits-arithmetic-medians.tsv)

In the earlier `bitwords` Mathlib check, 16,555 of MK-APP's 29,185
samples landed in one 16-byte machine-code interval. That interval loads
a table entry and compares it with the empty sentinel. The next hottest
interval (3,133 samples) reads the entry's type. EVAL-OPEN-APP's hottest
interval (5,572 of 33,036 samples) compares a vector slot with a saved
reference. This concentration makes memory layout a separate hypothesis
from integer arithmetic. A sampled instruction address alone cannot
distinguish memory latency from how frequently a path executes.
[Sample bins and instructions for the three hottest checker functions](mathlib-check-hot-bins.txt)

With the same non-PGO baseline, three alternating runs also compared
direct signed comparisons (`14f8febb`), direct EQL for canonical native
immediates (`7ce80434`) and huge-page advice for GC metadata
(`0a0f7214`). Std medians were 16.978, 17.105 and 17.113 s against
17.042 s for the control. All three ranges overlapped the control on
Std. [All 24 timings](word-compare-eql-pages.tsv) ·
[Phase and RSS medians](word-compare-eql-pages-medians.tsv)

## Empty rewinds in the alien compatibility layer

An isolated port experiment skipped a GC checkpoint when rewinding an
arena that had never been used since its creation or previous rewind.
Both builds used the same native compiler, `f2dfd0e`, and worker budget.
The change gave 9.867 s against 9.815 s on Init and 16.947 s against
16.905 s on Std. Std median peak RSS increased from 3,268,604 to
3,479,540 KiB. The published port patches retain their prior behavior.
[All 12 runs](empty-rewind.tsv) · [Medians](empty-rewind-medians.tsv)

A separate verbose Std run counted seven middle collections in the
control (0.193 s total) and three with the port change (0.080 s total).
Both made 17 minor and four full collections. The four removed middle
collections account for about 0.11 s in that diagnostic.

## Separate Mathlib CPU profiles at `f2dfd0e`

The unmodified PGO binary ran Mathlib under a 1 ms CPU sampler.
Breakpoints at entry to and return from `rt_gc_snapshot` switched the
sample destination. The import bucket includes startup and the check
bucket includes shutdown. The independently measured wall-time runs
above use input open through the final verdict. The diagnostic reported
27.49 s for import, 226.82 s for checking and zero failures for all
721,845 declarations.

| Interval | CPU samples | Largest contributors |
| --- | ---: | --- |
| Import through snapshot entry | 23,122 | FAST-LINES 32.9%, trace 23.3%, mpush 15.7% |
| Snapshot | 5,719 | trace 61.0%, mpush 35.3% |
| After snapshot through process exit | 189,549 | MK-APP 15.0%, EVAL-OPEN-APP 14.8%, INFER-APP-LONG-SPINE 10.6% |

The GC functions trace and mpush together accounted for 5.3% of checking
samples. Within MK-APP the hottest sampled interval computes the address
of the hash-table slot, loads it and tests for the empty sentinel.
[Phase counts](combined63-mathlib-cpu.txt) ·
[Checking instructions and sample counts](combined63-check-hot-bins.txt)

## Instance layout and allocation size classes

Using four complete runs per build on CPU 10, moving the mutable
32-bit instance hash into the native type header reduced the requested
size of each affected structure by eight bytes. An 80-byte request
shrunk to 72 bytes still uses the original 80-byte allocation class.
A second change added eight-byte class steps through 128 bytes.

| Native build | Init median | Std median | Std bytes charged, input open to exit |
| --- | ---: | ---: | ---: |
| Control, `f2dfd0e` | 9.812 s | 17.076 s | 10,185,997,320 |
| Size classes only, `51cd6af` | 9.597 s | 17.232 s | 10,007,379,152 |
| Header only, `c5604b2` | 9.584 s | 17.184 s | 9,862,897,656 |
| Both, `b74482f` | 9.436 s | 16.944 s | 9,710,777,584 |

For the combination, Init times ranged from 9.417 to 9.451 s against
9.789 to 9.840 s. Std ranges overlapped slightly. In a separate Std
run GDB read the allocator's cumulative charge when the input opened,
at snapshot entry, and at checker exit. The combined build charged
475,219,736 fewer bytes (4.67%). This accounts for size-class rounding.
Each checker used the same alien compatibility sources and returned the
full expected counts. Reproduce the timing with `compare-native.py
--runs 4` and the four builds in table order.
[All 32 runs](instance-layout.tsv) ·
[Phase and peak RSS medians](instance-layout-medians.tsv) ·
[Raw allocation counters and revisions](instance-layout-allocations.tsv)

To repeat the CPU diagnostic on Linux x86-64, set `checker` to the
absolute measured executable path, `module` to its Wasm module and
`input` to the absolute Mathlib export path. The sampler writes one
address histogram for each interval. Run from the compiler checkout.

```sh
cc -O2 -g -fPIC -shared bench/alien/phase-cpu.c -ldl -o /tmp/alien-phase-cpu.so
CLYSM_NATIVE_STABLE=1 sbcl --dynamic-space-size 8192 --script native/translate.lisp "$module" /tmp/alien-phase-c
CLYSM_SAMPLE_LIBRARY=/tmp/alien-phase-cpu.so CLYSM_SAMPLE_FILE=/tmp/alien-phase.samples \
  GC_THREADS=0 CLYSM_HEAP_GB=26 taskset -c 10 gdb -q -batch \
  -x bench/alien/phase-cpu.gdb --args "$checker" "$input"
python3 bench/alien/phase-cpu-report.py "$checker" /tmp/alien-phase-c/names.txt /tmp/alien-phase.samples
```

For the allocation diagnostic on the size-class builds, set `input` to
the absolute Std export path. The catchpoint reads the counter at the
input's first open. Both GDB runs keep instrumentation outside the
timed comparisons.

```bash
class_table_hex=$(nm -S "$checker" | awk '$4=="rt_bump" {print $2}')
NATIVE_ALLOC_CLASSES=$((16#$class_table_hex / 8)) ALIEN_COUNT_INPUT="$input" \
  GC_THREADS=0 CLYSM_HEAP_GB=26 taskset -c 10 gdb -q -batch \
  -x bench/alien/phase-bytes.gdb --args "$checker" "$input"
```

An allocation-order nursery for small objects after the import snapshot
(`f91bc13`, including the native GC regression) gave opposite effects on
the two inputs. Over three interleaved runs against the same non-PGO
`f2dfd0e`, Init went from 9.878 to 9.946 s, and Std from 17.272 to
17.141 s. Median peak RSS rose by 89,108 and 191,156 KiB respectively.
The native GC and threading regressions passed. The combined PGO build
uses the size-class allocator. Reproduce with `compare-native.py --runs
3` and the baseline and experimental binaries in that order.
[All paired runs](mixed-nursery.tsv) · [Medians](mixed-nursery-medians.tsv)

In `1224e23` the allocator skips the preliminary zeroing pass on a large
array when the caller fills every element. Three alternating whole-input
runs per build gave 9.837 → 9.745 s on Init and 17.107 → 17.033 s on Std
against `f2dfd0e`. The Std ranges overlapped. This runtime experiment
was measured separately from the packed headers.
[All 12 runs](large-array-init.tsv) · [Medians and RSS](large-array-init-medians.tsv)

## Instructions and branches on Std

Two observers attached to the same unprivileged checker process on CPU
12. They counted five user-mode PMU events for its threads. On receipt
of the import summary the parent disabled the first observer and enabled
the second. The first interval includes startup, and the second includes
the snapshot and shutdown. Observer switching introduces a short gap.
One diagnostic per binary checked all 101,146 declarations with zero
failures. The formal timings use separate runs on CPU 10.

| After the Std import summary | SBCL | Clysm PGO at `f050b4c` |
| --- | ---: | ---: |
| Retired instructions | 22.64 billion | 93.63 billion |
| Retired branches | 3.82 billion | 25.00 billion |
| Mispredicted branches | 141.67 million | 158.19 million |
| Cache misses (generic perf event) | 204.25 million | 291.51 million |

Clysm retired 4.13 times as many instructions and 6.55 times as many
branches. The number of branch mispredictions was 1.12 times SBCL's.
[All counters, including the non-PGO control](std-hardware-counters.tsv)

To reproduce, run once for each checker. Pass `--sudo-perf` if the
observer needs permission to attach. The checker runs as the invoking user.

```sh
CLYSM_HEAP_GB=26 python3 bench/alien/phase-perf.py --cpu 12 \
  "$checker" "$exports/std.ndjson" "$result_dir"
```

A separate Std run sampled cycles, retired instructions, retired
branches and cache misses at 499 Hz per event. For each event, samples
were weighted by their periods. Excluding the first 3 s of the checker,
EVAL-OPEN-APP accounted for 18.6% of retired instruction estimates and
18.7% of branches. MK-APP accounted for 11.3% and 10.0%, respectively.
In the PGO disassembly of EVAL-OPEN-APP, the full-width bounds test at
offset 0xf4 is followed by a second test of the narrowed index at offset
0x108. Since the vector length fits in 32 bits, success of the first test
proves the second one. Sample locations can skid beyond the instruction
that triggered the counter. [Weighted event counts](std-pgo-pmu-functions.tsv)

## Full packed-layout and bounded-word comparison

The compiled revision `f050b4cc2d255fca005c102c0601ab0fd2cb7a1d` adds bounded-word instructions, packed instance headers and eight-byte size classes to the earlier native comparison. The PGO build used all 36 separate Arena performance cases for training. It accepted 140 valid inputs and rejected 98 invalid inputs with exit code 1. All six Mathlib runs checked 721,845 declarations and 739,167 constants with zero failures.

| Input | Clysm median (s) | SBCL median (s) | Clysm median peak RSS (KiB) | SBCL median peak RSS (KiB) |
| --- | ---: | ---: | ---: | ---: |
| init | 8.603786 | 5.025893 | 2,705,656 | 2,622,024 |
| std | 15.103675 | 8.755373 | 3,213,952 | 2,941,856 |
| mathlib | 243.119026 | 110.814548 | 11,417,772 | 11,238,732 |

Reproduce with the full-program PGO and paired timing commands above, using this revision and both port patches. [All 18 runs](word-packed-pgo.tsv) · [Medians](word-packed-pgo-medians.tsv) · [Exact command, inputs, binary hashes and machine](word-packed-pgo-run.json)

## Native bounds checks, single-thread mode and relocatable aliases

Four interleaved non-PGO runs per build on CPU 10 used the same Wasm
from `f050b4c` and the unchanged checker port. In comparison to the
control, `df23287` gives GCC the 32-bit bound already established by a
64-bit subscript test. The slow path still tests the original subscript.
At `10ce095`, the opt-in single-thread build omits worker polling and
deep special-binding checks and disallows starting an OS worker.

| Build | Init median | Std median |
| --- | ---: | ---: |
| Control | 9.148 s | 17.755 s |
| Full-width bound available to GCC | 9.134 s | 16.937 s |
| Single-thread build | 8.731 s | 18.163 s |

Std control runs ranged from 15.851 to 17.947 s. Compilation and
correctness checks used other cores during this exploratory comparison.
Use the full paired comparison above for the SBCL result.
[All 24 runs](early-gcc-choice.tsv) · [Medians and peak RSS](early-gcc-choice-medians.tsv)

In an independent compiler comparison Clang 21 exposed a linker issue.
GNU ld treated aliases for fields of `rt_gr` as absolute addresses.
Clang emitted a static address table for a switch, which lost the PIE
load base when dereferenced during the Init import. Revision `345154d`
places aliases inside an output section to retain relocations. The
corrected Clang executable checked Init and Std completely with zero
failures and accepted all 140 valid and rejected all 98 invalid Arena
tests. Three focused GCC native regressions passed with the linker change.

## Application-table port experiment

The Mathlib profile placed many MK-APP samples on the first application
table probe. A separate port experiment placed 1,024 recently used
application entries in a direct-mapped table before the existing probe.
It compared the head and every argument before returning an entry, and
cleared the table at each session boundary. All 238 Arena verdicts
matched. On four interleaved full runs against the same `f2dfd0e`
native control, Init rose from 9.795 to 9.925 s and Std from 17.112 to
17.371 s. The measured three-input build uses the original table.
[Experimental port patch](local-app-cache.patch) ·
[Individual timings](local-app-cache.tsv) · [Medians and RSS](local-app-cache-medians.tsv)

## Generated operations on Std

A separate GCC coverage run used the `f050b4c` native module and the
original port with its snapshot hooks. GCC 15.2 compiled the three
translation units containing MK-APP, EVAL-OPEN-APP and INFER-APP-LONG-SPINE
at `-O2 --coverage`. The checker accepted all 101,146 declarations
(103,885 constants). GCC's per-line counts describe execution of generated
C lines. A line can contribute to multiple rows and the optimizer can
remove checks on a counted line.

EVAL-OPEN-APP ran 24,139,209 times. Its generated array bounds check
lines ran 330,294,401 times and its heap-subtype range test lines ran
316,689,075 times. In MK-APP, a single loop's subscript test on a tagged
integer ran 48,693,207 times. The index came from a LOOP variable declared
with an intersection of integer types. At this compiler revision
`declared-ty` infers the range of individual integer types but falls back
to an unknown type for their intersection in local declarations.
[Counts and operations per call](std-generated-operations.tsv)

## Local integer intervals

Revision `c284246c1150e314438c5d5fb903ff3494b57fe1` recognizes
intersections of contiguous integer types in local and parameter
declarations, including named types and exclusive endpoints. In generated
C for the NbE MK-APP function, signed i31 extractions decreased from 57
to 29 sites and checked reference casts from 107 to 71. All 157 compiler
cases and both focused native regressions passed.

Four non-PGO runs on CPU 10 with the unchanged port measured Init at
10.368 s against 10.405 s and Std at 18.652 s against 19.408 s. The Init
ranges overlap. Every Std pair was faster with the inferred intervals.
Other build and validation jobs used separate cores during these
measurements. The absolute times are comparable within this trial.
[All 16 runs](local-interval.tsv) · [Medians and peak RSS](local-interval-medians.tsv)

A user-mode PMU run on the same Std file and CPU 12 measured 103.884
billion retired instructions and 27.822 billion branches after import
in the non-PGO control. With local interval inference these fell to
99.722 and 26.850 billion. A separate native heap-tag experiment,
`42fa940`, distinguishes a heap object from null and both immediate
integer forms with one tag comparison. It retired 100.792 billion
instructions and 23.623 billion branches, with 163.5 million branch
misses against 163.4 million in the control. In a fourth build the
native emitter preserved Wasm branch hints. Its instruction and branch
counts both increased. The phase includes the snapshot and shutdown.
[Both phases and all counters](std-native-operation-counters.tsv)

## Choosing a profile-guided build for the next paired comparison

Four whole-input runs per build on CPU 10 used the same 36 Arena training
inputs. Each of the five executables accepted all 140 valid Arena cases
and rejected all 98 invalid cases. The table shows seconds from input
open to verdict. Other compilation jobs used separate cores. Std control
times ranged from 14.93 to 17.40 s.

| Build | Init median (s) | Std median (s) |
| --- | ---: | ---: |
| GCC 15.2, packed layout, `f050b4c` | 8.673 | 16.334 |
| GCC, local integer intervals, `c284246` | 8.754 | 15.828 |
| GCC, single-thread runtime, `10ce095` | 8.426 | 16.148 |
| GCC, `-march=znver5`, `f050b4c` | 8.971 | 16.648 |
| Clang 21, relocatable aliases and PGO, `1d41564` | 9.194 | 16.698 |

The single-thread build had the lowest geometric mean of the Init and Std
median ratios to the control, the selection rule for the three-input SBCL
comparison. The local interval build had the lowest Std median.
[All 40 runs](pgo-shortlist.tsv) · [Medians and peak RSS](pgo-shortlist-medians.tsv)

## Bulk vector copies in the alien port

The instrumented Mathlib run counted 16,625,963 frame-cache misses and
27,093,468 existing arguments across application prefixes. An isolated
port variant uses standard Lisp `replace` for two simple-vector copies,
which lets the existing compiler emit a bulk copy with one range write
barrier. If the source or destination is too short, it executes the
original indexed loop and preserves its bounds failure. The checker still
compares the complete argument lists and constructs the same frames.

On CPU 12, five alternating Std runs against the same non-PGO `f050b4c`
gave medians of 20.009 s for the original port and 18.701 s for the
variant. The variant was faster in four pairs, and the ranges overlap.
Concurrent host jobs contributed to the spread. A separate PMU run after
the import retired 103.468 billion instructions, against 103.884 billion
in the control. All 140 valid and 98 invalid Arena verdicts matched. The
official paired SBCL runs use the previously documented port.
[Port-only diff](vector-copy.patch) · [All ten runs](vector-copy.tsv) ·
[Medians and RSS](vector-copy-medians.tsv)

For the single-thread PGO build a separate Std hardware-counter run
retired 84.874 billion instructions and 22.592 billion branches after
the import summary. The corresponding packed PGO control retired
93.631 and 25.002 billion. Both accepted 101,146 declarations. The
single-thread option is available through the normal native build entry
point with `CLYSM_NATIVE_SINGLE_THREAD=1`.
[Both phases and all hardware counters](std-single-pgo-counters.tsv)

## Full single-thread native comparison

The compiled revision `10ce095f201f48dbeab7926e526119f3a57bf758` builds the packed native module with the optional single-thread runtime. The PGO build used all 36 separate Arena performance cases for training. It accepted 140 valid inputs and rejected 98 invalid inputs with exit code 1. All six Mathlib runs checked 721,845 declarations and 739,167 constants with zero failures.

| Input | Clysm median (s) | SBCL median (s) | Clysm median peak RSS (KiB) | SBCL median peak RSS (KiB) |
| --- | ---: | ---: | ---: | ---: |
| init | 9.346114 | 5.334365 | 2,710,920 | 2,622,512 |
| std | 18.516876 | 9.536922 | 3,203,556 | 2,939,464 |
| mathlib | 227.732004 | 112.220561 | 11,353,120 | 11,246,236 |

Reproduce with the full-program PGO and paired timing commands above, using this revision and both port patches. Pass `--single-thread` to native/build.sh for both profile generation and profile use. Use the same 36 Arena performance cases as the packed-layout series. Other jobs on the host contributed to timing variability in this series. [All 18 runs](early-single-pgo-runs.tsv) · [Medians](early-single-pgo-medians.tsv) · [Exact command, inputs, binary hashes and machine](early-single-pgo-run.json)

In this series the checker-reported Mathlib phase medians were 21.66 s
for Clysm import and 9.06 s for SBCL import. Checking took 202.68 and
103.16 s respectively. The median of each run's open-to-verdict time
minus its two reported phases was 4.90 s for Clysm and under 0.01 s
for SBCL. The earlier phase sampler places the Clysm snapshot in this
interval. The roughly 100 s checking gap is the largest remaining
difference.

Revision `eac9c5cb3b21ec7b4deacac8a24ef8b2128e5d67` combines the
single-thread build option and local integer interval inference. It also
uses fixed-size `memcpy` for unaligned native foreign loads and stores,
as occur in the NDJSON reader. All 157 compiler cases passed. A worker
probe built from the same Wasm module returned 42 with the normal
runtime and signalled a Lisp error with the single-thread runtime.
The single-thread GC, cooperative thread and CFFI programs passed,
including an odd-offset 64-bit read and write. These checks use the
integrated compiler and runtime. The preceding SBCL timing table uses
`10ce095`.

## Native structure tests during Std checking

Five interleaved non-PGO Std runs per variant used CPU 12 and the same
input and checker. Reusing an already typed reference for a parent
structure accessor (`8823e73`) finished sooner than the control in all
five pairs. In the first pair the difference was only 0.006 s. Encoding
a heap-only tag (`42fa940`) reduced the number of instructions executed
after import by 3.0%, but finished sooner in only three pairs. Caching
the type ID in the reference (`a45220a`) cut branches from 27.82 to
21.86 billion and finished later than the control in four pairs. Each
variant passed all 238 Arena cases.

| Build | Std median (s) | Median peak RSS (KiB) | After-import instructions (billions) |
| --- | ---: | ---: | ---: |
| Packed control | 17.707233 | 3,227,360 | 103.884 |
| Parent accessor reuse | 17.204720 | 3,227,816 | 103.250 |
| Heap-only tag | 16.938796 | 3,219,492 | 100.792 |
| Cached type ID | 18.572010 | 3,235,220 | 103.350 |

A separate PMU run on Std used the same CPU and collected the import
and post-import counters separately. Binaryen 132 local and cast
optimization passes on the control module and omitting unused first
reference arguments at direct calls (`d5bf239`) increased post-import
instruction counts to 104.504 and 104.280 billion, respectively. Both
passed all Arena cases. Reproduce the timing with `compare-native.py
--inputs std --runs 5 --cpu 12` and all four binaries in table order.
[All 20 runs](structure-native.tsv) · [Timing and RSS medians](structure-native-medians.tsv) · [Phase counters](std-structure-counters.tsv)

## Load stalls in the single-thread native checker

A process-attached Zen 5 PMU run on CPU 12 measured the original SBCL
checker and the single-thread PGO compiler revision `10ce095` on the
same Mathlib export. Both reported 721,845 declarations, 739,167
constants and zero failures. The import counter starts at process
startup and switches at the import summary. The post-import counter
includes snapshot, checking and shutdown. Each event ran for 83% of
the phase. Linux perf scales the counts for the time multiplexed out.

| Phase | Clysm / SBCL cycles (billions) | Clysm / SBCL cycles waiting for the oldest load (billions) | Clysm / SBCL dispatched loads (billions) |
| --- | ---: | ---: | ---: |
| Import | 92.25 / 34.11 | 60.97 / 24.43 | 42.37 / 11.61 |
| After import | 852.79 / 516.94 | 631.23 / 429.57 | 306.28 / 165.12 |

After import the load-wait event accounts for roughly 202 billion of the
336 billion extra cycles in these runs. Clysm dispatched 1.85 times as
many loads in this phase and 3.65 times as many during import. These
events do not identify the addresses of individual loads. Reproduce
on Zen 5 with the following command for each checker and export.
[Both inputs, both phases and all counters](zen5-resource-counters.tsv)

```sh
events='cycles:u,ex_no_retire.load_not_complete:u,ex_no_retire.empty:u,ic_tag_hit_miss.instruction_cache_miss:u,ls_dispatch.ld_dispatch:u,ls_dispatch.store_dispatch:u'
CLYSM_HEAP_GB=26 GC_THREADS=0 python3 bench/alien/phase-perf.py \
  --cpu 12 --sudo-perf --events "$events" "$checker" "$input" "$out"
```

## Array data alignment and the integrated compiler

In a native runtime experiment (`15e6a91`), a large array whose existing
block run had enough space placed its header 56 bytes after the block
start. This aligned the first element to 64 bytes without adding blocks.
All 238 Arena verdicts matched. A focused test verified elements on
either side of card boundaries across minor, checkpoint and full
collections. The GC and worker-thread programs produced their expected
output. On six interleaved Std pairs, each version finished first three
times. The candidate median was 19.895 s against 19.028 s for the
canonical single-thread control. This trial did not establish a speedup.
[Individual timings and RSS](aligned-large.tsv) · [Medians](aligned-large-medians.tsv)

With PGO, the integrated revision `eac9c5c` completed four interleaved
Std runs in a median 14.479 s against 15.197 s for `10ce095` and
15.511 s for `f050b4c`. Init medians were 10.109, 12.053 and 11.379 s
in the same order. Other validation jobs ran on separate cores during
the screening. All three builds passed the full Arena set. The original
SBCL checker is compared independently using the full measurement
procedure above. [All 24 Clysm screening runs](integrated-single-choice.tsv) ·
[Phase and RSS medians](integrated-single-choice-medians.tsv)

The earlier GCC line-coverage build also counted calls to the small
word-conversion helpers in the three hottest Std functions. EVAL-OPEN-APP
executed source lines that box a signed 64-bit result 116.80 million
times (4.84 per invocation), MK-APP 55.07 million (3.39 per invocation)
and INFER-APP-LONG-SPINE 16.15 million (4.23 per invocation). The
counts include conversions that GCC can inline. Most boxed integers in
this native representation are immediate values, so a conversion need
not allocate. [Conversion counts by caller](std-word-conversions.tsv)

## Full integrated native comparison

The compiled revision `eac9c5cb3b21ec7b4deacac8a24ef8b2128e5d67` combines local integer interval inference, the single-thread native runtime and unaligned foreign memory accesses. The PGO build used all 36 separate Arena performance cases for training. It accepted 140 valid inputs and rejected 98 invalid inputs with exit code 1. All six Mathlib runs checked 721,845 declarations and 739,167 constants with zero failures.

| Input | Clysm median (s) | SBCL median (s) | Clysm median peak RSS (KiB) | SBCL median peak RSS (KiB) |
| --- | ---: | ---: | ---: | ---: |
| init | 8.233356 | 4.998981 | 2,702,692 | 2,623,340 |
| std | 14.570029 | 8.650726 | 3,196,544 | 2,939,304 |
| mathlib | 230.750868 | 110.992113 | 11,333,236 | 11,231,868 |

The Mathlib phase medians were 19.14 s for import and 206.47 s for checking
on Clysm, compared with 8.55 s and 102.44 s on SBCL. Checking accounts for
104.03 s of the total 119.76 s gap. The phase timers omit work between
import and checking that is included in the end-to-end measurement.

Reproduce with the full-program PGO and paired timing commands above, using this revision and both port patches. Pass `--single-thread` to native/build.sh for both profile generation and profile use. Use the same 36 Arena performance cases as the packed-layout series. Other jobs on the host contributed to timing variability in this series. [All 18 runs](integrated-single-runs.tsv) · [Medians](integrated-single-medians.tsv) · [Exact command, inputs, binary hashes and machine](integrated-single-run.json)

A separate native link-time optimization trial at `10ce095` used GCC 15,
single-thread builds and four alternating pairs per input without PGO.
Init medians were 9.625 s for the control and 9.516 s with LTO. Std medians
were 17.034 s and 17.083 s respectively. Both variants passed all 238 Arena
cases. This trial provides no consistent improvement across inputs.
[Individual runs and RSS](canonical-lto.tsv) · [Medians](canonical-lto-medians.tsv)

AMD IBS sampled the two Std checkers on CPU 8 after each printed its import
summary. The integrated PGO executable recorded 218,813 user-space load
samples and SBCL recorded 132,184. Hardware classified 6,837 and 7,424,
respectively, as RAM hits. Their sampled load latency sums were 4.22 and
4.86 million cycles. These sums describe sampled loads. The separately
counted retire-stall cycles include the effects of dependent operations.

In Clysm, two instructions in NbE MK-APP accounted for 27.2% of the
latency weight of RAM hits. The comparison of the native type ID at
object offset zero contributed 786,997 cycles. The comparison of the
stored head at offset 64 contributed 359,269. The two fields occupy
different cache lines. Both checks remain in the measured executable.
The SBCL image lacked per-function symbols in this recording.
[Load counts by memory level](std-ibs-load-levels.tsv) ·
[Highest-weight Clysm sites](std-ibs-load-sites.tsv)

To repeat, pin each checker to CPU 8. After its import summary, attach to
its PID and wait for exit. Filter kernel addresses during report generation.
Both runs used the original Std input, a single checker thread and the
same sampling period. These diagnostic runs are excluded from the timing
tables.

```sh
sudo -n perf record -d -W -e ibs_op// -c 65536 -p "$pid" -o "$samples"
sudo -n perf script -i "$samples" -F ip,sym,symoff,weight,data_src |
  python3 bench/alien/ibs-loads.py > sites.tsv
```

A separate IBS recording on CPU 9 covered Mathlib startup and import.
The observer enabled collection before exec and disabled it on the import
summary, with a period of 131,072 operations. Both binaries imported the
entire export with 721,845 declarations and 27,428 retained expression-table
entries. The diagnostic then checked the first declaration. The hottest
weighted Clysm RAM location was the header test in MK-NAME-WITH-HASH,
with 396 samples and 276,533 cycles. The type test precedes the hash
comparison at object offset 40. FAST-LINES also had a field load with
180 RAM samples and 114,337 cycles. Collection contributed another
673 samples and 174,098 cycles at one site in trace.
[Import loads by memory level](mathlib-ibs-import-levels.tsv) ·
[Highest-weight Clysm import sites](mathlib-ibs-import-sites.tsv)

A diagnostic build at `eac9c5c` counted references presented to the
collector through each array slice or structure. Across startup and
the full Std import, 50,829,021 of 69,012,906 array heap-reference
candidates (73.7%) equalled the immediately preceding element.
Only 2,384,940 of 60,686,782 structure candidates (3.9%) did so.
The counter resets its previous element at the beginning of each
slice. The collector marks a valid object on its first push.
[Import and snapshot counts](std-gc-repeated-refs.tsv)

A second four-round trial of the native full-width subscript guard
(`df23287`) against `f050b4c` favored the candidate in all four Init
pairs and three of four Std pairs. Init medians were 15.566 s and
14.318 s. Std medians were 35.284 s and 33.276 s. These work-in-progress
runs shared the machine with other tests and their control times are
considerably higher than in the earlier GCC comparison.
[All interleaved pairs](array-guard.tsv) · [Medians](array-guard-medians.tsv)

Reusing an inherited structure accessor in the integrated single-thread
build gave a Std median of 20.275 s against 20.128 s for its control
over five pairs. With the older combined compiler, marking a destination
card without checking the stored reference (`60ab11c`) raised the
Init and Std medians. Neither change qualified for the integrated build
from these trials. [Accessor reuse runs](combined-parent.tsv) ·
[Card barrier runs](owner-barrier.tsv) · [Card barrier medians](owner-barrier-medians.tsv)

## Nursery size on a growing import heap

Four alternating rounds on CPU 9 imported all of Mathlib and checked the
first declaration on the integrated PGO executable. The automatic nursery,
fixed 2 GiB and fixed 4 GiB import medians were 43.485 s, 37.595 s and
38.790 s. The 2 GiB option finished sooner than automatic sizing in all
four rounds. Median process peak RSS increased from 9,667,522 KiB to
9,948,424 KiB. Other experiments shared the machine during this screen.

Verbose collection counters on a separate run of the same executable
showed 17 minor and three major collections before the import summary
with automatic sizing. They took 10.818 s combined. The 2 GiB nursery
made three minor and one major collection in 5.150 s. These diagnostic
times come from individual runs. They exclude the post-import snapshot.
Use `CLYSM_NURSERY_MB=2048` or `4096` for the fixed options, leave it
unset for the control, and use `compare-native.py --import-one --inputs
mathlib --cpu 9 --runs 4` as above. Set `CLYSM_GC_VERBOSE=1` only for
the collection diagnostic. [All timings](import-nursery.tsv) ·
[Medians and RSS](import-nursery-medians.tsv) · [Collection counts and durations](mathlib-import-gc.tsv)

## Native program startup and OS thread count

The original single-thread build had one running checker thread and an
initial OS thread waiting in pthread_join. A runtime experiment runs
the checker on a guarded stack on the process's initial thread. The
cooperative thread scheduler uses the same native stack-switch code.
An Init diagnostic pinned each executable to CPU 11 and sampled
`ps -L -p "$pid"` after two seconds. The original launcher had two OS
threads and the new launcher had one. Both accepted all 58,547 Init
declarations. The earlier three-input comparison used the original
launcher. The new stack path passed the GC, cooperative thread and CFFI
regressions. The general runtime passed the cooperative thread regression
and its OS worker probe returned 42. [Thread audit](native-launcher-threads.tsv)

## Specializing application construction

The compiler excluded NbE MK-APP from specialization because the function
contains a load-time array. Sharing one load-time cell between the general
entry and its specialized copies preserves object identity. In the trial
at `876e28e`, the generated module has four additional MK-APP entries
with unboxed fixnum or signed-word arguments. A regression calls both the
direct and indirect entries and checks the identity and contents of the
mutated vector. All 158 compiler cases passed, including this regression.
The checker gave the expected Arena verdict in all 238 cases.

Four Std rounds compared this compiler change with two separate experiments.
Prefetching the second cache line of wide structures changed only native
code generation. Placing the head and argument vector in each application
table bucket changed only the alien port. The latter keeps the original
full argument comparison and rebuilds all three bucket fields on growth.
Each candidate passed the Arena set.

| Build | Std median (s) | After-import retired instructions (billions) | After-import cycles (billions) |
| --- | ---: | ---: | ---: |
| Integrated non-PGO control | 27.164 | 89.250 | 79.563 |
| Shared load-time cells | 23.347 | 87.988 | 78.200 |
| Additional table keys in the port | 23.702 | 92.922 | 85.900 |
| Native second-line prefetch | 28.173 | 92.258 | 82.786 |

The control ranged from 25.821 to 33.101 seconds. Both the shared-cell
and additional-key variants finished sooner than the control in three
of four rounds. The separate CPU 14 counters showed fewer instructions
for the shared-cell variant and more for the other two. The next integrated
PGO comparison retains the original application table.
[All 16 runs](ibs-layout-std.tsv) · [Medians and RSS](ibs-layout-std-medians.tsv) ·
[Phase counters](std-layout-phase-counters.tsv) · [Experimental port patch](app-keys.patch)

A separate importer experiment kept one seven-bit hash fingerprint per
intern-table bucket. A matching fingerprint still requires equality of
the complete name key. It passed the Arena set. Four rounds importing
all of Mathlib and checking one declaration gave a 45.433 s median against
43.131 s for the unchanged non-PGO port.
[Import runs](name-tags.tsv) · [Medians](name-tags-medians.tsv) · [Port patch](name-tags.patch)

The native collector experiment coalescing adjacent equal array references
passed the GC regression and all 238 Arena cases. Five Mathlib import rounds
gave medians of 44.466 s with coalescing and 44.303 s without it. Although
many adjacent entries repeat during Std collection, this change gave no
measurable Mathlib import advantage. [Timings](trace-runs.tsv) · [Medians](trace-runs-medians.tsv)

A separate trial passed signed native structure fields directly to typed
function entries. In the generated INFER-APP-LONG-SPINE code it replaced
four static boxing sites with four unboxing sites. Five complete Std rounds
gave medians of 24.990 s for the trial and 26.019 s for the control.
The checker-only phase medians were 22.56 and 22.69 s.
[Timings](slot-args.tsv) · [Phase medians and RSS](slot-args-medians.tsv)

Two native integer-lowering trials used four alternating full runs per
build and input. Sharing word decoding gave Init and Std medians of
15.264 and 25.807 s, against 18.264 and 27.506 s for its control.
Direct integer lowering gave 13.715 and 28.889 s, against 16.209 and
28.233 s. In an independent Std run, after import, the control retired
89.25 billion instructions in 79.56 billion cycles. Shared decoding used
89.42 billion instructions and 85.21 billion cycles. Direct lowering
used 88.44 billion instructions and 89.60 billion cycles. Neither trial
was included in the next integrated build.
[Shared decoding runs](shared-word.tsv) · [Shared decoding medians and RSS](shared-word-medians.tsv) ·
[Direct lowering runs](direct-integer.tsv) · [Direct lowering medians and RSS](direct-integer-medians.tsv) ·
[Hardware counts by phase](std-native-word-counters.tsv)

In a separate complete Std run on CPU 3, Linux perf sampled every 500,003
retired user-mode instructions, starting after the import summary.
The SBCL checker wrote its Lisp symbol map with ALIEN_PERFMAP=1.
EVAL-OPEN-APP accounted for 29,278 of 160,172 Clysm samples and 10,080
of 44,507 SBCL samples. MK-APP accounted for 15,303 and 6,112 samples,
respectively. Both checkers finished all 101,146 declarations. Of the
Clysm MK-APP samples, 7,750 fell at offset 0x2bf, immediately after
loading an application-table entry. SBCL also concentrated 2,819 samples
at one offset in MK-APP. The retired-instruction event can skid, so these
counts locate a region and do not measure the latency of an individual
instruction. [Top functions and sampled offsets](std-retired-sites.tsv)

With the same non-PGO checker, retaining frequently used immutable reference
globals in local C variables won five of five Std pairs. The median fell
from 34.147 to 28.485 s. In contrast, a second five-pair Std trial of
shared load-time values alone gave 24.026 s against 22.666 s for the
control. These runs overlapped work on other cores. [Immutable global runs](constant-reads.tsv) ·
[Immutable global medians and RSS](constant-reads-medians.tsv) ·
[Shared load-time value runs](shared-ltv.tsv) · [Medians and RSS](shared-ltv-medians.tsv)

A heap-size-dependent nursery ceiling (up to 2 GiB on this 26 GiB heap)
retains the adaptive live-size rule and increases headroom during import.
It completed five of five Mathlib import pairs sooner. The median from
open through one checked declaration was 40.408 s against 47.378 s, and
median peak RSS was 9,884,540 against 9,668,232 KiB. In a separate
non-PGO trial, delaying a major collection after high retention won two
of four pairs (49.555 s against 50.611 s).
[Adaptive ceiling runs](heap-headroom.tsv) · [Medians and RSS](heap-headroom-medians.tsv) ·
[High-retention runs](retained-major.tsv) · [Medians and RSS](retained-major-medians.tsv)

Five pairs on the smaller inputs tested the fixed 2 GiB nursery with
the integrated PGO executable on CPU 7. Median Init time increased
from 15.498 to 16.637 s and Std decreased from 28.967 to 25.023 s.
The subsequent three-input comparison therefore uses the default
adaptive nursery. The timing directory for this screen contained
private input copies. An earlier incomplete screen overlapped compiler
processes on that core and was excluded. [All twenty runs](nursery-small.tsv) ·
[Phase and RSS medians](nursery-small-medians.tsv)

The integrated PGO subscript-guard trial also differed by input. Its Init
median was 18.155 s against 17.591 s and its Std median was 18.691 s
against 20.510 s. The candidate won four of five Std pairs.
[All twenty runs](integrated-guard.tsv) · [Phase medians and RSS](integrated-guard-medians.tsv)

The Linux timing scripts now take an advisory lock on the parent of their
result directory for the duration of a series. Place exploratory results
under the same parent to serialize them even when a second build becomes
ready before a running series ends. This covers both the paired SBCL
harness and native-only comparisons launched with the updated scripts.

## Full single-OS-thread and shared load-time value comparison

The native revision `dbb740e1f5229560b44167ec39e2b0bdf2c514d4` runs on one OS thread and allows integer-specialized functions to share load-time values with their generic entry. Both builds used the original alien revision 13cd627 and the same CPU 13. The Clysm port patches are listed in the manifest. Clysm passed the 140 valid and 98 invalid Arena checks after PGO training on 36 separate valid performance cases. All six Mathlib runs checked 721,845 declarations and 739,167 constants with zero failures.

| Input | Clysm median (s) | SBCL median (s) | Clysm median peak RSS (KiB) | SBCL median peak RSS (KiB) |
| --- | ---: | ---: | ---: | ---: |
| init | 9.084541 | 5.296897 | 2,770,796 | 2,622,152 |
| std | 14.662949 | 8.770001 | 3,194,272 | 2,939,564 |
| mathlib | 231.508022 | 111.112295 | 11,339,264 | 11,233,356 |

Use the full-program PGO command above with `--single-thread` in both build stages, the revision given here, and the environment in the manifest. [All 18 timings](specialized-stack-runs.tsv) · [Medians and RSS](specialized-stack-medians.tsv) · [Command, inputs, revisions, environment and executable hashes](specialized-stack-run.json) · [OS thread and affinity observations](specialized-stack-threads.tsv)

During all nine Clysm runs the process had one OS thread pinned to CPU 13.
For the last two Mathlib runs the original SBCL executable also had a
finalizer thread. Its CPU time stayed at zero ticks at 100 Hz, with both
threads pinned to CPU 13. The checker thread consumed the CPU. Mathlib
phase medians were 18.92 s for Clysm import and 206.23 s for checking,
compared with 8.46 and 102.65 s for SBCL. The measured interval also
includes the snapshot between phases. [SBCL thread samples](specialized-stack-sbcl-threads.tsv) ·
[Arena outcomes](specialized-stack-arena.tsv) · [PGO training input hashes](specialized-stack-training.tsv)

## Linux large-run discard and checking faults

In the last full Mathlib run above, the process had accumulated 7,688,982
minor faults and zero major faults at the last sample. In a separate pair
of complete Std checks on CPU 6, both runtimes released the same 48 dead
large runs totaling 2,022,834,176 bytes. Revision `3033812` asks Linux to
reclaim those pages lazily with MADV_FREE, falling back to MADV_DONTNEED
when unsupported. The compiler and PGO-generated checker objects are the
same. System CPU time was 2.915 s for the control and 0.254 s for lazy
discard. Peak RSS was 3,201,316 and 3,290,536 KiB respectively. The sample
period after import was 97 minor faults. The control had 1,730 samples
in memset out of 2,421, against 11 out of 99 with lazy discard. These
instrumented diagnostics are separate from alternating timing series.
[Full-process counters and advice volume](std-discard-faults.tsv) ·
[Fault samples by function](std-discard-fault-sites.tsv)

Five direct pairs on CPU 13 compared the shared-load-time compiler with
its preceding PGO Wasm, both using the same single-OS-thread launcher.
Init medians were 11.705 and 11.971 s, and Std medians were 16.328 and
15.459 s respectively. [All timings](paired-stack-components.tsv) ·
[Medians and RSS](paired-stack-components-medians.tsv)

The earlier packed compiler also tested eliding entry safepoint polls in
bounded leaf functions (`a181b65`). All four Std pairs finished sooner,
with medians of 23.046 and 29.086 s. On Init, the candidate took longer
in three pairs and the medians were 19.779 and 18.529 s. The integrated
single-thread runtime already suppresses synchronization in its entry
poll. [Individual runs](leaf-polls.tsv) · [Medians and RSS](leaf-polls-medians.tsv)

One complete Mathlib run per executable on CPU 9 separated startup and import
from the snapshot and checking. After import, lazy discard reduced minor
faults from 2,828,534 to 489,078 and task-clock from 205.05 to 201.18 s.
It retired 1.042 trillion user instructions there, against 284.51 billion
for SBCL at 101.83 s task-clock. During startup and import, the two Clysm
builds retired 152.44 billion instructions each, against 38.61 billion for
SBCL. All three checked 721,845 declarations with zero failures.
[Per-phase counters and checker times](mathlib-discard-phases.tsv)

To collect these counters independently of the interleaved timings, set
`program` to each executable in turn, and use a new directory for `out`.

```sh
CLYSM_HEAP_GB=26 python3 bench/alien/phase-perf.py --cpu 9 --sudo-perf \
  --events task-clock,minor-faults,major-faults,instructions:u \
  "$program" "$exports/mathlib.ndjson" "$out"
```

Sampling the lazy-discard binary after the full Mathlib import on CPU 9
at one sample per 5,000,003 events attributed 19.31% of retired-instruction
samples to EVAL-OPEN-APP, 8.96% to the specialized MK-APP entry and 6.36%
to INFER-APP-LONG-SPINE. Their cycle shares were 15.55%, 11.54% and 6.78%.
The ELF symbols were matched to the compiler's names.txt. The interval
includes the snapshot. The checker completed with zero failures.
[Retired-instruction and cycle samples by function](mathlib-discard-retired-sites.tsv)

The separate single-thread storage trial (`4ce77a1`) took 22.044 s on Std
against 21.014 s with its control over five alternating pairs. Compilation
overlapped part of this diagnostic, including work on the same physical
core. [Individual times](single-storage.tsv) · [Medians and RSS](single-storage-medians.tsv)

Using the adaptive nursery cap with the shared-load-time PGO compiler
(`0052983`) took 14.204 s on Std against 14.082 s in the control.
The five Init pairs measured 15.420 s and 14.294 s. Other host work
overlapped early Init pairs, including correctness checks on the same
core. These measurements do not establish an Init or Std speedup.
[All 20 runs](specialized-headroom.tsv) · [Medians and RSS](specialized-headroom-medians.tsv)

A separate Std run on CPU 12 recorded 12.63 million L1 data-TLB misses
that also missed the L2 TLB after import for lazy discard, and 3.15 million
for SBCL. Per thousand user instructions the counts were 0.159 and 0.139.
[Both phases and page sizes](std-discard-page-walks.tsv)

Counting promoted bytes during sweep instead of on each push took
24.192 s with the single-OS-thread PGO runtime, against 24.378 s in
its control. These five pairs cover Mathlib import, snapshot and one
declaration. Median checker import times were 19.09 and 18.98 s.
[All runs](specialized-sweep-counts.tsv) · [Medians](specialized-sweep-counts-medians.tsv)

The collector reuse check dirties six 5 MiB reference arrays, collects
them, and requires reuse of a previous address. It checks every element
of both zero-initializing constructors and a live reference in the last
slot across a second collection.

```sh
cc -O2 -g -fno-strict-aliasing -fwrapv -DCLYSM_SINGLE_THREAD -Inative/rt \
  native/rt/gc.c bench/alien/discard-reuse.c -o /tmp/clysm-discard-reuse
CLYSM_HEAP_GB=1 /tmp/clysm-discard-reuse
```

In five alternating full Std pairs on CPU 4, lazy discard finished sooner
in three pairs. The medians were 15.624 s for lazy discard and 15.909 s
for immediate discard. Peak RSS medians were 3,291,276 and 3,194,596 KiB.
The paired differences ranged from 1.054 s faster to 0.438 s slower. The
diagnostic fault reduction is clearer than the elapsed-time difference.
[All ten runs](lazy-discard-std.tsv) · [Medians and RSS](lazy-discard-std-medians.tsv)

The corresponding full SBCL Mathlib recording used the same CPU and
sample period, with ALIEN_PERFMAP=1 for function names. EVAL-OPEN-APP
accounted for 15,456 retired-instruction samples on SBCL against 40,228
on Clysm, and MK-APP for 6,825 against 18,660 in Clysm's hottest specialized
entry. Inlining and specialization affect attribution. All declarations
passed. [SBCL samples by function](mathlib-sbcl-retired-sites.tsv)

At `5d9eae4`, large allocations that their callers completely initialize
skip an initial memset. With lazy discard already enabled, this change
finished sooner in four of five alternating Std pairs. Median wall time
fell from 15.991 to 15.405 s, with median peak RSS of 3,289,844 and
3,291,480 KiB respectively. The reuse regression passed and all 238 Arena
verdicts matched. [All ten timings](large-single-fill.tsv) · [Medians and RSS](large-single-fill-medians.tsv)

A port-only experiment allocated the dense application memo in pages of
32,768 slots as rows were assigned. It kept the existing row token, reset
rules and key comparisons, targeting the 7.18 GB of cumulative large table
allocations in the earlier Mathlib profile. It passed all 238 Arena checks.
On five full Std pairs at the same compiler revision, the paged version took
19.390 s against 17.001 s, with median peak RSS of 3,252,608 and 3,201,712
KiB. [Port diff](paged-app-memo.patch) · [Timings](paged-app-memo.tsv) ·
[Medians and RSS](paged-app-memo-medians.tsv)

In a separate CPU 12 Mathlib pair the single-fill revision reported
23.06 s import and 173.80 s check against 27.73 s and 184.35 s for lazy
discard alone. Both checked the entire export with zero failures.
[Phase counters](mathlib-large-single-fill.tsv)

The profiler at the lazy-discard revision counted 10,281,627,288 requested
bytes before the snapshot and 71,048,778,856 bytes after snapshot entry.
The 72-byte application expression shape accounted for 6,592,417,488 bytes
during import. During checking, reference vectors accounted for
41,502,657,936 bytes and ENV-PUSH-MISS charged 7,306,987,712 bytes for
114,171,683 allocations. [Counts, types and allocation sites](discard-allocation-profile.txt)

On the specialized PGO revision, caching immutable globals locally
finished sooner in two of five Init pairs and three of five Std pairs.
Control times varied considerably across rounds. The paired Std advantage
had a median of 0.072 s, although the difference between the two series
medians was 6.212 s. [All runs](specialized-constants.tsv) · [Medians](specialized-constants-medians.tsv)

Moving the two instance metadata fields behind the payload (`c7fc294`)
took longer on each of five Std pairs. Medians were 15.580 s and 14.734 s.
All 238 Arena checks and five native structure/class tests passed.
[Timings](instance-metadata-tail.tsv) · [Medians and RSS](instance-metadata-tail-medians.tsv)

In a separate control, candidate, candidate, control sequence on CPU 12,
the cached-global PGO build retired 80.17 and 80.15 billion user
instructions after the Std import. The control retired 79.21 and
79.94 billion. Caching also increased dispatched loads and stores on
both observations. [Both phases and hardware counters](specialized-constant-counters.tsv)

A port-only experiment stores an application expression's argument count
and cache-row token in one slot. The common encoding uses 16 and 45 bits.
An out-of-range value uses a pair containing the original numbers. The
accessors still return the full signed count and unsigned token. Both SBCL
and native passed transitions at 65,535/65,536, at 2⁴⁵ and at signed
63-bit fixnum limits. All 140 valid and 98 invalid Arena verdicts matched.

On CPU 7, the allocator charged 10,243,662,288 bytes from input open to
snapshot for the original port and 9,511,171,456 for packed fields. The
732,490,832-byte difference is exactly eight bytes per application-shape
allocation counted in the independent profile. Each run imported all
721,845 declarations and checked one. Wall-time comparisons use separate
runs. [Port diff](packed-app-fields.patch) · [Allocation counters](packed-app-field-allocation.tsv)

## Full large-run discard and single-fill comparison

The native revision `5d9eae4e333f5dcb992db8a9def2ec39f96d469f` adds two
runtime changes to `dbb740e`: dead runs of 64 blocks or more are discarded
with `MADV_FREE` on Linux (`MADV_DONTNEED` elsewhere or on failure), and
large allocations that their callers initialize completely skip the
initial memset. The snapshot port was used, with PGO training as above on
the 36 separate cases, on CPU 13 with three alternating runs per input.
Clysm passed the 140 valid and 98 invalid Arena checks. All six Mathlib
runs checked 721,845 declarations with zero failures, and the Clysm
process had one OS thread throughout.

| Input | Clysm median (s) | SBCL median (s) | Clysm / SBCL | Clysm import / check (s) | SBCL import / check (s) |
| --- | ---: | ---: | ---: | ---: | ---: |
| init | 8.094 | 5.086 | 1.59 | 0.89 / 6.94 | 0.40 / 4.68 |
| std | 14.053 | 8.668 | 1.62 | 1.43 / 12.18 | 0.72 / 7.93 |
| mathlib | 196.800 | 110.921 | 1.77 | 21.42 / 170.73 | 8.54 / 102.40 |

Times are from input open to the checker summary. Against the previous
full comparison, Mathlib fell from 231.51 to 196.80 s; most of the
remaining gap is in checking. Median peak RSS was 11,354,756 KiB for
Clysm and 11,233,364 KiB for SBCL. A run of the lazy-discard revision
`3033812` alone gave 8.12 / 14.13 / 196.28 s, so the two changes are
equal within noise on these full runs; the single fill helped on Std pairs
above. [All 18 timings](discard-fill-full-runs.tsv) ·
[Medians and RSS](discard-fill-full-medians.tsv) ·
[Command, revisions and hashes](discard-fill-full-run.json) ·
[Arena outcomes](discard-fill-full-arena.tsv) ·
[OS threads](discard-fill-full-threads.tsv) ·
[Lazy discard alone](lazy-discard-full-medians.tsv)
