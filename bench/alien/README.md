# alien native checker benchmark

[Issue 184](https://github.com/cxxxr/clysm/issues/184) compares the wall time
and verdicts of the alien Lean checker on single-threaded SBCL and Clysm.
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
