# The native back end

Clysm compiles to WebAssembly, and Node.js or a browser runs the result.
The native back end turns the same program into an executable file that
runs without Node.js, on Linux (x86-64) and macOS (arm64).  It is for
programs built ahead of time: the REPL, compiling in the running image
(src/live.lisp), heap images and the JavaScript FFI are not there.  Day to
day development stays on the WebAssembly version.

```
bin/clysm build --target native [--system NAME]... [--eval FORM]... -o app [FILE...]
```

builds the program as `clysm build` does (the systems loaded into the REPL
image, compiled with the runtime into one module, `app.wasm`), then
translates it into the executable `app`.  The same two steps from SBCL:

```
sbcl --script tools/build.lisp --native app.wasm app.lisp   # :clysm-native in *features*
native/build.sh app.wasm app                                # → ./app
```

With `--target native`, `:clysm-native` is in the features of the program,
of the runtime compiled into it, and of the image while it loads the
systems (which so choose the same code); the image's ASDF keeps the fasls
of those systems in a cache of their own (`…-native`), and trivial-features
gives the platform's features (`:x86-64` or `:arm64`, `:64-bit`, `:linux` or
`:darwin`), which the program has too from its start.  Code that the image
compiles for itself meanwhile (the systems' files as ASDF loads them) calls
no C: a C call there does nothing and returns 0 (NIL for `v`), as
`(sys::%c-op "native" "i()")` does.  What a system does with C when it is
loaded (cl+ssl allocates foreign strings, programs open libraries), the
program does again when it starts: it runs its toplevel forms itself.

`native/build.sh` takes `-O LEVEL` (`CLYSM_NATIVE_OPT`, `-O2` by default;
`-O1` compiles in about 60% of the time, `-O0` much faster), `-j JOBS`
(`CLYSM_NATIVE_JOBS`; by default the number of processors, but at most one
for each GB of available memory), and `-k` to keep the C files (in
`app.c/`).  `CC` and `CFLAGS` are used as usual.

For a program that runs Lisp on one OS thread, build with
`CLYSM_NATIVE_SINGLE_THREAD=1 bin/clysm build --target native` and
the usual application arguments. To build from an existing Wasm module,
use `native/build.sh --single-thread app.wasm app`. The compiler omits
worker safepoint polls and uses shallow dynamic bindings. Cooperative
Lisp threads and callbacks on the Lisp thread are supported. Starting
an additional OS worker reports an error. Use the same setting for
both stages of a profile-guided build.

On Linux, the object files of the C are kept in a cache
(`CLYSM_NATIVE_CACHE`, by default `~/.cache/clysm/native`; `off` for none),
by the hash of their text, and a build compiles only the files that are not
there.  For that, the translator writes the functions into parts that do not
depend on the numbers of the functions and the globals (which a small change
of the program moves): a part names what it uses by numbers of its own, and
`aliases.ld`, given to the linker, says what each name is (see "Parts that
do not depend on the numbers" in `native/wasm-c.lisp`).  The code is the same
as with the numbers.  The parts are cut where the hashes of their functions
say, so that a changed function changes its own part only.  After a change of
a function of a program built with Clairn (50 MB of wasm), all but a few of
its 100 parts come from the cache, and the build takes about a minute: the
Wasm (26 s), its translation (19 s), the globals' files (19 s, not cached:
they are by number) and the link (5 s); without the cache, 7 minutes on 8
jobs.  The files not used for `CLYSM_NATIVE_CACHE_DAYS` (14) days are
removed.  (Apple's linker does not read such a script: on macOS every file
is compiled each time.)  A program whose systems were compiled again (the
first build after a change of Clysm or of a system) is not always the same
module as the next one of the same sources, and some parts are compiled
again then.

With GCC, profile-guided optimization is available for the generated program
functions. Build the training executable, run it on representative inputs,
then rebuild the same Wasm module using the recorded execution counts.
Use the same compiler, optimization flags and cache settings for both builds,
and a fresh profile directory for each training experiment.

```sh
native/build.sh --profile-generate ./app-profile app.wasm app-train
./app-train training-input
native/build.sh --profile-use ./app-profile app.wasm app
```

The profile stores GCC counters for each generated C translation unit.
Profiled parts bypass the object cache in both builds. GCC can optimize
cold paths for size and favor the frequently executed branches.

## Why the translator reads the .wasm file

The first idea was to take the symbolic WasmGC instructions that the code
generator makes, before they are encoded, as the IR and translate them to C.
The translator reads the final `.wasm` binary instead, as wasm2c does:

- the compiler encodes each function as soon as it is compiled and drops its
  symbolic body (`encode-function-early`), and the module is shaken after
  that; the binary is the one place where the whole program is, in its final
  form;
- the compiler and the WebAssembly back end are not changed, so the
  performance of the WebAssembly version cannot drop;
- what is different natively (the host, the C FFI) is expressed as imports
  of the module, which the C runtime provides.

The translator is written in Lisp and runs on SBCL (`native/wasm-read.lisp`
reads the module, `native/wasm-c.lisp` writes C).  The few compiler changes
for native programs are under the target feature `:clysm-native`
(`tools/build.lisp --native`), which also goes into `*features*` of the
program.

## Values in C

| WebAssembly | C |
|---|---|
| i32, i64, f32, f64 | u32, u64, f32, f64 |
| v128 | a GCC vector type |
| any reference | `R` (uintptr_t) |

Native i31 references store their 31 payload bits above a two-bit tag
whose value is 2. The `native_integer_box` export identifies an immutable
Lisp integer box. Signed 63-bit payloads fit directly in bits 1–63 of an
odd reference. The runtime allocates a cell for larger payloads. The
collector skips both immediate forms. Other references are zero (null),
a C function address (a funcref), or a heap address. A heap object starts
with a 32-bit type id and, for an array, its 32-bit length. Fields and
elements start at offset 8, naturally aligned.

Type ids are given in preorder over the trees of subtypes (structs, then
arrays), so `ref.test` and `ref.cast` are a comparison with a range.

## Control

- The operand stack becomes C variables (`s<depth><class>`); blocks become C
  blocks and labels, branches `goto`.
- Small functions (up to 40 instructions, no `try_table` or tail call) are
  also written into `module.h` as `static inline` copies (`wN_i`), which
  direct calls name: the parts are compiled one by one, and without them a
  call of a small function of another part (`FIXNUMP`, `CHARACTERP`) is
  not inlined (cl-ppcre 20% faster; as much as `-flto`, at no cost in
  build time).
- `try_table` is `__builtin_setjmp` on a chain of handlers, and `throw` is
  `__builtin_longjmp`.  Locals set inside the body of a try are `volatile`.
- `return_call` is a tail call: `__attribute__((musttail))` with GCC, the
  sibling-call optimization of clang.  So that musttail always works, only
  the first 6 integer and 8 floating-point parameters are C arguments, the
  others pass through the global `rt_xargs` (no arguments on the stack).
  GCC refuses musttail in a function that calls setjmp; those functions make
  an ordinary call and return.  A compiler without musttail (GCC before 15)
  makes ordinary calls: the tests pass so too, in the stack of 1 GB.
- Where GCC's `__builtin_setjmp` is not there (clang on arm64: macOS) the
  jumps are `_setjmp` and `_longjmp` (`RT_SETJMP`, `native/rt/clysm-rt.h`).

When a native module is built with `--shake`, src/preinit.lisp runs the
runtime's toplevel forms on Node.js, where the C functions are not
(host/run.mjs gives the module stubs that signal an error);
`(sys::%c-op "native" "i()")` is 0 there, 1 in the native program, which
`%getenv` asks to call the host it is on.

## Memory

The collector (`native/rt/gc.c`) is a mark-and-sweep one of its own that
does not move objects (so a C function can be given the address of an octet
vector).  The heap is a reservation of 64 GB in blocks of 64 KB, with size
classes up to 32 KB and runs of blocks for larger objects.  Roots (globals,
the stack, registered ranges) are scanned conservatively, objects precisely
from the layout of their types.  Boehm's collector was not used to keep the
runtime without dependencies.

- Allocation is inline in the generated code (`rt_alloc_nz` in
  `native/rt/clysm-rt.h`): a bump pointer through a run of free cells of the
  size class.  `struct.new`, `array.new` and `array.new_fixed` write every
  field, so their cells are not zeroed, nor is a block reused.
- Generations by sticky mark bits: the mark bits (a bitmap beside the heap)
  stay set after a collection, so a marked object is old.  A minor
  collection marks
  from the roots and from the old objects on the cards (512 octets) written
  since the last one, and does not trace old objects again.  The write
  barrier (`rt_wb`: `struct.set`, `array.set`, `array.fill` and
  `array.copy` of references) marks cards for stores into old objects.
  Single-reference stores skip the card when the referent is already old.
  A major collection, when the old objects have grown by max(64 MB
  (`CLYSM_GC_MB`), the live size of the last one), clears the bits first.
  The allocation budget between collections starts at 64 MiB and tracks
  one quarter of the live heap, bounded between 64 and 512 MiB. Setting
  `CLYSM_NURSERY_MB` selects a fixed budget.
- `(sys::%c-call "rt_bytes_allocated" "L()")` returns the cumulative
  bytes charged to the allocator across all threads and collections.
  Subtract two readings to budget a batch of work. Small allocations
  include size-class rounding.
- Sweeping is lazy: a collection only sorts the blocks (free, full, or with
  free cells); the free cells of a block are found from its mark bits when
  its class needs cells.  `CLYSM_GC_VERBOSE=1` reports the collections.
- A program that waits between bursts of work (a window between its
  frames) can collect while it waits: `(sys::%c-call "rt_gc_idle" "i(l)"
  octets)` collects, minor or major as allocation would, when OCTETS or
  more were allocated since the last collection, and returns 1 when it
  did.  A minor collection costs a few ms even when little survives (the
  roots), which a frame of 8 ms cannot hide.

The native GC also supports an explicit allocation phase. Call
`(sys::%c-call "rt_gc_snapshot" "v()")` to trace the heap and retain
the blocks that contain reachable objects. After releasing temporary
roots, `(sys::%c-call "rt_gc_checkpoint" "v()")` traces the roots and
references written into retained blocks, then reclaims unreachable
objects allocated since the snapshot. A full collection can reclaim
the retained blocks. With no active snapshot, a checkpoint creates one.
`(sys::%c-call "rt_gc_set_nursery" "l(l)" bytes)` changes the allocation
interval, preserves the pending allocation charge, and returns the old
explicit interval. Pass zero to restore automatic sizing.

The program runs with a stack of 1 GB by default (`CLYSM_STACK_MB`).
With `--single-thread`, the initial OS thread switches to a guarded stack
and runs the program there. The general runtime creates a pthread with
the requested stack size. A trap
prints `;; runtime trap`; with `CLYSM_DEBUG_TRAP=1` it aborts, for a
debugger.

## The host

The imports of the module `env` (characters in and out, files, arguments,
time, mathematics) are in `native/rt/host.c`.  The functions of the runtime
that ask Node.js (`fs`, `process`, `child_process`) have native definitions
in `runtime/native.lisp`, which call the C library through the C FFI below,
and the helpers of `native/rt/posix.c` and `process.c` where a call of libc
alone would need the layout of a system structure (`stat`, `dirent`) or
several calls (`fork` and `exec`).  A JavaScript import that a native
program reaches signals a Lisp error naming it.

A program reads the environment and ends with `sys:getenv` and `sys:exit`
(exported from SYSTEM in every image; on Node.js they ask `process`):
`(sys:getenv name)` is the value of the variable or NIL, and
`(sys:exit &key (code 0) abort)` finishes the output of `*standard-output*`
and `*error-output*` (unless ABORT) and ends the program with the status
CODE.  `tests/native/env-exit.lisp` tries them.

`sys::track-instances` holds the tracked instances in a table of their
class (JavaScript's version has weak references), so tracking keeps them
alive; it is meant for development.

## The C FFI

```lisp
(sys:%c-call "name" "sig" args...)          ; a C function by name
(sys:%c-call-pointer "sig" pointer args...) ; a C function by address
(sys:%c-op "op" "sig" args...)              ; load, store, data, address, object
```

The signature is the result letter, then the parameters in parentheses:
`v` void, `c`/`C` (un)signed char, `s`/`S` short, `i`/`I` int, `l`/`L` 64
bits, `p` pointer, `f` float, `d` double, `o` a Lisp object, and `.` before
the variadic arguments.  Each becomes an import of the module `c` (`cptr`,
`cop`), which the translator turns into a declaration of the C function and
a direct call.  `(%c-op "data" "p(o)" octets)` is the address of the
elements of an octet vector.

### CFFI

`contrib/cffi/cffi-clysm.lisp` is CFFI's backend (cffi-sys), added to
Quicklisp's CFFI by `contrib/fixups.lisp` when the program is native, so that
libraries written with CFFI (cl-sdl2, cl+ssl, the platform layer of clairn
written for SBCL) work unchanged.

- Pointers are integers, as in CFFI's backend for Allegro.
- A foreign function is found with `dlsym(RTLD_DEFAULT, name)` when a call
  is first made at each place (the address kept in a `load-time-value`
  cell), and called through its address: CFFI's types are known when the
  call is compiled, so each call is a C call of its signature.
  `load-foreign-library` is `dlopen` with `RTLD_GLOBAL`.
- A callback (`defcallback`) is a C function that the translator writes for
  its signature (`sys::%c-callback`, an import of the module `cb`): it puts
  its arguments in a frame of 8 octets each and calls the Lisp function
  registered for its address.  No libffi is needed (the first plan used
  it): every signature that CFFI calls or calls back with is known when the
  program is compiled.
- `with-pointer-to-vector-data` gives the address of the elements of a
  specialized vector: objects do not move.

Structures by value (cffi-libffi) are not there.

### Shared libraries shipped with a program

A program that opens shared libraries (SDL3, OpenSSL ...) can be given
with them: on Linux, when the directory `DIR/../lib/NAME/` is there beside
the program `DIR/NAME` (`/proc/self/exe`, so a symbolic link to the program
leads to it), the program runs itself again (`execv`) with that directory
first in `LD_LIBRARY_PATH` (`use_bundled_libraries`, `native/rt/rt.c`).
The dynamic loader reads `LD_LIBRARY_PATH` only when a process starts, and
so the libraries the program opens, those they need and those they open
later are all found there before the system's, with no launcher script and
no RUNPATH written into the libraries.  In the second run the environment
is given back as it was (`CLYSM_BUNDLED_LIBS` keeps the old value), so the
processes the program starts do not see the directory.  The layout is that
of a prefix: `PREFIX/bin/NAME` and `PREFIX/lib/NAME/` (not `PREFIX/lib`, so
that `/usr/bin/NAME` does not take `/usr/lib`).

## Threads

The green threads of `runtime/thread.lisp` run on WebAssembly with
JavaScript Promise Integration: a thread is a computation that JavaScript
suspends where it waits.  Natively a thread runs on a C stack of its own
(`native/rt/coro.c`: reserved, 256 MB by default, `CLYSM_THREAD_STACK_MB`,
with a guard page), and the scheduler is Lisp (`runtime/native.lisp`):

- a switch is a few instructions of assembly (x86-64, arm64) that save the
  callee-saved registers; it also saves the chain of handlers of non-local
  exits (`rt_handler`) and the base of the stack the collector scans, which
  scans the stacks of the threads that do not run too;
- switching threads installs the incoming thread's binding vector and depth;
- one thread runs until it waits (a lock, a condition variable, another
  thread, `sleep`, `thread-yield`, input of a socket, a pipe or the
  terminal) or, in code with interrupt checks, its time slice is over; when
  no thread can run, the scheduler waits with `poll` for the first input or
  the end of the first `sleep`.

Green threads take turns on the main OS thread. Native programs can also
start parallel workers and receive their results on a pollable mailbox.
See [OS threads](OS-THREADS.md) for the API, GC protocol and sharing rules.  When the program's main function returns, the program ends,
as SBCL's does.  `tests/native/threads.lisp` has the tests of
`tests/threads/run.lisp` but those of preemption (code compiled in the image
with `*interrupt-checks*`).

## Tests

`NATIVE_C=1 tools/run-tests.sh` (`make test-native`) builds every case of
`tests/cases` natively (at `-O0`, `NATIVE_C_OPT` to change it) and compares
the output with SBCL's.  The cases of JavaScript are listed in
`tests/native-skip.txt`; all the other 150 cases give SBCL's output on
Linux x86-64.  Then `tests/native/run.sh` builds the programs of
`tests/native` with `clysm build --target native` (CFFI from Quicklisp) and
compares their output with their `.expected` files.
`.github/workflows/native.yml` runs them on Linux and macOS (on main and
every day; on Linux for a pull request that changes the native back end), the cases on
three runners of each (`NATIVE_SHARD=I/3`: every case is a whole program
translated and compiled, 70 minutes on one runner of four cores), the
programs of `tests/native` on a runner of their own (each is built with
CFFI, 25 minutes on macOS).  `SHAKE=1` would make the programs
much smaller, but three cases need what shaking leaves out (functions
reached by `eval` or by name), on WebAssembly too.

`ANSI_NATIVE=1 tests/ansi/run.sh` runs the ANSI test suite in a native
program (`tests/ansi/native-load.lisp`) that loads the driver: rt and the
tests are evaluated (as rt evaluates the test forms in any implementation),
with the evaluator of the runtime, not compiled in the program.  21931 of
the 21932 tests pass, as on WebAssembly (the same one fails,
`SUBTYPEP-COMPLEX.8`), in half a minute on 32 threads.  A native program has
its arguments in `*posix-argv*` and the working directory in
`*default-pathname-defaults*` from its start.

`.github/workflows/clairn.yml` (on main and every day) builds Clairn (github.com/cxxxr/clairn, a web
browser in Common Lisp) natively on Linux and macOS, runs its tests
(`scripts/test-native`) and the checks of its milestones M4 to M7
(`scripts/check-m4 native` ...: pages laid out as Chrome lays them out,
TodoMVC driven by events).  Its window, fonts and TLS are SDL2, FreeType,
HarfBuzz and OpenSSL through CFFI, as in its SBCL version.  On Linux x86-64
(32 threads) the program builds in 7 minutes, and its 627 tests pass, as on
SBCL.  On a runner of GitHub, whose fonts are not those of the system the
tests and checks were written on, some tests of text widths fail and some
pages are laid out otherwise than Chrome lays them out, on SBCL too: there
the native program is not to fail a test or a check of M4 to M6 that passes
on SBCL on the same runner, and TodoMVC (M7) is to pass.

## Build times

`tests/hello.lisp` on an 8-core Linux machine:

| | wall | CPU |
|---|---|---|
| translation (SBCL) | 1.3 s | |
| C, `-O0` | 7 s | 81 s |
| C, `-O1` | 45 s | 256 s |
| C, `-O1`, `--shake` (1.9 MB of wasm) | 3.4 s | 26 s |

The C is split into files of functions (`part-K.c`) and of globals
(`globals-K.c`) of about 2 MB each (`CLYSM_NATIVE_PART_BYTES`), compiled in
parallel, the largest first.  The time and memory a C compiler takes grow
with the size of a file, and the build waits for the slowest: the files were
of a number of functions each, and of the program of Clairn's tests (51 MB of
wasm, 385 MB of C) the largest had 25 MB of C, and the slowest took 220 s
at `-O2`.  The code
that runs once is compiled at `-O0`, where optimizing it takes long and
gains little: the initializers of the globals, and `cold-K.c`, the huge
functions without loops (those of a saved image that fill its arrays, 6 MB
of C for one) and the pieces of a long initializer (a constant of 134,000
conses: 21 MB of C).  Clairn's tests on a 16-core (32 threads) machine:

| | C wall | C CPU | memory (all the cc) |
|---|---|---|---|
| before, `-O2`, 12 jobs | 330 s | 2900 s | 20 GB |
| `-O2`, 32 jobs | 140 s | 3900 s | 18 GB |
| `-O1`, 32 jobs | 85 s | 2400 s | 18 GB |

(The CPU time is larger with 32 jobs because two jobs share a core.)

A global whose initializer is a long constant (a quoted list of thousands of
elements, as the tables of Flexi Streams and Babel) is one expression that
deep: its slots are elements of an array for each class, not that many
variables, and the depth of the operand stack is kept, not counted for each
value (`tests/cases/long-literal-list.lisp`: translation from 27 s to 1 s,
the whole build from 82 s to 42 s).
