# OS threads in native programs

A native program can start a pthread to run a compiled Lisp closure in the same
nonmoving heap as the UI. Green threads still share the program's main Lisp
thread. This gives a worker CPU time while the UI is in Lisp or waiting for
input, and lets the existing green scheduler continue to own one run queue and
one set of file descriptors. WebAssembly and both Bordeaux Threads packages
(`bt` and `bt2`) retain their green-thread APIs.

## Passing work to the UI

```lisp
(let* ((box (sys:make-mailbox))
       (thread (sys:make-os-thread
                (lambda () (sys:mailbox-send box (search-document document)))
                :name "search")))
  (unwind-protect
       (display-result (sys:mailbox-receive box))
    (sys:join-os-thread thread)
    (sys:close-mailbox box)))
```

The worker starts with the global values of specials and fresh handler and
restart state. Captured lexical objects are shared. The name labels the Lisp
handle. Join once, from another thread. It waits for exit, reclaims the
pthread and its registry entry, and returns the primary result or signals the
worker's saved error. The main program's exit ends the process. Join and OS
mutex acquisition block the calling OS thread, including its green threads.

A mailbox is a FIFO of ordinary Lisp objects protected by its own mutex. The
queue cells, head and tail are traced Lisp references. `mailbox-send` links a
message under the lock. `mailbox-receive` returns the message and true. With
`:wait nil` it returns two NILs for an empty queue. To integrate with an
external event loop, poll the read descriptor from `mailbox-fd` and take
messages with `:wait nil`. Leave the pipe byte for the mailbox to consume.
The empty-to-nonempty transition writes one byte and removal of the last
message reads it under the same lock. Thus a burst needs only one byte and
readiness survives a partial drain. A blocking receive on a green thread
uses the scheduler's normal descriptor wait. Call `close-mailbox` once after
all senders, receivers and external descriptor watches have finished.

`make-os-mutex`, `os-mutex-lock`, `os-mutex-unlock` and `with-os-mutex`
provide a nonrecursive pthread mutex. `make-os-condition` creates a pthread
condition variable. Under the same mutex, test the predicate in a loop around
`os-condition-wait`, which releases the mutex during the wait and reacquires
it before returning. Update the predicate under that lock and call
`os-condition-notify` (optional true argument to broadcast). Release unused
resources with `destroy-os-condition` and `destroy-os-mutex` after their
last user exits. These native handles require a single owner for destruction.
A green thread holding an OS mutex must finish its critical section before
yielding or waiting on another green thread.

## Allocation and collection

The original inline size-class bump allocator runs until the first worker
starts. From then on all allocators take the world mutex, including for
large objects and lazy sweep. Ordinary computation runs outside the mutex.
This initial implementation pays for one lock per allocation to keep one
set of bump cursors and one nursery budget. Per-thread allocation buffers
would need to report every outstanding run to the lazy sweeper.

When the budget expires or Lisp explicitly requests GC, the collecting
mutator holds the mutex, sets the atomic stop flag and waits on a condition
until each other registered mutator has published a stopped frame. Waiting
releases the mutex so another allocator can acknowledge the request.
Generated function entries and loop headers poll independently of green
interrupt checks. These points are outside object construction. The
collector resumes all mutators after root marking, card processing and sweep.
Dirty-card stores from different threads use atomic byte writes, including
range barriers. A collection still pauses the UI. The pause depends on the
live heap and the time to the last safepoint.

Each stopped mutator publishes its current stack top and stack pointer after
spilling registers. GC scans that interval conservatively, as well as the
collector's own stack, its saved registers, each thread's extra argument
registers, exception and TLS reference slots, and startup closures in the
pthread registry. The main thread's suspended coroutine stacks still use
`coro.c`'s saved register frames. Worker admission, exit and removal share
the world mutex. An entry roots the closure even before its new pthread has
a Lisp stack.

A generated FFI wrapper saves registers and retains its object and pointer
arguments in the published frame before entering C. A thread in poll,
sleep, pthread join, mutex or condition wait, or a blocking foreign call
therefore already counts as stopped. Return to Lisp waits for the collector
to finish. Generated C callbacks on an attached thread temporarily re-enter
as active mutators. Stack switches, explicit collection and worker creation
are active runtime operations. Foreign code can operate on pinned raw octets.
Keep a Lisp owner live for pointers retained beyond a call, including objects
returned to C by callbacks. Foreign code must use a Lisp callback to modify
traced references. Callback entry on an unattached foreign pthread is
unsupported.

## Dynamic state

Compiled code binds a special by pushing a pair of symbol and **current
value** onto the active binding vector (`rt_bind`, inline in
`native/rt/clysm-rt.h`; the translation calls it in place of the module's
`:BIND`, and `rt_unbind` in place of `:UNBIND-TO`). Symbol-value field reads
and writes resolve the innermost matching entry, falling back to the shared
symbol field for an unbound special. The same path handles compiled special
references, SET, BOUNDP and MAKUNBOUND. Unwinding pops to the saved depth
and clears the abandoned entries. The Wasm interpreter used during the
build still uses its own binding protocol.

A read finds the entry without searching the vector. Each pthread has a
table `rt_bslot` of 4096 buckets, chosen by a hash of the symbol's address
(the collector does not move objects): a bucket holds the value slot of the
innermost entry of a symbol of that bucket, or null, and `rt_bprev` links
each entry to the previous one of its bucket. A read tests the bucket inline:
null means the global value, and an entry of the same symbol is the value;
only a symbol that shares its bucket with one bound later follows the links.
`rt_bind` and `rt_unbind` keep the table, `rt_bind_room` rebuilds it when the
vector grows, and switching green threads (`rt_install_bindings`) clears
the outgoing stack's buckets and indexes the incoming one. So the cost of a
read does not depend on how many bindings are live (with a search of the
vector, the evaluator's code was up to 50% slower and a special bound in a
loop several times slower).

`rt_bind` writes the entries without the write barrier: the collector scans
the live entries of each thread's active vector as roots
(`rt_scan_threads`), and a vector put aside by a green thread switch has
its cards marked then.

Each pthread has its own binding vector and depth, multiple-value vector and
count, poll counter, arithmetic scratch, hash cache, pending non-local exit
state and C handler chain. Switching green threads installs the saved vector
and depth. No green thread swaps values into shared symbols.

## Sharing rules for this step

* Send immutable input to a worker, or give it exclusive ownership. Sending
  a message publishes prior writes through the mailbox mutex. A sender that
  continues to mutate the same object needs a lock shared by its readers.
* Shared conses, arrays, lexical cells and global special values have ordinary
  loads and stores. Protect concurrent access with an OS mutex whenever any
  participant writes. Green locks coordinate only the main thread's green
  computations.
* Confine hash tables and streams to an owner or serialize their complete
  operations. Initialization of a cached instance identity hash is also a
  write. Keep package mutation, class/method changes, compiler/eval and
  lazy initialization of shared library state on the main thread, without
  overlapping worker access to that state. This step does not audit arbitrary
  library calls for hidden caches, readtable mutation or shared linear-memory
  scratch. Separate file descriptors and FFI octet buffers can be used by
  workers for independent I/O.
* Start green threads on the main OS thread. Worker cancellation, cross-thread
  Lisp interrupts, worker-side green scheduling, detached handles and automatic
  foreign-resource finalization are outside this API.

The native regression program is `tests/native/os-threads.lisp`. It checks
retained objects across forced collections, simultaneous dynamic bindings,
a condition-variable start barrier, descriptor wakeup, and timer service
during two CPU-bound jobs. It prints serial and parallel wall times and the
largest main-loop service interval on stderr. For collection counts and
phase timing set `CLYSM_GC_VERBOSE=1` and `CLYSM_NURSERY_MB=1`.
