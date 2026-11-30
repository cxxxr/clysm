// Clysm host runtime for Node.js: instantiates a compiled Lisp module.
//   node host/run.mjs MODULE.wasm [ARGS...]
import fs from 'node:fs';
import { Worker, isMainThread, workerData } from 'node:worker_threads';
import { fileURLToPath } from 'node:url';

// The modules that only one of the threads needs are imported by it (the
// main thread starts the worker sooner): the worker's
let makeImports, installSourceMap, imageBuild, imageHeader, compileImageModules, loadImage,
  byteSources, instrumentWasm, withEagerHints, imageWithOctets, installSaveImage, nodeModuleAccess;
async function importCommon() {
  if (makeImports) return;
  ({ makeImports, installSourceMap, imageBuild, imageHeader, compileImageModules, loadImage,
     byteSources, instrumentWasm, withEagerHints, imageWithOctets, installSaveImage } = await import('./common.mjs'));
}
async function importWorkerModules() {
  await importCommon();
  if (!nodeModuleAccess) ({ nodeModuleAccess } = await import('./lib.mjs'));
}
// and the main thread's, when the worker first asks for a socket or a process
let net, makeProcessManager;
async function importMainModules() {
  if (net) return;
  net = (await import('node:net')).default;
  ({ makeProcessManager } = await import('./process.mjs'));
}

// CLYSM_TRACE_START=1: the times of the steps of starting (milliseconds
// since the process started), on stderr when the process exits
const marks = process.env.CLYSM_TRACE_START ? [['run.mjs', performance.now()]] : null;
const mark = (name) => { if (marks) marks.push([name, performance.now()]); };
if (marks) process.on('exit', () => {
  mark('exit');
  let last = 0;
  console.error(marks.map(([n, t]) => { const d = t - last; last = t; return `${n} ${t.toFixed(1)} (+${d.toFixed(1)})`; }).join('\n'));
});

// The end of the process.  When the program has returned, Node.js first
// runs the tasks that the engine has queued for the main thread, among them
// the steps of a collection of the old generation that had begun (loading
// ASDF reaches the heap's first limit: 8 to 12 ms, every time), and when the
// event loop is empty it tears down the environment and the heap (5 ms
// after `--eval t`).  Neither is of use to a process that ends:
// * when the exit event has run its listeners, the process ends at once
//   (as process.exit() does), unless a listener was added after this one;
// * when the program's main function has returned (__clysm_main_done,
//   called by SYS::%MAIN-DONE) and the promise jobs queued have run, the
//   process exits if nothing is left that would run later: nothing keeps
//   the event loop alive (a timer, a socket, a file being read, a process),
//   no beforeExit listener is there, and the engine owes the program no
//   promise that the event loop does not know of (a module being compiled,
//   Atomics.waitAsync).
// CLYSM_SLOW_EXIT=1 leaves both to Node.js.  (In the process's main thread:
// a worker's end is its own.)
const slowExit = !!process.env.CLYSM_SLOW_EXIT;
if (!slowExit && isMainThread && typeof process.reallyExit === 'function') {
  const atExit = (code) => {
    const listeners = process.listeners('exit');
    if (listeners[listeners.length - 1] === atExit) process.reallyExit(process.exitCode ?? code);
  };
  process.on('exit', atExit);
}
let enginePromises = 0;
function countEnginePromises() {
  const counted = (p) => { enginePromises++; const done = () => { enginePromises--; }; p.then(done, done); };
  for (const name of ['compile', 'instantiate', 'compileStreaming', 'instantiateStreaming']) {
    const f = WebAssembly[name];
    if (typeof f === 'function') WebAssembly[name] = function (...args) { const p = f.apply(this, args); counted(p); return p; };
  }
  const waitAsync = Atomics.waitAsync;
  if (typeof waitAsync === 'function') {
    Atomics.waitAsync = function (...args) { const r = waitAsync.apply(this, args); if (r.async) counted(r.value); return r; };
  }
}
function installMainDone(state) {
  if (slowExit) return;
  countEnginePromises();
  const nothingLeft = () => {
    if (enginePromises !== 0 || process.listenerCount('beforeExit') !== 0) return false;
    const active = process.getActiveResourcesInfo();
    // (but the host's own flush of what the program wrote in this turn: nodePlatform)
    return active.length === 0 || (active.length === 1 && active[0] === 'Immediate' && state.flushPending());
  };
  let checking = false;
  globalThis.__clysm_main_done = () => {
    if (checking) return;
    checking = true;
    // Node.js runs the functions of process.nextTick when the queue of
    // promise jobs is empty, before it goes on to the engine's tasks and
    // the event loop: what the program left to run in this turn has run
    // then (twice: a job may have asked for a tick itself)
    process.nextTick(() => process.nextTick(() => {
      checking = false;
      if (nothingLeft()) { mark('nothing left'); state.flush(); writeTrace(); process.exit(); }
    }));
  };
}

// the program's file, arguments and whether its input is a terminal
let programData = null;
// whether the program runs in the process's main thread (and ends the process)
let inProcessThread = false;

// file system access for the Lisp side (pathnames, directories)
globalThis.__clysm_fs = fs;

// With CLYSM_TRACE_FILES=FILE, the files the program reads and the paths it
// looks at are written to FILE as JSON { read: [...], seen: [...] } when it
// exits (Lem on Clysm, cxxxr/lem's frontends/clysm/, packs those files for a page without a server).
const traceFile = process.env.CLYSM_TRACE_FILES;
const traced = { read: new Set(), seen: new Set() };
const traceRead = (path) => { if (traceFile && typeof path === 'string') traced.read.add(path); };
function writeTrace() {
  if (traceFile) {
    fs.writeFileSync(traceFile, JSON.stringify({ read: [...traced.read], seen: [...traced.seen] }));
  }
}
if (traceFile) {
  globalThis.__clysm_fs = new Proxy(fs, {
    get(target, name) {
      const value = target[name];
      if (typeof value !== 'function') return value;
      return (...args) => {
        // (file streams read with openSync and readSync)
        if (typeof args[0] === 'string') {
          const read = name === 'readFileSync' || (name === 'openSync' && (args[1] === undefined || args[1] === 'r'));
          (read ? traced.read : traced.seen).add(args[0]);
        }
        return value.apply(target, args);
      };
    },
  });
}
// octets of a file (compiled modules in fasls); the last file read is cached
{
  let cachedPath = null, cachedBuf = null, cachedMtime = 0;
  globalThis.__clysm_read_bytes = (path, offset, length) => {
    const mtime = fs.statSync(path).mtimeMs;
    if (path !== cachedPath || mtime !== cachedMtime) {
      cachedBuf = fs.readFileSync(path); cachedPath = path; cachedMtime = mtime;
    }
    traceRead(path);
    const bytes = new Uint8Array(cachedBuf.buffer, cachedBuf.byteOffset + offset, length);
    byteSources.set(bytes, { path, offset });
    return bytes;
  };
}
// the Clysm installation directory (REQUIRE finds bundled modules there)
globalThis.__clysm_root = fileURLToPath(new URL('..', import.meta.url));

// all of TEXT to FD: a pipe the parent reads (spawn's stdio 'pipe') is
// non-blocking, and a write to it when it is full fails with EAGAIN or
// writes a part
const sleepCell = new Int32Array(new SharedArrayBuffer(4));
function writeAll(fd, text) {
  const buf = Buffer.from(text, 'utf8');
  let done = 0;
  while (done < buf.length) {
    try { done += fs.writeSync(fd, buf, done, buf.length - done); }
    catch (e) { if (e.code !== 'EAGAIN') throw e; Atomics.wait(sleepCell, 0, 0, 1); }
  }
}

function nodePlatform(state, args) {
  const out = { 1: [], 2: [] };
  let flushScheduled = false;
  const flush = () => {
    for (const fd of [1, 2]) {
      if (out[fd].length) { writeAll(fd, out[fd].join('')); out[fd] = []; }
    }
  };
  // output written by Lisp code that JavaScript calls later (a timer, a
  // promise) is written out when that task ends
  const scheduleFlush = () => {
    if (!flushScheduled) { flushScheduled = true; setImmediate(() => { flushScheduled = false; flush(); }); }
  };
  state.flush = flush;
  state.flushPending = () => flushScheduled;
  state.writeText = (fd, text) => { flush(); writeAll(fd, text); };
  const stdinBuf = Buffer.alloc(1);
  // octets read ahead by stdinWait (a thread that waits for input without
  // blocking the others, runtime/thread.lisp)
  let stdinAhead = null, stdinAheadPos = 0, stdinEof = false;
  globalThis.__clysm_stdin = {
    ready: () => stdinEof || (stdinAhead !== null && stdinAheadPos < stdinAhead.length),
    wait: () => new Promise((resolve) => {
      const buf = Buffer.alloc(65536);
      fs.read(0, buf, 0, buf.length, null, (err, n) => {
        if (err && err.code === 'EAGAIN') { setTimeout(() => resolve(false), 10); return; }
        if (err || n === 0) stdinEof = true;
        else { stdinAhead = buf.subarray(0, n); stdinAheadPos = 0; }
        resolve(true);
      });
    }),
  };
  const readByte = () => {
    if (stdinAhead !== null && stdinAheadPos < stdinAhead.length) return stdinAhead[stdinAheadPos++];
    if (stdinEof) return -1;
    try {
      const n = fs.readSync(0, stdinBuf, 0, 1, null);
      return n === 0 ? -1 : stdinBuf[0];
    } catch (e) { if (e.code === 'EAGAIN') return readByte(); return -1; }
  };
  return {
    write_char(fd, code) {
      const o = out[fd] || out[1];
      o.push(String.fromCodePoint(code));
      if (fd === 2 || o.length > 8192) flush(); else scheduleFlush();
    },
    read_char() {
      flush();
      const b = readByte();
      if (b < 0) return -1;
      if (b < 0x80) return b;
      const n = b >= 0xF0 ? 3 : b >= 0xE0 ? 2 : 1;
      let cp = b & (0x3F >> n);
      for (let i = 0; i < n; i++) cp = (cp << 6) | (readByte() & 0x3F);
      return cp;
    },
    exit(code) { flush(); writeTrace(); process.exit(code); },
    flush() { flush(); },
    file_open(mode) {
      // the file name was accumulated by put_char_buf
      const name = state.nameBuf; state.nameBuf = '';
      try {
        if (mode === 0 || mode === 3) {
          // 0: text (UTF-8), 3: binary (one char per octet)
          traceRead(name);
          const data = fs.readFileSync(name, mode === 3 ? 'latin1' : 'utf8');
          state.setCharBuf(data);
          return data.length;
        }
        const content = state.writeBuf || ''; state.writeBuf = '';
        fs.writeFileSync(name, mode === 2 ? Buffer.from(content, 'latin1') : content);
        return 0;
      } catch (e) { return -1; }
    },
    argc() { return args.length; },
    arg_len(i) { return args[i].length; },
    arg_char(i, j) { return args[i].codePointAt(j); },
    debug_mode() { return process.env.CLYSM_DEBUG ? 1 : 0; },
    is_tty() { return (process.env.CLYSM_INTERACTIVE || programData?.tty) ? 1 : 0; },
  };
}

// The build of the image in the file PATH (its custom section clysm.build,
// at its end: see with-build-section in src/driver.lisp), read without
// reading the file, or null
function fileBuild(path) {
  try {
    const fd = fs.openSync(path, 'r');
    try {
      const size = fs.fstatSync(fd).size, n = Math.min(size, 64);
      const tail = Buffer.alloc(n);
      fs.readSync(fd, tail, 0, n, size - n);
      const at = tail.lastIndexOf('\x0bclysm.build', undefined, 'latin1');
      if (at < 2 || tail[at - 2] !== 0 || tail[at - 1] !== n - at) return null;
      return tail.subarray(at + 12).toString('latin1');
    } finally { fs.closeSync(fd); }
  } catch (e) { return null; }
}

// The heap image of the file PATH, for the image of build BUILD (null: not
// known), read in two steps: { build, octets, rest }, where OCTETS are the
// image's octets as it starts from it (imageOctets in host/common.mjs), read
// first (they are compiled while the rest is read), or null (when BUILD is
// not the image's, or the file does not have them), and REST() reads the
// rest and returns the whole file.  Null if there is no file.
function readHeapImage(path, build) {
  let fd;
  try { fd = fs.openSync(path, 'r'); } catch (e) { return null; }
  const size = fs.fstatSync(fd).size;
  const file = Buffer.allocUnsafe(size);
  let done = 0;
  const upto = (end) => { while (done < end) { const n = fs.readSync(fd, file, done, end - done, done); if (n <= 0) break; done += n; } };
  const rest = () => { upto(size); fs.closeSync(fd); return done === size ? file : null; };
  let octets = null;
  try {
    // (the header as imageHeader reads it)
    upto(Math.min(size, 65536));
    const length = size >= 12 ? file.readUInt32LE(8) : 0;
    if (build && file.toString('latin1', 0, 8) === 'CLYSMIMG' && 12 + length <= done) {
      const header = JSON.parse(file.toString('utf8', 12, 12 + length));
      const start = ((12 + length + 7) & ~7) + (header.image?.offset ?? 0);
      if (header.build === build && header.image && start + header.image.length <= size) {
        upto(start + header.image.length);
        octets = file.subarray(start, start + header.image.length);
        // (they end with the image's clysm.build section: a file rewritten
        // by a tool that does not know them may have left their place stale)
        const tail = octets.subarray(Math.max(0, octets.length - 64)).toString('latin1');
        if (!tail.endsWith('\x0bclysm.build' + build)) octets = null;
      }
    }
  } catch (e) { octets = null; }
  return { build, octets, rest };
}

// Start the image of the file PATH: from the heap image FILE (octets, with
// its HEADER) if there is one for it, else by its toplevel forms.  BYTES
// are the image's octets, and COMPILED a promise of the module being
// compiled (from the image's octets as it starts from the heap image, if
// FILE has them: imageOctets).
const TRAIN_TABLE = 192 << 20;   // (in the linear memory, above any heap image)
export async function runModule(path, args = [], { bytes = null, compiled = null, file = null, header = null,
                                                   training = null } = {}) {
  await importWorkerModules();
  const state = { ...nodeModuleAccess() };
  mark('worker modules imported');
  if (inProcessThread) installMainDone(state);
  const imports = makeImports(state, nodePlatform(state, args));
  mark('imports made');
  // (the image itself, for SAVE-IMAGE, which saves it as it starts from the heap image)
  if (process.env.CLYSM_SAVE_IMAGE) state.imageBytes = bytes;
  const modules = header && compileImageModules(file, header, undefined, (p) => fs.readFileSync(p));
  modules?.catch(() => {});
  let instance;
  try {
    let module;
    try {
      module = await (compiled || WebAssembly.compile(bytes));
      mark('image compiled');
    } catch (e) {
      // (the octets of the heap image are not the image's: the image itself)
      if (bytes) throw e;
      bytes = fs.readFileSync(path);
      module = await WebAssembly.compile(bytes);
    }
    // (a module for the native back end, docs/NATIVE.md, run here when it
    // is built, src/preinit.lisp: its C functions are not here)
    for (const imp of WebAssembly.Module.imports(module)) {
      if (imp.module === 'c' || imp.module === 'cptr' || imp.module === 'cop') {
        (imports[imp.module] ??= {})[imp.name] = imp.name === 'native:i()' ? () => 0 : () => {
          throw new Error(`${imp.module} ${imp.name}: only in a native program`);
        };
      }
    }
    instance = await WebAssembly.instantiate(module, imports);
    mark('image instantiated');
    installSourceMap(state, module);
    state.instance = instance;
    state.module = module;
    state.build = imageBuild(module);
    // with CLYSM_SAVE_IMAGE set, the modules compiled in the image are
    // recorded, for SAVE-IMAGE (runtime/image.lisp)
    // (=fasls: the modules read from fasls are referred to, not saved)
    if (process.env.CLYSM_SAVE_IMAGE) { state.modules = []; installSaveImage(state); }
    if (process.env.CLYSM_SAVE_IMAGE === 'fasls') state.imageFasls = true;
  } catch (e) {
    console.error('instantiate failed:', e.message);
    process.exit(3);
  }
  let restored = false;
  if (training && header) {
    const memory = instance.exports.memory;
    const pages = Math.ceil((TRAIN_TABLE + training.count) / 65536);
    if (memory.buffer.byteLength < pages * 65536) memory.grow(pages - memory.buffer.byteLength / 65536);
    process.on('exit', () => {
      if (!restored) return;
      const ran = new Uint8Array(instance.exports.memory.buffer, TRAIN_TABLE, training.count);
      const functions = [];
      for (let f = 0; f < training.count; f++) if (ran[f]) functions.push(f);
      fs.writeFileSync(process.env.CLYSM_IMAGE,
                       imageWithOctets(file, header, withEagerHints(training.octets, functions)));
    });
  }
  if (header) {
    try {
      await loadImage(state, file, header, await modules);
      mark('heap image loaded');
      restored = true;
    } catch (e) {
      console.error(';; the heap image could not be loaded:', e.message);
      state.codeIndex = null;
      // (the image itself: the one compiled may be the image as it starts from the heap image)
      bytes ??= fs.readFileSync(path);
      state.module = await WebAssembly.compile(bytes);
      instance = await WebAssembly.instantiate(state.module, imports);
      state.instance = instance;
    }
  }
  try {
    if (restored) instance.exports.image_resume(); else instance.exports._start();
  } catch (e) {
    state.flush();
    if (e instanceof WebAssembly.Exception) {
      console.error(';; uncaught Lisp non-local exit (throw/return-from to an exited extent)');
    } else {
      console.error(';; runtime trap:', e.stack ? state.mapStack(e.stack) : e);
    }
    process.exit(2);
  }
  mark('program done');
  state.flush();
}

// ---------------------------------------------------------------------------
// Synchronous TCP sockets for the Lisp side (used e.g. by Quicklisp).
// The Lisp program runs in a worker; a socket operation posts a request to
// the main thread, which performs it with node:net, and the worker blocks on
// Atomics.wait until the reply is in the shared buffer.
//   control: [state, status, length]  (state 0 = waiting, 1 = done)
const NET_DATA_BYTES = 1 << 20;

// [3]: incremented when data arrives on any socket (read without a call:
// a program can tell cheaply whether a socket may have input, see dataSeq)
//
// A worker with threads (runtime/thread.lisp) waits for a read, a connection
// or an accept without blocking: the request has an id (reqId) and the reply
// is a message, { clysmNetReply: id, status, bytes }, while the other
// threads run.
function makeNetServer(worker, sab) {
  const ctrl = new Int32Array(sab, 0, 3);
  const seq = new Int32Array(sab, 12, 1);
  const data = new Uint8Array(sab, 16);
  const sockets = new Map();
  let nextId = 1;
  const syncReply = (status, bytes) => {
    const n = Math.min(bytes.length, data.length);
    data.set(bytes.subarray(0, n));
    ctrl[1] = status; ctrl[2] = n;
    Atomics.store(ctrl, 0, 1);
    Atomics.notify(ctrl, 0);
  };
  // a reply: { ok(bytes), fail(error) }
  const replier = (send) => ({
    ok: (bytes = new Uint8Array(0)) => send(0, bytes),
    fail: (e) => send(1, Buffer.from(String((e && e.message) || e), 'utf8')),
  });
  const syncR = replier(syncReply);
  const asyncR = (id) => replier((status, bytes) =>
    worker.postMessage({ clysmNetReply: id, status, bytes: Buffer.from(bytes).toString('latin1') }));
  const tryRead = (s, max, r) => {
    if (s.chunks.length) {
      let chunk = s.chunks[0];
      if (chunk.length > max) { s.chunks[0] = chunk.subarray(max); chunk = chunk.subarray(0, max); }
      else s.chunks.shift();
      r.ok(chunk); return true;
    }
    if (s.error) { r.fail(s.error); return true; }
    if (s.ended) { r.ok(); return true; }
    return false;
  };
  const servers = new Map();
  // the reads waiting for data: [{ max, r }]
  const wake = (s) => { while (s.waiting.length && tryRead(s, s.waiting[0].max, s.waiting[0].r)) s.waiting.shift(); };
  const track = (sock) => {
    const s = { sock, chunks: [], ended: false, error: null, waiting: [] };
    sock.on('data', (b) => { s.chunks.push(b); Atomics.add(seq, 0, 1); wake(s); });
    sock.on('end', () => { s.ended = true; Atomics.add(seq, 0, 1); wake(s); });
    sock.on('close', () => { s.ended = true; Atomics.add(seq, 0, 1); wake(s); });
    return s;
  };
  // the accepts waiting for a connection: [r]
  const wakeServer = (sv) => {
    while (sv.waiting.length && (sv.pending.length || sv.error)) {
      const r = sv.waiting.shift();
      if (sv.pending.length) {
        const s = sv.pending.shift(); const id = nextId++; sockets.set(id, s);
        r.ok(Buffer.from(String(id)));
      } else r.fail(sv.error);
    }
  };
  let processes = null;
  const netOp = (op, args, r) => {
    if (op === 'connect') {
      const [host, port] = args;
      // a null port: HOST is the path of a Unix domain socket
      const sock = (port === null || port === undefined) ? net.connect({ path: host }) : net.connect({ host, port });
      const s = track(sock);
      sock.once('connect', () => {
        const id = nextId++; sockets.set(id, s);
        sock.on('error', (e) => { s.error = e; wake(s); });
        r.ok(Buffer.from(String(id)));
      });
      sock.once('error', (e) => { if (![...sockets.values()].includes(s)) r.fail(e); });
    } else if (op === 'listen') {
      // a server: connections that arrive are queued until accepted
      const [host, port] = args;
      const server = net.createServer();
      const sv = { server, pending: [], waiting: [], error: null };
      server.on('connection', (sock) => {
        const s = track(sock);
        sock.on('error', (e) => { s.error = e; wake(s); });
        sv.pending.push(s); Atomics.add(seq, 0, 1); wakeServer(sv);
      });
      server.once('error', (e) => { if (!servers.has(sv.id)) r.fail(e); else { sv.error = e; wakeServer(sv); } });
      server.listen({ host: host || undefined, port }, () => {
        sv.id = nextId++; servers.set(sv.id, sv);
        r.ok(Buffer.from(sv.id + ' ' + server.address().port));
      });
    } else if (op === 'accept') {
      const sv = servers.get(args[0]);
      if (!sv) r.fail('the server is closed');
      else { sv.waiting.push(r); wakeServer(sv); }
    } else if (op === 'close-server') {
      const sv = servers.get(args[0]);
      if (sv) {
        sv.server.close(); servers.delete(args[0]);
        for (const w of sv.waiting) w.fail('the server is closed');
        sv.waiting = [];
      }
      r.ok();
    } else if (op === 'write') {
      const s = sockets.get(args[0]);
      s.sock.write(Buffer.from(args[1], 'latin1'), (e) => (e ? r.fail(e) : r.ok()));
    } else if (op === 'read') {
      const s = sockets.get(args[0]);
      const max = Math.min(args[1], NET_DATA_BYTES);
      if (!s) r.ok();
      else if (s.waiting.length || !tryRead(s, max, r)) s.waiting.push({ max, r });
    } else if (op === 'available') {
      // is a read possible without waiting?
      const s = sockets.get(args[0]);
      r.ok(Buffer.from(s && (s.chunks.length || s.ended || s.error) ? '1' : '0'));
    } else if (op === 'close') {
      const s = sockets.get(args[0]);
      if (s) {
        s.sock.destroy(); sockets.delete(args[0]);
        s.ended = true; wake(s);
      }
      r.ok();
    } else r.fail('unknown socket operation ' + op);
  };
  worker.on('message', async (m) => {
    if (!m || (m.clysmProc === undefined && m.clysmNet === undefined)) return;
    // (the replies keep the order of the requests: each waits for the same import)
    await importMainModules();
    processes ??= makeProcessManager();
    if (m && m.clysmProc !== undefined && m.reqId !== undefined) {
      // the same, answered by a message (a thread waits for it)
      Promise.resolve().then(() => processes[m.op](...m.args)).then(
        (v) => worker.postMessage({ clysmProcReply: m.reqId, status: 0, value: v === undefined ? null : v }),
        (e) => worker.postMessage({ clysmProcReply: m.reqId, status: 1, value: String((e && e.message) || e) }));
      return;
    }
    if (m && m.clysmProc !== undefined) {
      // a call of the process manager (host/process.mjs): the value is sent
      // as octets (status 0), JSON (2), null (3) or text (4)
      Promise.resolve().then(() => processes[m.op](...m.args)).then((v) => {
        if (v instanceof Uint8Array) syncReply(0, v);
        else if (v === null || v === undefined) syncReply(3, new Uint8Array(0));
        else if (typeof v === 'string') syncReply(4, Buffer.from(v, 'utf8'));
        else syncReply(2, Buffer.from(JSON.stringify(v), 'utf8'));
      }, syncR.fail);
      return;
    }
    if (!m || m.clysmNet === undefined) return;
    const r = m.reqId === undefined ? syncR : asyncR(m.reqId);
    try { netOp(m.op, m.args, r); } catch (e) { r.fail(e); }
  });
}

function installNetClient(port, sab) {
  const ctrl = new Int32Array(sab, 0, 3);
  const seq = new Int32Array(sab, 12, 1);
  const data = new Uint8Array(sab, 16);
  const call = (op, ...args) => {
    Atomics.store(ctrl, 0, 0);
    port.postMessage({ clysmNet: 1, op, args });
    Atomics.wait(ctrl, 0, 0);
    const bytes = Buffer.from(data.subarray(0, ctrl[2]));
    if (ctrl[1] !== 0) throw new Error(bytes.toString('utf8'));
    return bytes;
  };
  // requests answered by a message (the port keeps the worker alive only
  // while one is pending)
  const pending = new Map();
  let nextReq = 1;
  port.on('message', (m) => {
    if (!m) return;
    const id = m.clysmNetReply !== undefined ? m.clysmNetReply : m.clysmProcReply;
    if (id === undefined) return;
    const p = pending.get(id);
    if (!p) return;
    pending.delete(id);
    if (pending.size === 0) port.unref();
    if (m.clysmProcReply !== undefined) {
      if (m.status === 0) p.resolve(m.value); else p.reject(new Error(m.value));
    } else if (m.status === 0) p.resolve(m.bytes);
    else p.reject(new Error(Buffer.from(m.bytes, 'latin1').toString('utf8')));
  });
  port.unref();
  const callAsync = (op, ...args) => new Promise((resolve, reject) => {
    const id = nextReq++;
    pending.set(id, { resolve, reject });
    if (pending.size === 1) port.ref();
    port.postMessage({ clysmNet: 1, op, args, reqId: id });
  });
  // the process manager of the main thread, called synchronously
  const callProc = (op, args) => {
    Atomics.store(ctrl, 0, 0);
    port.postMessage({ clysmProc: 1, op, args });
    Atomics.wait(ctrl, 0, 0);
    const status = ctrl[1];
    const bytes = Buffer.from(data.subarray(0, ctrl[2]));
    if (status === 1) throw new Error(bytes.toString('utf8'));
    if (status === 0) return new Uint8Array(bytes);
    if (status === 3) return null;
    if (status === 4) return bytes.toString('utf8');
    return JSON.parse(bytes.toString('utf8'));
  };
  globalThis.__clysm_proc_sync = new Proxy({}, {
    get: (target, op) => (...args) => callProc(op, args.map((a) => (a instanceof Uint8Array ? a : a))),
  });
  // the calls that may wait (a read, the end of a process), for threads
  globalThis.__clysm_proc_async = new Proxy({}, {
    get: (target, op) => (...args) => new Promise((resolve, reject) => {
      const id = nextReq++;
      pending.set(id, { resolve, reject });
      if (pending.size === 1) port.ref();
      port.postMessage({ clysmProc: 1, op, args, reqId: id });
    }),
  });
  // strings carry octets (latin1), one character per octet
  globalThis.__clysm_net = {
    connect: (host, port) => Number(call('connect', host, port).toString()),
    write: (id, octets) => { call('write', id, octets); },
    read: (id, max) => call('read', id, max).toString('latin1'),
    close: (id) => { call('close', id); },
    available: (id) => call('available', id).toString() === '1',
    // a server on HOST (null: all interfaces) and PORT (0: any free port):
    // "ID PORT"
    listen: (host, port) => call('listen', host, port).toString(),
    accept: (id) => Number(call('accept', id).toString()),
    closeServer: (id) => { call('close-server', id); },
    dataSeq: () => Atomics.load(seq, 0),
    // the same, waiting without blocking the worker (promises)
    readAsync: (id, max) => callAsync('read', id, max),
    acceptAsync: (id) => callAsync('accept', id).then(Number),
    connectAsync: (host, port) => callAsync('connect', host, port).then(Number),
  };
}

// Where the program runs.  Deep non-tail recursion is common in Lisp
// programs, and the main thread's stack is the system's (8 MB): a program
// runs in a worker, whose stack can be as large as asked (CLYSM_STACK_MB),
// unless it starts from a heap image.  An image started from one runs its
// function as a computation that can wait (%call-as-main-thread,
// runtime/thread.lisp), on a stack of the engine's whose size the flags
// give in the main thread as well, and the REPL then runs in the main
// thread: starting a worker and ending it cost 30 ms of the 130 of
// `clysm eval t`.  The sockets and processes, which the program calls as if
// they were synchronous (it waits with Atomics.wait while another thread
// answers), are then served by a worker started when first needed.
//   CLYSM_WORKER=1: always in a worker
const selfPath = fileURLToPath(import.meta.url);
const NET_BUFFER_BYTES = 16 + NET_DATA_BYTES;
const stackMb = () => Number(process.env.CLYSM_STACK_MB || 1024);
// The young generation may grow to semi-spaces of 256 MB (CLYSM_NURSERY_MB;
// the engine's default is 64): it grows only while what it holds survives,
// and data that lives for a while (lists being built, a cache) is then
// copied once or not at all instead of twice by scavenges that also lose
// the order of the lists ("Allocation, garbage collection and the engine's
// flags" in docs/INTERNALS.md).  A worker is given it here (the young
// generation is three semi-spaces); the main thread's heap is made before
// this file runs, so bin/clysm gives node --max-semi-space-size.
const nurseryMb = () => Number(process.env.CLYSM_NURSERY_MB || 256);
// Whether the young generation of a worker grows past the engine's own
// limit (64 MB a semi-space) is decided by what its scavenges keep
// ("Allocation, garbage collection and the engine's flags" in
// docs/INTERNALS.md).  The engine grows it when what survived since it last
// grew is more than its size, however little of each scavenge that is: a
// program that keeps part of everything (a compiler) ends with 256 MB that
// save it nothing and cost memory, page faults and longer pauses.  Growing
// pays when what a scavenge keeps dies soon after (a larger space keeps a
// smaller part), or when it keeps nearly all.  nurseryControl runs in the
// worker every 50 ms (superviseNursery below asks for it from the main
// thread; the worker itself never returns to its event loop while the
// program runs): from the collections since its last run (v8.GCProfiler)
// it takes the part of the young generation that each scavenge of
// semi-spaces of 64 MB or more kept, and sets --semi-space-growth-factor,
// which the engine reads at each growth, to 1 (nothing grows) or 2:
//   - growth, as the engine decides, until two scavenges at the present
//     size have been seen (it needs several that keep little before it
//     grows, one or two that keep much);
//   - then growth while they keep 80% or more, or 15% or more unless the last
//     growth was of no use (the part kept is more than 0.7 of what it was
//     at the size before), which holds until they keep 25 points more than
//     they did then (the program does something else).
// Opt-in: CLYSM_NURSERY_ADAPT=1 (off by default: the control opens an inspector
// session into the worker, and it gives back half of what list building gains).
const NURSERY_EARNED = 64 << 20;
function nurseryControl(v8) {
  let profiler = null, size = 0, kept = 0, count = 0, keptBefore = -1, useless = false, keptUseless = 0, factor = 2, runs = 0, oldBefore = 0;
  const space = (stats, name) => stats.heapSpaceStatistics.find((s) => s.spaceName === name);
  return () => {
    // (the profiler records the heap at each collection: only while the
    // semi-spaces are of 32 MB or more, when scavenges are tens a second;
    // those of a young generation of 1 MB are thousands)
    const spaces = v8.getHeapSpaceStatistics(), now = spaces.find((s) => s.space_name === 'new_space');
    const oldUsed = spaces.find((s) => s.space_name === 'old_space')?.space_used_size ?? 0;
    const promoting = oldUsed - oldBefore >= size / 10;   // (since the last run: much survives now)
    oldBefore = oldUsed;
    const large = now && now.space_size >= NURSERY_EARNED;   // (two semi-spaces of 32 MB)
    const report = profiler && profiler.stop();
    // (and once there is nothing to decide, the limit reached or no growth
    // for four scavenges, only while the old generation gains a tenth of a
    // semi-space between two runs, and one run in twenty: recording the
    // heap at each scavenge was 5% of the time of a program whose garbage
    // dies young in semi-spaces of 64 MB)
    const settled = size >= (nurseryMb() << 20) || (factor === 1 && count >= 4);
    profiler = large && (!settled || promoting || ++runs % 20 === 0) ? new v8.GCProfiler() : null;
    profiler?.start();
    let semi = 0;
    for (const gc of report?.statistics ?? []) {
      if (gc.gcType !== 'Scavenge') continue;
      const young = space(gc.beforeGC, 'new_space'), youngAfter = space(gc.afterGC, 'new_space');
      const old = space(gc.beforeGC, 'old_space'), oldAfter = space(gc.afterGC, 'old_space');
      if (!young || !youngAfter || !old || !oldAfter || !young.spaceUsedSize) continue;
      semi = young.spaceSize / 2;
      if (semi !== size) { keptBefore = size && count >= 2 && semi > size ? kept : -1; size = semi; kept = 0; count = 0; }
      const k = Math.min(1, (youngAfter.spaceUsedSize + Math.max(0, oldAfter.spaceUsedSize - old.spaceUsedSize))
                            / young.spaceUsedSize);
      kept = count ? 0.6 * kept + 0.4 * k : k;
      count++;
    }
    if (!semi) return factor;
    let grow = true;
    if (size >= NURSERY_EARNED) {
      if (count >= 2) {
        // (what the size before kept is compared once, with what the program did then)
        if (kept >= 0.8 || (useless && kept > keptUseless + 0.25)) { useless = false; keptBefore = -1; }
        else if (!useless && keptBefore >= 0 && kept > 0.7 * keptBefore) { useless = true; keptUseless = kept; }
        grow = kept >= 0.8 || (kept >= 0.15 && !useless);
      }
    }
    const f = grow ? 2 : 1;
    if (f !== factor) { factor = f; v8.setFlagsFromString('--semi-space-growth-factor=' + f); }
    if (process.env.CLYSM_NURSERY_TRACE) console.error(`;; nursery: semi ${size >> 20} MB, kept ${kept.toFixed(2)} (${count}), before ${keptBefore.toFixed(2)}, factor ${f}`);
    return factor;
  };
}
// The main thread asks the worker to run nurseryControl: through the
// inspector (the NodeWorker domain), whose messages a worker handles at its
// next stack check even while it runs the program, where a message of the
// thread's own port would wait for the event loop.  Started 250 ms after the
// worker (a young generation takes longer than that to reach 64 MB), so a
// short program does not load the inspector.
async function superviseNursery() {
  try {
    const inspector = await import('node:inspector');
    const session = new inspector.Session();
    session.connect();
    let id = 0, waiting = 0;
    session.on('NodeWorker.attachedToWorker', (m) => {
      const sessionId = m.params.sessionId;
      setInterval(() => {
        if (waiting >= 2) return;
        waiting++;
        session.post('NodeWorker.sendMessageToWorker', {
          sessionId,
          message: JSON.stringify({ id: ++id, method: 'Runtime.evaluate',
                                    params: { expression: 'globalThis.__clysm_nursery?.()', returnByValue: true } }) });
      }, 50).unref();
    });
    session.on('NodeWorker.receivedMessageFromWorker', () => { if (waiting) waiting--; });
    session.post('NodeWorker.enable', { waitForDebuggerOnStart: false });
  } catch (e) {}
}
const nurseryAdapts = () => process.env.CLYSM_NURSERY_ADAPT === '1' && nurseryMb() > 64;

async function inMainThread() {
  const env = process.env;
  if (env.CLYSM_WORKER || env.CLYSM_HEAP_MB || !env.CLYSM_IMAGE || env.CLYSM_SAVE_IMAGE) return false;
  // (without JSPI the program would run on the main thread's stack)
  if (typeof WebAssembly.Suspending !== 'function' || typeof WebAssembly.promising !== 'function') return false;
  if (!fs.existsSync(env.CLYSM_IMAGE)) return false;
  // the worker's heap is limited to 4 GB: the main thread's must be as large
  const v8 = await import('node:v8');
  return v8.getHeapStatistics().heap_size_limit >= 4000 * 1048576;
}

// A port to a worker that serves the sockets and processes of a program
// running in the main thread, started when a message is first posted
// (the interface of installNetClient: postMessage, on('message'), ref, unref)
function lazyServerPort(netBuffer) {
  let worker = null, referenced = false;
  const handlers = [];
  const start = () => {
    worker = new Worker(selfPath, { workerData: { netServer: true, netBuffer }, stdin: false });
    for (const h of handlers) worker.on('message', h);
    worker.on('error', (e) => { console.error(';; worker error:', e); process.exit(2); });
    if (!referenced) worker.unref();
    return worker;
  };
  return {
    postMessage: (m) => (worker || start()).postMessage(m),
    on: (event, h) => { handlers.push(h); if (worker) worker.on(event, h); },
    ref: () => { referenced = true; if (worker) worker.ref(); },
    unref: () => { referenced = false; if (worker) worker.unref(); },
  };
}

// Run the program: workerData-like { file, args, tty }; PORT and NETBUFFER
// connect it to the thread that serves its sockets and processes.
async function runProgram(data, port, netBuffer) {
  try {
    const v8 = await import('node:v8');
    // the compiler marks unlikely branches (the branch hinting section of the modules)
    v8.setFlagsFromString('--experimental-wasm-branch-hinting');
    // a function is validated when it is first compiled, as it is compiled
    // then (most of the image's functions and of a fasl's never run): the
    // image compiles in 17 ms instead of 30 (CLYSM_EAGER_VALIDATION=1:
    // every function of every module is validated when the module is
    // made, to check the compiler's code)
    if (!process.env.CLYSM_EAGER_VALIDATION) v8.setFlagsFromString('--wasm-lazy-validation');
    // the functions that a heap image's image names (its compilationHints
    // section: see training below) are compiled with the module
    v8.setFlagsFromString('--experimental-wasm-compilation-hints');
    // the engine copies a function into its callers when its body is at
    // most 500 octets; the step of an integer accumulator is 130 octets
    // longer than the fixnum addition it was (its paths for a boxed integer
    // and an unboxed double), so the functions that were just within the
    // limit stay within it (docs/INTERNALS.md, "Sums of values of unknown
    // type"; CLYSM_WASM_INLINE_MAX=500 is the engine's own)
    v8.setFlagsFromString('--wasm-inlining-max-size=' + (process.env.CLYSM_WASM_INLINE_MAX || '640'));
        // the stacks of computations that can wait (JSPI, the threads of
    // runtime/thread.lisp) as deep as the worker's own (they are limited by
    // --stack-size too, which, set now, leaves the limit of the thread's
    // own stack as it is: the main thread's stays within the system's)
    const kb = stackMb() * 1024;
    v8.setFlagsFromString('--wasm-stack-switching-stack-size=' + kb);
    v8.setFlagsFromString('--stack-size=' + kb);
    if (!isMainThread && nurseryAdapts()) globalThis.__clysm_nursery = nurseryControl(v8);
  } catch (e) {}
  mark('flags set');
  // with CLYSM_IMAGE=FILE, the image starts from the heap image FILE if it
  // was saved by this build of the image (otherwise as usual); the image is
  // then compiled from the octets that FILE has of it (readHeapImage), and
  // the image's own file is not read
  const imagePath = process.env.CLYSM_IMAGE;
  const image = imagePath ? readHeapImage(imagePath, fileBuild(data.file)) : null;
  let bytes = null;
  if (!image?.octets) bytes = fs.readFileSync(data.file);
  // CLYSM_TRAIN_IMAGE=1 (bin/clysm, once it has saved the heap image): the
  // functions of the image that run are noted (instrumentWasm), and the heap
  // image is written again with them named in the image's compilationHints
  // section when the program ends
  const training = process.env.CLYSM_TRAIN_IMAGE && image?.octets ? { octets: image.octets } : null;
  if (training) {
    await importCommon();
    const r = instrumentWasm(image.octets, 0, TRAIN_TABLE);
    training.count = r.count;
    image.octets = r.bytes;
  }
  // the module compiles in V8's threads while this one reads the heap and
  // imports the rest
  mark('image octets read');
  let compiled = WebAssembly.compile(image?.octets || bytes);
  mark('compile started');
  compiled.catch(() => {});
  const file = image && image.rest();
  mark('heap read');
  let header = null;
  if (file) {
    await importCommon();
    header = imageHeader(bytes || image.build || (bytes = fs.readFileSync(data.file)), file);
  }
  if (image?.octets && !header) {
    // (a file cut short: the image itself, which starts as usual)
    bytes = fs.readFileSync(data.file);
    compiled = WebAssembly.compile(bytes);
    compiled.catch(() => {});
  }
  mark('header');
  await importWorkerModules();
  installNetClient(port, netBuffer);
  // the program may run as a computation that can wait (sys::main, threads)
  globalThis.__clysm_deep_async_stacks = true;
  // CLYSM_DOM=1 (bin/clysm.mjs test --dom): a document of happy-dom, found
  // from the working directory, as in a page
  if (process.env.CLYSM_DOM) {
    try {
      const { Window } = nodeModuleAccess().require('happy-dom');
      const window = new Window({ url: 'http://localhost/' });
      for (const k of ['window', 'document', 'navigator', 'location', 'HTMLElement', 'Node', 'Event',
                       'KeyboardEvent', 'MouseEvent', 'CustomEvent', 'requestAnimationFrame', 'getComputedStyle']) {
        if (window[k] !== undefined && globalThis[k] === undefined) {
          globalThis[k] = typeof window[k] === 'function' && /^[a-z]/.test(k) ? window[k].bind(window) : window[k];
        }
      }
      globalThis.window = window;
    } catch (e) {
      console.error(';; CLYSM_DOM: happy-dom is not installed here (npm install happy-dom)');
      process.exit(2);
    }
  }
  await runModule(data.file, data.args, { bytes, compiled, file, header, training });
  writeTrace();
  // the program ends when nothing is left to do: the promises and timers that
  // it made are settled and run first
}

if (isMainThread && process.argv[1] === selfPath) {
  // (whether the input is a terminal is asked for when the REPL starts
  // without arguments: process.stdin makes the stream and its handle, 1.7
  // ms, and the handle of a pipe or a terminal would be among the active
  // resources at the end; tty.isatty makes none)
  const data = {
    file: process.argv[2], args: process.argv.slice(3),
    get tty() {
      const tty = process.getBuiltinModule?.('node:tty');
      const value = tty ? tty.isatty(0) : process.stdin.isTTY;
      Object.defineProperty(data, 'tty', { value, enumerable: true });
      return value;
    },
  };
  if (await inMainThread()) {
    mark('main thread chosen');
    programData = data;
    inProcessThread = true;
    // (as the worker's 'error' below)
    const fail = (e) => { console.error(';; worker error:', e); process.exit(2); };
    process.on('uncaughtException', fail);
    process.on('unhandledRejection', fail);
    const netBuffer = new SharedArrayBuffer(NET_BUFFER_BYTES);
    await runProgram(data, lazyServerPort(netBuffer), netBuffer);
  } else {
    const netBuffer = new SharedArrayBuffer(NET_BUFFER_BYTES);
    const worker = new Worker(selfPath, {
      workerData: { ...data, netBuffer },
      resourceLimits: { stackSizeMb: stackMb(), maxOldGenerationSizeMb: Number(process.env.CLYSM_HEAP_MB || 4096),
                        maxYoungGenerationSizeMb: 3 * nurseryMb() },
      stdin: false,
    });
    makeNetServer(worker, netBuffer);
    worker.on('error', (e) => { console.error(';; worker error:', e); process.exit(2); });
    worker.on('exit', (code) => process.exit(code));
    if (nurseryAdapts()) setTimeout(superviseNursery, 250).unref();
  }
} else if (!isMainThread && workerData && workerData.netServer) {
  // the sockets and processes of a program in the main thread
  const { parentPort } = await import('node:worker_threads');
  makeNetServer(parentPort, workerData.netBuffer);
} else if (!isMainThread && workerData && workerData.file) {
  // The engine's flags are set once the worker has started and imported its
  // modules: a flag set before (in the main thread, or on the command line)
  // makes Node.js compile its own JavaScript again instead of taking it from
  // its code cache, made with the default flags (35 ms).
  programData = workerData;
  const { parentPort } = await import('node:worker_threads');
  await runProgram(workerData, parentPort, workerData.netBuffer);
}
