# Clysm — Common Lisp on WebAssembly GC
.PHONY: all test test-native test-all test-link test-fasl-images test-lib test-static test-system test-downstream npm test-ui test-asdf test-quicklisp test-mcclim test-swank test-threads repl selfhost fixpoint web site ansi clean

all: build/clysm-native.wasm

build/clysm-native.wasm:
	sbcl --script tools/build-repl.lisp $@

repl: all
	node --max-semi-space-size=256 host/run.mjs build/clysm-native.wasm

test:
	tools/run-tests.sh

# the cases of tests/cases built as native executables (docs/NATIVE.md),
# then the native programs of tests/native (CFFI: Quicklisp's, from
# ~/quicklisp)
test-native:
	NATIVE_C=1 tools/run-tests.sh
	tests/native/run.sh

# load a small system with the bundled ASDF (third_party/asdf)
# install Quicklisp from scratch into build/quicklisp-test and load libraries
# (downloads from quicklisp.org)
test-quicklisp:
	rm -rf build/quicklisp-test && mkdir -p build/quicklisp-test
	curl -sfL -o build/quicklisp-test/quicklisp.lisp https://beta.quicklisp.org/quicklisp.lisp
	bin/clysm script tests/quicklisp/install.lisp build/quicklisp-test/quicklisp.lisp build/quicklisp-test/home/ \
	  | tee build/quicklisp-test/log.txt | tail -2
	grep -q 'split-sequence: ("a" "b" "" "c")' build/quicklisp-test/log.txt && \
	grep -q 'str: ("x" "y")' build/quicklisp-test/log.txt && echo "quicklisp: ok"

# McCLIM (from an existing Quicklisp installation) on a virtual X server
test-mcclim:
	tests/mcclim/run.sh

# green threads (runtime/thread.lisp) and Bordeaux Threads (needs Quicklisp)
test-threads:
	mkdir -p build; bin/clysm script tests/threads/run.lisp > build/threads-test.out 2> build/threads-test.err; \
	if cmp -s build/threads-test.out tests/threads/run.expected; then echo "threads: ok"; \
	else diff tests/threads/run.expected build/threads-test.out; exit 1; fi

# SLIME's SWANK server (from an existing Quicklisp installation) and a client
test-swank:
	tests/swank/run.sh

test-ui:
	tools/test-ui.sh

# host/link.mjs: a heap image's modules linked into one (as cxxxr/lem's build does)
test-link:
	tests/link/run.sh

# a fasl compiled in one image and loaded in another without some of its packages
test-fasl-images:
	tests/fasl-images/run.sh

# a program compiled as a library (bin/clysm library) and called from JavaScript
test-lib:
	tests/lib/run.sh

# an application of ASDF systems built into one module (bin/clysm build)
test-static:
	tests/static/run.sh

# bin/clysm test with an ASDF system and its dependencies (from Quicklisp)
test-system:
	tests/system/run.sh

# the programs of tests/downstream/projects.txt, with this Clysm
test-downstream:
	tools/test-downstream.sh

# the npm package (Node.js only, no SBCL): build/npm/
npm:
	tools/build-npm.sh

test-asdf:
	mkdir -p build; bin/clysm script tests/asdf/run.lisp > build/asdf-test.out 2> build/asdf-test.err; \
	if cmp -s build/asdf-test.out tests/asdf/run.expected; then echo "asdf: ok"; \
	else diff tests/asdf/run.expected build/asdf-test.out; exit 1; fi

selfhost:
	tools/build-selfhost.sh

SRCS = src/package.lisp src/wasm.lisp src/reader.lisp src/layout.lisp src/frontend.lisp \
       src/types.lisp src/inline.lisp src/codegen.lisp src/prims.lisp src/typed.lisp src/driver.lisp src/hostenv.lisp src/preinit.lisp src/selfhost.lisp

# stage 2 and stage 3 compilers (built by the Wasm-hosted compiler) must be identical
fixpoint: selfhost
	node host/run.mjs build/clysmc.wasm build/clysmc2.wasm $(SRCS)
	node host/run.mjs build/clysmc2.wasm build/clysmc3.wasm $(SRCS)
	cmp build/clysmc2.wasm build/clysmc3.wasm && echo "fixed point reached"

# test, test-link, test-fasl-images, test-lib, test-asdf, test-static, selfhost
# and the modes STATIC, INTERP, NATIVE and SELFHOST of tools/run-tests.sh,
# some of them at the same time, then tests/lib/selfhost-same.sh
# (tools/test-all.sh)
test-all:
	tools/test-all.sh

web:
	tools/build-web.sh

site:
	tools/build-site.sh

# the ANSI test suite (third_party/ansi-test); results in build/ansi/
ansi:
	git submodule update --init third_party/ansi-test
	tests/ansi/run.sh

clean:
	rm -rf build
