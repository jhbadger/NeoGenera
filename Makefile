CC      ?= cc
CFLAGS  ?= -O2 -g -std=gnu11 -Wall -Wextra -Wno-unused-parameter -fno-strict-aliasing \
           -ffile-prefix-map=$(CURDIR)=. -fdebug-prefix-map=$(CURDIR)=.
LDFLAGS ?= -lm -lpthread
SRC      = src/memory.c src/symbols.c src/stream.c src/reader.c src/printer.c \
           src/eval.c src/vm.c src/prims_core.c src/prims_data.c src/prims_num.c src/bignum.c src/term.c src/prims_sys.c src/prims_io.c src/prims_bio.c src/prims_gfx.c src/strings.c src/fasl.c src/jit.c src/proc.c src/main.c
BIN      = build/neogenera
NG       = $(BIN) --no-toplevel
LISP_SRC = $(wildcard lisp/*/*.lisp lisp/prolog/*.pl lisp/sources.lisp docs/manual/*.md)

.PHONY: all kernel stage0 stage1 stage2 selfhost world test test-c test-lisp test-pty test-stress asan clean \
        bench soak fuzz stress-file conformance ansi-test install dist deb repro-check examples docs site release-check jit-x64-emu

all: world

kernel: $(BIN)
$(BIN): $(SRC) src/neogenera.h src/vm_dataops.h src/jit_x64.inc src/x64emu.inc
	@mkdir -p build
	$(CC) $(CFLAGS) -o $@ $(SRC) $(LDFLAGS)

# stage 0: the C evaluator loads the whole system (compiler included)
stage0: build/stage0.img
build/stage0.img: $(BIN) $(LISP_SRC) lisp/boot.lisp
	$(NG) --no-image --load lisp/boot.lisp --save-image $@

# stage 1: the interpreted compiler compiles the system; load the result
stage1: build/stage1.img
build/stage1.img: build/stage0.img
	@mkdir -p build/s1
	$(NG) -i build/stage0.img --eval '(ng-build-fasls "build/s1")'
	$(NG) -i build/stage0.img --eval '(ng-load-fasls "build/s1")' --eval '(ng-use-compiler-eval)' --save-image $@

# stage 2: the compiled compiler recompiles the system
stage2: build/s2.done
build/s2.done: build/stage1.img
	@mkdir -p build/s2
	$(NG) -i build/stage1.img --eval '(ng-build-fasls "build/s2")'
	@touch $@

# fixed point: stage-1 and stage-2 output must be byte-identical
selfhost: build/s2.done
	@for f in build/s1/*.nfasl; do \
	  cmp -s $$f build/s2/$$(basename $$f) || { echo "FIXED POINT FAILED: $$f"; exit 1; }; \
	done; echo "fixed point reached: stage1 == stage2 ($$(ls build/s1/*.nfasl | wc -l) files, $$(cat build/s1/*.nfasl | wc -c) bytes)"

world: build/neogenera.img
build/neogenera.img: build/stage1.img selfhost
	$(NG) -i build/stage1.img --eval '(ng-load-fasls "build/s2")' --eval '(ng-use-compiler-eval)' \
	      --eval '(ng-finalize-image)' --save-image $@

test: test-c test-lisp test-pty
test-c: $(BIN)
	@sh tests/c/run.sh
test-lisp: world
	$(BIN) -i build/neogenera.img --no-toplevel --load tests/lisp/run-all.lisp

test-pty: world
	python3 tests/ui/pty_test.py

# every GC safe point collects: finds missing roots
test-stress: world
	NG_STRESS=1 $(BIN) -i build/neogenera.img --gc-stress --no-toplevel --load tests/lisp/run-all.lisp

asan:
	@mkdir -p build
	$(CC) -O1 -g -std=gnu11 -fno-strict-aliasing -fsanitize=address,undefined -fno-omit-frame-pointer \
	      -o build/neogenera-asan $(SRC) $(LDFLAGS)

clean:
	rm -rf build

# The x86-64 native-code generator (src/jit_x64.inc) tested on a machine that is not x86-64: the kernel is built with -DNG_X64_EMU,
# which runs the code the generator emits in a small x86-64 interpreter (src/x64emu.inc) that also checks the calling convention.
# Every function is compiled the first time it runs.  (On an x86-64 machine, `make test` runs the real thing.)
jit-x64-emu: world
	$(CC) $(CFLAGS) -DNG_X64_EMU -o build/neogenera-x64emu $(SRC) $(LDFLAGS)
	NG_JIT=1 NG_JIT_THRESHOLD=0 build/neogenera-x64emu -i build/neogenera.img --no-toplevel \
	  --eval '(progn (load "tests/lisp/vm-fast-tests.lisp") (exit (if (run-tests) 0 1)))'

# ---- performance, soak and fuzz runs ---------------------------------------------------------------------------

bench: world
	$(BIN) -i build/neogenera.img --no-toplevel --load bench/bench.lisp

soak: world
	NG_SOAK_SECONDS=$${NG_SOAK_SECONDS:-60} $(BIN) -i build/neogenera.img --no-toplevel --load tests/soak/soak.lisp

# one Lisp test file under ASan+UBSan with a collection at every safe point: finds missing GC roots whatever the
# stack happens to hold (slow: minutes per file).  make stress-file FILE=core-tests
stress-file: world asan
	ASAN_OPTIONS=detect_leaks=0 NG_STRESS=1 build/neogenera-asan -i build/neogenera.img --gc-stress --no-toplevel \
	  --eval '(progn (load "tests/lisp/$(FILE).lisp") (exit (if (run-tests) 0 1)))'

# the fuzz tests are part of `make test`; this runs them under ASan+UBSan as well
fuzz: world asan
	ASAN_OPTIONS=detect_leaks=0 build/neogenera-asan -i build/neogenera.img --no-toplevel --load tests/lisp/run-all.lisp

conformance: world
	NG_CONF_REPORT=docs/CONFORMANCE.md $(BIN) -i build/neogenera.img --no-toplevel --load tests/conformance/run.lisp

# the ANSI ansi-test suite (fetched once, at a pinned commit, into build/ansi-test); writes docs/ANSI-TEST.md
ANSI_TEST_REPO   = https://gitlab.common-lisp.net/ansi-test/ansi-test.git
ANSI_TEST_COMMIT = 941290a6151b1c0e5ede819739fe5f46d4b3d6b6
build/ansi-test:
	git clone -q $(ANSI_TEST_REPO) $@ && git -C $@ checkout -q $(ANSI_TEST_COMMIT)
ansi-test: world build/ansi-test
	python3 tests/ansi/run.py --fresh --report docs/ANSI-TEST.md

# ---- documentation and the example gallery ------------------------------------------------------------------------

docs: world
	rm -rf build/docs && mkdir -p build/docs
	$(BIN) -i build/neogenera.img --no-toplevel --eval '(export-documentation "build/docs")'

examples: world
	@sh examples/run-all.sh

site: docs
	@sh packaging/make-site.sh

# ---- installation and packaging -----------------------------------------------------------------------------------------

VERSION  := $(shell grep -o 'ng-version[*] "[0-9.]*"' lisp/core/60-listener.lisp | grep -o '[0-9][0-9.]*')
PREFIX   ?= /usr/local
DESTDIR  ?=
ARCH     := $(shell uname -m)
OS       := $(shell uname -s | tr A-Z a-z)
DIST      = neogenera-$(VERSION)-$(OS)-$(ARCH)

install: world docs
	install -d $(DESTDIR)$(PREFIX)/bin $(DESTDIR)$(PREFIX)/lib/neogenera $(DESTDIR)$(PREFIX)/share/neogenera \
	        $(DESTDIR)$(PREFIX)/share/doc/neogenera/html $(DESTDIR)$(PREFIX)/share/man/man1
	install -m 755 bin/neogenera $(DESTDIR)$(PREFIX)/bin/neogenera
	install -m 755 build/neogenera $(DESTDIR)$(PREFIX)/lib/neogenera/neogenera
	install -m 644 build/neogenera.img $(DESTDIR)$(PREFIX)/lib/neogenera/neogenera.img
	cp -R lisp docs examples $(DESTDIR)$(PREFIX)/share/neogenera/
	install -m 644 LICENSE README.md $(DESTDIR)$(PREFIX)/share/doc/neogenera/
	cp -R build/docs/. $(DESTDIR)$(PREFIX)/share/doc/neogenera/html/
	install -m 644 packaging/neogenera.1 $(DESTDIR)$(PREFIX)/share/man/man1/neogenera.1

# a prebuilt world: the binary and its image (they must travel together), sources, documentation, checksums
dist: world docs
	rm -rf build/dist && mkdir -p build/dist
	$(MAKE) install DESTDIR=$(CURDIR)/build/dist/$(DIST) PREFIX=/usr
	cd build/dist && tar --sort=name --owner=0 --group=0 --numeric-owner --mtime='2020-01-01 00:00Z' -cf - $(DIST) | gzip -9n > $(DIST).tar.gz
	cd build/dist && (sha256sum $(DIST).tar.gz > SHA256SUMS 2>/dev/null || shasum -a 256 $(DIST).tar.gz > SHA256SUMS)
	@echo "wrote build/dist/$(DIST).tar.gz"; cat build/dist/SHA256SUMS

deb: world docs
	@sh packaging/build-deb.sh $(VERSION)

# two clean builds in different directories must produce byte-identical images (and binaries)
repro-check:
	@sh packaging/repro-check.sh

release-check: test repro-check
	@echo "release checks passed"
