.PHONY: all clean test test-web test-stress test-remote docs docs-serve docs-publish

MILANG:=milang
PYTHON:=python
GHC:=ghc

GHC_PATH:=$(shell which "$(GHC)")
GHC_PKG_PATH:=$(shell dirname "$(GHC_PATH)")/ghc-pkg

DYNAMIC_HI_COUNT:=$(shell ls $$($(GHC_PKG_PATH) field base library-dirs --simple-output)/*.dyn_hi 2>/dev/null | wc -l)
ifneq ($(DYNAMIC_HI_COUNT),0)
    DYNAMIC:=1
else
    DYNAMIC:=0
endif

DYNAMIC_0:=
DYNAMIC_1:=-dynamic
GHC_OPTIONS:=-Wall -O2 ${DYNAMIC_${DYNAMIC}}

all:
	@sh core/gen-version.sh core/src/Core/Version.hs
	@# (cbits/milang_prim.c includes runtime/milang_sys.c, which cabal does not
	@# track: rebuild it when that changes)
	@[ core/cbits/milang_prim.c -nt core/runtime/milang_sys.c ] || touch core/cbits/milang_prim.c
	@# (nor the web target's files, which Core/WebFiles.hs embeds)
	@for f in core/web/*; do [ core/src/Core/WebFiles.hs -nt "$$f" ] || touch core/src/Core/WebFiles.hs; done
	cd core && cabal build --ghc-options="${GHC_OPTIONS}"
	ln -sf "$$(cd core && cabal list-bin -v0 exe:milang-core | tr -d '\r' | tr '\\' '/')" "$(MILANG)"

clean:
	cd core && cabal clean
	rm -f $(MILANG) milang

# (each test may take 120 s, not the default 30: the largest compile near
# that on CI's Windows machines)
test:
	$(PYTHON) tests/run.py -m ${MILANG} --docs docs/src --timeout 120 $(if $(CC),--cc $(CC),)
	$(PYTHON) tests/doc_check.py -m ${MILANG}
	$(PYTHON) tests/fmt_check.py -m ${MILANG}
	$(PYTHON) tests/lsp_check.py -m ${MILANG}
	$(PYTHON) tests/repl_check.py -m ${MILANG}
	$(PYTHON) tests/web_check.py -m ${MILANG}

# The tests compiled for the web (--target web: emcc and node), in each
# threads mode; programs using what the web has not are skipped. (Each has
# longer than the default: emcc with Asyncify takes over a minute on the
# largest; a loop that never waits cannot be cancelled with async.)
test-web:
	for t in none workers async; do \
	  ex=; [ $$t = async ] && ex="--exclude task_cancel_loop"; \
	  $(PYTHON) tests/run.py -m ${MILANG} --mode native --timeout 240 --run-arg=--target=web --run-arg=--threads=$$t $$ex || exit 1; done

# The compiled tests with a collection after every 4 KB allocated, under
# AddressSanitizer: a value the collector cannot reach is then read after
# it was freed, and reported. (The tests that build hundreds of megabytes on
# purpose are left out: collecting that every 4 KB takes hours.)
test-stress:
	MILANG_GC_STRESS=4096 ASAN_OPTIONS=detect_leaks=0 $(PYTHON) tests/run.py -m ${MILANG} --mode native --cc $(CURDIR)/tests/asan-cc --timeout 600 \
	  --exclude gc_builtin_partial --exclude gc_closure_env --exclude par.mi

# Remote (URL) import checks; serves modules from a local HTTP server and needs curl.
# Package imports from a local git repository; needs git.
test-remote:
	$(PYTHON) tests/remote_imports.py -m ${MILANG} $(if $(CC),--cc $(CC),)
	$(PYTHON) tests/package_imports.py -m ${MILANG} $(if $(CC),--cc $(CC),)

# (with the REPL's WebAssembly, when web-repl/build.sh has built it: the
# examples' run buttons and the Try milang chapter use it)
docs:
	rm -rf docs/src/repl
	if [ -f web-repl/milang.wasm ]; then mkdir -p docs/src/repl && \
	  cp web-repl/milang.wasm web-repl/ghc_wasm_jsffi.js web-repl/milang-repl.mjs web-repl/wasi.mjs docs/src/repl/; fi
	cd docs && mdbook build

docs-serve:
	cd docs && mdbook serve --open

docs-publish: docs
	@TMP=$$(mktemp -d) && \
	cp -r docs-out/. $$TMP/ && \
	cd $$TMP && git init -b gh-pages && git add -A && \
	git commit -m "Deploy docs $$(date +%Y-%m-%d)" && \
	git push -f git@github.com:klarh/milang.git HEAD:gh-pages && \
	rm -rf $$TMP
