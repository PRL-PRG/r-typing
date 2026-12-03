# The checker is tyr. In the CI image CHECKER_DIR/CHECKER come from the
# environment (/checker); locally they default to a sibling tyr checkout's
# build tree, which holds types/ and prelude/ next to bin/.
TYR_DIR     ?= $(or $(TYPR_DIR),$(abspath ../tyr))
CHECKER_DIR ?= $(TYR_DIR)/_build/default
CHECKER     ?= $(CHECKER_DIR)/bin/main.exe
# The prelude: base R's signatures, and those of stats, utils and methods (attached
# by default).
# In tyr's build tree they are in types/ (next to NativeSem's .ty files); the
# image has them in prelude/.
PRELUDE_DIR ?= $(if $(wildcard $(CHECKER_DIR)/types/base.R),$(CHECKER_DIR)/types,$(CHECKER_DIR)/prelude)
PRELUDE     ?= $(PRELUDE_DIR)/base.R $(PRELUDE_DIR)/stats.R $(PRELUDE_DIR)/utils.R $(PRELUDE_DIR)/methods.R
# The signatures of the packages a package imports: a checkout of r-typeshed
# (https://github.com/PRL-PRG/r-typeshed), in r-typeshed/ here (CI checks it
# out there) or next to this repository. TYPESHED= runs without it.
TYPESHED    ?= $(firstword $(wildcard $(abspath r-typeshed) $(abspath ../r-typeshed)))
NPROC       := $(shell nproc)
TIMEOUT     := 6000
FUN_TIMEOUT ?= 30
# How much one definition may grow the checker's heap, in GB (tyr's
# --memory-limit): beyond it, the definition is stopped and reported as a
# timeout. A few definitions grow it by 4-5 GB within their 30 s, enough for
# four runs to fill a 16 GB runner. Raise it on a bigger machine; 0 or empty
# disables it.
FUN_MEM_LIMIT ?= 2

# Memory. vctrs alone peaks near 14 GB, and its strict and gradual runs start
# together. GNU parallel starts no new run while less than MEMFREE is free,
# and when free memory falls below half of it, kills the youngest run; with
# --retries that run is queued again. Big runs end up one after the other
# instead of exhausting the machine (CI runners have 16 GB). A run killed
# more than RETRIES times is recorded as exit 137 below, so the dashboard
# shows it rather than losing it.
MEMFREE ?= 4G
RETRIES ?= 3
# The checker's GC: a lower space_overhead (OCaml's default is 120) makes it
# collect sooner. On vctrs, o=40 halves the peak (16 GB to 8 GB, strict and
# gradual alike): without it vctrs does not fit on a 16 GB runner since Rsem
# reorders named arguments (more definitions typed). It costs about 8% more
# time, which a larger minor heap (s=16M words, 128 MB, instead of 2 MB)
# wins back: fewer short-lived values are promoted to the major heap (half as
# many on vctrs), and the peak is slightly lower still (7.8 GB).
CHECKER_OCAMLRUNPARAM ?= o=40,s=16M
# Optional caps on a single run, applied by run_one_package.sh so a capped run
# is still recorded: RUN_TIMEOUT in seconds (exit 124), MEM_LIMIT_MB on the
# checker's address space. 0 or empty disables them.
RUN_TIMEOUT  ?= 0
MEM_LIMIT_MB ?= 0

TS_LIB_DIR  ?= /home/pierre/Documents/RLanguage/r-parser/core/tree-sitter/lib

# Recursive typing (RECURSIVE=1; off by default until its cost is
# measured): before the runs, `make deps` types the dependencies of all the
# packages, each once, with tyr's scripts/recursive.R (--deps-only), the
# hand-written signatures of TYPESHED first. Their signatures go to
# TYPESHED_CACHE (in r-typeshed's layout), which every run then gets after
# TYPESHED: the names a package imports from a dependency are typed. A
# dashboard package that another depends on is typed there too, from its
# sources. The cache is only written by `make deps`, so the runs of `make
# typecheck` read it at the same time. It is kept across runs (CI restores
# it, keyed on the commits the image was built from and r-typeshed's): a
# dependency is typed again at another version only, or after
# `rm -rf $(TYPESHED_CACHE)`. DEPS_JOBS runs at a time, each assumed to need
# DEPS_MEM_PER_JOB GB, and limited to DEPS_MEM_LIMIT GB of address space
# (empty: the memory divided by DEPS_JOBS; 0: no limit); a dependency's run is
# killed after DEPS_PACKAGE_TIMEOUT seconds. The summary is at the end of work/deps.log.
RECURSIVE ?= 0
TYPESHED_CACHE_DIR ?= $(abspath work/typeshed-cache)
TYPESHED_CACHE := $(if $(filter 1,$(RECURSIVE)),$(TYPESHED_CACHE_DIR))
RECURSIVE_SCRIPT ?= $(firstword $(wildcard $(TYR_RECURSIVE_SCRIPT) $(abspath $(dir $(CHECKER))../scripts/recursive.R) $(TYR_DIR)/scripts/recursive.R))
DEPS_JOBS ?= $(NPROC)
DEPS_MEM_PER_JOB ?= 4
DEPS_PACKAGE_TIMEOUT ?= 3600
DEPS_MEM_LIMIT ?=

# Every package is checked once per mode: strict reports every unbound name,
# gradual gives it the dyn type instead.
MODES ?= strict gradual

# Pass arbitrary flags to the checker. FALLBACK says which native functions
# that fail to type are bound at their declared C signature, so that their
# callers don't cascade as "unbound variable": all of them, none, or
# except-all-sexp (the default): not those whose parameters and result are all
# SEXP, whose signature only says that they take and return R values. 1 and 0
# still mean all and none.
# LOG_TIMINGS=1 adds NativeSem's per-function timing lines to the .out files;
# the measurements come from the JSONL report either way.
FALLBACK ?= except-all-sexp
LOG_TIMINGS ?= 0
CHECKER_OPTS ?=
ifneq ($(filter all 1,$(FALLBACK)),)
CHECKER_OPTS += --fallback-c-signature
else ifneq ($(filter none 0,$(FALLBACK)),)
else
CHECKER_OPTS += --fallback-mode $(FALLBACK)
endif
ifeq ($(LOG_TIMINGS),1)
CHECKER_OPTS += --log-times
endif

# The LLM fallback: LLM=provider:model (e.g. anthropic:claude-haiku-5-5) asks
# that model for a signature of each definition inference fails on, and checks
# it. Only in the modes of LLM_MODES. The API key comes from the environment
# (ANTHROPIC_API_KEY, ...). LLM_OPTS: more --llm-* flags of tyr; LLM_CACHE: a
# directory where the replies are kept and reused (a rerun then costs nothing
# for the requests it repeats).
LLM ?=
LLM_MODES ?= gradual
LLM_OPTS ?=
LLM_CACHE ?=

# Optional: profile each package with `perf record`. Produces
# work/raw_output/<mode>/<pkg>.perf.data alongside the existing .out/.time/.exit
# files. Override PERF_OPTS to change sample rate or unwind mode.
# Requires kernel.perf_event_paranoid <= 1 (or sudo).
PERF ?= 0
PERF_OPTS ?= -F 99 --call-graph dwarf

# Baseline for the dashboard. Auto-picks results.prev/ when present; users can
# override with `make webpage BASELINE=results.true_baseline_fb` or disable
# entirely with `make webpage BASELINE=none`.
BASELINE ?= $(shell test -f results.prev/summary.csv && echo results.prev)

# Fuzzing of the inferred types (FUZZ=1): the strict runs also call the
# packages' functions on values drawn inside and just outside their inferred
# domains (see the README). The packages must be installed: `make install`
# then comes before `make typecheck`. FUZZ_SANDBOX=bwrap (the default) or
# none (with FUZZ_UNSAFE=1): see scripts/fuzz_sandbox.sh.
FUZZ ?= 0
FUZZ_SAMPLES ?= 8
FUZZ_SEED ?= 1
FUZZ_CALL_TIMEOUT ?= 5
FUZZ_RUN_TIMEOUT ?= 600
FUZZ_MEM_MB ?= 4096
FUZZ_SANDBOX ?= bwrap
FUZZ_UNSAFE ?= 0
# The harness: the image's, or the tyr checkout's.
FUZZ_HARNESS ?= $(or $(TYR_FUZZ_HARNESS),$(TYPR_FUZZ_HARNESS),$(TYR_DIR)/fuzz)

export CHECKER_DIR CHECKER CHECKER_OCAMLRUNPARAM PRELUDE TYPESHED TYPESHED_CACHE TS_LIB_DIR FUN_TIMEOUT FUN_MEM_LIMIT CHECKER_OPTS PERF PERF_OPTS RUN_TIMEOUT MEM_LIMIT_MB
export LLM LLM_MODES LLM_OPTS LLM_CACHE
export LIBRARY FUZZ FUZZ_SAMPLES FUZZ_SEED FUZZ_CALL_TIMEOUT FUZZ_RUN_TIMEOUT FUZZ_MEM_MB FUZZ_SANDBOX FUZZ_UNSAFE FUZZ_HARNESS

.PHONY: all download extract install deps typecheck results snapshot webpage dashboard discover build-checker trends clean clean-results perf-report

all: results

# --- Download source tarballs ---
work/.download_done: packages.txt scripts/download_packages.R
	Rscript scripts/download_packages.R packages.txt work/tarballs
	touch $@

download: work/.download_done

# --- Extract tarballs ---
work/.extract_done: work/.download_done
	@mkdir -p work/sources
	@for tarball in work/tarballs/*.tar.gz; do \
		[ -f "$$tarball" ] || continue; \
		echo "Extracting $$(basename $$tarball)"; \
		tar xzf "$$tarball" -C work/sources; \
	done
	touch $@

extract: work/.extract_done

# --- Install the packages, for fuzzing their inferred types ---
# Each from its own tarball, into LIBRARY; dependencies from CRAN (binaries
# when bspm is installed, as in the tyr image). Failures are recorded in
# LIBRARY/install_status.csv, not fatal.
LIBRARY ?= work/library

work/.install_done: work/.download_done scripts/install_packages.R
	Rscript scripts/install_packages.R work/tarballs $(LIBRARY)
	touch $@

install: work/.install_done

ifeq ($(FUZZ),1)
work/.typecheck_done: work/.install_done
endif

# --- Type the dependencies (RECURSIVE=1) ---
# From CHECKER_DIR, as run_one_package.sh: NativeSem looks for types/ among
# the ancestors of the working directory. The dependencies' runs get the
# options of a strict run (the script keeps those that change what is
# checked: prelude, limits, fallback).
work/.deps_done: work/.extract_done $(CHECKER)
ifeq ($(RECURSIVE),1)
	@test -n "$(RECURSIVE_SCRIPT)" || { echo "RECURSIVE=1: tyr's scripts/recursive.R not found (RECURSIVE_SCRIPT)"; exit 1; }
	@mkdir -p "$(TYPESHED_CACHE)"
	cd "$(CHECKER_DIR)" && OCAMLRUNPARAM="$(CHECKER_OCAMLRUNPARAM)" \
		LD_LIBRARY_PATH="$(TS_LIB_DIR)$${LD_LIBRARY_PATH:+:$$LD_LIBRARY_PATH}" \
		Rscript "$(RECURSIVE_SCRIPT)" --deps-only --tyr "$(abspath $(CHECKER))" \
		$(if $(TYPESHED),--typeshed "$(TYPESHED)") --cache "$(TYPESHED_CACHE)" \
		--jobs $(DEPS_JOBS) --mem-per-job $(DEPS_MEM_PER_JOB) \
		$(if $(DEPS_MEM_LIMIT),--mem-limit $(DEPS_MEM_LIMIT)) \
		--package-timeout $(DEPS_PACKAGE_TIMEOUT) --lib "$(abspath $(LIBRARY))" -- \
		$(foreach p,$(PRELUDE),--prelude "$(abspath $(p))") \
		$(if $(FUN_TIMEOUT),--timeout $(FUN_TIMEOUT)) \
		$(if $(filter-out 0,$(FUN_MEM_LIMIT)),--memory-limit $(FUN_MEM_LIMIT)) \
		$(CHECKER_OPTS) $(abspath work/sources)/* > "$(abspath work/deps.log)" 2>&1 \
		|| { echo "make deps failed:"; tail -20 work/deps.log; exit 1; }
	@sed -n '/^Dependencies of/,$$p' work/deps.log
endif
	touch $@

deps: work/.deps_done

# --- Run type checker ---
work/.typecheck_done: work/.extract_done work/.deps_done $(CHECKER)
	@mkdir -p work/raw_output
	@bash scripts/record_checker_version.sh "$(CHECKER_DIR)" work
	@git -C "$(TYPESHED)" rev-parse HEAD > work/typeshed_version.txt 2>/dev/null || echo none > work/typeshed_version.txt
	@bash scripts/record_runner.sh work
	find work/sources -mindepth 1 -maxdepth 1 -type d \
		| parallel -j$(NPROC) --timeout $(TIMEOUT) --memfree $(MEMFREE) --retries $(RETRIES) \
			--joblog work/typecheck.joblog --bar \
			bash scripts/run_one_package.sh {1} work/raw_output {2} :::: - ::: $(MODES) \
		|| { echo "Some runs did not finish; see work/typecheck.joblog:"; \
		     awk 'NR == 1 || $$7 != 0' work/typecheck.joblog; }
	@for d in work/sources/*/; do p=$$(basename "$$d"); for m in $(MODES); do \
		[ -f "work/raw_output/$$m/$$p.exit" ] && continue; \
		echo "$$p ($$m): killed before finishing, recorded as exit 137"; \
		mkdir -p "work/raw_output/$$m"; echo 137 > "work/raw_output/$$m/$$p.exit"; \
	done; done
	touch $@

typecheck: work/.typecheck_done

# --- Snapshot the previous run before regenerating CSVs ---
# Manual target: unconditionally moves results/ to results.prev/. Useful before
# a known-disruptive checker change ("make snapshot" then iterate).
snapshot:
	@if [ -d results ] && [ -f results/summary.csv ]; then \
	    rm -rf results.prev; \
	    mv results results.prev; \
	    echo "Snapshotted previous results -> results.prev/"; \
	fi

# --- Parse output into CSV ---
# Auto-snapshot fires only when typecheck has produced fresher raw_output than
# the current results/. That way `make webpage` (which depends on results) is a
# no-op when nothing has changed, and doesn't clobber results.prev/ with a copy
# of the current run.
results: work/.typecheck_done scripts/parse_output.R
	@if [ -f results/summary.csv ] && [ work/.typecheck_done -nt results/summary.csv ]; then \
	    rm -rf results.prev; \
	    mv results results.prev; \
	    echo "Snapshotted previous results -> results.prev/"; \
	fi
	Rscript scripts/parse_output.R work/raw_output results

# --- Generate summary webpage ---
webpage: results
	Rscript scripts/generate_webpage.R results results/index.html $(BASELINE)

# --- Open dashboard in browser ---
dashboard: webpage
	xdg-open results/index.html

# --- Optional: discover packages with native code ---
discover:
	Rscript scripts/discover_packages.R > packages.txt

# --- Build the type checker ---
build-checker:
	$(MAKE) -C $(TYR_DIR) build

# --- Trend report across CI runs ---
# Downloads results/ artifacts from past successful CI runs (cached under
# work/artifacts/) and renders time-series plots. Requires `gh` CLI auth'd
# against this repo.
trends:
	@mkdir -p results
	Rscript -e 'rmarkdown::render("scripts/trends.Rmd", output_file = "../results/trends.html", knit_root_dir = normalizePath("."))'

# --- Open perf report for a single package ---
# Usage: make perf-report PKG=clue [MODE=gradual]
# Requires `make typecheck PERF=1` to have been run.
MODE ?= strict
perf-report:
	@if [ -z "$(PKG)" ]; then \
	    echo "Usage: make perf-report PKG=<package-name>"; exit 2; \
	fi
	@perf_data="work/raw_output/$(MODE)/$(PKG).perf.data"; \
	if [ ! -f "$$perf_data" ]; then \
	    echo "No perf data at $$perf_data — run 'make typecheck PERF=1' first."; exit 1; \
	fi; \
	perf report -i "$$perf_data"

# --- Clean targets ---
clean:
	rm -rf work results

clean-results:
	rm -rf results work/.typecheck_done
