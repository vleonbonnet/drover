# Build and test drover in a separate batch Emacs.
#
# DEPS is a directory holding the dependency packages, one subdirectory
# each, such as elpaca's builds directory.  OPENCODE_EL, AGENT_SHELL_EL
# and CLAUDE_CODE_IDE_EL are the checkouts of the front ends drover's
# backends compile and test against: their sources, since a build
# directory lags behind new modules.  agent-shell needs shell-maker and
# acp, claude-code-ide websocket and web-server, all from DEPS.  Give
# them as absolute file names: compile-standalone compiles elsewhere.

EMACS ?= emacs
DEPS ?= $(HOME)/.emacs.d/elpaca/builds
OPENCODE_EL ?= $(HOME)/.emacs.d/elpaca/sources/opencode
AGENT_SHELL_EL ?= $(HOME)/.emacs.d/elpaca/sources/agent-shell
CLAUDE_CODE_IDE_EL ?= $(HOME)/.emacs.d/elpaca/sources/claude-code-ide
# Spyglass, which the remote layer loads as it starts: its checkout,
# with channels and spyglass-reconnect.  Without it, the tests of the
# remote layer are skipped.
SPYGLASS_EL ?= $(HOME)/.emacs.d/elpaca/sources/spyglass
# Anvil, whose MCP server drover-anvil's tools register with: its
# checkout.  Without it, the tests calling them through Anvil's
# dispatcher are skipped.
ANVIL_EL ?= $(HOME)/.emacs.d/elpaca/sources/anvil
# global-status, which shows the counts of the mode line: its build.
GLOBAL_STATUS_EL ?= $(DEPS)/global-status
# What drover's Package-Requires names, and what those need: a package
# manager compiles drover with these alone, as elpaca does.
REQUIRED_PATH = \
  -L $(DEPS)/magit-section -L $(DEPS)/compat -L $(DEPS)/cond-let -L $(DEPS)/llama \
  -L $(OPENCODE_EL) -L $(DEPS)/transient -L $(GLOBAL_STATUS_EL)
LOAD_PATH = -L . -L test $(REQUIRED_PATH) \
  -L $(AGENT_SHELL_EL) -L $(DEPS)/shell-maker -L $(DEPS)/acp \
  -L $(CLAUDE_CODE_IDE_EL) -L $(DEPS)/websocket -L $(DEPS)/web-server \
  -L $(SPYGLASS_EL) -L $(ANVIL_EL)
# Stale byte code must never shadow an edited source, in builds or tests.
PREFER_NEWER = --eval '(setq load-prefer-newer t)'
# Native code comes from the tests' own cache, never from the user's.
# drover's files load from where the user's Emacs may load them, and
# Emacs runs the native code its cache holds of a file, compiled by
# that other Emacs, rather than the file's byte code when the native
# code is newer.  The tests then ran what the user's Emacs compiled.
ELN_CACHE = --eval '(when (featurep (quote native-compile)) (startup-redirect-eln-cache "$(TEST_CACHE)/eln"))'
# Byte code runs, unless NATIVE is set: then the native code test-native
# compiled of drover's files runs, as in the user's Emacs.  test-all
# sets it.
NATIVE ?=
LOAD_NATIVE = --eval '(setq load-no-native $(if $(NATIVE),nil,t))'
BATCH = $(EMACS) -Q --batch $(ELN_CACHE) $(LOAD_NATIVE) $(LOAD_PATH) $(PREFER_NEWER)
# A batch Emacs keeps SIGPIPE's default action, which kills it when it
# writes to a peer that just closed, as the tests of the remote layer
# do; ignored signals stay ignored across exec.
NOPIPE = trap '' PIPE;
# Tests share the processors with what the user does: PRIORITY nice
# runs them below the normal priority, utility at macOS's utility class,
# background at the lowest priority, on Apple silicon's efficiency cores
# only; JOBS of them at once, leaving cores to the user (see
# test/cpu-share.sh).  NICE= and JOBS= override either.  The script is
# found beside this Makefile, as compile-standalone runs make elsewhere.
CPU_SHARE := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))test/cpu-share.sh
PRIORITY ?= nice
ifeq ($(origin NICE),undefined)
NICE := $(shell $(CPU_SHARE) command $(PRIORITY))
endif
NO_WARNINGS = --eval '(setq byte-compile-error-on-warn t)'

SOURCES = $(filter-out %-pkg.el %-autoloads.el,$(wildcard drover*.el))
TESTS = $(wildcard test/*-test.el)
# One test file for test-one, and the tests of it to run, a regexp.
FILE ?=
SELECTOR ?=
# Names of tests, for test-promote.
NAMES ?=

.PHONY: all compile compile-standalone test-compile test-native test test-all test-alone test-promote test-one lint clean bench bench-bulk bench-search bench-toggle bench-idle bench-remote bench-review bench-usage real-data readme-menu

all: compile test

compile:
	@$(MAKE) --no-print-directory -j$(JOBS) $(addprefix compile-file/,$(SOURCES))
	@$(MAKE) --no-print-directory compile-standalone

# Each file compiles in a batch Emacs of its own, as native compilation
# compiles it: in one Emacs compiling them all, what the files before
# it loaded would hide a require or a declaration a file lacks.  JOBS
# of them at once, the output of each shown whole once it ends.
# COMPILE_PATH is the load path they compile with.
COMPILE_PATH = $(LOAD_PATH)
compile-file/%:
	@out=$$($(EMACS) -Q --batch $(ELN_CACHE) $(COMPILE_PATH) $(PREFER_NEWER) $(NO_WARNINGS) \
	  -f batch-byte-compile $* 2>&1); status=$$?; \
	[ -z "$$out" ] || printf '%s\n' "$$out"; exit $$status

# Every file, the backends of optional front ends included, compiles
# with the required packages alone, as a package manager compiles it,
# in a copy of the sources so that no front end's checkout is found
# beside them.  The definitions must match, apart from uninterned-symbol
# numbering, docstring positions and the printer's shared-object labels.
compile-standalone:
	@build=$$(mktemp -d); status=0; \
	cp $(SOURCES) "$$build" && \
	$(MAKE) --no-print-directory -j$(JOBS) -C "$$build" -f "$(CURDIR)/Makefile" \
	  COMPILE_PATH='-L . $(REQUIRED_PATH)' $(addprefix compile-file/,$(SOURCES)) || status=1; \
	if [ $$status -eq 0 ]; then \
	  $(EMACS) -Q --batch --script test/bytecode-compare.el "$$build" $(SOURCES:.el=.elc) || status=1; \
	fi; \
	rm -rf "$$build"; \
	[ $$status -ne 0 ] || echo "Compiled with the required packages alone: $(SOURCES)"; \
	exit $$status

# The byte code the tests load, as a package manager installs it,
# compiled again once a source changed, drover's or one of the packages
# it loads, whose macros expand into it; byte code whose source is gone
# is removed.  Warnings are for compile to report.
TEST_DEPENDS = $(foreach dir,$(filter-out -L . test,$(LOAD_PATH)),$(wildcard $(dir)/*.el))
test-compile:
	@for elc in drover*.elc; do [ ! -f "$$elc" ] || [ -f "$${elc%c}" ] || rm -f "$$elc"; done; \
	stale=; for elc in $(SOURCES:.el=.elc); do [ -f "$$elc" ] || stale=1; done; \
	if [ -z "$$stale" ]; then \
	  oldest=$$(ls -tr $(SOURCES:.el=.elc) | head -1); \
	  for el in $(SOURCES) $(TEST_DEPENDS); do [ "$$el" -nt "$$oldest" ] && stale=1 && break; done; \
	fi; \
	if [ -n "$$stale" ]; then \
	  log=$$(mktemp); \
	  if $(BATCH) -f batch-byte-compile $(SOURCES) > "$$log" 2>&1; then \
	    echo "Compiled $(words $(SOURCES)) files for the tests"; rm -f "$$log"; \
	  else \
	    cat "$$log"; rm -f "$$log"; exit 1; \
	  fi; \
	fi

# The native code of drover's files, compiled into the tests' cache, as
# the user's Emacs compiles it: it may differ from the byte code, as
# when Emacs's compiler took a copy of a record for a sequence (see
# drover-copy-record).  Compiled again once a source changed, drover's
# or one of the packages it loads; byte code compiled since from the
# same sources leaves it current, made newer than that byte code, as
# Emacs runs native code only when it is.  Nothing without native
# compilation.
test-native: test-compile
	@elns=$$($(BATCH) --eval '(when (featurep (quote native-compile)) (dolist (file (list $(patsubst %,"%",$(SOURCES)))) (princ (format "%s\n" (comp-el-to-eln-filename (expand-file-name file))))))'); \
	if [ -n "$$elns" ]; then \
	  stale=; for eln in $$elns; do [ -f "$$eln" ] || stale=1; done; \
	  if [ -z "$$stale" ]; then \
	    oldest=$$(ls -tr $$elns | head -1); \
	    for el in $(SOURCES) $(TEST_DEPENDS); do [ "$$el" -nt "$$oldest" ] && stale=1 && break; done; \
	  fi; \
	  if [ -n "$$stale" ]; then \
	    $(MAKE) --no-print-directory -j$(JOBS) $(addprefix native-file/,$(SOURCES)) || exit 1; \
	    echo "Compiled $(words $(SOURCES)) files to native code for the tests"; \
	  else \
	    touch $$elns; \
	  fi; \
	fi

# One file of test-native, each in a batch Emacs of its own, what it
# loads as byte code, whatever the others compile meanwhile.
native-file/%:
	@log=$$(mktemp); \
	if $(BATCH) --eval '(setq load-no-native t)' -f batch-native-compile $* > "$$log" 2>&1; then \
	  rm -f "$$log"; \
	else \
	  cat "$$log"; rm -f "$$log"; exit 1; \
	fi

# Two runs of the tests.  test, while working, runs the local list,
# LOCAL_TESTS: tests quick on every machine, and those that failed in a
# full run.  It must stay under TEST_BUDGET seconds on each machine: past
# it, the run fails and names tests to move out of the list.  test-all,
# before merging, runs every test, on native code (see test-native).
#
# Every Emacs runs through test/batch-tests.sh, JOBS of them at once:
# each under TIMEOUT seconds and RSS_LIMIT kB of resident memory, its
# standard input closed so that a test reading it fails rather than
# waits.  A line tells each Emacs's count as it ends, then the log of
# each that failed shows.  The directory of the logs is removed once
# every Emacs passed, else kept and named, as when the run is
# interrupted.  Shares of tests take about as long as one another by
# the times of the last runs, which TEST_CACHE keeps, with the
# trampolines native compilation makes for primitives tests redefine
# (test/batch-tests.el).  SELECTOR, a regexp, runs some tests only.
ifeq ($(origin JOBS),undefined)
JOBS := $(shell $(CPU_SHARE) jobs $(PRIORITY))
endif
TIMEOUT ?= 600
RSS_LIMIT ?= 2097152
TEST_CACHE ?= $(patsubst %/,%,$(or $(TMPDIR),$(TEMP),/tmp))/drover-tests
TEST_LOGS ?=
TEST_ENV = SELECTOR="$(SELECTOR)" BATCH_TESTS_ELN="$(TEST_CACHE)/eln"
LOCAL_TESTS = test/local-tests
TEST_BUDGET ?= 60

# test: each of JOBS Emacs loads every test file, which costs a few
# seconds once rather than once per file, and runs a share of the list.
# The budget counts the processor time of the slowest Emacs, which
# other work on the machine does not swell as it does the clock's.
test: $(if $(NATIVE),test-native,test-compile)
	@logs=$$(mktemp -d "$${TMPDIR:-/tmp}/drover-tests.XXXXXX"); start=$$(date +%s); \
	trap 'test/batch-tests.sh report "$$logs" $(JOBS) $$(($$(date +%s) - start)); exit 130' HUP INT TERM; \
	mkdir "$$logs/times"; \
	cat "$(TEST_CACHE)"/times/drover-*.times "$(TEST_CACHE)"/times/local.times > "$$logs/times/all" 2> /dev/null; \
	$(MAKE) --no-print-directory -j$(JOBS) TEST_LOGS="$$logs" $(addprefix test-local/,$(shell seq 1 $(JOBS))); \
	test/batch-tests.sh report -b $(TEST_BUDGET) -l $(LOCAL_TESTS) \
	  "$$logs" $(JOBS) $$(($$(date +%s) - start)) "$(TEST_CACHE)/times"

# One Emacs of test: test-local/I runs the I-th of JOBS shares.
test-local/%:
	@$(TEST_ENV) BATCH_TESTS_LIST=$(LOCAL_TESTS) BATCH_TESTS_LOAD="$(TESTS)" BATCH_TESTS_SHARD=$*/$(JOBS) \
	BATCH_TESTS_TIMES="$(TEST_LOGS)/times/all" BATCH_TESTS_TIMES_OUT="$(TEST_LOGS)/local.$*.times" \
	BATCH_TESTS_CPU_OUT="$(TEST_LOGS)/local.$*.cpu" \
	test/batch-tests.sh run -t $(TIMEOUT) -m $(RSS_LIMIT) -o "$(TEST_LOGS)/local.$*.log" -n local.$* \
	  $(NICE) $(BATCH) -l test/batch-tests.el -f batch-tests-run

# test-all: each test file runs alone, in a batch Emacs of its own, so
# that each requires what it uses rather than what files before it
# loaded, and no test counts on another having run.  TEST_SHARDS names
# the longest files, longest first, and how many Emacs share the tests
# of each, which start first.  The names of the tests that failed go to
# TEST_CACHE's failed: `make test-promote NAMES=...' puts them in the
# local list.  `make test-one NATIVE=1 FILE=...' runs one on native code,
# as here.
TEST_SHARDS = drover-remote-test:6 drover-list-test:4 drover-command-test:3 drover-robustness-test:2
shards = $(or $(word 2,$(subst :, ,$(filter $(1):%,$(TEST_SHARDS)))),1)
SHARDED = $(foreach shard,$(TEST_SHARDS),test/$(word 1,$(subst :, ,$(shard))).el)
TEST_JOBS = $(foreach test,$(filter $(TESTS),$(SHARDED)) $(filter-out $(SHARDED),$(TESTS)),\
  $(foreach n,$(call shards,$(basename $(notdir $(test)))),\
    $(foreach i,$(wordlist 1,$(n),1 2 3 4 5 6 7 8 9),$(test).$(i).$(n))))

test-all: test-native
	@logs=$$(mktemp -d "$${TMPDIR:-/tmp}/drover-tests.XXXXXX"); start=$$(date +%s); \
	trap 'test/batch-tests.sh report "$$logs" $(JOBS) $$(($$(date +%s) - start)); exit 130' HUP INT TERM; \
	mkdir "$$logs/times"; cp "$(TEST_CACHE)"/times/drover-*.times "$$logs/times" 2> /dev/null; \
	$(MAKE) --no-print-directory -j$(JOBS) NATIVE=1 TEST_LOGS="$$logs" $(addprefix test-job/,$(TEST_JOBS)); \
	test/batch-tests.sh report -f "$(TEST_CACHE)/failed" \
	  "$$logs" $(JOBS) $$(($$(date +%s) - start)) "$(TEST_CACHE)/times"

# One Emacs of test-all: test-job/FILE.I.N runs the I-th of N shares of
# the tests of FILE, by the times of the run before this one.
test-job/%:
	@job=$*; n=$${job##*.}; job=$${job%.*}; i=$${job##*.}; file=$${job%.*}; \
	base=$$(basename $$file .el); name=$$base; [ $$n -eq 1 ] || name=$$base.$$i; \
	$(TEST_ENV) BATCH_TESTS_FILE=$$file BATCH_TESTS_SHARD=$$i/$$n \
	BATCH_TESTS_TIMES="$(TEST_LOGS)/times/$$base.times" BATCH_TESTS_TIMES_OUT="$(TEST_LOGS)/$$name.times" \
	test/batch-tests.sh run -t $(TIMEOUT) -m $(RSS_LIMIT) -o "$(TEST_LOGS)/$$name.log" -n $$name \
	  $(NICE) $(BATCH) -l $$file -l test/batch-tests.el -f batch-tests-run

# Each test file whole, alone, one at a time.
test-alone:
	@$(MAKE) --no-print-directory test-all JOBS=1 TEST_SHARDS=

# Put NAMES, of tests that failed in test-all, first in the local
# list, dated: of those that leave it once it passes its budget, they
# leave last.
test-promote:
	@if [ -z "$(NAMES)" ]; then echo "test-promote needs NAMES, names of tests"; exit 2; fi
	@test/batch-tests.sh promote $(LOCAL_TESTS) $(NAMES)

# One test file, FILE, alone, or the tests of it SELECTOR matches: what
# to run while working, before test.
test-one: $(if $(NATIVE),test-native,test-compile)
	@if [ -z "$(FILE)" ]; then echo "test-one needs FILE, a test file"; exit 2; fi
	$(NOPIPE) $(TEST_ENV) BATCH_TESTS_FILE="$(FILE)" $(NICE) $(BATCH) -l $(FILE) -l test/batch-tests.el -f batch-tests-run \
	  < /dev/null

# The menu's example in README, as the menu is drawn now: what to run
# when drover-keys-test-readme-menu fails.
readme-menu:
	$(BATCH) -l test/drover-keys-test.el -f drover-keys-test-readme-write

# Times the list over thousands of sessions, as compiled: not part of
# test.  opencode.el, whose look the list draws with, is compiled too,
# as installed, in a copy of OPENCODE_EL's sources, which stay as they
# are.  EMACS_GUI names a graphical Emacs to run it in instead, where
# measuring text and collecting garbage cost what they cost the user;
# DROVER_BENCH_FONT, DROVER_BENCH_THEME and DROVER_BENCH_THEME_DIRECTORY
# choose its font and theme.  See test/drover-bench.el.
#
# A graphical Emacs starts through test/gui-emacs.sh: on macOS through
# `open', neither activated nor shown, its frames off screen and
# transparent, so that nothing comes in front of the user's windows nor
# takes the focus; under GUI_TIMEOUT and a memory guard of 2 GB, its
# status and output returned.  Never start one otherwise.
EMACS_GUI ?=
GUI_TIMEOUT ?= 600
GUI = test/gui-emacs.sh -t $(GUI_TIMEOUT) $(EMACS_GUI)
BENCH_FILES = -l test/drover-test-helpers.el -l test/drover-bench.el --eval '(drover-bench-main)'
OPENCODE_DEPS = -L $(DEPS)/transient -L $(DEPS)/cond-let -L $(DEPS)/compat -L $(DEPS)/llama
bench: compile
	@opencode=$$(mktemp -d); status=0; \
	cp $(OPENCODE_EL)/opencode*.el "$$opencode" && \
	(cd "$$opencode" && $(EMACS) -Q --batch $(ELN_CACHE) -L . $(OPENCODE_DEPS) -f batch-byte-compile opencode*.el \
	   > /dev/null 2>&1) || { echo "Could not compile opencode.el from $(OPENCODE_EL)"; status=1; }; \
	if [ $$status -eq 0 ]; then \
	  if [ -n "$(EMACS_GUI)" ]; then \
	    out=$$(mktemp); \
	    DROVER_BENCH_OUTPUT=$$out $(GUI) $(ELN_CACHE) -L "$$opencode" $(LOAD_PATH) $(PREFER_NEWER) \
	      $(BENCH_FILES) || status=1; \
	    cat $$out; rm -f $$out; \
	  else \
	    $(EMACS) -Q --batch $(ELN_CACHE) -L "$$opencode" $(LOAD_PATH) $(PREFER_NEWER) $(BENCH_FILES) || status=1; \
	  fi; \
	fi; \
	rm -rf "$$opencode"; exit $$status

# Times an action on every one of thousands of sessions at once, the
# list showing them: the longest Emacs is kept from its timers, and
# until the last session settled.  `make bench' runs it too; EMACS_GUI
# as for bench.  See test/drover-bulk-bench.el.
bench-bulk:
	@$(MAKE) --no-print-directory bench \
	  BENCH_FILES="-l test/drover-test-helpers.el -l test/drover-bulk-bench.el --eval '(drover-bulk-bench-main)'"

# Times what the user waits for as the sidebar steps aside and comes
# back, as it is toggled, and as the dispatch menu opens, over thousands
# of sessions: not part of bench.  DROVER_BENCH_PROFILE=1 profiles each
# measure, DROVER_BENCH_ONLY=REGEXP takes the measures it matches alone;
# EMACS_GUI as for bench.  See test/drover-toggle-bench.el.
bench-toggle:
	@$(MAKE) --no-print-directory bench \
	  BENCH_FILES="-l test/drover-test-helpers.el -l test/drover-toggle-bench.el --eval '(drover-toggle-bench-main)'"

# Times the search of sessions over thousands of them, each key typed
# and its candidates, then ripgrep searching transcripts of fixtures and
# what it costs Emacs's main thread.  `make bench' runs it too; EMACS_GUI
# as for bench.  See test/drover-search-bench.el.
bench-search:
	@$(MAKE) --no-print-directory bench \
	  BENCH_FILES="-l test/drover-test-helpers.el -l test/drover-search-bench.el --eval '(drover-search-bench-run)'"

# Times the review of large diffs: 5000 lines changed in one file and
# in 100, 50,000 in 200, with comments to place.  See
# test/drover-review-bench.el.
bench-review: compile
	$(BATCH) -l test/drover-test-helpers.el -l test/drover-review-bench.el -f drover-review-bench-main

# Measures what drover costs in a graphical Emacs while nothing happens,
# while a session streams, and once Emacs lost focus: processor time,
# allocation, redisplays, the minute's refresh.  Not part of test; it
# needs EMACS_GUI, and takes a few minutes.  See test/drover-idle-bench.el.
IDLE_BENCH_FILES = -l test/drover-test-helpers.el -l test/drover-idle-bench.el --eval '(drover-idle-bench-main)'
bench-idle: compile
	@if [ -z "$(EMACS_GUI)" ]; then echo "bench-idle needs EMACS_GUI, a graphical Emacs"; exit 1; fi; \
	opencode=$$(mktemp -d); status=0; \
	cp $(OPENCODE_EL)/opencode*.el "$$opencode" && \
	(cd "$$opencode" && $(EMACS) -Q --batch $(ELN_CACHE) -L . $(OPENCODE_DEPS) -f batch-byte-compile opencode*.el \
	   > /dev/null 2>&1) || { echo "Could not compile opencode.el from $(OPENCODE_EL)"; status=1; }; \
	if [ $$status -eq 0 ]; then \
	  out=$$(mktemp -d)/idle.txt; \
	  DROVER_BENCH_OUTPUT=$$out $(GUI) \
	    $(ELN_CACHE) -L "$$opencode" $(LOAD_PATH) $(PREFER_NEWER) $(IDLE_BENCH_FILES) || status=1; \
	  cat $$out; echo "Profiles: $$(dirname $$out)"; \
	fi; \
	rm -rf "$$opencode"; exit $$status

# Times the remote layer between two batch Emacs: this one following
# the 2511 sessions of an agent, here through 127.0.0.1, or with
# REMOTE=HOST on another host through SSH -W, its files in a temporary
# directory there, removed after.  BACK=PROGRAM has the agent dial back
# through SSH run as PROGRAM there, with BACK_ARGS, comma-separated.
# SEARCH=WORDS, comma-separated, measures instead searches of what was
# said in the conversations Claude Code recorded on the agent's host,
# read only, for each word; CLONE=MEGABYTES a Claude Code conversation
# of a transcript that large cloned to the agent's host and back; NEW=1
# sessions started on the agent's host from here.  See
# test/drover-remote-bench.el.
REMOTE ?=
SSH ?= ssh
REMOTE_EMACS ?= emacs
BACK ?=
BACK_ARGS ?=
BACK_HOST ?=
SEARCH ?=
CLONE ?=
NEW ?=
bench-remote: compile
	$(NOPIPE) DROVER_BENCH_REMOTE="$(REMOTE)" DROVER_BENCH_SSH="$(SSH)" \
	DROVER_BENCH_REMOTE_EMACS="$(REMOTE_EMACS)" DROVER_BENCH_BACK="$(BACK)" \
	DROVER_BENCH_BACK_ARGS="$(BACK_ARGS)" DROVER_BENCH_BACK_HOST="$(BACK_HOST)" \
	DROVER_BENCH_SEARCH="$(SEARCH)" DROVER_BENCH_CLONE="$(CLONE)" DROVER_BENCH_NEW="$(NEW)" \
	$(BATCH) -l test/drover-test-helpers.el -l test/drover-remote-bench.el -f drover-remote-bench-main

# Times the totals of usage over OpenCode's database of 2500 sessions
# and 120 Claude Code transcripts, written in a throwaway home: the
# first read in slices, the facts, each session's totals, the reports,
# the list with its costs, a turn read, and an Emacs starting from what
# was kept.  See test/drover-usage-bench.el.
bench-usage: compile
	$(BATCH) -l test/drover-test-helpers.el -l test/drover-usage-bench.el -f drover-usage-bench-main

# Indexes the user's own Claude Code transcripts and Codex rollouts,
# ~/.claude and ~/.codex or DROVER_CLAUDE_HOME and DROVER_CODEX_HOME,
# read only, and times the list over them: not part of test.  See
# test/drover-real-data.el.
real-data: compile
	$(BATCH) -l test/drover-test-helpers.el -l test/drover-real-data.el

lint:
	$(BATCH) --eval '(dolist (file (list $(patsubst %,"%",$(SOURCES)))) (checkdoc-file file))'

clean:
	rm -f *.elc test/*.elc
