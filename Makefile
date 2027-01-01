EMACS ?= emacs
EMACSCLIENT ?= emacsclient

# Emacs package directory used by batch commands, including `make test`.
# Override with `make test PACKAGE_USER_DIR=/path/to/elpa` if needed.
PACKAGE_USER_DIR ?= $(HOME)/.emacs.d/elpa

.DEFAULT_GOAL := check

# All project Elisp files, excluding Git and Ende internals.
# Expand on demand: eval operators don't enumerate sources or load packages.
EL_FILES = $(sort $(shell find . -type d \( -name .git -o -name .ende \) -prune -o \
	-type f -name '*.el' -print))
EL_DIRS = $(sort $(dir $(EL_FILES)))
TEST_FILES = $(filter %-test.el %-tests.el,$(EL_FILES))
TEST_SELECTOR ?= t
TEST_VERBOSE ?= 0
BENCHMARK_SIZES ?= 100 1000 10000
BENCHMARK_SAMPLES ?= 5
BENCHMARK_INSTRUMENT ?= nil
CHAT_BENCHMARK_SIZES ?= 10 100
CHAT_BENCHMARK_SCENARIOS ?= plain deep unrelated-roots folded-hidden context-fence tool-heavy

# Libraries shipped by the MELPA recipe; do not lint test fixtures as packages.
PACKAGE_FILES = $(sort $(wildcard lisp/ende*.el))

EMACS_BATCH = $(EMACS) -Q --batch \
	$(foreach dir,$(EL_DIRS),-L "$(dir)") \
	--eval '(require (quote package))' \
	--eval '(setq package-user-dir "$(PACKAGE_USER_DIR)")' \
	--eval '(package-initialize)' \
	--eval '(setq load-prefer-newer t)'


# These expressions must not contain shell single quotes.
define CHECK_SYNTAX
(let ((files command-line-args-left))
  (setq command-line-args-left nil)
  (dolist (file files)
    (message "Checking %s" file)
    (with-temp-buffer
      (insert-file-contents file)
      (emacs-lisp-mode)
      (check-parens))))
endef

# Use absolute paths: the server may have a different working directory.
define INDENT_FILES
(let ((files (quote ($(foreach file,$(EL_FILES),"$(abspath $(file))")))))
  (save-current-buffer
    (dolist (file files)
      (message "Indenting %s" file)
      (with-current-buffer (find-file-noselect file)
        (save-excursion
          (save-restriction
            (widen)
            (indent-region (point-min) (point-max))))
        (save-buffer))))
  (format "Indented %d files" (length files)))
endef

.PHONY: check check-docs check-package check-melpa lint syntax compile test test-fast test-verbose test-compiled test-run test-autobahn format clean
.PHONY: benchmark-search benchmark-search-quick benchmark-chat benchmark-chat-startup benchmark-websocket benchmark-mcp benchmark-dedup

# Explicit sequencing also keeps "make -j check" safe.
check:
	$(MAKE) clean
	$(MAKE) lint
	$(MAKE) test-run

# Additional submission checks.  Checkdoc reports style warnings (advisory);
# package-lint fails on diagnostics.  Install package-lint in PACKAGE_USER_DIR
# before running check-package or check-melpa; never install dependencies here.
check-docs:
	$(EMACS_BATCH) --eval '(require (quote checkdoc))' \
		--eval '(let ((files command-line-args-left)) (setq command-line-args-left nil) (dolist (file files) (checkdoc-file file)))' $(PACKAGE_FILES)

check-package:
	$(EMACS_BATCH) \
		--eval '(unless (require (quote package-lint) nil t) (error "Install package-lint in PACKAGE_USER_DIR before running check-package"))' \
		--eval '(setq package-lint-main-file (expand-file-name "lisp/ende.el") package-lint-batch-fail-on-warnings t)' \
		-f package-lint-batch-and-exit $(PACKAGE_FILES)

# Keep the ordinary development checks usable without package-lint.
# This is the single entry point for local or CI submission checks.
check-melpa:
	$(MAKE) check
	$(MAKE) check-docs
	$(MAKE) check-package

clean:
	$(RM) $(EL_FILES:.el=.elc)

compile:
	$(EMACS_BATCH) \
		--eval '(setq byte-compile-error-on-warn t)' \
		-f batch-byte-compile $(EL_FILES)
format:
	$(EMACS_BATCH) --eval '$(strip $(INDENT_FILES))'

lint:
	$(MAKE) syntax
	$(MAKE) compile

syntax:
	$(EMACS_BATCH) --eval '$(strip $(CHECK_SYNTAX))' $(EL_FILES)

test:
	@$(MAKE) --no-print-directory clean >/dev/null
	@$(MAKE) --no-print-directory test-run

test-fast:
	@$(MAKE) --no-print-directory test TEST_SELECTOR='(not (tag integration))'

test-autobahn:
	$(EMACS) -Q --batch -L lisp -l tests/ende-websocket-autobahn.el \
		-f ende-websocket-autobahn-run

test-verbose:
	@$(MAKE) --no-print-directory clean >/dev/null
	@$(MAKE) --no-print-directory test-run TEST_VERBOSE=1

test-compiled:
	$(MAKE) clean
	$(MAKE) compile
	$(MAKE) test-run

benchmark-search:
	@$(MAKE) --no-print-directory compile >/dev/null
	@$(EMACS_BATCH) -l ende-search-benchmark \
		--eval '(setq ende-search-benchmark-sizes (quote ($(BENCHMARK_SIZES))) ende-search-benchmark-samples $(BENCHMARK_SAMPLES) ende-search-benchmark-instrument $(BENCHMARK_INSTRUMENT))' \
		-f ende-search-benchmark-run

benchmark-search-quick: BENCHMARK_SIZES = 100
benchmark-search-quick: BENCHMARK_SAMPLES = 1
benchmark-search-quick: benchmark-search

benchmark-chat:
	@$(MAKE) --no-print-directory compile >/dev/null
	@$(EMACS_BATCH) -l ende-chat-benchmark -f ende-chat-benchmark-run

override export DEDUP_FROM := $(value DEDUP_FROM)
override export DEDUP_UNTIL := $(value DEDUP_UNTIL)
override export DEDUP_DIRECTORY := $(value DEDUP_DIRECTORY)
override export DEDUP_TOKENIZER := $(value DEDUP_TOKENIZER)
benchmark-dedup:
	@$(EMACS) -Q --batch -L lisp -L benchmark --eval '(setq load-prefer-newer t byte-compile-error-on-warn t)' \
		-f batch-byte-compile benchmark/ende-dedup-*.el
	@$(EMACS) -Q --batch -L lisp -L benchmark -l ende-dedup-batch -f ende-dedup-benchmark-run

benchmark-chat-startup:
	@$(MAKE) --no-print-directory compile >/dev/null
	@$(EMACS_BATCH) -l ende-chat-benchmark \
		--eval '(ende-chat-benchmark-startup-run (quote ($(CHAT_BENCHMARK_SIZES))) $(BENCHMARK_SAMPLES) (quote ($(CHAT_BENCHMARK_SCENARIOS))))'

benchmark-websocket:
	@$(MAKE) --no-print-directory compile >/dev/null
	@$(EMACS) -Q --batch -L lisp -L benchmark -l ende-websocket-benchmark \
		-f ende-websocket-benchmark-run

benchmark-mcp:
	@$(MAKE) --no-print-directory compile >/dev/null
	@$(EMACS) -Q --batch -L lisp -L benchmark -l ende-mcp-benchmark \
		-f ende-mcp-benchmark-run
	@$(EMACS) -Q --batch -L lisp -L benchmark -l ende-mcp-latency \
		-f ende-mcp-latency-run

# Independent repository Q&A operators.  Optional EVAL_CONFIG is a complete
# local JSON file (empty = defaults).  Config prints it; plan prints pinned
# revisions and the public schedule; doctor checks local host prerequisites.
# Only eval-build prepares an image (may download); it prints the image ID.
# Preflight probes the adapters offline; smoke runs unscored fixtures.  Both
# require the local image and print a new private session directory.
# For offline eval-packet and eval-report, set EVAL_SESSION to that absolute
# directory.  EVAL_PACKET optionally names a new packet (default packet.json).
# EVAL_REVIEW and EVAL_PRICES are optional private JSON basenames for regrading;
# eval-report writes report.json.  Both commands print the output path.
# Export literal fields, including any dollar signs, not Make or shell code.
override export EVAL_CONFIG := $(value EVAL_CONFIG)
override export EVAL_OCI_RUNTIME := $(value EVAL_OCI_RUNTIME)
override export EVAL_SESSION := $(value EVAL_SESSION)
override export EVAL_PACKET := $(value EVAL_PACKET)
override export EVAL_REVIEW := $(value EVAL_REVIEW)
override export EVAL_PRICES := $(value EVAL_PRICES)
EVAL_BATCH = $(EMACS) -Q --batch -L lisp -L benchmark --eval '(setq load-prefer-newer t)' \
	-l ende-eval-batch.el -f ende-eval-batch

.PHONY: eval-config eval-plan eval-doctor eval-build eval-preflight eval-smoke eval-live RUN-SCORED eval-packet eval-report
eval-config eval-plan eval-doctor eval-build eval-preflight eval-smoke eval-packet eval-report:
	@$(EVAL_BATCH) $(@:eval-%=%)

# A paid run requires `make eval-live RUN-SCORED` every time.  Accept the
# separate goal only from make's own argv-derived goal list, not the environment.
eval-live:
	@$(EVAL_BATCH) live $(if $(and $(filter default,$(origin MAKECMDGOALS)),$(filter RUN-SCORED,$(value MAKECMDGOALS))),RUN-SCORED)

RUN-SCORED:
	@:

test-run: archive
	@log=$$(mktemp); \
	status=0; \
	ENDE_TEST_LOG="$$log" $(EMACS_BATCH) \
		-l ./tests/ende-test-storage.el \
		--eval '(setq auth-sources nil)' \
		--eval '(setq ende-test-runner--load-start (current-time))' \
		$(foreach file,$(TEST_FILES),-l $(file)) \
		-l ./tests/ende-test-runner.el \
		--eval '(if (= $(TEST_VERBOSE) 1) (ert-run-tests-batch-and-exit (quote $(TEST_SELECTOR))) (ende-test-runner (quote $(TEST_SELECTOR))))' >"$$log" 2>&1 || status=$$?; \
	if [ "$(TEST_VERBOSE)" = 1 ]; then cat "$$log"; \
	else grep -E '^(Running |TEST-FAILED:|TEST-SUMMARY:|TEST-RUNNER-ERROR:|TEST-LOAD:|TEST-SLOW:)' "$$log" || true; fi; \
	if [ "$$status" -eq 0 ]; then rm -f "$$log"; \
	else printf 'Full test output: %s\n' "$$log"; fi; \
	exit "$$status"

# Optional developer archive, linked against the system SQLite.
ARCHIVE_CFLAGS = -std=c11 -O2 -Wall -Wextra -Werror $(CFLAGS)
ARCHIVE_LIBS = -lsqlite3 -lzstd -lnettle
.PHONY: archive
archive: lisp/ende-archive-codec.so lisp/ende-archive-worker
lisp/ende-archive-codec.so: lisp/ende-archive-storage.c lisp/ende-archive-module.c lisp/ende-archive-query.c \
		lisp/ende-archive-storage.h lisp/ende-archive-query.h
	$(CC) $(ARCHIVE_CFLAGS) -fPIC -shared -o $@ $(filter %.c,$^) $(ARCHIVE_LIBS)
lisp/ende-archive-worker: lisp/ende-archive-storage.c lisp/ende-archive-worker.c lisp/ende-archive-storage.h
	$(CC) $(ARCHIVE_CFLAGS) -o $@ lisp/ende-archive-storage.c lisp/ende-archive-worker.c $(ARCHIVE_LIBS)

override export ARCHIVE := $(value ARCHIVE)
.PHONY: archive-inspect archive-migrate archive-switch
archive-inspect archive-migrate archive-switch: archive
	@$(EMACS) -Q --batch -L lisp --eval '(setq load-prefer-newer t)' \
		-l ende-archive-migrate -f ende-archive-migrate-batch $(@:archive-%=%)

.PHONY: archive-analytics
archive-analytics: archive
	@$(EMACS) -Q --batch -L lisp --eval '(setq load-prefer-newer t)' \
		-l ende-analytics -f ende-analytics-batch
