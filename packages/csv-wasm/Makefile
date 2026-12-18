EMACS ?= emacs
WASI_CC ?= $(if $(WASI_SDK),$(WASI_SDK)/bin/)wasm32-wasip1-clang
WASM2WAT ?= wasm2wat
EMACSFLAGS ?=

.PHONY: all build refresh-wat check-wat check
all build: refresh-wat

refresh-wat check-wat: src/index.c
	@set -e; \
	export PATH="$$PATH:$$HOME/.local/opt/wasi-sdk-35.0/bin:$$HOME/.local/opt/wabt-1.0.42/bin"; \
	command -v "$(WASI_CC)" >/dev/null || { echo "Missing $(WASI_CC). Set WASI_SDK to the WASI SDK 35.0 directory or set WASI_CC." >&2; exit 1; }; \
	command -v "$(WASM2WAT)" >/dev/null || { echo "Missing $(WASM2WAT). Set WASM2WAT to the WABT 1.0.42 wasm2wat executable." >&2; exit 1; }; \
	if [ "$@" = refresh-wat ]; then \
		work=$$(mktemp -d ./.csv-index.XXXXXX); \
	else \
		work=$$(mktemp -d "$${TMPDIR:-/tmp}/csv-index.XXXXXX"); \
	fi; \
	trap 'rm -rf "$$work"' EXIT; \
	trap 'exit 1' HUP INT TERM; \
	"$(WASI_CC)" -std=c17 -O3 -Wall -Wextra -Werror -nostdlib -Wl,--no-entry -Wl,--strip-all "$<" -o "$$work/csv-index.wasm"; \
	"$(WASM2WAT)" "$$work/csv-index.wasm" -o "$$work/csv-index.wat"; \
	if [ "$@" = refresh-wat ]; then \
		if [ -d csv-index.wat ]; then \
			echo "Cannot replace csv-index.wat because it points to a directory." >&2; \
			exit 1; \
		fi; \
		mv -f "$$work/csv-index.wat" csv-index.wat; \
	elif ! cmp -s "$$work/csv-index.wat" csv-index.wat; then \
		echo "csv-index.wat is missing or differs from src/index.c. Run make refresh-wat with the documented tools." >&2; \
		exit 1; \
	fi

check:
	$(EMACS) -Q --batch -L . $(if $(RUNTIME_DIR),-L "$(RUNTIME_DIR)",-f package-initialize) $(EMACSFLAGS) -l test/csv-wasm-test.el -f ert-run-tests-batch-and-exit
