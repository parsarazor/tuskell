GHC     ?= ghc
BUILD   ?= build
BIN     := $(BUILD)/tuskell
TESTBIN := $(BUILD)/tuskell-test
PREFIX  ?= /usr/local

# Auto-detect dynamic-only GHC installations (e.g. Arch Linux without ghc-static)
GHC_LIBDIR := $(shell $(GHC) --print-libdir 2>/dev/null)
GHC_DYNAMIC ?= $(shell if [ -n "$(GHC_LIBDIR)" ] && [ -z "$$(find "$(GHC_LIBDIR)" -name Prelude.hi -print -quit 2>/dev/null)" ] && [ -n "$$(find "$(GHC_LIBDIR)" -name Prelude.dyn_hi -print -quit 2>/dev/null)" ]; then echo -dynamic; fi)

WARNFLAGS := -Wall -Werror
GHCFLAGS := --make $(GHC_DYNAMIC) -O2 $(WARNFLAGS) -isrc -outputdir $(BUILD)/obj
TESTFLAGS := --make $(GHC_DYNAMIC) $(WARNFLAGS) -isrc -outputdir $(BUILD)/test-obj

.PHONY: all build test examples install clean

all: build

build: $(BIN)

$(BIN): src/*.hs app/Main.hs
	@mkdir -p $(BUILD)/obj
	$(GHC) $(GHCFLAGS) app/Main.hs -o $(BIN)

test: $(BIN)
	@mkdir -p $(BUILD)/test-obj
	$(GHC) $(TESTFLAGS) test/TestMain.hs -o $(TESTBIN)
	$(TESTBIN)

examples: $(BIN)
	@mkdir -p $(BUILD)/examples-out
	$(BIN) examples/ch1_times3.tsk --out $(BUILD)/examples-out/ch1_times3
	$(BIN) examples/ch2_cfg_pda.tsk --out $(BUILD)/examples-out/ch2_cfg_pda
	$(BIN) examples/ch3_turing_and_complexity.tsk --out $(BUILD)/examples-out/ch3_turing
	$(BIN) examples/sipser_full_tour.tsk --out $(BUILD)/examples-out/sipser_full_tour
	@negout=$(BUILD)/examples-out/undecidability-negative.txt; \
	if $(BIN) examples/ch5_ch7_undecidability_errors.tsk --check-only > $$negout 2>&1; then \
		echo "expected undecidability example to fail static checks"; exit 1; \
	fi; \
	errors=$$(grep -c '\[ERROR\]' $$negout || true); \
	if [ "$$errors" -ne 7 ]; then \
		echo "expected 7 static errors in undecidability example, got $$errors"; cat $$negout; exit 1; \
	fi; \
	for expected in \
		"under complement '!'" \
		"under intersection '&'" \
		"cannot be determinized in general" \
		"CFG/PDA equivalence is undecidable" \
		"E_TM is undecidable" \
		"EQ_TM is undecidable" \
		"Minimizing a Turing Machine is undecidable"; do \
		if ! grep -F "$$expected" $$negout >/dev/null; then \
			echo "missing expected undecidability diagnostic: $$expected"; cat $$negout; exit 1; \
		fi; \
	done

install: $(BIN)
	install -d $(PREFIX)/bin
	install -m 755 $(BIN) $(PREFIX)/bin/tuskell

clean:
	rm -rf $(BUILD) out
