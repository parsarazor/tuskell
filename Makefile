GHC     ?= ghc
BUILD   ?= build
BIN     := $(BUILD)/tuskell
TESTBIN := $(BUILD)/tuskell-test
PREFIX  ?= /usr/local
GHCFLAGS := --make -O2 -Wall -Werror -isrc -outputdir $(BUILD)/obj

.PHONY: all build test examples install clean

all: build

build: $(BIN)

$(BIN): src/*.hs app/Main.hs
	@mkdir -p $(BUILD)/obj
	$(GHC) $(GHCFLAGS) app/Main.hs -o $(BIN)

test: $(BIN)
	@mkdir -p $(BUILD)/test-obj
	$(GHC) --make -Wall -Werror -isrc -outputdir $(BUILD)/test-obj test/TestMain.hs -o $(TESTBIN)
	$(TESTBIN)

examples: $(BIN)
	@mkdir -p $(BUILD)/examples-out
	$(BIN) examples/ch1_times3.tsk --out $(BUILD)/examples-out/ch1_times3
	$(BIN) examples/ch2_cfg_pda.tsk --out $(BUILD)/examples-out/ch2_cfg_pda
	$(BIN) examples/ch3_turing_and_complexity.tsk --out $(BUILD)/examples-out/ch3_turing
	$(BIN) examples/sipser_full_tour.tsk --out $(BUILD)/examples-out/sipser_full_tour
	! $(BIN) examples/ch5_ch7_undecidability_errors.tsk --check-only

install: $(BIN)
	install -d $(PREFIX)/bin
	install -m 755 $(BIN) $(PREFIX)/bin/tuskell

clean:
	rm -rf $(BUILD) out
