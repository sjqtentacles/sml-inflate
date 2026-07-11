# sml-inflate build
#
#   make            build the test binary with MLton (default)
#   make test       build + run tests under MLton
#   make test-poly  run tests under Poly/ML (use-and-run; no link step)
#   make all-tests  run the suite under both compilers
#   make fixtures   regenerate test/fixtures.sml from python's zlib
#   make clean      remove build artifacts

MLTON      ?= mlton
POLY       ?= poly
BIN        := bin
LIBDIR     := lib/github.com/sjqtentacles/sml-inflate
TEST_MLB   := test/test.mlb
SRCS       := $(wildcard $(LIBDIR)/*.sml $(LIBDIR)/*.sig $(LIBDIR)/*.mlb) \
              $(wildcard test/*.sml) $(TEST_MLB)

.PHONY: all test poly test-poly verify-identical all-tests fixtures clean

all: $(BIN)/test-mlton

$(BIN)/test-mlton: $(SRCS) | $(BIN)
	$(MLTON) -output $@ $(TEST_MLB)

test: $(BIN)/test-mlton
	$(BIN)/test-mlton

# Poly/ML has no native .mlb support; the test suite runs at top level and
# exits on its own, so we just `use` the sources in dependency order.
poly test-poly:
	printf 'use "$(LIBDIR)/inflate.sig";\nuse "$(LIBDIR)/inflate.sml";\nuse "test/harness.sml";\nuse "test/fixtures.sml";\nuse "test/support.sml";\nuse "test/test_checksum.sml";\nuse "test/test_decode.sml";\nuse "test/test_edge.sml";\nuse "test/entry.sml";\nuse "test/main.sml";\n' | $(POLY) -q --error-exit

all-tests: test test-poly verify-identical

fixtures:
	python3 bin/gen_fixtures.py

$(BIN):
	mkdir -p $(BIN)

clean:
	rm -f $(BIN)/test-mlton

# The dual-compiler contract: both suites must print byte-identical output.
# Recursive make -s captures the raw suite stdout regardless of poly strategy.
verify-identical:
	$(MAKE) -s test > $(BIN)/out-mlton.txt
	$(MAKE) -s test-poly > $(BIN)/out-poly.txt
	diff $(BIN)/out-mlton.txt $(BIN)/out-poly.txt
	@echo "byte-identical: OK"
