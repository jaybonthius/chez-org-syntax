SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
DEPENDENCIES := $(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test bench differential clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss $(LEVEL) $(OBJ)

# chez-test reports a failure on standard error and still exits 0, so a test
# file that writes there fails.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

ORG_LISP ?=
CORPUS ?=

differential: build
	$(CAP) python3 -B tests/differential.py '$(SCHEME)' '$(LIBDIRS)' '$(OBJ)' '$(ORG_LISP)' $(CORPUS)

bench: build
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/bench/bench.so $(CORPUS)

clean:
	rm -rf build
