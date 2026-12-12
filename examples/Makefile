STACK ?= stack
EXAMPLE_SOURCES := $(filter-out %M.hs,$(wildcard *.hs))
EXAMPLE_OUTPUTS := $(EXAMPLE_SOURCES:.hs=M.hs)

.PHONY: examples examples-build check-datatypes-sample check
examples: $(EXAMPLE_OUTPUTS) check-datatypes-sample

# Regenerate on each run so outputs reflect the current translator and runtime.
$(EXAMPLE_OUTPUTS): %M.hs: %.hs examples-build
	$(STACK) exec -- cost-translate "$<" "$@"

examples-build:
	$(STACK) build cost-translate:exe:cost-translate MemoristANT:lib

check-datatypes-sample: DatatypesM.hs
	$(STACK) exec -- runghc -package=MemoristANT -package=QuickCheck -i. checks/DatatypesSample.hs

# Start without translations so the sample can only import the fresh DatatypesM.
check:
	@set -eu; \
	tmp=$$(mktemp -d); \
	trap 'rm -rf "$$tmp"' EXIT; \
	trap 'exit 1' HUP INT TERM; \
	mkdir "$$tmp/checked" "$$tmp/build" "$$tmp/generated"; \
	cp ./*.hs "$$tmp/checked/"; \
	cp -R Makefile checks $(EXAMPLE_SOURCES) "$$tmp/build/"; \
	STACK_YAML="$${STACK_YAML:-$(abspath ../stack.yaml)}" \
		$(MAKE) -C "$$tmp/build" examples; \
	cp "$$tmp"/build/*.hs "$$tmp/generated/"; \
	(cd "$$tmp" && git diff --no-index --no-renames -- checked generated)
