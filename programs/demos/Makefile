.PHONY: all clean


MISA_AS ?= misa-as

EXTNS := -e dynamichw syscall privilege interrupt

PROGRAMS := bubblesort
BINARIES := $(addprefix bin/, $(addsuffix .bin, $(PROGRAMS)))

COMMON_SRC := common/vectors.S common/handlers.S
COMMON_MAP := common/memmap.ld
RANDOM_SRC := random.S


all: $(BINARIES)


bin/bubblesort.bin: bubblesort.S $(COMMON_SRC) $(COMMON_MAP) $(RANDOM_SRC)
	@mkdir -p bin
	$(MISA_AS) $< $(COMMON_SRC) $(RANDOM_SRC) $(EXTNS) \
		-l="-M $(COMMON_MAP) -g bin/bubblesort.g"  \
		-o $@


clean:
	rm -rf bin
