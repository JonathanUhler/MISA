# MISA Makefile
#
# Type `make help` for all the details of what you can do. Information is not repeated as comments
# in this file.


BUILD_DIR    ?= build
INSTALL_DIR  ?= install
TEST_OPTIONS ?=
TT_DIR       ?= misa-tt
VENV_DIR     ?= venv

EXPORT := $(VENV_DIR)/bin/python3 -m misa_hw.export

FPGA_NAME        ?= $(shell $(EXPORT) top-module --tt-dir $(TT_DIR))
FPGA_CLOCK_HZ    ?= 12000000
FPGA_PORT        ?= /dev/ttyACM0
FPGA_SET_DEFAULT ?=
FPGA_IMAGE       ?=
FPGA_PMOD        ?=
FPGA_RUN_ARGS    ?=
TT_TOOLS_URL     ?= https://github.com/TinyTapeout/tt-support-tools.git
TT_TOOLS_REF     ?= a329b99ef7e38e8c7953c06e2a02fb94bf67dbdd

HOST_DIR     := $(BUILD_DIR)/host
HOST_IMAGE   := /misa-image.bin
comma        := ,
PMOD_ENABLED := $(if $(filter-out 0 false no off,$(strip $(FPGA_PMOD))),1,)

TT_DOCS_DIR    := $(BUILD_DIR)/tt-docs
TT_TOOLS_DIR   := $(BUILD_DIR)/tt-support-tools
TT_TOOLS_VENV  := $(BUILD_DIR)/tt-tools-venv
TT_TOOLS_STAMP := $(TT_TOOLS_VENV)/tt-support-tools-$(TT_TOOLS_REF)

FPGA_DIR       := $(BUILD_DIR)/fpga
FPGA_PROJECT   := $(FPGA_DIR)/project
FPGA_CLOCK_MHZ  = $(shell awk 'BEGIN { print $(FPGA_CLOCK_HZ) / 1000000 }')
MPREMOTE       := $(TT_TOOLS_VENV)/bin/mpremote connect $(FPGA_PORT)
TT_FPGA        := PATH="$(abspath $(TT_TOOLS_VENV)/bin):$$PATH" $(TT_TOOLS_VENV)/bin/python3 \
                  $(TT_TOOLS_DIR)/tt_fpga.py --project-dir $(FPGA_PROJECT)


.PHONY: all build build-toolchain clean docs fpga fpga-connect fpga-run fpga-upload help host     \
	host-upload install test test-hw tools-check tt tt-check tt-docs tt-docs-render tt-lint     \
	tt-tools tt-verilog venv


all: build install venv


build: build-spec build-toolchain


build-spec:
	cd misa-spec && lake build


build-toolchain:
	stack build --work-dir $(BUILD_DIR)


clean:
	rm -rf $(BUILD_DIR) $(INSTALL_DIR) $(VENV_DIR)


docs: $(VENV_DIR)/bin/activate
	cd docs/arch &&                                                             \
	QUARTO_PYTHON=$(abspath $(VENV_DIR)/bin/python3) quarto render --to pdf &&  \
	cp _book/*.pdf ..


install:
	@mkdir -p $(INSTALL_DIR)
	cp misa-spec/.lake/build/bin/misa-spec-exe $(INSTALL_DIR)
	stack install --work-dir $(BUILD_DIR) --local-bin-path $(INSTALL_DIR)


test: test-hw


test-hw: $(VENV_DIR)/bin/activate
	$(VENV_DIR)/bin/python3 -m pytest misa-hw $(TEST_OPTIONS)


tt: tt-verilog tt-lint tt-docs


tt-verilog: $(VENV_DIR)/bin/activate
	$(EXPORT) verilog --tt-dir $(TT_DIR)


tt-lint: tt-verilog
	$(EXPORT) lint --tt-dir $(TT_DIR) --log $(BUILD_DIR)/tt-lint.log


tt-docs: tt-docs-render
	rm -rf $(TT_DIR)/docs/info_files
	cp $(TT_DOCS_DIR)/info.md $(TT_DIR)/docs/info.md
	cp -r $(TT_DOCS_DIR)/info_files $(TT_DIR)/docs/info_files


tt-docs-render: $(VENV_DIR)/bin/activate
	rm -rf $(TT_DOCS_DIR)
	$(VENV_DIR)/bin/python3 docs/tt_info.py --tt-dir $(TT_DIR) -o $(TT_DOCS_DIR)/info.qmd
	QUARTO_PYTHON=$(abspath $(VENV_DIR)/bin/python3) quarto render $(TT_DOCS_DIR)/info.qmd


tt-check: tt-docs-render
	$(EXPORT) verilog --tt-dir $(TT_DIR) --check
	diff -u $(TT_DIR)/docs/info.md $(TT_DOCS_DIR)/info.md
	diff -r $(TT_DIR)/docs/info_files $(TT_DOCS_DIR)/info_files


tt-tools: $(TT_TOOLS_STAMP)


$(TT_TOOLS_STAMP):
	rm -rf $(TT_TOOLS_DIR) $(TT_TOOLS_VENV)
	git init -q $(TT_TOOLS_DIR)
	git -C $(TT_TOOLS_DIR) fetch -q --depth 1 $(TT_TOOLS_URL) $(TT_TOOLS_REF)
	git -C $(TT_TOOLS_DIR) checkout -q FETCH_HEAD
	python3.11 -m venv $(TT_TOOLS_VENV)
	$(TT_TOOLS_VENV)/bin/pip3 install -r $(TT_TOOLS_DIR)/requirements.txt
	touch $@


fpga: $(TT_TOOLS_STAMP) $(VENV_DIR)/bin/activate
	rm -rf $(FPGA_PROJECT)
	mkdir -p $(FPGA_PROJECT)
	cp $(TT_DIR)/info.yaml $(FPGA_PROJECT)/info.yaml
	cp -r $(TT_DIR)/src $(FPGA_PROJECT)/src
	TT_FPGA_FREQ=$(FPGA_CLOCK_MHZ) $(TT_FPGA) harden --name $(FPGA_NAME)
	@grep "Max frequency" $(FPGA_PROJECT)/build/02-nextpnr.log | tail -1


fpga-connect:
	$(MPREMOTE) repl


fpga-upload: $(TT_TOOLS_STAMP) $(VENV_DIR)/bin/activate
	$(TT_FPGA) configure --port $(FPGA_PORT) --upload --name $(FPGA_NAME)     \
	    --clockrate $(FPGA_CLOCK_HZ) $(if $(FPGA_SET_DEFAULT),--set-default)


host: $(VENV_DIR)/bin/activate
	rm -rf $(HOST_DIR)
	mkdir -p $(HOST_DIR)/misa
	cp -r misa-host/board/misa $(HOST_DIR)
	$(EXPORT) constants -o $(HOST_DIR)/misa/constants.py --clock-hz $(FPGA_CLOCK_HZ)


host-upload: host $(TT_TOOLS_STAMP)
	$(MPREMOTE) cp -r $(HOST_DIR)/misa :


fpga-run: host-upload
	@test -n "$(FPGA_IMAGE)" || { echo "fpga-run needs FPGA_IMAGE=<64-KiB-image>"; exit 1; }
	@test -n "$(FPGA_PMOD)" || { echo "fpga-run needs FPGA_PMOD=<0|1>"; exit 1; }
	$(MPREMOTE) cp $(FPGA_IMAGE) :$(HOST_IMAGE)
	$(MPREMOTE) exec "from misa.constants import *; from misa.run import run; run('$(FPGA_NAME)', '$(HOST_IMAGE)'$(if $(PMOD_ENABLED),$(comma) pmod = True)$(if $(FPGA_RUN_ARGS),$(comma) $(FPGA_RUN_ARGS)))"


tools-check:
	@status=0;										  \
	check() {										  \
	    group="$$1"; shift; missing="";							  \
	    for tool in "$$@"; do								  \
	        command -v "$$tool" > /dev/null 2>&1 || missing="$$missing $$tool";		  \
	    done;										  \
	    if [ -n "$$missing" ]; then echo "$$group: missing$$missing"; status=1;		  \
	    else echo "$$group: ok"; fi;							  \
	};											  \
	check "make tt" $(QUARTO) verilator;							  \
	check "make tt-tools" git python3.11;							  \
	check "make fpga" yosys nextpnr-ice40 icepack;						  \
	check "make fpga-upload host-upload" $(TT_TOOLS_VENV)/bin/mpremote;			  \
	if $(TT_TOOLS_VENV)/bin/python3 $(TT_TOOLS_DIR)/tt_fpga.py --help > /dev/null 2>&1; then  \
	    echo "tt_fpga.py: ok";								  \
	else											  \
	    echo "tt_fpga.py: does not start";							  \
	    status=1;									  	  \
	fi;											  \
	exit $$status


venv: $(VENV_DIR)/bin/activate


$(VENV_DIR)/bin/activate:
	python3.11 -m venv $(VENV_DIR)
	$(VENV_DIR)/bin/pip3 install -e misa-cli
	$(VENV_DIR)/bin/pip3 install -e misa-hw[test]
	$(VENV_DIR)/bin/pip3 install jupyter wavedrom


help:
	@echo "MISA Makefile"
	@echo
	@echo "usage: make [target ...] [VAR=VALUE ...]"
	@echo
	@echo "targets:"
	@echo
	@echo "  all -- an alias for 'build install venv'"
	@echo "  build -- an alias for 'build-spec build-toolchain'"
	@echo "  build-spec -- builds misa-spec and its proofs with lake in the misa-spec directory"
	@echo "  build-toolchain -- builds all the Haskell tools with stack in BUILD_DIR"
	@echo "  clean -- deletes BUILD_DIR, INSTALL_DIR, and VENV_DIR"
	@echo "  docs -- renders docs/arch/ as a pdf with quarto"
	@echo "  install -- copies the toolchain and misa-spec binaries to INSTALL_DIR"
	@echo "  test -- an alias for 'test-hw'"
	@echo "  test-hw -- runs misa-hw unit tests using pylint with TEST_OPTIONS extra options"
	@echo "  tt -- an alias for 'tt-verilog tt-lint tt-docs'"
	@echo "  tt-verilog -- elaborates misa-hw as Verilog and exports the result to TT_DIR/src"
	@echo "  tt-lint -- lints the result of 'tt-verilog' in TT_DIR"
	@echo "  tt-docs -- creates info.md from docs/arch/ and places the result in TT_DIR/docs"
	@echo "  tt-check -- verifies that the generated files in TT_DIR are up-to-date"
	@echo "  tt-tools -- downloads and sets up the Tiny Tapeout tools"
	@echo "  fpga -- hardens the Verilog in TT_DIR to create an fpga bitsream file"
	@echo "  fpga-connect -- connect to the micropython repl running on the fpga"
	@echo "  fpga-run -- runs FPGA_IMAGE on the fpga from the host memory model or the Pmod"
	@echo "  fpga-upload -- uploads the bitsream created by 'fpga' to the fpga at FPGA_PORT"
	@echo "  host -- exports constants from misa-hw and copies host code to BUILD_DIR"
	@echo "  host-upload -- uploads the artifacts created by 'host' to the fpga at FPGA_PORT"
	@echo "  tools-check -- reports which dependencies are/aren't available for make targets"
	@echo "  venv -- creates a populates a python virtual environment in VENV_DIR"
	@echo
	@echo "variables:"
	@echo
	@echo "  BUILD_DIR -- path to the directory to place build artifacts"
	@echo "  INSTALL_DIR -- path to the directory to place installed toolchain binaries"
	@echo "  TEST_OPTIONS -- extra options to pass to pytest for the 'test-hw' target"
	@echo "  TT_DIR -- path to the ttsky-verilog-misa submodule"
	@echo "  VENV_DIR -- path to create the python virtual environment"
	@echo
	@echo "  FPGA_NAME -- name to pass to tt_fpga.py"
	@echo "  FPGA_CLOCK_HZ -- target fpga clock speed in Hz, and the host code's default clock"
	@echo "  FPGA_PORT -- serial port that the fpga is connected to"
	@echo "  FPGA_SET_DEFAULT -- pass '--set-default' to tt_fpga.py during configuration"
	@echo "  FPGA_IMAGE -- the 64 KiB memory image that 'fpga-run' runs"
	@echo "  FPGA_PMOD -- if not 0, 'fpga-run' loads FPGA_IMAGE into a PSRAM on the QSPI Pmod"
	@echo "  FPGA_RUN_ARGS -- extra keyword arguments for 'misa.run.run()', e.g. 'limit = 5000'"
	@echo "  TT_TOOLS_URL -- github url to tt-support-tools"
	@echo "  TT_TOOLS_REL -- git commit hash to checkout for tt-support-tools"
