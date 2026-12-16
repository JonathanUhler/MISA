BUILD_DIR    ?= build
INSTALL_DIR  ?= install
VENV_DIR     ?= venv
TEST_OPTIONS ?=
TT_DIR       ?= misa-tt
TT_DOCS_DIR  ?= $(BUILD_DIR)/tt-docs
QUARTO       ?= quarto

EXPORT := $(VENV_DIR)/bin/python3 -m misa_hw.export


.PHONY: all build build-toolchain clean docs install test test-hw tt tt-check tt-docs \
        tt-docs-render tt-lint tt-verilog venv


all: build install venv


build: build-spec build-toolchain


build-spec:
	cd misa-spec && lake build


build-toolchain:
	stack build --work-dir $(BUILD_DIR)


clean:
	rm -rf $(BUILD_DIR) $(INSTALL_DIR) $(VENV_DIR)


docs:
	cd docs/arch && $(QUARTO) render --to pdf && cp _book/*.pdf ..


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
	QUARTO_PYTHON=$(abspath $(VENV_DIR)/bin/python3) $(QUARTO) render $(TT_DOCS_DIR)/info.qmd


tt-check: tt-docs-render
	$(EXPORT) verilog --tt-dir $(TT_DIR) --check
	diff -u $(TT_DIR)/docs/info.md $(TT_DOCS_DIR)/info.md
	diff -r $(TT_DIR)/docs/info_files $(TT_DOCS_DIR)/info_files


venv: $(VENV_DIR)/bin/activate


$(VENV_DIR)/bin/activate:
	python3.11 -m venv $(VENV_DIR)
	$(VENV_DIR)/bin/pip3 install -e misa-cli
	$(VENV_DIR)/bin/pip3 install -e misa-hw[test]
	$(VENV_DIR)/bin/pip3 install jupyter wavedrom
