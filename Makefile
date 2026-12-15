BUILD_DIR    ?= build
INSTALL_DIR  ?= install
VENV_DIR     ?= venv
TEST_OPTIONS ?=


.PHONY: all build build-toolchain clean docs install test test-hw venv


all: build install venv


build: build-spec build-toolchain


build-spec:
	cd misa-spec && lake build


build-toolchain:
	stack build --work-dir $(BUILD_DIR)


clean:
	rm -rf $(BUILD_DIR) $(INSTALL_DIR) $(VENV_DIR)


docs:
	cd docs/arch && quarto render --to pdf && cp _book/*.pdf ..


install:
	@mkdir -p $(INSTALL_DIR)
	cp misa-spec/.lake/build/bin/misa-spec-exe $(INSTALL_DIR)
	stack install --work-dir $(BUILD_DIR) --local-bin-path $(INSTALL_DIR)


test: test-hw


test-hw: $(VENV_DIR)/bin/activate
	$(VENV_DIR)/bin/python3 -m pytest misa-hw $(TEST_OPTIONS)


venv: $(VENV_DIR)/bin/activate


$(VENV_DIR)/bin/activate:
	python3.11 -m venv $(VENV_DIR)
	$(VENV_DIR)/bin/pip3 install -e misa-cli
	$(VENV_DIR)/bin/pip3 install -e misa-hw[test]
	$(VENV_DIR)/bin/pip3 install jupyter wavedrom
