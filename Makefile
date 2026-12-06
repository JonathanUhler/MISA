BUILD_DIR   ?= build
INSTALL_DIR ?= install


.PHONY: all build build-toolchain docs install clean


all: build install


build: build-spec build-toolchain


build-spec:
	cd misa-spec && lake build


build-toolchain:
	stack build --work-dir $(BUILD_DIR)


docs:
	cd docs/arch && quarto render --to pdf && cp _book/*.pdf ..


install:
	@mkdir -p $(INSTALL_DIR)
	cp misa-spec/.lake/build/bin/misa-spec-exe $(INSTALL_DIR)
	stack install --work-dir $(BUILD_DIR) --local-bin-path $(INSTALL_DIR)


clean:
	rm -rf $(BUILD_DIR) $(INSTALL_DIR)
