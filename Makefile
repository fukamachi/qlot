.PHONY: all
all: build

.PHONY: build
build: .qlot

.PHONY: bundle
bundle: .bundle-libs

.PHONY: install
install: build
	./scripts/install.sh

.PHONY: uninstall
uninstall:
	./scripts/qlot-uninstaller.sh

.qlot:
	./scripts/setup.sh

.bundle-libs:
	./scripts/bundle.sh

.PHONY: clean
clean:
	rm -rf .qlot .bundle-libs
