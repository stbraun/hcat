# hcat build tasks. Run "make help" for an overview.

BINARY       := hcat
BINDIR       ?= $(HOME)/.local/bin
STACK        ?= stack
VERSION_FILE := package.yaml
CURRENT      := $(shell sed -n 's/^version:[[:space:]]*\([0-9.]*\)[[:space:]]*$$/\1/p' $(VERSION_FILE))

# For "make bump": either VERSION=1.2.3.4, or PART=major|minor|patch.
# Versions follow the Haskell PVP, A.B.C.D: A.B is the major version, C the minor, D the patch.
VERSION ?=
PART    ?= patch

.PHONY: help build test install uninstall bump clean

help:
	@echo "make build      build $(BINARY) (version $(CURRENT))"
	@echo "make test       build with -Wall and run the tests"
	@echo "make install    build and copy the binary to $(BINDIR)"
	@echo "make uninstall  remove the binary from $(BINDIR)"
	@echo "make bump       raise the version: PART=major|minor|patch (default patch)"
	@echo "                (PVP: major 0.1.0.0 -> 0.2.0.0, minor -> 0.1.1.0, patch -> 0.1.0.1)"
	@echo "                or set it: VERSION=1.2.3.4"
	@echo "make clean      remove the build output (stack clean)"

build:
	$(STACK) build

test:
	$(STACK) test

install: build
	$(STACK) install --local-bin-path $(BINDIR)
	@echo "Installed $(BINARY) $(CURRENT) to $(BINDIR)"
	@case ":$$PATH:" in *":$(BINDIR):"*) ;; *) echo "Note: $(BINDIR) is not in your PATH";; esac

uninstall:
	rm -f $(BINDIR)/$(BINARY)

# The version is stored only in $(VERSION_FILE); "hcat --version" reads it from there.
bump:
	@new="$(VERSION)"; \
	if [ -z "$$new" ]; then \
		new=$$(echo "$(CURRENT)" | awk -F. -v part="$(PART)" '\
			part == "major" { printf "%d.%d.0.0", $$1, $$2 + 1 } \
			part == "minor" { printf "%d.%d.%d.0", $$1, $$2, $$3 + 1 } \
			part == "patch" { printf "%d.%d.%d.%d", $$1, $$2, $$3, $$4 + 1 }'); \
	fi; \
	if ! echo "$$new" | grep -Eq '^[0-9]+(\.[0-9]+){0,3}$$'; then \
		echo "usage: make bump [PART=major|minor|patch] or make bump VERSION=1.2.3.4"; exit 1; \
	fi; \
	if [ "$$new" = "$(CURRENT)" ]; then echo "Version is already $$new"; exit 1; fi; \
	old=$$(echo "$(CURRENT)" | sed 's/\./\\./g'); \
	sed -i.bak "s/^version:\([[:space:]]*\)$$old[[:space:]]*$$/version:\1$$new/" $(VERSION_FILE) && \
	rm -f $(VERSION_FILE).bak; \
	if ! grep -Eq "^version:[[:space:]]*$$new[[:space:]]*$$" $(VERSION_FILE); then \
		echo "Could not update the version in $(VERSION_FILE); check the file"; exit 1; \
	fi; \
	echo "Version $(CURRENT) -> $$new ($(VERSION_FILE))"

clean:
	$(STACK) clean
