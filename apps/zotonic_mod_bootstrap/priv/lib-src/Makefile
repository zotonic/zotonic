.PHONY: all bootstrap javascript

all: bootstrap javascript

bootstrap:
	$(MAKE) -C bootstrap

# Upstream maps are not shipped; filenames are also changed for Zotonic.
# Run after replacing the bundled Bootstrap JavaScript during an update.
javascript:
	@set -e; for file in ../lib/bootstrap/js/bootstrap5*.js; do \
		sed '/^\/\/[#@] sourceMappingURL=/d' "$$file" > "$$file.tmp"; \
		mv "$$file.tmp" "$$file"; \
	done
