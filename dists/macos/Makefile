ARCH ?= $(shell uname -m)

export ARCH
export MACOSX_DEPLOYMENT_TARGET

.PHONY: all install
all: prefix/$(ARCH)/built_libs

prefix/$(ARCH)/built_libs: tasks.sh
	@./tasks.sh dl
	@./tasks.sh all_deps
