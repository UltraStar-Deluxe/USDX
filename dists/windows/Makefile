ARCH = $(shell uname -m)

.PHONY: all install
all: prefix/$(ARCH)/built_libs

prefix/$(ARCH)/built_libs: tasks.sh Makefile sdl2-wasapi-capture-endpoint.patch sdl2_image-1-no-webp-anim.patch
	@./tasks.sh dl
	@./tasks.sh all_deps

install: all
	@./tasks.sh install
