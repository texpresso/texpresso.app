##
# texpresso - incremental XeTeX engine
#

# --- Shared configuration

CC_native	?= gcc
CXX_native	?= g++
LD_native	?= g++
AR_native	?= ar

CC_wasm		?= emcc
CXX_wasm	?= em++
LD_wasm		?= em++
AR_wasm		?= emar

CC_dce	?= $(CC_native)
CXX_dce	?= $(CXX_native)
LD_dce	?= $(LD_native)
AR_dce	?= $(AR_native)

# Builds go in build/engine at the top of the repository
BUILD_DIRECTORY:=../build/engine
override FLAGS += $(FLAGS_$(CONFIG)) $(FLAGS_$(VARIANT)) $(FLAGS_$(CONFIG)_$(VARIANT))
override CFLAGS += $(CFLAGS_$(CONFIG)) $(CFLAGS_$(VARIANT)) $(CFLAGS_$(CONFIG)_$(VARIANT)) \
		  $(FLAGS) -Isrc/include -Isrc/teckit -Isrc/layout -Isrc/dpx -Isrc/instrument -Isrc/bibtex \
         -Ivendor/graphite/include -Ivendor/harfbuzz/include
override CXXFLAGS += -std=c++17 -fno-rtti -fno-exceptions $(CXXFLAGS_$(CONFIG)) $(CXXFLAGS_$(VARIANT)) $(CXXFLAGS_$(CONFIG)_$(VARIANT)) $(CFLAGS)
override LDFLAGS += -lm -lz $(LDFLAGS_$(CONFIG)) $(LDFLAGS_$(VARIANT)) $(LDFLAGS_$(CONFIG)_$(VARIANT)) $(FLAGS)

# --- System packages

# MacOS/homebrew compatibility
ifeq ($(UNAME_S),Darwin)
PKG_CONFIG?=PKG_CONFIG_PATH=/opt/homebrew/opt/icu4c/lib/pkgconfig pkg-config
else
PKG_CONFIG?=pkg-config
endif

PKG = freetype2 fontconfig icu-uc libpng
PKG_CFLAGS  := $(shell $(PKG_CONFIG) $(PKG) --cflags)
PKG_LDFLAGS := $(shell $(PKG_CONFIG) $(PKG) --libs)
CFLAGS_native  += $(PKG_CFLAGS)
LDFLAGS_native += $(PKG_LDFLAGS)

FLAGS_dce += $(FLAGS_native)
CFLAGS_dce += $(CFLAGS_native) -fdata-sections -ffunction-sections
LDFLAGS_dce += $(LDFLAGS_native) -Wl,--gc-sections

# --- Generate format in native modes
FLAGS_native = -DFORMAT_GENERATION

# --- WASM configuration

FLAGS_wasm += -sUSE_FREETYPE=1 -sUSE_ICU=1 -sUSE_LIBPNG=1 -DNO_FONTCONFIG
# setjmp/longjmp (BibTeX, libpng) with wasm exceptions: the default, through
# JS frames (invoke_*), cannot be suspended by JSPI
FLAGS_wasm += -sSUPPORT_LONGJMP=wasm
LDFLAGS_wasm += -sWASM=1 \
  -sEXPORTED_RUNTIME_METHODS=stackSave,stackRestore,wasmMemory,HEAP8,HEAPU8,HEAP16,HEAPU16,HEAP32,HEAPU32,HEAP64,HEAPU64 \
  -sINITIAL_MEMORY=256MB -sALLOW_MEMORY_GROWTH=1 -sASSERTIONS=1 -sEXPORT_ES6=1 -sENVIRONMENT=worker
# xdvipdfmx (src.mk): an instance per export, started from the worker
LDFLAGS_xdvipdfmx_wasm = -sINITIAL_MEMORY=64MB \
  -sEXPORTED_FUNCTIONS=_xdvipdfmx_export,_xdvipdfmx_pdf,_xdvipdfmx_pdf_size,_xdvipdfmx_log,_malloc,_free \
  -sEXPORTED_RUNTIME_METHODS=HEAPU8,UTF8ToString
LDFLAGS_jspi = -sJSPI -sJSPI_IMPORTS=fs_lookup,fs_fetch,host_poll -sJSPI_EXPORTS=tex_start,tex_resume

# Default entrypoint

.PHONY: all save-default

-include $(BUILD_DIRECTORY)/Makefile.default

ifneq ($(PROFILE),)
default: save-default profile-$(PROFILE)
	@rm -f $(BUILD_DIRECTORY)/default
	@ln -sfn $(PROFILE) $(BUILD_DIRECTORY)/default   # relative: the repository can move
else
default:
	@echo
	@echo "No profile has been set yet. Select and build a profile by running:"
	@echo "  $(MAKE) PROFILE=<profile>      # Valid profiles:$(CONFIGS)"
	@echo
	@echo "Other options:"
	@echo "  NO_NATIVE=y                 # Disable native builds"
	@echo "  NO_WASM=y                   # Disable wasm builds"
	@echo "  NATIVE_DCE=y                # Build a "dce" native variant with dead-code elimination"
	@echo "  RETCON_native=DIR RETCON_wasm=DIR  # The retcon libraries of PROFILE=retcon (retcon.mk)"
	@echo "  LUATEX_native=DIR LUATEX_wasm=DIR  # The LuaTeX libraries of PROFILE=retcon (retcon.mk)"
	@echo
endif

save-default:
	@mkdir -p $(BUILD_DIRECTORY)
	@echo -e "PROFILE ?= $(PROFILE)\nNO_NATIVE ?= $(NO_NATIVE)\nNO_WASM ?= $(NO_WASM)\nNATIVE_DCE ?= $(NATIVE_DCE)\nRETCON_native ?= $(RETCON_native)\nRETCON_wasm ?= $(RETCON_wasm)\nLUATEX_native ?= $(LUATEX_native)\nLUATEX_wasm ?= $(LUATEX_wasm)" | \
		tee $(BUILD_DIRECTORY)/Makefile.default

# Help

.PHONY: help
help:
	@echo
	@echo "Build (d)XeTeX in a variety of configurations called PROFILEs."
	@echo "Available profiles:$(CONFIGS)."
	@echo
	@echo "To build one of them:"
	@echo "  make PROFILE=debug"
	@echo "(Equivalent to make default PROFILE=debug)"
	@echo
	@echo "The last profile is remembered, just typing make is sufficient to rebuild."
	@echo "Each profile generates a native binary and a wasm module."
	@echo "To build all-profiles:"
	@echo "  make all-profiles"
	@echo
	@echo "Other useful commands:"
	@echo "  make clean        # Remove compiled files"
	@echo "  make distclean    # Remove build directories"
	@echo "  bear -- make      # Generate compile_commands.json for LSP support."
	@echo "  make FLAGS='-m32' # Build 32-bits flavors."
	@echo "  make serve        # Sample server hosting a minimal frontend."
	@echo "  make format       # Regenerate the format file of the frontend."
	@echo

# Command verbosity

ifdef VERBOSE
CMD_CC  = $(CC_$(VARIANT))
CMD_CXX = $(CXX_$(VARIANT))
CMD_LD  = $(LD_$(VARIANT))
CMD_AR  = $(AR_$(VARIANT))
else
CMD_CC  = @echo -e "CC  \e[34m$(CONFIG) \e[32m$(VARIANT)\e[0m\t$@"; $(CC_$(VARIANT))
CMD_CXX = @echo -e "CXX \e[34m$(CONFIG) \e[32m$(VARIANT)\e[0m\t$@"; $(CXX_$(VARIANT))
CMD_LD  = @echo -e "LD  \e[34m$(CONFIG) \e[32m$(VARIANT)\e[0m\t$@"; $(LD_$(VARIANT))
CMD_AR  = @echo -e "AR  \e[34m$(CONFIG) \e[32m$(VARIANT)\e[0m\t$@"; $(AR_$(VARIANT))
endif

# Source directories

SRC_DIRS = src/dpx src/layout src/teckit src/bibtex

ifdef AMALGAMATED
SRC_DIRS += src/amalgamation
else
SRC_DIRS += src/xetex src/instrument
endif

# --- debug profile ---
CONFIG := debug
CFLAGS_debug += -O0 -ggdb -DDEBUG -DTRACE_TO_MEM
FLAGS_debug_wasm += -gsource-map
include srcs.mk

# --- release profile ---
CONFIG := release
FLAGS_release += $(if $(filter wasm,$(VARIANT)),-Oz,-O2)
include srcs.mk

# --- sanitization profile ---
CONFIG := sanitize
CFLAGS_sanitize += -O0 -ggdb3 -DTRACE_TO_MEM -DTRACE_TO_FILE \
				   -Wall -Wextra -Wpedantic -Wno-unused-parameter -Wno-unused-function
FLAGS_sanitize += -fsanitize=address,undefined
FLAGS_sanitize_wasm += -gsource-map
include srcs.mk

# --- retcon profile (retcon.mk) ---
include retcon.mk

# Entrypoints

.PHONY: all-profiles
all-profiles: $(foreach config,$(CONFIGS), profile-$(config))

.PHONY: clean
clean: $(foreach config,$(CONFIGS), clean-$(config))

.PHONY: distclean
distclean:
	rm -rf $(BUILD_DIRECTORY)

# Format file of the web frontend (LaTeX preloaded), generated by the native
# engine from xelatex.ini. It is built when missing; "make format" rebuilds
# it, e.g. after a change of the engine's memory layout. The generator looks
# up files in its directory, then in ../bundle (a link to $(BUNDLE)).
BUNDLE ?= ../bundles/tt2026
FORMAT := ../build/txetex.fmt
# The format is that of the engine of the profile: the retcon engine has its own
FORMAT_ENGINE := $(BUILD_DIRECTORY)/$(if $(filter retcon,$(PROFILE)),retcon,release)/dxetex-bin.exe
FORMAT_DIR := ../build/format

.PHONY: format
format:
	rm -f $(FORMAT)
	$(MAKE) $(FORMAT)

$(FORMAT):
	$(MAKE) NO_NATIVE= NO_WASM=y $(FORMAT_ENGINE)
	rm -rf $(FORMAT_DIR)
	mkdir -p $(FORMAT_DIR)/work
	ln -s $(realpath $(BUNDLE)) $(FORMAT_DIR)/bundle
	cd $(FORMAT_DIR)/work && $(abspath $(FORMAT_ENGINE)) txetex.fmt > generate.log 2>&1 \
		|| { tail -20 generate.log; echo "Format generation failed, see $(FORMAT_DIR)/work/generate.log"; exit 1; }
	# \dump names the format after the job (xelatex.ini)
	mv $(FORMAT_DIR)/work/xelatex.fmt $@

.PHONY: serve
serve: $(FORMAT)
	# The app, on http://localhost:8000/beta/
	$(MAKE) -C ../app

# end
