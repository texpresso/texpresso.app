# The engines of the app: the driver of the app (src/rmain.c, with lio.c
# and lkpse.c for LuaTeX, and BibTeX) linked with the engines of the
# submodule ../engines (texpresso-engines), and xdvipdfmx, the PDF export.
# See doc/RETCON.md.
#
#   make                     the engines, in build/engine/retcon (and
#                            build/engine/default, the link the app follows)
#   make format              the format of the local app, build/txetex.fmt
#   make clean, distclean
#
# NO_NATIVE=y: without the native engines (they make the formats, and run
# the tests); NO_WASM=y: without the wasm ones (the app). RETCON_native=DIR...
# use other libraries of the engines (retcon.mk). The settings given are
# remembered (build/engine/Makefile.default).

CC_native	?= gcc
CXX_native	?= g++
LD_native	?= g++
AR_native	?= ar

CC_wasm		?= emcc
CXX_wasm	?= em++
LD_wasm		?= em++
AR_wasm		?= emar

# Builds go in build/engine at the top of the repository
BUILD_DIRECTORY := ../build/engine

-include $(BUILD_DIRECTORY)/Makefile.default

# --- The wasm programs

LDFLAGS_wasm += -sWASM=1 \
  -sEXPORTED_RUNTIME_METHODS=stackSave,stackRestore,wasmMemory,HEAP8,HEAPU8,HEAP16,HEAPU16,HEAP32,HEAPU32,HEAP64,HEAPU64 \
  -sINITIAL_MEMORY=256MB -sALLOW_MEMORY_GROWTH=1 -sMAXIMUM_MEMORY=4GB -sASSERTIONS=1 -sEXPORT_ES6=1 -sENVIRONMENT=worker
# (the engines with JSPI: the lookups of files suspend the wasm stack until
# the page answers)
LDFLAGS_jspi = -sJSPI -sJSPI_IMPORTS=fs_lookup,fs_fetch,host_poll -sJSPI_EXPORTS=tex_start,tex_resume

.PHONY: all default save-default
.DEFAULT_GOAL := default
default: save-default profile-retcon
	@ln -sfn retcon $(BUILD_DIRECTORY)/default   # relative: the repository can move
all: default

save-default:
	@mkdir -p $(BUILD_DIRECTORY)
	@printf 'NO_NATIVE ?= %s\nNO_WASM ?= %s\nRETCON_native ?= %s\nRETCON_wasm ?= %s\nLUATEX_native ?= %s\nLUATEX_wasm ?= %s\n' \
	  '$(NO_NATIVE)' '$(NO_WASM)' '$(RETCON_native)' '$(RETCON_wasm)' '$(LUATEX_native)' '$(LUATEX_wasm)' \
	  > $(BUILD_DIRECTORY)/Makefile.default

# --- The engines (retcon.mk)
include retcon.mk

# --- xdvipdfmx: a program of its own, for the PDF export (see
# src/xdvipdfmx), an instance per export, started from the worker. It reads
# the XDV once the page has stripped its tags.
ifeq ($(NO_WASM),)
XDVIPDFMX_DIR := $(RETCON_DIR)/xdvipdfmx
XDVIPDFMX_OBJECTS := $(patsubst src/%.c,$(XDVIPDFMX_DIR)/%.o, \
  $(wildcard src/xdvipdfmx/*.c src/xdvipdfmx/bridge/*.c src/xdvipdfmx/pdf_io/*.c))
XDVIPDFMX_FLAGS := -Oz -sUSE_FREETYPE=1 -sUSE_ICU=1 -sUSE_LIBPNG=1 -DNO_FONTCONFIG -sSUPPORT_LONGJMP=wasm
LDFLAGS_xdvipdfmx_wasm = -sINITIAL_MEMORY=64MB \
  -sEXPORTED_FUNCTIONS=_xdvipdfmx_export,_xdvipdfmx_pdf,_xdvipdfmx_pdf_size,_xdvipdfmx_log,_malloc,_free \
  -sEXPORTED_RUNTIME_METHODS=HEAPU8,UTF8ToString \
  -sJSPI -sJSPI_IMPORTS=fs_lookup -sJSPI_EXPORTS=xdvipdfmx_export

$(XDVIPDFMX_DIR)/%.o: src/%.c
	@mkdir -p $(dir $@)
	$(CC_wasm) $(XDVIPDFMX_FLAGS) -std=gnu11 -iquote src/xdvipdfmx/bridge -iquote src/xdvipdfmx/pdf_io \
	  -Wno-pointer-sign -Wno-format-truncation -Wno-unknown-warning-option -c -o $@ $<

$(RETCON_DIR)/xdvipdfmx.js: $(XDVIPDFMX_OBJECTS) Makefile
	$(LD_wasm) -o $@ $(XDVIPDFMX_OBJECTS) -lm -lz $(XDVIPDFMX_FLAGS) $(LDFLAGS_wasm) $(LDFLAGS_xdvipdfmx_wasm)

profile-retcon: $(RETCON_DIR)/xdvipdfmx.js
endif

.PHONY: clean distclean
clean: clean-retcon
distclean:
	rm -rf $(BUILD_DIRECTORY)

# --- The format of the web frontend (LaTeX preloaded), made by the native
# XeTeX engine from xelatex.ini. It is built when missing; "make format"
# rebuilds it, e.g. after a change of the engine's memory layout. The engine
# looks up files in its directory, then in ../bundle (a link to $(BUNDLE)).
BUNDLE ?= ../bundles/tt2026
FORMAT := ../build/txetex.fmt
FORMAT_ENGINE := $(RETCON_DIR)/dxetex-bin.exe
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
