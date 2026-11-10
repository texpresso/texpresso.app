# retcon.mk
# ------------------------------------------------------------------
# The retcon profile: src/rmain.c driving the XeTeX of TeXpresso transformed
# by commode, with tags (see doc/RETCON.md). The engines come as libraries
# made by the submodule ../engines (texpresso-engines, make lib: its
# build-retcon with LIB=DIR TRAIL=1 TAGS=1, and WASM=... for wasm), with an
# installed commode: RETCON_native and RETCON_wasm are the directories of
# XeTeX's, LUATEX_native and LUATEX_wasm those of LuaTeX's, each with the
# library, include/ and libs (its link flags). By default, those of
# ../engines/build/lib, made again by its Makefile when they change; others
# given (DIR) are used as they are.

ENGINES_DIR := ../engines
ENGINES_LIB := $(ENGINES_DIR)/build/lib
RETCON_native ?= $(ENGINES_LIB)/xetex-native
RETCON_wasm ?= $(ENGINES_LIB)/xetex-wasm
LUATEX_native ?= $(ENGINES_LIB)/luatex-native
LUATEX_wasm ?= $(ENGINES_LIB)/luatex-wasm

# (the files of a library depend on its make, which updates them only when
# they change: what is linked with them is linked again then)
ENGINES_LIBS_USED := $(filter $(ENGINES_LIB)/%,$(if $(NO_NATIVE),,$(RETCON_native) $(LUATEX_native)) \
  $(if $(NO_WASM),,$(RETCON_wasm) $(LUATEX_wasm)))
define engines_lib
$(1)/%: engines-$(notdir $(1)) ;
.PHONY: engines-$(notdir $(1))
engines-$(notdir $(1)):
	$$(MAKE) -C $(ENGINES_DIR) build/lib/$(notdir $(1))/exports.txt
endef
$(foreach l,$(ENGINES_LIBS_USED),$(eval $(call engines_lib,$(l))))

CONFIG := retcon
CONFIGS := $(CONFIGS) $(CONFIG)
RETCON_DIR := $(BUILD_DIRECTORY)/$(CONFIG)
RETCON_SRCS := src/rmain.c src/util.c
# BibTeX (run by rmain.c between passes): its bridge has the names of the
# compartment's (Tectonic's), renamed bibtex_*, implemented in rmain.c
RETCON_BIB_FLAGS := -Isrc/include -Isrc/bibtex \
  $(foreach f,input_open input_getc input_close output_open output_open_stdout \
    output_putc output_write output_close,-Dttstub_$(f)=bibtex_$(f)) \
  -Dttstub_fprintf=bibtex_fprintf \
  -Dttbc_global_engine_enter=bibtex_engine_enter -Dttbc_global_engine_exit=bibtex_engine_exit

# setjmp/longjmp by wasm exceptions, as in the compartment: JSPI suspends the
# lookups of files through them
RETCON_WASM_FLAGS := -fwasm-exceptions -sSUPPORT_LONGJMP=wasm -sUSE_ZLIB=1

ifeq ($(NO_NATIVE),)
ifneq ($(RETCON_native),)
RETCON_NATIVE_OBJS := $(patsubst src/%.c,$(RETCON_DIR)/%_native.o,$(RETCON_SRCS)) \
  $(RETCON_DIR)/bibtex_native.o

$(RETCON_DIR)/bibtex_native.o: src/bibtex/bibtex.c src/bibtex/bibtex-bridge.h
	@mkdir -p $(dir $@)
	$(CC_native) -std=gnu11 -O2 -g $(RETCON_BIB_FLAGS) -c -o $@ $<

$(RETCON_DIR)/%_native.o: src/%.c $(RETCON_native)/include/compartment.h
	@mkdir -p $(dir $@)
	$(CC_native) -std=gnu11 -O2 -g -DFORMAT_GENERATION -I$(RETCON_native)/include -Isrc -c -o $@ $<

$(RETCON_DIR)/dxetex-bin.exe: $(RETCON_NATIVE_OBJS) $(RETCON_native)/texpresso-retcon.o
	$(LD_native) -o $@ $^ $(shell cat $(RETCON_native)/libs)

profile-retcon: $(RETCON_DIR)/dxetex-bin.exe
endif
endif

ifeq ($(NO_WASM),)
ifneq ($(RETCON_wasm),)
RETCON_WASM_OBJS := $(patsubst src/%.c,$(RETCON_DIR)/%_wasm.o,$(RETCON_SRCS)) \
  $(RETCON_DIR)/bibtex_wasm.o

$(RETCON_DIR)/bibtex_wasm.o: src/bibtex/bibtex.c src/bibtex/bibtex-bridge.h
	@mkdir -p $(dir $@)
	$(CC_wasm) -std=gnu11 -O2 $(RETCON_WASM_FLAGS) $(RETCON_BIB_FLAGS) -c -o $@ $<

$(RETCON_DIR)/%_wasm.o: src/%.c $(RETCON_wasm)/include/compartment.h
	@mkdir -p $(dir $@)
	$(CC_wasm) -std=gnu11 -O2 $(RETCON_WASM_FLAGS) -I$(RETCON_wasm)/include -Isrc -c -o $@ $<

RETCON_WASM_LINK = $(RETCON_WASM_OBJS) $(RETCON_wasm)/texpresso-retcon.a \
  $(shell cat $(RETCON_wasm)/libs) $(RETCON_WASM_FLAGS) $(LDFLAGS_wasm) -O2

$(RETCON_DIR)/dxetex-bin.js: $(RETCON_WASM_OBJS) $(RETCON_wasm)/texpresso-retcon.a
	$(LD_wasm) -o $@ $(RETCON_WASM_LINK)

$(RETCON_DIR)/dxetex-bin-jspi.js: $(RETCON_WASM_OBJS) $(RETCON_wasm)/texpresso-retcon.a
	$(LD_wasm) -o $@ $(RETCON_WASM_LINK) $(LDFLAGS_jspi)

profile-retcon: $(RETCON_DIR)/dxetex-bin.js $(RETCON_DIR)/dxetex-bin-jspi.js

# The PDF export (xdvipdfmx, a program of its own: the release's, which
# reads the XDV once the page has stripped its tags)
$(RETCON_DIR)/xdvipdfmx.js: $(BUILD_DIRECTORY)/release/xdvipdfmx.js
	@mkdir -p $(dir $@)
	cp $< $@
	cp $(<:.js=.wasm) $(@:.js=.wasm)

profile-retcon: $(RETCON_DIR)/xdvipdfmx.js
endif
endif

# The LuaTeX engine: rmain.c driving the LuaTeX of commode
# (the engines' luatex/build-retcon TAGS=1 LIB=DIR, with WASM=... for wasm), whose
# stdio and kpathsea are lio.c and lkpse.c; LUATEX_native and LUATEX_wasm are
# the directories of the libraries. Its primitives (prims.c, the outside
# calls of the compartment) are compiled here, the calls of the files of the
# system renamed to those of lio.c.
LUATEX_SYS := stat stat64 lstat lstat64 access opendir readdir readdir64 closedir mkdir \
  rmdir chdir getcwd unlink remove rename utime readlink symlink link tmpfile tmpfile64 \
  mkstemp mkstemp64 mkdtemp getenv popen pclose system execv execve fork
LUATEX_PRIMS_FLAGS := -w -Dexit=retcon_trail_exit $(foreach f,$(LUATEX_SYS),'-D$(f)(...)=lio_$(f)(__VA_ARGS__)')
# (src/bridge: the headers of the bridge of the retcon engine, from TeXpresso
# and commode, for the types of rmain.c)
LUATEX_FLAGS := -DRETCON_LUATEX -Isrc -Isrc/bridge

ifeq ($(NO_NATIVE),)
ifneq ($(LUATEX_native),)
LUATEX_NATIVE_OBJS := $(RETCON_DIR)/luatex/rmain_native.o $(RETCON_DIR)/luatex/util_native.o \
  $(RETCON_DIR)/luatex/lkpse_native.o $(RETCON_DIR)/luatex/prims_native.o $(RETCON_DIR)/bibtex_native.o

$(RETCON_DIR)/luatex/rmain_native.o: src/rmain.c src/lio.c src/extractbb.c $(LUATEX_native)/include/retcon_clock.h
	@mkdir -p $(dir $@)
	$(CC_native) -std=gnu11 -O2 -g -DFORMAT_GENERATION $(LUATEX_FLAGS) -I$(LUATEX_native)/include -c -o $@ $<

$(RETCON_DIR)/luatex/%_native.o: src/%.c
	@mkdir -p $(dir $@)
	$(CC_native) -std=gnu11 -O2 -g $(LUATEX_FLAGS) -I$(LUATEX_native)/include -c -o $@ $<

$(RETCON_DIR)/luatex/prims_native.o: $(LUATEX_native)/prims.c
	@mkdir -p $(dir $@)
	$(CC_native) -std=gnu11 -O2 $(LUATEX_PRIMS_FLAGS) -I$(LUATEX_native) -c -o $@ $<

$(RETCON_DIR)/dluatex-bin.exe: $(LUATEX_NATIVE_OBJS) $(LUATEX_native)/luatex-retcon.o
	$(LD_native) -o $@ $^ $(shell cat $(LUATEX_native)/libs) -lz

profile-retcon: $(RETCON_DIR)/dluatex-bin.exe
endif
endif

ifeq ($(NO_WASM),)
ifneq ($(LUATEX_wasm),)
LUATEX_WASM_OBJS := $(RETCON_DIR)/luatex/rmain_wasm.o $(RETCON_DIR)/luatex/util_wasm.o \
  $(RETCON_DIR)/luatex/lkpse_wasm.o $(RETCON_DIR)/luatex/prims_wasm.o $(RETCON_DIR)/bibtex_wasm.o

$(RETCON_DIR)/luatex/rmain_wasm.o: src/rmain.c src/lio.c src/extractbb.c $(LUATEX_wasm)/include/retcon_clock.h
	@mkdir -p $(dir $@)
	$(CC_wasm) -std=gnu11 -O2 $(RETCON_WASM_FLAGS) $(LUATEX_FLAGS) -I$(LUATEX_wasm)/include -c -o $@ $<

$(RETCON_DIR)/luatex/%_wasm.o: src/%.c
	@mkdir -p $(dir $@)
	$(CC_wasm) -std=gnu11 -O2 $(RETCON_WASM_FLAGS) $(LUATEX_FLAGS) -I$(LUATEX_wasm)/include -c -o $@ $<

$(RETCON_DIR)/luatex/prims_wasm.o: $(LUATEX_wasm)/prims.c
	@mkdir -p $(dir $@)
	$(CC_wasm) -std=gnu11 -O2 $(RETCON_WASM_FLAGS) $(LUATEX_PRIMS_FLAGS) -I$(LUATEX_wasm) -c -o $@ $<

# (LuaTeX and its Lua need more than the 64KB stack of emscripten)
LUATEX_WASM_LINK = $(LUATEX_WASM_OBJS) $(LUATEX_wasm)/luatex-retcon.a \
  $(shell cat $(LUATEX_wasm)/libs) $(RETCON_WASM_FLAGS) $(LDFLAGS_wasm) -O2 -sSTACK_SIZE=8MB

$(RETCON_DIR)/dluatex-bin.js: $(LUATEX_WASM_OBJS) $(LUATEX_wasm)/luatex-retcon.a
	$(LD_wasm) -o $@ $(LUATEX_WASM_LINK)

$(RETCON_DIR)/dluatex-bin-jspi.js: $(LUATEX_WASM_OBJS) $(LUATEX_wasm)/luatex-retcon.a
	$(LD_wasm) -o $@ $(LUATEX_WASM_LINK) $(LDFLAGS_jspi)

# The native driver in wasm, run by node on the files (NODERAWFS): it makes
# the format of the wasm engine, and the caches of luaotfload, as dluatex-bin.exe
# does natively. Lua bytecode, in both, depends on the size of size_t.
$(RETCON_DIR)/luatex/rmain_node.o: src/rmain.c src/lio.c src/extractbb.c $(LUATEX_wasm)/include/retcon_clock.h
	@mkdir -p $(dir $@)
	$(CC_wasm) -std=gnu11 -O2 $(RETCON_WASM_FLAGS) -DRETCON_NODE -DFORMAT_GENERATION $(LUATEX_FLAGS) -I$(LUATEX_wasm)/include -c -o $@ $<

$(RETCON_DIR)/dluatex-node.js: $(RETCON_DIR)/luatex/rmain_node.o $(LUATEX_WASM_OBJS) $(LUATEX_wasm)/luatex-retcon.a
	$(LD_wasm) -o $@ $< $(filter-out %/rmain_wasm.o,$(LUATEX_WASM_OBJS)) $(LUATEX_wasm)/luatex-retcon.a \
	  $(shell cat $(LUATEX_wasm)/libs) $(RETCON_WASM_FLAGS) -O2 -sSTACK_SIZE=8MB -sNODERAWFS=1 \
	  -sALLOW_MEMORY_GROWTH=1 -sMAXIMUM_MEMORY=4GB -sEXIT_RUNTIME=1 -sENVIRONMENT=node

profile-retcon: $(RETCON_DIR)/dluatex-bin.js $(RETCON_DIR)/dluatex-bin-jspi.js $(RETCON_DIR)/dluatex-node.js
endif
endif

.PHONY: profile-retcon clean-retcon
profile-retcon:
	@test -n "$(RETCON_native)$(RETCON_wasm)$(LUATEX_native)$(LUATEX_wasm)" || \
	  { echo "The retcon profile needs RETCON_native=DIR and/or RETCON_wasm=DIR"; exit 2; }

clean-retcon:
	rm -rf $(RETCON_DIR)
