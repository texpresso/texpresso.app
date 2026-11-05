# retcon.mk
# ------------------------------------------------------------------
# The retcon profile: src/rmain.c driving the XeTeX of TeXpresso transformed
# by commode, with tags (see doc/RETCON.md). The retcon comes as libraries
# made by commode's tools/check-texpresso-retcon (LIB=DIR TRAIL=1 TAGS=1,
# with WASM=... for wasm): RETCON_native and RETCON_wasm are their
# directories, each with the library, include/ and libs (its link flags).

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
# setjmp/longjmp by wasm exceptions, as in the compartment: JSPI suspends the
# lookups of files through them
RETCON_WASM_FLAGS := -fwasm-exceptions -sSUPPORT_LONGJMP=wasm -sUSE_ZLIB=1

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

.PHONY: profile-retcon clean-retcon
profile-retcon:
	@test -n "$(RETCON_native)$(RETCON_wasm)" || \
	  { echo "The retcon profile needs RETCON_native=DIR and/or RETCON_wasm=DIR"; exit 2; }

clean-retcon:
	rm -rf $(RETCON_DIR)
