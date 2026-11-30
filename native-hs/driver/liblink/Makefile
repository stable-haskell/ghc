# SPDX-License-Identifier: Apache-2.0
# Standalone liblink build + check. Host cc only; no RTS, no JVM.
#
# Note [Static archive link path]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Downstream native-driver static linking consumes `liblink` as an `ar`
# archive, never by recompiling `LibLink.c` into each consumer (which
# would silently mask archive-index skew). `check` therefore proves both
# paths: the direct harness (historical flow) and `test_liblink_archive`
# linked against `liblink.a` (the archive flow). Static archives stay
# link-time artifacts: at run time `liblink_load` refuses them fail-closed
# (see the `liblink-archive-load-refused` leg), mirroring in-tree
# `LoadArchive.c` staying out of the standalone extraction.
CC ?= cc
CFLAGS ?= -O2 -Wall -Wextra -Werror
AR ?= ar
RANLIB ?= ranlib

UNAME_S := $(shell uname -s)
ifeq ($(UNAME_S),Darwin)
  SHLIB_EXT = dylib
  SHLIB_FLAG = -dynamiclib
else
  SHLIB_EXT = so
  SHLIB_FLAG = -shared
endif

BUILD ?= .build
PROBE = $(BUILD)/probe.$(SHLIB_EXT)
DUP_A = $(BUILD)/dup_a.$(SHLIB_EXT)
DUP_B = $(BUILD)/dup_b.$(SHLIB_EXT)
HARNESS = $(BUILD)/test_liblink
LIBLINK_O = $(BUILD)/LibLink.o
LIBLINK_A = $(BUILD)/liblink.a
HARNESS_ARCHIVE = $(BUILD)/test_liblink_archive

all: $(HARNESS) $(HARNESS_ARCHIVE) $(PROBE) $(DUP_A) $(DUP_B)

$(BUILD):
	mkdir -p $(BUILD)

$(HARNESS): test_liblink.c LibLink.c LibLink.h | $(BUILD)
	$(CC) $(CFLAGS) -I. test_liblink.c LibLink.c -o $(HARNESS)

$(LIBLINK_O): LibLink.c LibLink.h | $(BUILD)
	$(CC) $(CFLAGS) -I. -c LibLink.c -o $(LIBLINK_O)

$(LIBLINK_A): $(LIBLINK_O)
	$(AR) crus $(LIBLINK_A) $(LIBLINK_O)
	$(RANLIB) $(LIBLINK_A)

$(HARNESS_ARCHIVE): test_liblink.c LibLink.h $(LIBLINK_A) | $(BUILD)
	$(CC) $(CFLAGS) -I. test_liblink.c $(LIBLINK_A) -o $(HARNESS_ARCHIVE)

$(PROBE): fixtures/probe.c | $(BUILD)
	$(CC) $(CFLAGS) $(SHLIB_FLAG) -fPIC fixtures/probe.c -o $(PROBE)

$(DUP_A): fixtures/probe_dup_a.c | $(BUILD)
	$(CC) $(CFLAGS) $(SHLIB_FLAG) -fPIC fixtures/probe_dup_a.c -o $(DUP_A)

$(DUP_B): fixtures/probe_dup_b.c | $(BUILD)
	$(CC) $(CFLAGS) $(SHLIB_FLAG) -fPIC fixtures/probe_dup_b.c -o $(DUP_B)

check: all
	$(HARNESS) $(PROBE) $(DUP_A) $(DUP_B) $(BUILD)
	$(HARNESS_ARCHIVE) $(PROBE) $(DUP_A) $(DUP_B) $(BUILD) $(LIBLINK_A)

clean:
	rm -rf $(BUILD)

.PHONY: all check clean
