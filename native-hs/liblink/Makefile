# SPDX-License-Identifier: Apache-2.0
# Standalone liblink build + check. Host cc only; no RTS, no JVM.
CC ?= cc
CFLAGS ?= -O2 -Wall -Wextra -Werror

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

all: $(HARNESS) $(PROBE) $(DUP_A) $(DUP_B)

$(BUILD):
	mkdir -p $(BUILD)

$(HARNESS): test_liblink.c LibLink.c LibLink.h | $(BUILD)
	$(CC) $(CFLAGS) -I. test_liblink.c LibLink.c -o $(HARNESS)

$(PROBE): fixtures/probe.c | $(BUILD)
	$(CC) $(CFLAGS) $(SHLIB_FLAG) -fPIC fixtures/probe.c -o $(PROBE)

$(DUP_A): fixtures/probe_dup_a.c | $(BUILD)
	$(CC) $(CFLAGS) $(SHLIB_FLAG) -fPIC fixtures/probe_dup_a.c -o $(DUP_A)

$(DUP_B): fixtures/probe_dup_b.c | $(BUILD)
	$(CC) $(CFLAGS) $(SHLIB_FLAG) -fPIC fixtures/probe_dup_b.c -o $(DUP_B)

check: all
	$(HARNESS) $(PROBE) $(DUP_A) $(DUP_B) $(BUILD)

clean:
	rm -rf $(BUILD)

.PHONY: all check clean
