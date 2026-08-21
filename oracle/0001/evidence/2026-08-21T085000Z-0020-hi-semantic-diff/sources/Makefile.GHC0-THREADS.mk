-- excerpt Makefile lines 110-210
-- GHC0 9.8.4; GHC1/GHC2; THREADS

CABAL0 ?= cabal
GHC0   ?= ghc-9.8.4

AR     ?= ar
CC     ?= cc
LD     ?= ld
PYTHON ?= python3
SED    ?= sed
LN     ?= ln
LN_S   ?= $(LN) -s
LN_SF  ?= $(LN) -sf
ifeq ($(UNAME), FreeBSD)
TAR    ?= gtar
else
TAR    ?= tar
endif

ifeq ($(UNAME), Darwin)
DLL       := *.dylib
else
DLL       := *.so
endif

# Notes
#
# - rts configure script is a bit evil.
#   λ rg AC_PATH rts/configure.ac
#   489:AC_PATH_PROG([NM], nm)
#   495:AC_PATH_PROG([OBJDUMP], objdump)
#   501:AC_PATH_PROG([DERIVE_CONSTANTS], deriveConstants)
#   505:AC_PATH_PROG([GENAPPLY], genapply)
#

#
# Some compiler toolchain settings
#

CABAL_ARGS         ?=
CC_LINK_OPT         =
GHC_CONFIGURE_ARGS  =

GHC_TOOLCHAIN_ARGS  = --disable-ld-override

#
# Build directories and paths
#

# NOTE: it's tricky to know when and where we need an absolute path or we can
# get away with a relative path. We make BUILD_DIR absolute and all derived
# paths will be absolute too.
BUILD_DIR  := _build
STAGE_DIR   = $(BUILD_DIR)/$(STAGE)
STORE_DIR   = $(STAGE_DIR)/store
LOGS_DIR    = $(STAGE_DIR)/logs

DIST_DIR   := $(BUILD_DIR)/dist

# Timing directory for phase start/end timestamps
TIMING_DIR := $(BUILD_DIR)/timing

# Metrics directory for CPU/memory CSV data
METRICS_DIR := $(BUILD_DIR)/metrics

# Stamp files — Make uses these to know a stage is complete.
# Phony targets like `stage2` always re-run their recipe, which causes `test`
# (which depends on `stage2`) to re-execute the entire build even when nothing
# changed. File-based stamps let Make skip already-completed stages.
STAGE0_STAMP := $(BUILD_DIR)/.stamp-stage0
STAGE1_STAMP := $(BUILD_DIR)/.stamp-stage1
STAGE2_STAMP := $(BUILD_DIR)/.stamp-stage2

# Stamp fallback rules: if a stamp doesn't exist, invoke the corresponding
# stage via recursive make. The stage recipe touches the stamp on success.
# Because there are no prerequisites, Make won't re-run these when the stamp
# file already exists — which is the whole point: `test: $(STAGE2_STAMP)` will
# skip the build if stage2 already completed.
$(STAGE0_STAMP): ; @$(MAKE) stable-cabal
$(STAGE1_STAMP): ; @$(MAKE) stage1
$(STAGE2_STAMP): ; @$(MAKE) stage2

# HOST_PLATFROM is always from the bootstrap compiler
HOST_PLATFORM := $(shell $(GHC0) --print-host-platform)

CABAL      ?= $(BUILD_DIR)/cabal/bin/cabal$(EXE_EXT)

STAGE1_PATH := $(let STAGE,stage1,$(STORE_DIR)/host/$(HOST_PLATFORM))
STAGE2_PATH := $(let STAGE,stage2,$(STORE_DIR)/host/$(HOST_PLATFORM))

GHC1        := $(STAGE1_PATH)/bin/ghc$(EXE_EXT)
GHC2        := $(STAGE2_PATH)/bin/ghc$(EXE_EXT)

#
# Misc settings
#

# Handle CPUS and THREADS
CPUS_DETECT_SCRIPT := ./mk/detect-cpu-count.sh
CPUS := $(shell if [ -x $(CPUS_DETECT_SCRIPT) ]; then $(CPUS_DETECT_SCRIPT); else echo 2; fi)
THREADS ?= $(shell echo $$(( $(CPUS) + 1 )))

