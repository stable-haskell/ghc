# SPDX-License-Identifier: Apache-2.0
# Goal 0037 Phase C1: Hadrian-free two-stage build of the unified ghc driver.
#
#   make -f mk/goal0037-stage12.mk stage1 stage2
#
# Stage 1 builds native-hs/unified-ghc (plus its linked-in leg packages:
# unified-ghc-backend, unified-ghc-targets, unified-ghc-services,
# unified-ghc-mcp, the Phase C2/C3 unified-ghc-flags and
# unified-ghc-pkgdb libraries, and the Phase D2/D3
# unified-ghc-frontend and unified-ghc-cas libraries) with the pinned
# GHC; stage 2 rebuilds the same nine-package closure USING the
# stage-1 binary as its Haskell compiler (the stage-1 compile
# passthrough forwards to the real driver, so a green stage 2 proves
# the fold compiles itself, legs, services, flag surface,
# package-db resolver, in-process frontend, and CAS linker included).
# Pure Cabal project files plus make, kept Hadrian-free: no separate
# build-script layer anywhere in this file.
#
# Note [Phase D4 explicit flag/pkgdb libs]: the unified-ghc executable
# does not yet build-depend on unified-ghc-flags / unified-ghc-pkgdb
# (that link is owned by another lane), so both stages name their
# libraries explicitly on the cabal build line. This keeps the flag
# surface and the package-db resolver inside the bootstrap fold even
# before they become link dependencies of the single binary.
#
# Note [Phase E1 explicit frontend/CAS libs]: Phase D4 wired the
# seven-package closure above explicitly on the cabal build line.
# Phase E1 extends that pattern to the nine-package closure: both
# stages additionally name lib:unified-ghc-frontend (the Phase-D2
# in-process frontend) and lib:unified-ghc-cas (the Phase-D3 CAS
# linker) explicitly, so the bootstrap fold covers them even though
# unified-ghc already links them as Cabal dependencies for its
# --compile-inproc / --link-cas in-process dispatch.
#
# This makefile is standalone: ROOT derives from its own path, so it works
# from any CWD. It never touches the shared Makefile (Goal 0037 isolation).

ROOT := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/..)

# Toolchain: honour the repo PINNED_GHC convention, then ghcup, then PATH.
GHC ?= $(or $(PINNED_GHC),$(wildcard $(HOME)/.ghcup/bin/ghc),$(shell command -v ghc 2>/dev/null))
CABAL ?= $(or $(wildcard $(HOME)/.ghcup/bin/cabal),$(shell command -v cabal 2>/dev/null))
GHC_PKG := $(patsubst %ghc,%ghc-pkg,$(GHC))

BUILD := $(ROOT)/.build/goal0037
STAGE1_DIR := $(BUILD)/dist-stage1
STAGE2_DIR := $(BUILD)/dist-stage2
STAGE1_BIN := $(BUILD)/stage1/unified-ghc
STAGE2_BIN := $(BUILD)/stage2/unified-ghc

CABAL_FLAGS_1 = --project-file=$(ROOT)/cabal.project.stage1 --builddir=$(STAGE1_DIR) --with-compiler=$(GHC)
CABAL_FLAGS_2 = --project-file=$(ROOT)/cabal.project.stage2 --builddir=$(STAGE2_DIR) --with-compiler=$(STAGE1_BIN) --with-hc-pkg=$(GHC_PKG)

.DEFAULT_GOAL := all

.PHONY: all stage1 stage2 self-check clean check-tools

all: stage1 stage2 ## Build both stages (default).

check-tools: ## Fail closed when the Haskell toolchain is missing.
	@command -v "$(GHC)" >/dev/null 2>&1 || { echo "goal0037: no GHC found (set GHC= or PINNED_GHC=)" >&2; exit 1; }
	@command -v "$(CABAL)" >/dev/null 2>&1 || { echo "goal0037: no cabal found (set CABAL=)" >&2; exit 1; }

stage1: check-tools ## Stage 1: build unified-ghc with the pinned GHC.
	@"$(CABAL)" build $(CABAL_FLAGS_1) exe:unified-ghc lib:unified-ghc-flags lib:unified-ghc-pkgdb lib:unified-ghc-frontend lib:unified-ghc-cas
	@mkdir -p "$(dir $(STAGE1_BIN))"
	@BIN="$$("$(CABAL)" list-bin $(CABAL_FLAGS_1) exe:unified-ghc 2>/dev/null | tail -n 1)"; cp "$$BIN" "$(STAGE1_BIN)"
	@"$(STAGE1_BIN)" --self-check

stage2: stage1 ## Stage 2: rebuild unified-ghc using the stage-1 binary.
	@UNIFIED_GHC_REAL_GHC="$(GHC)" "$(CABAL)" build $(CABAL_FLAGS_2) exe:unified-ghc lib:unified-ghc-flags lib:unified-ghc-pkgdb lib:unified-ghc-frontend lib:unified-ghc-cas
	@mkdir -p "$(dir $(STAGE2_BIN))"
	@BIN="$$("$(CABAL)" list-bin $(CABAL_FLAGS_2) exe:unified-ghc 2>/dev/null | tail -n 1)"; cp "$$BIN" "$(STAGE2_BIN)"
	@"$(STAGE2_BIN)" --self-check
	@"$(STAGE2_BIN)" --version

self-check: stage2 ## Run the stage-2 resident acceptance probes.
	@"$(STAGE2_BIN)" --health
	@"$(STAGE2_BIN)" --list-targets | grep -q "^legs-linked: 5$$"
	@"$(STAGE2_BIN)" --list-targets | grep -q "^spawns-subprocess: no$$"

clean: ## Remove Goal 0037 stage outputs (under ignored .build/).
	@rm -rf "$(BUILD)"
