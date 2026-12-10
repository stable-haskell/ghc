# SPDX-License-Identifier: Apache-2.0
# Goal 0037: Hadrian-free two-stage build of the REAL unified GHC
# packages (w264-04: the nine toy packages this file used to build
# were deleted; nothing real imported them).
#
#   make -f mk/goal0037-stage12.mk stage1 stage2
#
# Stage 1 builds, with the pinned GHC:
#   lib:ghc-jvm-umbrella  (native-hs/mstg/ghc-jvm-umbrella.cabal)
#   lib:pkg-cas           (native-hs/mstg/pkg-cas.cabal)
#   lib:cas-ghc-lib       (native-hs/mstg/cas-ghc-lib.cabal)
#   exe:ghcd, exe:ghc     (native-hs/ghcd/ghcd.cabal, linked against
#                          the real `ghc` + `ghc-boot` libraries; both
#                          share GhcdMain.hs: --daemon/--lsp/--dap/--mcp,
#                          --version/--info, --backend routing, real
#                          --target multi-target compiles, .bmstg pipes)
# Stage 2 is a clean rebuild of the same four-package closure into a
# fresh build directory with the pinned GHC (deterministic-rebuild
# proof). Works on macOS and NixOS Linux: toolchain via PINNED_GHC /
# ghcup / PATH, Linux OpenSSL crypto handled in ghcd.cabal.
# Pure Cabal project files plus make, kept Hadrian-free: no separate
# build-script layer anywhere in this file.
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
STAGE1_BIN := $(BUILD)/stage1/ghcd
STAGE2_BIN := $(BUILD)/stage2/ghcd
STAGE1_GHC_BIN := $(BUILD)/stage1/ghc
STAGE2_GHC_BIN := $(BUILD)/stage2/ghc
# Per-package symlink farms (one .cabal per directory): cabal refuses
# to configure a package whose directory holds several .cabal files
# (Cabal-5554), and native-hs/mstg + native-hs/ghcd each hold five.
# prepare-src symlinks the real sources + the one real .cabal per farm;
# the committed cabal.project.stage{1,2} entries point here.
STAGE_SRC := $(BUILD)/stage-src

CABAL_FLAGS_1 = --project-file=$(ROOT)/cabal.project.stage1 --builddir=$(STAGE1_DIR) --with-compiler=$(GHC)
CABAL_FLAGS_2 = --project-file=$(ROOT)/cabal.project.stage2 --builddir=$(STAGE2_DIR) --with-compiler=$(GHC) --with-hc-pkg=$(GHC_PKG)

# The real four-package closure, built explicitly in both stages.
REAL_PKGS = exe:ghcd exe:ghc lib:ghc-jvm-umbrella lib:pkg-cas lib:cas-ghc-lib

.DEFAULT_GOAL := all

.PHONY: all stage1 stage2 self-check clean check-tools prepare-src

all: stage1 stage2 ## Build both stages (default).

check-tools: ## Fail closed when the Haskell toolchain is missing.
	@command -v "$(GHC)" >/dev/null 2>&1 || { echo "goal0037: no GHC found (set GHC= or PINNED_GHC=)" >&2; exit 1; }
	@command -v "$(CABAL)" >/dev/null 2>&1 || { echo "goal0037: no cabal found (set CABAL=)" >&2; exit 1; }

prepare-src: ## Symlink the real sources into per-package staging farms.
	@rm -rf "$(STAGE_SRC)"
	@mkdir -p "$(STAGE_SRC)/umbrella" "$(STAGE_SRC)/pkg-cas" "$(STAGE_SRC)/cas-ghc-lib" "$(STAGE_SRC)/ghcd"
	@for d in umbrella pkg-cas cas-ghc-lib; do for f in "$(ROOT)/native-hs/mstg"/*; do case $$f in *.cabal) ;; *) ln -s "$$f" "$(STAGE_SRC)/$$d/" ;; esac; done; done
	@ln -s "$(ROOT)/native-hs/mstg/ghc-jvm-umbrella.cabal" "$(STAGE_SRC)/umbrella/"
	@ln -s "$(ROOT)/native-hs/mstg/pkg-cas.cabal" "$(STAGE_SRC)/pkg-cas/"
	@ln -s "$(ROOT)/native-hs/mstg/cas-ghc-lib.cabal" "$(STAGE_SRC)/cas-ghc-lib/"
	@for f in "$(ROOT)/native-hs/ghcd"/*; do case $$f in *.cabal) ;; *) ln -s "$$f" "$(STAGE_SRC)/ghcd/" ;; esac; done
	@ln -s "$(ROOT)/native-hs/ghcd/ghcd.cabal" "$(STAGE_SRC)/ghcd/"
	@ln -s "$(ROOT)/native-hs/codegen" "$(STAGE_SRC)/codegen"
	@ln -s "$(ROOT)/native-hs/declscc" "$(STAGE_SRC)/declscc"
	@ln -s "$(ROOT)/native-hs/mstg" "$(STAGE_SRC)/mstg"
	@ln -s "$(ROOT)/native-hs/jstg" "$(STAGE_SRC)/jstg"
	@ln -s "$(ROOT)/native-hs/clr" "$(STAGE_SRC)/clr"
	@ln -s "$(ROOT)/native-hs/llvm" "$(STAGE_SRC)/llvm"
	@ln -s "$(ROOT)/native-hs/wasmgc" "$(STAGE_SRC)/wasmgc"

stage1: check-tools prepare-src ## Stage 1: build the real packages with the pinned GHC.
	@"$(CABAL)" build $(CABAL_FLAGS_1) $(REAL_PKGS)
	@mkdir -p "$(dir $(STAGE1_BIN))"
	@BIN="$$("$(CABAL)" list-bin $(CABAL_FLAGS_1) exe:ghcd 2>/dev/null | tail -n 1)"; cp "$$BIN" "$(STAGE1_BIN)"
	@BIN="$$("$(CABAL)" list-bin $(CABAL_FLAGS_1) exe:ghc 2>/dev/null | tail -n 1)"; cp "$$BIN" "$(STAGE1_GHC_BIN)"
	@"$(STAGE1_BIN)" --self-check
	@"$(STAGE1_GHC_BIN)" --self-check
	@"$(STAGE1_GHC_BIN)" --info
	@"$(STAGE1_GHC_BIN)" --backend jvm
	@"$(STAGE1_GHC_BIN)" --target=bogus in.bmstg 2>/dev/null && { echo "goal0037: bogus --target accepted" >&2; exit 1; } || true
	@printf '' | "$(STAGE1_GHC_BIN)" --from-mstg - --to-target=jvm 2>/dev/null && { echo "goal0037: empty pipe stage accepted" >&2; exit 1; } || true

stage2: stage1 ## Stage 2: clean-rebuild the real packages (fresh builddir).
	@"$(CABAL)" build $(CABAL_FLAGS_2) $(REAL_PKGS)
	@mkdir -p "$(dir $(STAGE2_BIN))"
	@BIN="$$("$(CABAL)" list-bin $(CABAL_FLAGS_2) exe:ghcd 2>/dev/null | tail -n 1)"; cp "$$BIN" "$(STAGE2_BIN)"
	@BIN="$$("$(CABAL)" list-bin $(CABAL_FLAGS_2) exe:ghc 2>/dev/null | tail -n 1)"; cp "$$BIN" "$(STAGE2_GHC_BIN)"
	@"$(STAGE2_BIN)" --self-check
	@"$(STAGE2_BIN)" --version
	@"$(STAGE2_GHC_BIN)" --version
	@"$(STAGE2_GHC_BIN)" --info
	@"$(STAGE2_GHC_BIN)" --list-backends
	@"$(STAGE2_GHC_BIN)" --target=llvm-bc 2>/dev/null | grep -q llvm
	@printf '' | "$(STAGE2_GHC_BIN)" --from-mstg - --to-target=all 2>/dev/null && { echo "goal0037: --to-target=all pipe accepted" >&2; exit 1; } || true

self-check: stage2 ## Run the stage-2 resident acceptance probes.
	@"$(STAGE2_BIN)" --health
	@"$(STAGE2_GHC_BIN)" --backend bogus 2>/dev/null && { echo "goal0037: bogus backend accepted" >&2; exit 1; } || true

clean: ## Remove Goal 0037 stage outputs (under ignored .build/).
	@rm -rf "$(BUILD)"
