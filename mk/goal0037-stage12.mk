# SPDX-License-Identifier: Apache-2.0
# Goal 0037: Hadrian-free two-stage build of the REAL unified GHC
# packages (w264-04: the nine toy packages this file used to build
# were deleted; nothing real imported them).
#
#   make -f mk/goal0037-stage12.mk stage1 stage2
#   make -f mk/goal0037-stage12.mk stage1-compiler  (see Note [Stage 1 iteration])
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
# Stage 2 is a TRUE self-host rebuild of the same four-package
# closure into a fresh build directory using ONLY the produced
# stage1 exe:ghc as compiler (see Note [Stage2 self-host] below).
# stage2-deterministic-rebuild preserves the older two-pinned-builds
# deterministic check under its own name/dirs; it is NOT selfhosting
# and must never be called that. Works on macOS and NixOS Linux:
# toolchain via PINNED_GHC / ghcup / PATH, Linux OpenSSL in ghcd.cabal.
# Pure Cabal project files plus make, kept Hadrian-free: no separate
# build-script layer anywhere in this file.
#
# This makefile is standalone: ROOT derives from its own path, so it works
# from any CWD. It never touches the shared Makefile (Goal 0037 isolation).

ROOT := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/..)

# Toolchain: PINNED_GHC, then PATH (the caller's pinned fast PATH must
# win over any ghcup install), then ghcup as last-resort fallback.
#
# Note [Linux-9 auto-resolution w294-g02]: the Linux-9 fleet pins only
# GHC_PKG_914 (its ghc may not be on the bare-SSH PATH at all), and
# ghcd.cabal links -lcrypto with no library directory. Resolution,
# highest precedence first, no ad-hoc caller wrapper needed:
#   GHC_PKG_914: explicit env/make value, else ghc-pkg-9.14 on PATH,
#     else ghcup, else /nix/store/*/bin/ghc-pkg-9.14 (Linux).
#   GHC: PINNED_GHC, else (when GHC_PKG_914 was explicit) its sibling
#     ghc-9.14/ghc, else PATH ghc, else ghcup. An explicit PINNED_GHC
#     always wins over the GHC_PKG_914 sibling derivation.
#   GHC_PKG: explicit GHC_PKG_914, else derived from GHC (ghc ->
#     ghc-pkg, ghc-9.14 -> ghc-pkg-9.14), else auto-found GHC_PKG_914.
#   OPENSSL_LIB_DIR: explicit env, else $OPENSSL_ROOT_DIR/lib, else
#     first /nix/store/*openssl*-dev/lib then /nix/store/*openssl*/lib
#     actually containing libcrypto.so (the -lcrypto-ready file; a
#     libcrypto.so.3-only runtime dir cannot satisfy -lcrypto), else
#     /run/current-system/sw/lib. Passed to cabal as --extra-lib-dirs.
UNAME_S ?= $(shell uname -s 2>/dev/null)
GHC_PKG_914_ENV := $(strip $(GHC_PKG_914))
ifeq ($(strip $(GHC_PKG_914)),)
override GHC_PKG_914 := $(or $(shell command -v ghc-pkg-9.14 2>/dev/null),$(wildcard $(HOME)/.ghcup/bin/ghc-pkg-9.14))
ifeq ($(UNAME_S),Linux)
ifeq ($(strip $(GHC_PKG_914)),)
override GHC_PKG_914 := $(firstword $(wildcard /nix/store/*/bin/ghc-pkg-9.14))
endif
endif
endif
ifeq ($(strip $(PINNED_GHC)),)
ifneq ($(GHC_PKG_914_ENV),)
GHC_PKG_914_SUFFIX := $(patsubst ghc-pkg%,%,$(notdir $(GHC_PKG_914_ENV)))
GHC := $(or $(wildcard $(dir $(GHC_PKG_914_ENV))ghc$(GHC_PKG_914_SUFFIX)),$(wildcard $(dir $(GHC_PKG_914_ENV))ghc),$(dir $(GHC_PKG_914_ENV))ghc$(GHC_PKG_914_SUFFIX))
endif
endif
GHC ?= $(or $(PINNED_GHC),$(shell command -v ghc 2>/dev/null),$(wildcard $(HOME)/.ghcup/bin/ghc))
CABAL ?= $(or $(shell command -v cabal 2>/dev/null),$(wildcard $(dir $(GHC))cabal),$(wildcard $(HOME)/.ghcup/bin/cabal))
GHC_PKG_FROM_GHC := $(patsubst %ghc,%ghc-pkg,$(GHC))
ifeq ($(GHC_PKG_FROM_GHC),$(GHC))
GHC_PKG_FROM_GHC := $(dir $(GHC))ghc-pkg$(patsubst ghc%,%,$(notdir $(GHC)))
endif
GHC_PKG := $(GHC_PKG_FROM_GHC)
ifneq ($(GHC_PKG_914_ENV),)
GHC_PKG := $(GHC_PKG_914_ENV)
else
ifeq ($(wildcard $(GHC_PKG_FROM_GHC)),)
ifneq ($(strip $(GHC_PKG_914)),)
GHC_PKG := $(strip $(GHC_PKG_914))
endif
endif
endif
ifeq ($(strip $(OPENSSL_LIB_DIR)),)
ifneq ($(strip $(OPENSSL_ROOT_DIR)),)
override OPENSSL_LIB_DIR := $(patsubst %/libcrypto.so,%,$(firstword $(wildcard $(OPENSSL_ROOT_DIR)/lib/libcrypto.so)))
endif
endif
ifeq ($(strip $(OPENSSL_LIB_DIR)),)
override OPENSSL_LIB_DIR := $(patsubst %/libcrypto.so,%,$(firstword $(wildcard /nix/store/*openssl*-dev/lib/libcrypto.so /nix/store/*openssl*/lib/libcrypto.so /run/current-system/sw/lib/libcrypto.so)))
endif
OPENSSL_CABAL_FLAGS := $(if $(strip $(OPENSSL_LIB_DIR)),--extra-lib-dirs=$(OPENSSL_LIB_DIR),)

BUILD := $(ROOT)/.build/goal0037
STAGE1_DIR := $(BUILD)/dist-stage1
STAGE2_DIR := $(BUILD)/dist-stage2
STAGE1_BIN := $(BUILD)/stage1/ghcd
STAGE2_BIN := $(BUILD)/stage2/ghcd
STAGE1_GHC_BIN := $(BUILD)/stage1/ghc
STAGE2_GHC_BIN := $(BUILD)/stage2/ghc
STAGE1_COMPILER_BIN := $(BUILD)/stage1-compiler/ghc
# Deterministic-rebuild outputs: disjoint from stage1/selfhost dirs.
DET_DIR := $(BUILD)/dist-stage2-deterministic
DET_BIN := $(BUILD)/stage2-deterministic/ghcd
DET_GHC_BIN := $(BUILD)/stage2-deterministic/ghc
# Note [Oracle package database]
# The pinned Nix oracle keeps ghc-pkg with the bootstrap tools. Its
# default global DB is empty. Let Cabal see the actual compiler DB
# explicitly, including during list-bin and self-host builds. A regular
# bindist already has the right global DB and needs no extra flag.
STAGE1_LIBDIR := $(shell timeout 20 "$(GHC)" --print-libdir 2>/dev/null)
ORACLE_PKG := $(if $(STAGE1_LIBDIR),$(wildcard $(abspath $(STAGE1_LIBDIR)/../e4-host-ghc/bin/ghc-pkg)))
ifneq ($(ORACLE_PKG),)
GHC_PKG := $(or $(GHC_PKG_914_ENV),$(ORACLE_PKG))
ORACLE_DB := $(STAGE1_LIBDIR)/package.conf.d
ORACLE_DB_FLAG := --package-db=$(ORACLE_DB)
# Note [Darwin oracle iconv]
# The split oracle registers ghc-internal with -liconv but no search
# directory. Reuse the library already linked into that exact GHC.
# A different store generation (or the host SDK) can have another ABI.
# Leave ordinary bindists, system libraries and other platforms alone.
ifeq ($(UNAME_S),Darwin)
ORACLE_ICONV_DYLIB := $(shell timeout 10 otool -L "$(GHC)" 2>/dev/null | awk '$$1 ~ /^\/.*\/libiconv(\.[0-9]+)*\.dylib$$/ { print $$1; exit }')
ifneq ($(ORACLE_ICONV_DYLIB),)
ORACLE_ICONV_DIR := $(patsubst %/,%,$(dir $(ORACLE_ICONV_DYLIB)))
ifneq ($(wildcard $(ORACLE_ICONV_DIR)/libiconv.dylib),)
ORACLE_ICONV_FLAG := --extra-lib-dirs=$(ORACLE_ICONV_DIR)
endif
endif
endif
endif
STAGE1_GHC_PKG := $(GHC_PKG)
# Per-package symlink farms (one .cabal per directory): cabal refuses
# to configure a package whose directory holds several .cabal files
# (Cabal-5554), and native-hs/mstg + native-hs/ghcd each hold five.
# prepare-src symlinks the real sources + the one real .cabal per farm;
# the committed cabal.project.stage{1,2} entries point here.
STAGE_SRC := $(BUILD)/stage-src

# Stage1 and the deterministic rebuild pin compiler AND hc-pkg
# identically (stage 1 used to omit --with-hc-pkg, so it could pick a
# stray ghc-pkg from PATH). Stage2 (true self-host) instead pins
# --with-compiler=$(STAGE1_GHC_BIN) ONLY as compiler and the hc-pkg
# matching stage1's libdir ($(STAGE1_GHC_PKG)); no wrapper script,
# symlink farm, or PATH ghc is ever substituted for stage1 ghc. All
# pass --disable-shared: with a bare nix-store GHC (no nix-develop
# wrapper LDFLAGS) linking dyn libs fails `ld: library not found for
# -liconv`. See also Note [Darwin oracle iconv] for static Haskell builds.
#
# Note [Stage2 self-host]
# ~~~~~~~~~~~~~~~~~~~~~~~
# The produced stage1 exe:ghc supplies Cabal metadata and compiles the
# native closure in-process through GHC.Driver.NativeSession. Both stages
# share the pinned GHC library directory and its package database tool.
# A build of this closure does not rebuild the upstream GHC library.
# Keep the pinned rebuild separate so it cannot satisfy the self-host test.
CABAL_BUILD_FLAGS ?= --offline -j2
CABAL_FLAGS_1 = --project-file=$(ROOT)/cabal.project.stage1 --builddir=$(STAGE1_DIR) --with-compiler=$(GHC) --with-hc-pkg=$(GHC_PKG) $(ORACLE_DB_FLAG) --disable-shared $(ORACLE_ICONV_FLAG) $(OPENSSL_CABAL_FLAGS)
CABAL_FLAGS_2 = --project-file=$(ROOT)/cabal.project.stage2 --builddir=$(STAGE2_DIR) --with-compiler=$(STAGE1_GHC_BIN) --with-hc-pkg=$(STAGE1_GHC_PKG) $(ORACLE_DB_FLAG) --disable-shared $(ORACLE_ICONV_FLAG) $(OPENSSL_CABAL_FLAGS)
CABAL_FLAGS_DET = --project-file=$(ROOT)/cabal.project.stage2 --builddir=$(DET_DIR) --with-compiler=$(GHC) --with-hc-pkg=$(GHC_PKG) $(ORACLE_DB_FLAG) --disable-shared $(ORACLE_ICONV_FLAG) $(OPENSSL_CABAL_FLAGS)

# The real four-package closure, built explicitly in both stages.
REAL_PKGS = exe:ghcd exe:ghc lib:ghc-jvm-umbrella lib:pkg-cas lib:cas-ghc-lib

# Note [Stage 1 iteration]
# Cabal compiles the driver's shared sources separately for each executable.
# Requesting only exe:ghc avoids the second compilation and lets Cabal select
# its dependencies. Share the dist directory with stage1 but keep the checked
# executable separate so the published ghc and ghcd pair stays in sync.

.DEFAULT_GOAL := all

.PHONY: all stage1 stage1-compiler stage2 stage2-deterministic-rebuild stage2-config-check self-check clean check-tools prepare-src multi-module-check stage12-pkg-check stage1-multilib-check target-dispatch-check make-multitarget-check parallel-dump-hi-check dynamic-haddock-check stage2-multitarget-chain-check dump-stg-mstg-check

all: stage1 stage2 target-dispatch-check make-multitarget-check parallel-dump-hi-check dynamic-haddock-check stage2-multitarget-chain-check dump-stg-mstg-check ## Build both stages (default).

check-tools: ## Fail closed when the Haskell toolchain is missing.
	@echo "goal0037: GHC=$(GHC) GHC_PKG=$(GHC_PKG) GHC_PKG_914=$(if $(strip $(GHC_PKG_914)),$(strip $(GHC_PKG_914)),<derived>) CABAL=$(CABAL) OPENSSL_LIB_DIR=$(if $(strip $(OPENSSL_LIB_DIR)),$(OPENSSL_LIB_DIR),<system-default>)"
	@if [ -n "$(GHC_PKG_914_ENV)" ]; then test -x "$(GHC_PKG_914_ENV)" || { echo "goal0037: GHC_PKG_914=$(GHC_PKG_914_ENV) is not executable (explicit override fails closed)" >&2; exit 1; }; fi
	@command -v "$(GHC)" >/dev/null 2>&1 || { echo "goal0037: no GHC found (set GHC=, PINNED_GHC=, or GHC_PKG_914=)" >&2; exit 1; }
	@test -x "$(GHC_PKG)" || { echo "goal0037: no ghc-pkg found at $(GHC_PKG) (derives from GHC; GHC_PKG_914=$(strip $(GHC_PKG_914)))" >&2; exit 1; }
	@command -v "$(CABAL)" >/dev/null 2>&1 || { echo "goal0037: no cabal found (set CABAL=)" >&2; exit 1; }
	@if [ "$(UNAME_S)" = Linux ]; then if [ -n "$(OPENSSL_LIB_DIR)" ]; then test -f "$(OPENSSL_LIB_DIR)/libcrypto.so" || { echo "goal0037: OPENSSL_LIB_DIR=$(OPENSSL_LIB_DIR) has no libcrypto.so for -lcrypto (auto-resolve searched /nix/store/*openssl*/lib; fix or unset OPENSSL_LIB_DIR)" >&2; exit 1; }; else test -f /usr/lib/libcrypto.so -o -f /usr/lib64/libcrypto.so -o -f /run/current-system/sw/lib/libcrypto.so || { echo "goal0037: Linux -lcrypto not found: no /nix/store/*openssl*/lib/libcrypto.so auto-resolved and no system libcrypto.so (set OPENSSL_LIB_DIR=)" >&2; exit 1; }; fi; fi

ifneq ($(ORACLE_PKG),)
	@set -eu; \
	ver=$$(timeout 10 "$(GHC)" --numeric-version); \
	pkgver=$$(timeout 10 "$(GHC_PKG)" --version); \
	case "$$pkgver" in *" $$ver") ;; *) echo "goal0037: hc-pkg version '$$pkgver' != pinned $$ver" >&2; exit 1 ;; esac; \
	for pkg in base ghc ghc-boot ghc-boot-th; do \
	  id=$$(timeout 10 "$(GHC_PKG)" --global-package-db="$(ORACLE_DB)" --global field "$$pkg" id --simple-output) || id=; \
	  case "$$id" in "$$pkg"-?*) ;; *) echo "goal0037: package database $(ORACLE_DB) missing $$pkg" >&2; exit 1 ;; esac; \
	done
endif

# The farm is rebuilt from scratch on every prepare-src run (rm -rf
# below). Keep the GHC command-line driver in the app tree and
# link it together with the frontend library into both executables.
prepare-src: ## Symlink the real sources into per-package staging farms.
	@for d in codegen plan declscc mstg jstg clr llvm wasmgc ghcd driver; do test -d "$(ROOT)/native-hs/$$d" || { echo "goal0037: missing source dir native-hs/$$d (sparse checkout? git sparse-checkout add native-hs/$$d)" >&2; exit 1; }; done
	@test -d "$(ROOT)/frontend/src" || { echo "goal0037: missing source dir frontend/src (sparse checkout? git sparse-checkout add frontend/src)" >&2; exit 1; }
	@test -d "$(ROOT)/frontend/app" || { echo "goal0037: missing source dir frontend/app (sparse checkout? git sparse-checkout add frontend/app)" >&2; exit 1; }
	@for f in mstg/ghc-jvm-umbrella.cabal mstg/pkg-cas.cabal mstg/cas-ghc-lib.cabal ghcd/ghcd.cabal; do test -f "$(ROOT)/native-hs/$$f" || { echo "goal0037: missing cabal file native-hs/$$f" >&2; exit 1; }; done
	@rm -rf "$(STAGE_SRC)"
	@mkdir -p "$(STAGE_SRC)/umbrella" "$(STAGE_SRC)/pkg-cas" "$(STAGE_SRC)/cas-ghc-lib" "$(STAGE_SRC)/ghcd"
	@for d in umbrella pkg-cas cas-ghc-lib; do for f in "$(ROOT)/native-hs/mstg"/*; do case $$f in *.cabal) ;; *) ln -s "$$f" "$(STAGE_SRC)/$$d/" ;; esac; done; done
	@ln -s "$(ROOT)/native-hs/mstg/ghc-jvm-umbrella.cabal" "$(STAGE_SRC)/umbrella/"
	@ln -s "$(ROOT)/native-hs/mstg/pkg-cas.cabal" "$(STAGE_SRC)/pkg-cas/"
	@ln -s "$(ROOT)/native-hs/mstg/cas-ghc-lib.cabal" "$(STAGE_SRC)/cas-ghc-lib/"
	@for f in "$(ROOT)/native-hs/ghcd"/*; do case $$f in *.cabal) ;; *) ln -s "$$f" "$(STAGE_SRC)/ghcd/" ;; esac; done
	@ln -s "$(ROOT)/native-hs/ghcd/ghcd.cabal" "$(STAGE_SRC)/ghcd/"
	@ln -s "$(ROOT)/native-hs/codegen" "$(STAGE_SRC)/codegen"
	@ln -s "$(ROOT)/native-hs/plan" "$(STAGE_SRC)/plan"
	@ln -s "$(ROOT)/native-hs/declscc" "$(STAGE_SRC)/declscc"
	@ln -s "$(ROOT)/native-hs/mstg" "$(STAGE_SRC)/mstg"
	@ln -s "$(ROOT)/native-hs/jstg" "$(STAGE_SRC)/jstg"
	@ln -s "$(ROOT)/native-hs/clr" "$(STAGE_SRC)/clr"
	@ln -s "$(ROOT)/native-hs/llvm" "$(STAGE_SRC)/llvm"
	@ln -s "$(ROOT)/native-hs/driver" "$(STAGE_SRC)/driver"
	@ln -s "$(ROOT)/native-hs/wasmgc" "$(STAGE_SRC)/wasmgc"
	@ln -s "$(ROOT)/frontend/src" "$(STAGE_SRC)/frontend"
	@ln -s "$(ROOT)/frontend/app" "$(STAGE_SRC)/frontend-app"

# Cabal 3.17 can print a BuildResult before the absolute list-bin
# path even at -v0. Keep the command status separate from the pipeline
# so a failed query cannot publish a stale executable it happened to name.
define copy-stage-exe
RAW="$$("$(CABAL)" list-bin $(1) exe:$(2))" || exit 1; \
BIN="$$(printf '%s\n' "$$RAW" | tail -n 1)"; \
case "$$BIN" in /*) ;; *) echo "goal0037: invalid list-bin path for $(2)" >&2; exit 1;; esac; \
test -f "$$BIN" && test -x "$$BIN" || { echo "goal0037: unavailable executable $$BIN" >&2; exit 1; }; \
cp "$$BIN" "$(3)"
endef

stage1: check-tools prepare-src ## Stage 1: build the real packages with the pinned GHC.
	@"$(CABAL)" build $(CABAL_BUILD_FLAGS) $(CABAL_FLAGS_1) $(REAL_PKGS)
	@mkdir -p "$(dir $(STAGE1_BIN))"
	@$(call copy-stage-exe,$(CABAL_FLAGS_1),ghcd,$(STAGE1_BIN))
	@$(call copy-stage-exe,$(CABAL_FLAGS_1),ghc,$(STAGE1_GHC_BIN))
	@"$(STAGE1_BIN)" --self-check
	@"$(STAGE1_GHC_BIN)" --self-check
	@GHC_JVM_GHC_LIBDIR="$(STAGE1_LIBDIR)" "$(STAGE1_GHC_BIN)" --info
	@"$(STAGE1_GHC_BIN)" --backend jvm
	@"$(STAGE1_GHC_BIN)" --target=bogus in.bmstg 2>/dev/null && { echo "goal0037: bogus --target accepted" >&2; exit 1; } || true
	@printf '' | "$(STAGE1_GHC_BIN)" --from-mstg - --to-target=jvm 2>/dev/null && { echo "goal0037: empty pipe stage accepted" >&2; exit 1; } || true

stage1-compiler: check-tools prepare-src ## Build and check just the compiler for local iteration.
	@"$(CABAL)" build $(CABAL_BUILD_FLAGS) $(CABAL_FLAGS_1) exe:ghc
	@mkdir -p "$(dir $(STAGE1_COMPILER_BIN))"
	@$(call copy-stage-exe,$(CABAL_FLAGS_1),ghc,$(STAGE1_COMPILER_BIN).tmp)
	@"$(STAGE1_COMPILER_BIN).tmp" --self-check
	@GHC_JVM_GHC_LIBDIR="$(STAGE1_LIBDIR)" "$(STAGE1_COMPILER_BIN).tmp" --info
	@if "$(STAGE1_COMPILER_BIN).tmp" --target=bogus in.bmstg 2>/dev/null; then echo "goal0037: bogus --target accepted" >&2; exit 1; fi
	@mv "$(STAGE1_COMPILER_BIN).tmp" "$(STAGE1_COMPILER_BIN)"

stage2-config-check: ## Print resolved stage1-only selfhost config; fail closed on bad libdir/hc-pkg.
	@test -n "$(STAGE1_LIBDIR)" -a -f "$(STAGE1_LIBDIR)/settings" -a -d "$(STAGE1_LIBDIR)/package.conf.d" || { echo "goal0037: stage1 libdir '$(STAGE1_LIBDIR)' missing settings/package.conf.d (pinned GHC= must resolve via --print-libdir)" >&2; exit 1; }
	@test -x "$(STAGE1_GHC_PKG)" || { echo "goal0037: no ghc-pkg matching stage1 libdir at $(STAGE1_GHC_PKG) (stage1 produces no ghc-pkg; see Note [Stage2 self-host])" >&2; exit 1; }
	@echo "goal0037: stage2 selfhost compiler=$(STAGE1_GHC_BIN) libdir=$(STAGE1_LIBDIR) hc-pkg=$(STAGE1_GHC_PKG) builddir=$(STAGE2_DIR)"

stage2: stage1 ## Stage 2 TRUE self-host: rebuild real packages with ONLY produced stage1 exe:ghc (fresh builddir).
	@test -x "$(STAGE1_GHC_BIN)" || { echo "goal0037: produced stage1 ghc missing at $(STAGE1_GHC_BIN)" >&2; exit 1; }
	@test "$(STAGE1_GHC_BIN)" != "$(GHC)" || { echo "goal0037: stage1 ghc resolves to pinned GHC; refusing fake selfhost" >&2; exit 1; }
	@test -n "$(STAGE1_LIBDIR)" -a -f "$(STAGE1_LIBDIR)/settings" -a -d "$(STAGE1_LIBDIR)/package.conf.d" || { echo "goal0037: stage1 libdir '$(STAGE1_LIBDIR)' missing settings/package.conf.d" >&2; exit 1; }
	@test -x "$(STAGE1_GHC_PKG)" || { echo "goal0037: no ghc-pkg matching stage1 libdir at $(STAGE1_GHC_PKG) (see Note [Stage2 self-host])" >&2; exit 1; }
	@set -eu; export GHC_JVM_GHC_LIBDIR="$(STAGE1_LIBDIR)"; \
	S1HASH=$$(sha256sum "$(STAGE1_GHC_BIN)" 2>/dev/null || shasum -a 256 "$(STAGE1_GHC_BIN)"); S1HASH=$${S1HASH%% *}; \
	SLIBDIR=$$("$(STAGE1_GHC_BIN)" --print-libdir); \
	test "$$SLIBDIR" = "$(STAGE1_LIBDIR)" || { echo "goal0037: stage1 --print-libdir='$$SLIBDIR' != stage1 libdir '$(STAGE1_LIBDIR)'" >&2; exit 1; }; \
	S1VER=$$("$(STAGE1_GHC_BIN)" --numeric-version); PINVER=$$("$(GHC)" --numeric-version); \
	test "$$S1VER" = "$$PINVER" || { echo "goal0037: stage1 version $$S1VER != pinned $$PINVER" >&2; exit 1; }; \
	PKGVER=$$("$(STAGE1_GHC_PKG)" --version); \
	case "$$PKGVER" in *"$$PINVER") ;; *) echo "goal0037: hc-pkg version '$$PKGVER' != pinned $$PINVER" >&2; exit 1 ;; esac; \
	test "$(STAGE2_DIR)" = "$(BUILD)/dist-stage2" || { echo "goal0037: unexpected stage2 build directory" >&2; exit 1; }; \
	rm -rf "$(STAGE2_DIR)"; \
	export PATH="$(dir $(STAGE1_GHC_BIN)):$$PATH"; \
	"$(CABAL)" build $(CABAL_BUILD_FLAGS) $(CABAL_FLAGS_2) $(REAL_PKGS) || { echo "goal0037: stage2 build failed using $(STAGE1_GHC_BIN)" >&2; exit 1; }; \
	mkdir -p "$(dir $(STAGE2_BIN))"; \
	$(call copy-stage-exe,$(CABAL_FLAGS_2),ghcd,$(STAGE2_BIN)); \
	$(call copy-stage-exe,$(CABAL_FLAGS_2),ghc,$(STAGE2_GHC_BIN)); \
	S1HASH2=$$(sha256sum "$(STAGE1_GHC_BIN)" 2>/dev/null || shasum -a 256 "$(STAGE1_GHC_BIN)"); S1HASH2=$${S1HASH2%% *}; \
	test "$$S1HASH" = "$$S1HASH2" || { echo "goal0037: stage1 ghc mutated during stage2" >&2; exit 1; }; \
	{ echo "stage2-selfhost-provenance 1"; \
	echo "source-head: $$(git -C "$(ROOT)" rev-parse HEAD 2>/dev/null || echo unknown)"; \
	echo "stage1-ghc-only: $(STAGE1_GHC_BIN) sha256=$$S1HASH version=$$S1VER"; \
	echo "stage1-libdir: $(STAGE1_LIBDIR)"; \
	echo "stage1-ghc-pkg: $(STAGE1_GHC_PKG) version-line=$$PKGVER"; \
	echo "pinned-ghc-stage1-builder: $(GHC) version=$$PINVER"; \
	echo "builddir: $(STAGE2_DIR)"; } > "$(dir $(STAGE2_BIN))provenance.txt.tmp"
	@test -x "$(STAGE2_BIN)" -a -x "$(STAGE2_GHC_BIN)" || { echo "goal0037: stage2 binaries missing/not executable" >&2; exit 1; }
	@"$(STAGE2_BIN)" --self-check
	@"$(STAGE2_BIN)" --version
	@GHC_JVM_GHC_LIBDIR="$(STAGE1_LIBDIR)" "$(STAGE2_GHC_BIN)" --self-check
	@"$(STAGE2_GHC_BIN)" --version
	@GHC_JVM_GHC_LIBDIR="$(STAGE1_LIBDIR)" "$(STAGE2_GHC_BIN)" --info
	@"$(STAGE2_GHC_BIN)" --list-backends
	@"$(STAGE2_GHC_BIN)" --target=llvm-bc 2>/dev/null | grep -q llvm
	@printf '' | "$(STAGE2_GHC_BIN)" --from-mstg - --to-target=all 2>/dev/null && { echo "goal0037: --to-target=all pipe accepted" >&2; exit 1; } || true
	@mv "$(dir $(STAGE2_BIN))provenance.txt.tmp" "$(dir $(STAGE2_BIN))provenance.txt"

stage2-deterministic-rebuild: stage1 ## NOT selfhosting: preserved deterministic clean rebuild with pinned GHC (disjoint dirs).
	@rm -rf "$(DET_DIR)"
	@"$(CABAL)" build $(CABAL_BUILD_FLAGS) $(CABAL_FLAGS_DET) $(REAL_PKGS)
	@mkdir -p "$(dir $(DET_BIN))"
	@$(call copy-stage-exe,$(CABAL_FLAGS_DET),ghcd,$(DET_BIN))
	@$(call copy-stage-exe,$(CABAL_FLAGS_DET),ghc,$(DET_GHC_BIN))
	@test -x "$(DET_BIN)" -a -x "$(DET_GHC_BIN)" || { echo "goal0037: deterministic-rebuild binaries missing/not executable" >&2; exit 1; }
	@"$(DET_BIN)" --self-check
	@"$(DET_GHC_BIN)" --version
	@GHC_JVM_GHC_LIBDIR="$(STAGE1_LIBDIR)" "$(DET_GHC_BIN)" --info
	@"$(DET_GHC_BIN)" --list-backends

multi-module-check: stage1 ## Compile multi-module .hs -> JVM jar with exe:ghc and run it.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for multi-module-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/multi-module"
	@printf 'module Lib where\nanswer = 40 + 2\n' > "$(BUILD)/multi-module/Lib.hs"
	@printf 'module Main where\nimport Lib\nentry = answer\n' > "$(BUILD)/multi-module/Main.hs"
	@"$(STAGE1_GHC_BIN)" --target=jvm -o "$(BUILD)/multi-module/app.jar" "$(BUILD)/multi-module/Main.hs" "$(BUILD)/multi-module/Lib.hs"
	@test -s "$(BUILD)/multi-module/app.jar" || { echo "goal0037: multi-module jar missing/empty" >&2; exit 1; }
	@java -jar "$(BUILD)/multi-module/app.jar" > "$(BUILD)/multi-module/run.out" 2>/dev/null || { echo "goal0037: multi-module jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/multi-module/run.out" || { echo "goal0037: multi-module jar output != 42: $$(cat "$(BUILD)/multi-module/run.out")" >&2; exit 1; }

stage1-multilib-check: stage1 ## Stage1 exe:ghc compiles 2-library chain LibA<-LibB<-Main to JVM jar printing 42.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for stage1-multilib-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/multi-lib-chain"
	@printf 'module LibA where\nbaseVal :: Int\nbaseVal = 40\n' > "$(BUILD)/multi-lib-chain/LibA.hs"
	@printf 'module LibB where\nimport LibA\nmidVal :: Int\nmidVal = LibA.baseVal + 2\n' > "$(BUILD)/multi-lib-chain/LibB.hs"
	@printf 'module Main where\nimport LibB\nentry = LibB.midVal\n' > "$(BUILD)/multi-lib-chain/Main.hs"
	@"$(STAGE1_GHC_BIN)" --target=jvm -o "$(BUILD)/multi-lib-chain/app.jar" "$(BUILD)/multi-lib-chain/Main.hs" "$(BUILD)/multi-lib-chain/LibB.hs" "$(BUILD)/multi-lib-chain/LibA.hs"
	@test -s "$(BUILD)/multi-lib-chain/app.jar" || { echo "goal0037: multi-lib jar missing/empty" >&2; exit 1; }
	@java -jar "$(BUILD)/multi-lib-chain/app.jar" > "$(BUILD)/multi-lib-chain/run.out" 2>/dev/null || { echo "goal0037: multi-lib jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/multi-lib-chain/run.out" || { echo "goal0037: multi-lib jar output != 42: $$(cat "$(BUILD)/multi-lib-chain/run.out")" >&2; exit 1; }
	@cd "$(BUILD)/multi-lib-chain" && "$(STAGE1_GHC_BIN)" --make --target=jvm -o app-make.jar Main.hs
	@cmp "$(BUILD)/multi-lib-chain/app.jar" "$(BUILD)/multi-lib-chain/app-make.jar" || { echo "goal0037: --make chain jar differs from explicit" >&2; exit 1; }
	@rm -f "$(BUILD)/multi-lib-chain/bogus.jar"
	@cd "$(BUILD)/multi-lib-chain" && "$(STAGE1_GHC_BIN)" --target=bogus -o bogus.jar Main.hs LibB.hs LibA.hs 2>/dev/null && { echo "goal0037: bogus target accepted (chain)" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/multi-lib-chain/bogus.jar" || { echo "goal0037: bogus target left artifact (chain)" >&2; exit 1; }

stage12-pkg-check: stage2 ## Stage1->stage2 self-host: both exe:ghc compile a real 3-module package; jars byte-identical, run 42.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for stage12-pkg-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/multi-module-pkg/Sub"
	@printf 'module Lib where\nanswerBase :: Int\nanswerBase = 40\n' > "$(BUILD)/multi-module-pkg/Lib.hs"
	@printf 'module Sub.Deep where\ndeepVal :: Int\ndeepVal = 2\n' > "$(BUILD)/multi-module-pkg/Sub/Deep.hs"
	@printf 'module Main where\nimport Lib\nimport Sub.Deep\nentry = Lib.answerBase + Sub.Deep.deepVal\n' > "$(BUILD)/multi-module-pkg/Main.hs"
	@cd "$(BUILD)/multi-module-pkg" && "$(STAGE2_GHC_BIN)" --make --target=jvm -o app2.jar Main.hs
	@cd "$(BUILD)/multi-module-pkg" && "$(STAGE1_GHC_BIN)" --target=jvm -o app1.jar Main.hs Lib.hs Sub/Deep.hs
	@cmp "$(BUILD)/multi-module-pkg/app1.jar" "$(BUILD)/multi-module-pkg/app2.jar" || { echo "goal0037: stage1/stage2 multi-module jars differ" >&2; exit 1; }
	@java -jar "$(BUILD)/multi-module-pkg/app2.jar" > "$(BUILD)/multi-module-pkg/run.out" 2>/dev/null || { echo "goal0037: stage12-pkg jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/multi-module-pkg/run.out" || { echo "goal0037: stage12-pkg jar output != 42: $$(cat "$(BUILD)/multi-module-pkg/run.out")" >&2; exit 1; }
	@printf 'module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n' > "$(BUILD)/multi-module-pkg/NoImp.hs"
	@rm -f "$(BUILD)/multi-module-pkg/bogus.jar"
	@cd "$(BUILD)/multi-module-pkg" && "$(STAGE2_GHC_BIN)" --target=bogus -o bogus.jar Main.hs 2>/dev/null && { echo "goal0037: bogus target accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/multi-module-pkg/bogus.jar" || { echo "goal0037: bogus target left artifact" >&2; exit 1; }
	@cd "$(BUILD)/multi-module-pkg" && "$(STAGE2_GHC_BIN)" --target=jvm -o bogus.jar NoImp.hs 2>/dev/null && { echo "goal0037: missing import accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/multi-module-pkg/bogus.jar" || { echo "goal0037: missing import left artifact" >&2; exit 1; }

# W275-s5a: ONE exe:ghc, every --target door, in-process only (the
# poisoned PATH below proves no ghc/javac subprocess is shelled out to;
# java appears solely to run the emitted jar). Aliases canonicalise in
# GHC.Driver.Daemon and resolve to the host native target for ncg.
target-dispatch-check: stage1 ## Smoke --target={jvm,llvm,clr,wasmgc,ncg} + aliases from stage1 exe:ghc.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for target-dispatch-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/target-dispatch/poison-empty"
	@printf 'module Hello where\nentry = 42\n' > "$(BUILD)/target-dispatch/Hello.hs"
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=jvm -o app.jar Hello.hs
	@java -jar "$(BUILD)/target-dispatch/app.jar" > "$(BUILD)/target-dispatch/run.out" 2>/dev/null || { echo "goal0037: target-dispatch jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/target-dispatch/run.out" || { echo "goal0037: target-dispatch jar output != 42" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=llvm -o app.bc Hello.hs && head -c 2 app.bc | grep -q BC || { echo "goal0037: llvm artifact lacks BC magic" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=clr -o app.dll Hello.hs && head -c 2 app.dll | grep -q MZ || { echo "goal0037: clr artifact lacks MZ magic" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=wasmgc -o app.wasm Hello.hs && head -c 4 app.wasm | grep -q asm || { echo "goal0037: wasmgc artifact lacks wasm magic" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=ncg -o app-native Hello.hs && { head -c 4 app-native | od -An -tx1 | tr -d ' \n' | grep -qi cffaedfe || head -c 4 app-native | od -An -tx1 | tr -d ' \n' | grep -qi 7f454c46; } || { echo "goal0037: ncg artifact lacks native magic" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=wasm -o alias.wasm Hello.hs && cmp app.wasm alias.wasm || { echo "goal0037: wasm alias differs from wasmgc" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --backend=jvm -o alias.jar Hello.hs && cmp app.jar alias.jar || { echo "goal0037: --backend=jvm door differs from --target=jvm" >&2; exit 1; }
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --make --target=ncg -o make-native Hello.hs && cmp app-native make-native || { echo "goal0037: --make ncg differs from --target=ncg" >&2; exit 1; }
	@rm -f "$(BUILD)/target-dispatch/bogus.bin"
	@cd "$(BUILD)/target-dispatch" && PATH="$(BUILD)/target-dispatch/poison-empty" "$(STAGE1_GHC_BIN)" --target=bogus -o bogus.bin Hello.hs 2>/dev/null && { echo "goal0037: bogus target accepted (dispatch)" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/target-dispatch/bogus.bin" || { echo "goal0037: bogus target left artifact (dispatch)" >&2; exit 1; }

# W276-s5b: --make -hidir/-odir over a 2-module package for every
# target door (poisoned PATH: in-process only, no Python/legacy-builder, no
# ghc/javac subprocess; java runs solely the emitted jvm jar).
make-multitarget-check: stage1 ## Smoke --make -hidir/-odir 2-module package across jvm/llvm/clr/wasmgc.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for make-multitarget-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/make-multitarget/poison-empty"
	@printf 'module Lib where\nanswer = 40 + 2\n' > "$(BUILD)/make-multitarget/Lib.hs"
	@printf 'module Main where\nimport Lib\nentry = Lib.answer\n' > "$(BUILD)/make-multitarget/Main.hs"
	@cd "$(BUILD)/make-multitarget" && for t in jvm llvm clr wasmgc; do \
	  case $$t in jvm) suf=.jar; n=2; magic=PK;; llvm) suf=.bc; n=2; magic=BC;; clr) suf=.dll; n=2; magic=MZ;; wasmgc) suf=.wasm; n=4; magic=asm;; esac; \
	  PATH="$(BUILD)/make-multitarget/poison-empty" "$(STAGE1_GHC_BIN)" --make --target=$$t -hidir hi-$$t -odir od-$$t Main.hs || { echo "goal0037: --make $$t failed" >&2; exit 1; }; \
	  test -f hi-$$t/Lib.hi -a -f hi-$$t/Main.hi || { echo "goal0037: --make $$t lacks per-module .hi files" >&2; exit 1; }; \
	  grep -qx 'module: Lib' hi-$$t/Lib.hi && grep -qx 'binders: answer' hi-$$t/Lib.hi || { echo "goal0037: --make $$t Lib.hi content wrong" >&2; exit 1; }; \
	  grep -qx 'module: Main' hi-$$t/Main.hi && grep -qx 'binders: entry' hi-$$t/Main.hi || { echo "goal0037: --make $$t Main.hi content wrong" >&2; exit 1; }; \
	  test -s od-$$t/entry$$suf || { echo "goal0037: --make $$t artifact missing in -odir" >&2; exit 1; }; \
	  head -c $$n od-$$t/entry$$suf | grep -q "$$magic" || { echo "goal0037: --make $$t artifact lacks magic" >&2; exit 1; }; \
	done
	@java -jar "$(BUILD)/make-multitarget/od-jvm/entry.jar" > "$(BUILD)/make-multitarget/run.out" 2>/dev/null || { echo "goal0037: make-multitarget jvm jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/make-multitarget/run.out" || { echo "goal0037: make-multitarget jar output != 42" >&2; exit 1; }
	@cd "$(BUILD)/make-multitarget" && PATH="$(BUILD)/make-multitarget/poison-empty" "$(STAGE1_GHC_BIN)" --make --target=jvm -hidirhi-att -odirod-att Main.hs || { echo "goal0037: attached -hidir/-odir forms refused" >&2; exit 1; }
	@test -f "$(BUILD)/make-multitarget/hi-att/Lib.hi" -a -f "$(BUILD)/make-multitarget/hi-att/Main.hi" || { echo "goal0037: attached forms lack per-module .hi files" >&2; exit 1; }
	@cmp "$(BUILD)/make-multitarget/od-jvm/entry.jar" "$(BUILD)/make-multitarget/od-att/entry.jar" || { echo "goal0037: attached-form jar differs from pair-form jar" >&2; exit 1; }
	@rm -rf "$(BUILD)/make-multitarget/od-bogus" "$(BUILD)/make-multitarget/hi-bogus"
	@cd "$(BUILD)/make-multitarget" && PATH="$(BUILD)/make-multitarget/poison-empty" "$(STAGE1_GHC_BIN)" --make --target=bogus -hidir hi-bogus -odir od-bogus Main.hs 2>/dev/null && { echo "goal0037: bogus --make target accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/make-multitarget/od-bogus/entry.jar" -a ! -e "$(BUILD)/make-multitarget/hi-bogus/Main.hi" || { echo "goal0037: bogus --make target left artifacts" >&2; exit 1; }
	@printf 'module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n' > "$(BUILD)/make-multitarget/NoImp.hs"
	@cd "$(BUILD)/make-multitarget" && PATH="$(BUILD)/make-multitarget/poison-empty" "$(STAGE1_GHC_BIN)" --make --target=jvm -hidir hi-bogus -odir od-bogus NoImp.hs 2>/dev/null && { echo "goal0037: --make missing import accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/make-multitarget/od-bogus/entry.jar" || { echo "goal0037: --make missing import left artifact" >&2; exit 1; }

# W277-s5a: -j<N> parallel scheduling + -ddump-hi/--show-iface parity
# on both compile doors (poisoned PATH: in-process only, no Python,
# no legacy builder, no ghc/javac subprocess; java solely runs the jar).
# Jars are byte-identical for -j1/-j2/-j4/bare -j; -ddump-hi writes
# GHCD-HI 1 text to stderr; --show-iface round-trips a -hidir file
# and refuses a tampered abi-hash.
parallel-dump-hi-check: stage1 ## Smoke -j<N> determinism, -ddump-hi stderr dump, --show-iface round-trip + tamper refusal.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for parallel-dump-hi-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/par-dump-hi/poison-empty"
	@printf 'module Lib where\nanswer = 40 + 2\n' > "$(BUILD)/par-dump-hi/Lib.hs"
	@printf 'module Main where\nimport Lib\nentry = Lib.answer\n' > "$(BUILD)/par-dump-hi/Main.hs"
	@cd "$(BUILD)/par-dump-hi" && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make -j2 --target=jvm -hidir hi -odir od Main.hs || { echo "goal0037: --make -j2 failed" >&2; exit 1; }
	@test -f "$(BUILD)/par-dump-hi/hi/Lib.hi" -a -f "$(BUILD)/par-dump-hi/hi/Main.hi" || { echo "goal0037: -j2 --make lacks per-module .hi files" >&2; exit 1; }
	@java -jar "$(BUILD)/par-dump-hi/od/entry.jar" > "$(BUILD)/par-dump-hi/run.out" 2>/dev/null || { echo "goal0037: -j2 jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/par-dump-hi/run.out" || { echo "goal0037: -j2 jar output != 42" >&2; exit 1; }
	@cd "$(BUILD)/par-dump-hi" && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make -j1 --target=jvm -o one.jar Main.hs && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make -j4 --target=jvm -o four.jar Main.hs && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make -j --target=jvm -o auto.jar Main.hs || { echo "goal0037: -j1/-j4/bare -j --make failed" >&2; exit 1; }
	@cmp "$(BUILD)/par-dump-hi/one.jar" "$(BUILD)/par-dump-hi/od/entry.jar" && cmp "$(BUILD)/par-dump-hi/one.jar" "$(BUILD)/par-dump-hi/four.jar" && cmp "$(BUILD)/par-dump-hi/one.jar" "$(BUILD)/par-dump-hi/auto.jar" || { echo "goal0037: -j jars differ (nondeterministic scheduling)" >&2; exit 1; }
	@cd "$(BUILD)/par-dump-hi" && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make -j2 -ddump-hi --target=jvm -hidir hi -o dd.jar Main.hs 2> dd.err || { echo "goal0037: --make -ddump-hi failed" >&2; exit 1; }
	@grep -qx 'GHCD-HI 1' "$(BUILD)/par-dump-hi/dd.err" && grep -qx 'module: Lib' "$(BUILD)/par-dump-hi/dd.err" && grep -qx 'module: Main' "$(BUILD)/par-dump-hi/dd.err" || { echo "goal0037: -ddump-hi stderr lacks per-module GHCD-HI text" >&2; exit 1; }
	@cmp "$(BUILD)/par-dump-hi/one.jar" "$(BUILD)/par-dump-hi/dd.jar" || { echo "goal0037: -ddump-hi jar differs" >&2; exit 1; }
	@cd "$(BUILD)/par-dump-hi" && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --target=jvm -j2 -ddump-hi -hidir hix -o tx.jar Main.hs Lib.hs 2> tx.err || { echo "goal0037: --target -j2 -ddump-hi failed" >&2; exit 1; }
	@grep -qx 'GHCD-HI 1' "$(BUILD)/par-dump-hi/tx.err" && grep -qx 'module: Main' "$(BUILD)/par-dump-hi/tx.err" || { echo "goal0037: --target -ddump-hi stderr lacks GHCD-HI text" >&2; exit 1; }
	@"$(STAGE1_GHC_BIN)" --show-iface "$(BUILD)/par-dump-hi/hi/Lib.hi" > "$(BUILD)/par-dump-hi/shown.txt" || { echo "goal0037: --show-iface refused a valid .hi" >&2; exit 1; }
	@cmp "$(BUILD)/par-dump-hi/hi/Lib.hi" "$(BUILD)/par-dump-hi/shown.txt" || { echo "goal0037: --show-iface output differs from .hi file" >&2; exit 1; }
	@sed 's/^abi-hash: .*/abi-hash: 0000000000000000000000000000000000000000000000000000000000000000/' "$(BUILD)/par-dump-hi/hi/Lib.hi" > "$(BUILD)/par-dump-hi/bad.hi"
	@"$(STAGE1_GHC_BIN)" --show-iface "$(BUILD)/par-dump-hi/bad.hi" > "$(BUILD)/par-dump-hi/bad.out" 2>/dev/null && { echo "goal0037: --show-iface accepted tampered abi-hash" >&2; exit 1; } || true
	@test ! -s "$(BUILD)/par-dump-hi/bad.out" || { echo "goal0037: tampered --show-iface wrote stdout" >&2; exit 1; }
	@"$(STAGE1_GHC_BIN)" --show-iface "$(BUILD)/par-dump-hi/no-such.hi" 2>/dev/null && { echo "goal0037: --show-iface accepted missing file" >&2; exit 1; } || true
	@for j in -j0 -j65 -jx; do rm -f "$(BUILD)/par-dump-hi/neg.jar"; cd "$(BUILD)/par-dump-hi" && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make $$j --target=jvm -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: --make $$j accepted" >&2; exit 1; } || true; test ! -e "$(BUILD)/par-dump-hi/neg.jar" || { echo "goal0037: --make $$j left artifact" >&2; exit 1; }; done
	@rm -f "$(BUILD)/par-dump-hi/neg.jar"
	@cd "$(BUILD)/par-dump-hi" && PATH="$(BUILD)/par-dump-hi/poison-empty" "$(STAGE1_GHC_BIN)" --make -j2 --target=bogus -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: --make -j2 bogus target accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/par-dump-hi/neg.jar" || { echo "goal0037: --make -j2 bogus target left artifact" >&2; exit 1; }

# W278-s7a: -dynamic-too/-haddock-opts/-j<N> parity + --show-iface on
# both compile doors (poisoned PATH: in-process only). -dynamic-too
# writes a byte-identical <artifact>.dyn companion beside a file
# primary and refuses the stdout channel; -haddock-opts records
# validated operands without changing artifacts.
dynamic-haddock-check: stage1 ## Smoke -dynamic-too companion, -haddock-opts recording, --show-iface=FILE.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for dynamic-haddock-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/dyn-haddock/poison-empty"
	@printf 'module Lib where\nanswer = 40 + 2\n' > "$(BUILD)/dyn-haddock/Lib.hs"
	@printf 'module Main where\nimport Lib\nentry = Lib.answer\n' > "$(BUILD)/dyn-haddock/Main.hs"
	@cd "$(BUILD)/dyn-haddock" && PATH="$(BUILD)/dyn-haddock/poison-empty" "$(STAGE1_GHC_BIN)" --make -j2 -dynamic-too -haddock-opts --show-interface -haddock-opts=--lib --target=jvm -hidir hi -o dyn.jar Main.hs || { echo "goal0037: --make -dynamic-too/-haddock-opts/-j2 failed" >&2; exit 1; }
	@cmp "$(BUILD)/dyn-haddock/dyn.jar" "$(BUILD)/dyn-haddock/dyn.jar.dyn" || { echo "goal0037: .dyn companion differs from primary" >&2; exit 1; }
	@java -jar "$(BUILD)/dyn-haddock/dyn.jar" > "$(BUILD)/dyn-haddock/run.out" 2>/dev/null || { echo "goal0037: dyn jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/dyn-haddock/run.out" || { echo "goal0037: dyn jar output != 42" >&2; exit 1; }
	@cd "$(BUILD)/dyn-haddock" && PATH="$(BUILD)/dyn-haddock/poison-empty" "$(STAGE1_GHC_BIN)" --make -j1 --target=jvm -o plain.jar Main.hs && cmp dyn.jar plain.jar || { echo "goal0037: plain jar differs (flags changed artifact)" >&2; exit 1; }
	@test ! -e "$(BUILD)/dyn-haddock/plain.jar.dyn" || { echo "goal0037: .dyn written without -dynamic-too" >&2; exit 1; }
	@cd "$(BUILD)/dyn-haddock" && PATH="$(BUILD)/dyn-haddock/poison-empty" "$(STAGE1_GHC_BIN)" --target=jvm -j2 -dynamic-too -haddock-opts x -odir od Main.hs Lib.hs && cmp od/entry.jar od/entry.jar.dyn || { echo "goal0037: --target -dynamic-too failed" >&2; exit 1; }
	@"$(STAGE1_GHC_BIN)" --show-iface="$(BUILD)/dyn-haddock/hi/Lib.hi" > "$(BUILD)/dyn-haddock/shown.txt" && cmp "$(BUILD)/dyn-haddock/hi/Lib.hi" "$(BUILD)/dyn-haddock/shown.txt" || { echo "goal0037: --show-iface=FILE round-trip failed" >&2; exit 1; }
	@cd "$(BUILD)/dyn-haddock" && PATH="$(BUILD)/dyn-haddock/poison-empty" "$(STAGE1_GHC_BIN)" --make -dynamic-too --target=jvm Main.hs > dyn.stdout 2>/dev/null && { echo "goal0037: -dynamic-too stdout accepted" >&2; exit 1; } || true
	@test ! -s "$(BUILD)/dyn-haddock/dyn.stdout" || { echo "goal0037: -dynamic-too stdout refusal wrote bytes" >&2; exit 1; }
	@rm -f "$(BUILD)/dyn-haddock/neg.jar"
	@for bad in "-dynamic-too=x" "-haddock-opts="; do cd "$(BUILD)/dyn-haddock" && PATH="$(BUILD)/dyn-haddock/poison-empty" "$(STAGE1_GHC_BIN)" --make $$bad --target=jvm -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: --make $$bad accepted" >&2; exit 1; } || true; test ! -e "$(BUILD)/dyn-haddock/neg.jar" || { echo "goal0037: --make $$bad left artifact" >&2; exit 1; }; done
	@cd "$(BUILD)/dyn-haddock" && PATH="$(BUILD)/dyn-haddock/poison-empty" "$(STAGE1_GHC_BIN)" --make -haddock-opts 2>/dev/null && { echo "goal0037: dangling -haddock-opts accepted" >&2; exit 1; } || true

# W279-s7a: stage2 self-host repeated --target accumulation: ONE
# --make invocation builds the LibA<-LibB library chain (-c) and the
# Main binary for jvm/llvm/clr/wasmgc (poisoned PATH: in-process only,
# no Python/legacy-builder/subprocess; java solely runs the jvm jar).
stage2-multitarget-chain-check: stage2 ## Smoke stage2 --make repeated --target library+binary chain across jvm/llvm/clr/wasmgc.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for stage2-multitarget-chain-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/stage2-multi/poison-empty"
	@printf 'module LibA where\nbaseVal = 40 + 2\n' > "$(BUILD)/stage2-multi/LibA.hs"
	@printf 'module LibB where\nimport LibA\nmidVal = LibA.baseVal\n' > "$(BUILD)/stage2-multi/LibB.hs"
	@printf 'module Main where\nimport LibB\nentry = LibB.midVal\n' > "$(BUILD)/stage2-multi/Main.hs"
	@cd "$(BUILD)/stage2-multi" && for t in jvm llvm clr wasmgc; do \
	  case $$t in jvm) suf=.jar; n=2; magic=PK;; llvm) suf=.bc; n=2; magic=BC;; clr) suf=.dll; n=2; magic=MZ;; wasmgc) suf=.wasm; n=4; magic=asm;; esac; \
	  PATH="$(BUILD)/stage2-multi/poison-empty" "$(STAGE2_GHC_BIN)" --make -c --target=jvm --target=llvm --target=clr --target=wasmgc -hidir hi-lib -odir od-lib LibB.hs || { echo "goal0037: stage2 --make -c multi failed" >&2; exit 1; }; \
	  test -s od-lib/LibB$$suf || { echo "goal0037: stage2 library $$t artifact missing" >&2; exit 1; }; \
	  head -c $$n od-lib/LibB$$suf | grep -q "$$magic" || { echo "goal0037: stage2 library $$t artifact lacks magic" >&2; exit 1; }; \
	done
	@test -f "$(BUILD)/stage2-multi/hi-lib/LibA.hi" -a -f "$(BUILD)/stage2-multi/hi-lib/LibB.hi" || { echo "goal0037: stage2 library .hi files missing" >&2; exit 1; }
	@cd "$(BUILD)/stage2-multi" && PATH="$(BUILD)/stage2-multi/poison-empty" "$(STAGE2_GHC_BIN)" --make --target=jvm --target=llvm --target=clr --target=wasmgc -hidir hi-bin -odir od-bin Main.hs || { echo "goal0037: stage2 --make multi binary failed" >&2; exit 1; }
	@for t in jvm llvm clr wasmgc; do \
	  case $$t in jvm) suf=.jar; n=2; magic=PK;; llvm) suf=.bc; n=2; magic=BC;; clr) suf=.dll; n=2; magic=MZ;; wasmgc) suf=.wasm; n=4; magic=asm;; esac; \
	  test -s "$(BUILD)/stage2-multi/od-bin/entry$$suf" || { echo "goal0037: stage2 binary $$t artifact missing" >&2; exit 1; }; \
	  head -c $$n "$(BUILD)/stage2-multi/od-bin/entry$$suf" | grep -q "$$magic" || { echo "goal0037: stage2 binary $$t artifact lacks magic" >&2; exit 1; }; \
	done
	@test -f "$(BUILD)/stage2-multi/hi-bin/LibA.hi" -a -f "$(BUILD)/stage2-multi/hi-bin/LibB.hi" -a -f "$(BUILD)/stage2-multi/hi-bin/Main.hi" || { echo "goal0037: stage2 binary .hi files missing" >&2; exit 1; }
	@java -jar "$(BUILD)/stage2-multi/od-bin/entry.jar" > "$(BUILD)/stage2-multi/run.out" 2>/dev/null || { echo "goal0037: stage2 multi jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/stage2-multi/run.out" || { echo "goal0037: stage2 multi jar output != 42" >&2; exit 1; }
	@cd "$(BUILD)/stage2-multi" && PATH="$(BUILD)/stage2-multi/poison-empty" "$(STAGE2_GHC_BIN)" --make --target=jvm -o single.jar Main.hs && cmp od-bin/entry.jar single.jar || { echo "goal0037: stage2 multi-target jvm jar differs from single-target" >&2; exit 1; }
	@rm -f "$(BUILD)/stage2-multi/neg.jar"
	@cd "$(BUILD)/stage2-multi" && PATH="$(BUILD)/stage2-multi/poison-empty" "$(STAGE2_GHC_BIN)" --make --target=jvm --target=bogus -odir od-neg Main.hs 2>/dev/null && { echo "goal0037: bogus repeated target accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/stage2-multi/od-neg/entry.jar" || { echo "goal0037: bogus repeated target left artifact" >&2; exit 1; }
	@cd "$(BUILD)/stage2-multi" && PATH="$(BUILD)/stage2-multi/poison-empty" "$(STAGE2_GHC_BIN)" --make --target=all --target=jvm -odir od-neg Main.hs 2>/dev/null && { echo "goal0037: --target=all mixed accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/stage2-multi/od-neg/entry.jar" || { echo "goal0037: --target=all mixed left artifact" >&2; exit 1; }
	@printf 'module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n' > "$(BUILD)/stage2-multi/NoImp.hs"
	@cd "$(BUILD)/stage2-multi" && PATH="$(BUILD)/stage2-multi/poison-empty" "$(STAGE2_GHC_BIN)" --make --target=jvm --target=llvm --target=clr --target=wasmgc -odir od-neg NoImp.hs 2>/dev/null && { echo "goal0037: multi-target missing import accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/stage2-multi/od-neg/entry.jar" || { echo "goal0037: multi-target missing import left artifact" >&2; exit 1; }

# W280-s7a: -ddump-stg-final/-ddump-mstg/--show-iface parity on the
# stage2 multi-package --make door (poisoned PATH: in-process only,
# no Python/legacy-builder/subprocess; java solely runs the jvm jar).
# -ddump-stg-final is the pinned frontend's own Final STG dump (real
# frontend flags, stderr or dump file, once per module);
# -ddump-mstg is this driver's post-compile text .mstg on stderr.
# Neither dump changes artifact bytes; the standalone
# -ddump-stg-final door is dump-only (empty stdout, no artifact).
dump-stg-mstg-check: stage2 ## Smoke stage2 -ddump-stg-final/-ddump-mstg stderr dumps + --show-iface round-trip.
	@command -v java >/dev/null 2>&1 || { echo "goal0037: no java found for dump-stg-mstg-check" >&2; exit 1; }
	@mkdir -p "$(BUILD)/dump-stg-mstg/poison-empty"
	@printf 'module LibA where\nbaseVal :: Int\nbaseVal = 40\n' > "$(BUILD)/dump-stg-mstg/LibA.hs"
	@printf 'module LibB where\nimport LibA\nmidVal :: Int\nmidVal = LibA.baseVal + 2\n' > "$(BUILD)/dump-stg-mstg/LibB.hs"
	@printf 'module Main where\nimport LibB\nentry :: Int\nentry = LibB.midVal\nmain :: IO ()\nmain = putStrLn (show entry)\n' > "$(BUILD)/dump-stg-mstg/Main.hs"
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make -j2 -ddump-stg-final -ddump-mstg --target=jvm --target=llvm -hidir hi -odir od Main.hs 2> dump.err || { echo "goal0037: stage2 --make dumps failed" >&2; exit 1; }
	@grep -q 'Final STG:' "$(BUILD)/dump-stg-mstg/dump.err" && grep -q 'midVal' "$(BUILD)/dump-stg-mstg/dump.err" && grep -q 'entry' "$(BUILD)/dump-stg-mstg/dump.err" || { echo "goal0037: stage2 dumps lack Final STG/binders" >&2; exit 1; }
	@test "$$(grep -c 'Final STG:' "$(BUILD)/dump-stg-mstg/dump.err")" = 3 || { echo "goal0037: stage2 Final STG count != 3 modules" >&2; exit 1; }
	@! grep -q 'STG FINAL' "$(BUILD)/dump-stg-mstg/dump.err" || { echo "goal0037: stage2 dumps carry fake STG FINAL header" >&2; exit 1; }
	@test -s "$(BUILD)/dump-stg-mstg/od/entry.jar" -a -s "$(BUILD)/dump-stg-mstg/od/entry.bc" || { echo "goal0037: stage2 dump artifacts missing" >&2; exit 1; }
	@test -f "$(BUILD)/dump-stg-mstg/hi/LibA.hi" -a -f "$(BUILD)/dump-stg-mstg/hi/LibB.hi" -a -f "$(BUILD)/dump-stg-mstg/hi/Main.hi" || { echo "goal0037: stage2 dump .hi files missing" >&2; exit 1; }
	@java -jar "$(BUILD)/dump-stg-mstg/od/entry.jar" > "$(BUILD)/dump-stg-mstg/run.out" 2>/dev/null || { echo "goal0037: stage2 dump jar failed to run" >&2; exit 1; }
	@grep -qx 42 "$(BUILD)/dump-stg-mstg/run.out" || { echo "goal0037: stage2 dump jar output != 42" >&2; exit 1; }
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make --target=jvm -o plain.jar Main.hs 2>/dev/null && cmp od/entry.jar plain.jar || { echo "goal0037: dumps changed artifact bytes" >&2; exit 1; }
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make -c -ddump-stg-final --target=jvm --target=llvm --target=clr --target=wasmgc -hidir hi-lib -odir od-lib LibB.hs 2> lib.err || { echo "goal0037: stage2 --make -c dumps failed" >&2; exit 1; }
	@grep -q 'Final STG:' "$(BUILD)/dump-stg-mstg/lib.err" && test "$$(grep -c 'Final STG:' "$(BUILD)/dump-stg-mstg/lib.err")" = 2 && test -s "$(BUILD)/dump-stg-mstg/od-lib/LibB.jar" -a -s "$(BUILD)/dump-stg-mstg/od-lib/LibB.wasm" || { echo "goal0037: stage2 -c dump library artifacts missing" >&2; exit 1; }
	@"$(STAGE2_GHC_BIN)" -ddump-mstg "$(BUILD)/dump-stg-mstg/Main.hs" "$(BUILD)/dump-stg-mstg/LibB.hs" "$(BUILD)/dump-stg-mstg/LibA.hs" > "$(BUILD)/dump-stg-mstg/mstg.out" || { echo "goal0037: -ddump-mstg standalone failed" >&2; exit 1; }
	@"$(STAGE2_GHC_BIN)" -ddump-stg-final "$(BUILD)/dump-stg-mstg/Main.hs" "$(BUILD)/dump-stg-mstg/LibB.hs" "$(BUILD)/dump-stg-mstg/LibA.hs" > "$(BUILD)/dump-stg-mstg/stg.out" 2> "$(BUILD)/dump-stg-mstg/stg.err" || { echo "goal0037: -ddump-stg-final standalone failed" >&2; exit 1; }
	@test ! -s "$(BUILD)/dump-stg-mstg/stg.out" || { echo "goal0037: -ddump-stg-final standalone wrote stdout (want dump-only)" >&2; exit 1; }
	@grep -q 'Final STG:' "$(BUILD)/dump-stg-mstg/stg.err" && grep -q 'midVal' "$(BUILD)/dump-stg-mstg/stg.err" && test "$$(grep -c 'Final STG:' "$(BUILD)/dump-stg-mstg/stg.err")" = 3 || { echo "goal0037: standalone Final STG missing/count != 3" >&2; exit 1; }
	@! grep -q 'STG FINAL' "$(BUILD)/dump-stg-mstg/stg.err" || { echo "goal0037: standalone carries fake STG FINAL header" >&2; exit 1; }
	@grep -s -q 'midVal' "$(BUILD)/dump-stg-mstg/mstg.out" || { echo "goal0037: -ddump-mstg standalone stdout lacks binders" >&2; exit 1; }
	@"$(STAGE2_GHC_BIN)" --show-iface "$(BUILD)/dump-stg-mstg/hi/LibB.hi" > "$(BUILD)/dump-stg-mstg/shown.txt" && cmp "$(BUILD)/dump-stg-mstg/hi/LibB.hi" "$(BUILD)/dump-stg-mstg/shown.txt" || { echo "goal0037: --show-iface round-trip failed" >&2; exit 1; }
	@"$(STAGE2_GHC_BIN)" --show-iface="$(BUILD)/dump-stg-mstg/hi/Main.hi" > "$(BUILD)/dump-stg-mstg/shown2.txt" && cmp "$(BUILD)/dump-stg-mstg/hi/Main.hi" "$(BUILD)/dump-stg-mstg/shown2.txt" || { echo "goal0037: --show-iface= round-trip failed" >&2; exit 1; }
	@rm -f "$(BUILD)/dump-stg-mstg/neg.jar"
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make -ddump-stg-final=x --target=jvm -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: -ddump-stg-final=x accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/dump-stg-mstg/neg.jar" || { echo "goal0037: -ddump-stg-final=x left artifact" >&2; exit 1; }
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --target=jvm -ddump-mstg= -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: -ddump-mstg= accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/dump-stg-mstg/neg.jar" || { echo "goal0037: -ddump-mstg= left artifact" >&2; exit 1; }
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make -ddump-stg --target=jvm -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: -ddump-stg accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/dump-stg-mstg/neg.jar" || { echo "goal0037: -ddump-stg left artifact" >&2; exit 1; }
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make -ddump-stg-finalx --target=jvm -o neg.jar Main.hs 2>/dev/null && { echo "goal0037: -ddump-stg-finalx accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/dump-stg-mstg/neg.jar" || { echo "goal0037: -ddump-stg-finalx left artifact" >&2; exit 1; }
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" -ddump-stg-final --to-target=jvm Main.hs > neg.out 2>/dev/null && { echo "goal0037: standalone -ddump-stg-final with --to-target accepted" >&2; exit 1; } || true
	@test ! -s "$(BUILD)/dump-stg-mstg/neg.out" || { echo "goal0037: standalone --to-target refusal wrote stdout" >&2; exit 1; }
	@"$(STAGE2_GHC_BIN)" --show-iface "$(BUILD)/dump-stg-mstg/no-such.hi" 2>/dev/null && { echo "goal0037: --show-iface accepted missing file" >&2; exit 1; } || true
	@printf 'module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n' > "$(BUILD)/dump-stg-mstg/NoImp.hs"
	@cd "$(BUILD)/dump-stg-mstg" && PATH="$(BUILD)/dump-stg-mstg/poison-empty" "$(STAGE2_GHC_BIN)" --make -ddump-stg-final --target=jvm -o neg.jar NoImp.hs 2>/dev/null && { echo "goal0037: dumps missing import accepted" >&2; exit 1; } || true
	@test ! -e "$(BUILD)/dump-stg-mstg/neg.jar" || { echo "goal0037: dumps missing import left artifact" >&2; exit 1; }

self-check: stage2 ## Run the stage-2 resident acceptance probes.
	@"$(STAGE2_BIN)" --health
	@"$(STAGE2_GHC_BIN)" --backend bogus 2>/dev/null && { echo "goal0037: bogus backend accepted" >&2; exit 1; } || true

clean: ## Remove Goal 0037 stage outputs (under ignored .build/).
	@rm -rf "$(BUILD)"

.PHONY: library-checks
library-checks: ## Test production JVM lowering and entryless library targets
	@PINNED_GHC="$(GHC)" timeout 1800 python3 -B "$(ROOT)/scripts/check_goal0037_libraries.py" $(CHECKS)
