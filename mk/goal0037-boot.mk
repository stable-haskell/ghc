# SPDX-License-Identifier: Apache-2.0
# Goal 0037 production boot jar: fresh boot docs -> production_boot_jar.sh.
#
# Included from the root Makefile (integrator owns that line); also usable
# standalone: make -f mk/goal0037-boot.mk production-boot-jar
#
# The stage1 exe:ghc is a prebuilt input by path (GHC_JVM_EXE_GHC, required):
# building it is a separate heavy job (mk/goal0037-stage12.mk stage1) and
# this target never recurses into make. Docs are captured fresh in a
# mktemp dir via scripts/production_boot_docs.sh --out <tmp>/out (contract:
# <tmp>/out/docs/ holds the 207 boot docs, <tmp>/out/GHC.Internal.Prim.
# Panic.jstg.json is the sibling Panic doc), passed explicitly to
# scripts/production_boot_jar.sh, and the tempdir is removed on exit
# (guarded: only a mktemp-created */goal0037-boot.* basename is ever
# deleted).
#
# Optional PRODUCTION_BOOT_CAPTURE=<new-absolute-dir> (default empty =
# the ephemeral behaviour above): when set, the fresh docs are captured
# directly at that path by the one production_boot_docs.sh invocation
# (that script stages atomically and itself refuses pre-existing
# output; this target additionally refuses any existing file, directory
# or symlink at the capture path, including a broken symlink, before
# creating anything or invoking either script), production_boot_jar.sh
# consumes $PRODUCTION_BOOT_CAPTURE/docs and the sibling Panic doc from
# that same invocation (no second capture, no copy), and the capture
# is retained afterwards for Pixel consumers -- including when the jar
# step fails, so failed production evidence stays in place for
# diagnosis. No tempdir is created in capture mode; the exit trap only
# ever removes a goal0037-boot.* mktemp dir created by this recipe.
# Only the final jar is exposed: PRODUCTION_BOOT_OUT, or
# $(BUILD_ROOT)/production-boot/boot.jar by default. No parse-time shell
# runs, so `make -n` writes nothing.
#
# production_boot_jar.sh publishes a detached '<jar>.producer-sha256'
# sidecar by default. PRODUCTION_BOOT_NO_PRODUCER_SIDECAR=1 (empty or 1
# only) forwards its --no-producer-sha256 opt-out; the root Makefile's
# prepare-boot-archive-data CAND route sets it because that route emits
# producer-evidence.txt under a strict output allowlist instead.
#
# User-supplied paths are never interpolated into shell commands. Every
# path variable is bound only as a target-specific export for
# production-boot-jar (the repo `target: export VAR := $(VAR)` idiom) and
# the recipe references the exported values solely through quoted shell
# variables, so spaces and literal shell metacharacters in a path are
# data, never syntax. In particular this file defines no global default
# for, and does not globally export, any GHC_JVM* variable or
# GHC_PINNED_SRC: when included from the root Makefile those names keep
# whatever origin the includer gave them, and the pinned defaults below
# live only in private capture variables feeding the target-specific
# exports. GHC_JVM_GHC_LIBDIR defaults to the pinned oracle libdir (its
# package root carries the sibling stage2/ tree and
# lib/<host>/rts-1.0.3/include) and GHC_PINNED_SRC to the pinned source
# tree, each only when the variable is wholly undefined (an explicitly
# empty value stays empty and fails closed in the recipe, as before);
# GHC_JVM_SANDBOX_PROFILE is optional.

BOOT_MK_ROOT := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/..)
# Captures use $(value VAR): the raw value with no expansion of any
# references inside it, so a user path containing literal $(), ${},
# backticks or quotes survives capture byte-for-byte instead of being
# re-expanded (and corrupted) by make.
ifeq ($(origin BUILD_ROOT),undefined)
BOOT_BUILD_ROOT := $(BOOT_MK_ROOT)/.build
else
BOOT_BUILD_ROOT := $(value BUILD_ROOT)
endif
ifeq ($(origin PRODUCTION_BOOT_OUT),undefined)
_GOAL0037_BOOT_OUT := $(BOOT_BUILD_ROOT)/production-boot/boot.jar
PRODUCTION_BOOT_OUT ?= $(_GOAL0037_BOOT_OUT)
else
_GOAL0037_BOOT_OUT := $(value PRODUCTION_BOOT_OUT)
endif
ifeq ($(origin PRODUCTION_BOOT_DOCS_SH),undefined)
_GOAL0037_BOOT_DOCS_SH := $(BOOT_MK_ROOT)/scripts/production_boot_docs.sh
PRODUCTION_BOOT_DOCS_SH ?= $(_GOAL0037_BOOT_DOCS_SH)
else
_GOAL0037_BOOT_DOCS_SH := $(value PRODUCTION_BOOT_DOCS_SH)
endif
ifeq ($(origin PRODUCTION_BOOT_JAR_SH),undefined)
_GOAL0037_BOOT_JAR_SH := $(BOOT_MK_ROOT)/scripts/production_boot_jar.sh
PRODUCTION_BOOT_JAR_SH ?= $(_GOAL0037_BOOT_JAR_SH)
else
_GOAL0037_BOOT_JAR_SH := $(value PRODUCTION_BOOT_JAR_SH)
endif
ifeq ($(origin GHC_JVM_GHC_LIBDIR),undefined)
_GOAL0037_BOOT_LIBDIR := /nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib
else
_GOAL0037_BOOT_LIBDIR := $(value GHC_JVM_GHC_LIBDIR)
endif
ifeq ($(origin GHC_PINNED_SRC),undefined)
_GOAL0037_BOOT_SRC := /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source
else
_GOAL0037_BOOT_SRC := $(value GHC_PINNED_SRC)
endif
_GOAL0037_BOOT_EXE := $(value GHC_JVM_EXE_GHC)
_GOAL0037_BOOT_SANDBOX := $(value GHC_JVM_SANDBOX_PROFILE)
# Optional retention path for the fresh docs (default empty = ephemeral
# tempdir, unchanged). Captured literally like the paths above so spaces
# and shell metacharacters survive byte-for-byte.
_GOAL0037_BOOT_CAPTURE := $(value PRODUCTION_BOOT_CAPTURE)
_GOAL0037_BOOT_NO_SIDECAR := $(value PRODUCTION_BOOT_NO_PRODUCER_SIDECAR)

production-boot-jar: override export GHC_JVM_EXE_GHC := $(_GOAL0037_BOOT_EXE)
production-boot-jar: override export GHC_JVM_GHC_LIBDIR := $(_GOAL0037_BOOT_LIBDIR)
production-boot-jar: override export GHC_PINNED_SRC := $(_GOAL0037_BOOT_SRC)
production-boot-jar: override export GHC_JVM_SANDBOX_PROFILE := $(_GOAL0037_BOOT_SANDBOX)
production-boot-jar: override export PRODUCTION_BOOT_OUT := $(_GOAL0037_BOOT_OUT)
production-boot-jar: override export PRODUCTION_BOOT_DOCS_SH := $(_GOAL0037_BOOT_DOCS_SH)
production-boot-jar: override export PRODUCTION_BOOT_JAR_SH := $(_GOAL0037_BOOT_JAR_SH)
production-boot-jar: override export PRODUCTION_BOOT_CAPTURE := $(_GOAL0037_BOOT_CAPTURE)
production-boot-jar: override export PRODUCTION_BOOT_NO_PRODUCER_SIDECAR := $(_GOAL0037_BOOT_NO_SIDECAR)

.PHONY: production-boot-jar
production-boot-jar: ## Build the production boot jar from the already-built stage1 exe:ghc (GHC_JVM_EXE_GHC required; fresh docs in a tempdir cleaned up after, or retained at PRODUCTION_BOOT_CAPTURE when set).
	@set -eu; TMP=; DOCS_OUT=; \
	cleanup() { case "$${TMP##*/}" in goal0037-boot.*) if [ -n "$$TMP" ] && [ -d "$$TMP" ]; then rm -rf "$$TMP"; fi ;; esac; }; \
	trap cleanup 0; trap 'exit 1' 1 2 15; \
	case "$$PRODUCTION_BOOT_CAPTURE" in \
	"") ;; \
	/*) test ! -e "$$PRODUCTION_BOOT_CAPTURE" -a ! -L "$$PRODUCTION_BOOT_CAPTURE" || { echo "production-boot-jar: PRODUCTION_BOOT_CAPTURE already exists (file, directory or symlink, including broken); refusing before any work:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_CAPTURE" >&2; exit 1; }; \
	    test -d "$$(dirname "$$PRODUCTION_BOOT_CAPTURE")" || { echo "production-boot-jar: parent directory of PRODUCTION_BOOT_CAPTURE does not exist; refusing before any work:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_CAPTURE" >&2; exit 1; } ;; \
	*) echo "production-boot-jar: PRODUCTION_BOOT_CAPTURE must be an absolute path when set:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_CAPTURE" >&2; exit 1 ;; \
	esac; \
	test -n "$$GHC_JVM_EXE_GHC" || { echo "production-boot-jar: GHC_JVM_EXE_GHC is required (build stage1 first in a separate heavy job: make -f mk/goal0037-stage12.mk stage1, then pass its exe:ghc path)" >&2; exit 1; }; \
	test -f "$$GHC_JVM_EXE_GHC" -a -x "$$GHC_JVM_EXE_GHC" || { echo "production-boot-jar: GHC_JVM_EXE_GHC is not an executable file (already-built stage1 by path; no recursive build here):" >&2; printf '%s\n' "$$GHC_JVM_EXE_GHC" >&2; exit 1; }; \
	test -n "$$GHC_JVM_GHC_LIBDIR" || { echo "production-boot-jar: GHC_JVM_GHC_LIBDIR is empty" >&2; exit 1; }; \
	test -n "$$GHC_PINNED_SRC" || { echo "production-boot-jar: GHC_PINNED_SRC is empty" >&2; exit 1; }; \
	test -x "$$PRODUCTION_BOOT_DOCS_SH" || { echo "production-boot-jar: PRODUCTION_BOOT_DOCS_SH is missing or not executable:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_DOCS_SH" >&2; exit 1; }; \
	test -x "$$PRODUCTION_BOOT_JAR_SH" || { echo "production-boot-jar: PRODUCTION_BOOT_JAR_SH is missing or not executable:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_JAR_SH" >&2; exit 1; }; \
	test -n "$$PRODUCTION_BOOT_OUT" || { echo "production-boot-jar: PRODUCTION_BOOT_OUT is empty" >&2; exit 1; }; \
	case "$$PRODUCTION_BOOT_NO_PRODUCER_SIDECAR" in "") SIDECAR_ARG= ;; 1) SIDECAR_ARG="--no-producer-sha256" ;; *) echo "production-boot-jar: PRODUCTION_BOOT_NO_PRODUCER_SIDECAR must be empty or 1, got: $$PRODUCTION_BOOT_NO_PRODUCER_SIDECAR" >&2; exit 1 ;; esac; \
	test ! -e "$$PRODUCTION_BOOT_OUT" -a ! -L "$$PRODUCTION_BOOT_OUT" || { echo "production-boot-jar: output already exists; refusing to overwrite stale jar:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_OUT" >&2; exit 1; }; \
	if [ -n "$$PRODUCTION_BOOT_CAPTURE" ]; then \
		DOCS_OUT="$$PRODUCTION_BOOT_CAPTURE"; \
	else \
		TMPBASE="$${TMPDIR:-/tmp}"; \
		TMP=$$(mktemp -d "$$TMPBASE/goal0037-boot.XXXXXX") || { echo "production-boot-jar: mktemp failed" >&2; exit 1; }; \
		case "$${TMP##*/}" in goal0037-boot.*) ;; *) echo "production-boot-jar: mktemp returned a path whose basename is not a goal0037-boot tempdir; refusing to use it" >&2; exit 1 ;; esac; \
		test -n "$$TMP" -a -d "$$TMP" || { echo "production-boot-jar: mktemp returned invalid dir" >&2; exit 1; }; \
		DOCS_OUT="$$TMP/out"; \
	fi; \
	"$$PRODUCTION_BOOT_DOCS_SH" --out "$$DOCS_OUT" || { echo "production-boot-jar: production_boot_docs.sh failed" >&2; exit 1; }; \
	test -d "$$DOCS_OUT/docs" || { echo "production-boot-jar: docs script left no docs directory under its --out dir" >&2; exit 1; }; \
	test -f "$$DOCS_OUT/GHC.Internal.Prim.Panic.jstg.json" || { echo "production-boot-jar: docs script left no sibling Panic doc" >&2; exit 1; }; \
	OUT_DIR=$$(dirname "$$PRODUCTION_BOOT_OUT"); \
	mkdir -p "$$OUT_DIR"; \
	GHC_JVM_BOOT_DOCS_DIR="$$DOCS_OUT/docs" GHC_JVM_PANIC_DOC="$$DOCS_OUT/GHC.Internal.Prim.Panic.jstg.json" "$$PRODUCTION_BOOT_JAR_SH" --out "$$PRODUCTION_BOOT_OUT" $$SIDECAR_ARG || { echo "production-boot-jar: production_boot_jar.sh failed" >&2; exit 1; }; \
	test -s "$$PRODUCTION_BOOT_OUT" || { echo "production-boot-jar: jar script left no output at:" >&2; printf '%s\n' "$$PRODUCTION_BOOT_OUT" >&2; exit 1; }; \
	printf 'production-boot-jar: %s\n' "$$PRODUCTION_BOOT_OUT"
