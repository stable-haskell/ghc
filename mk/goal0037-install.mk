# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
#
# Goal 0037 production install of the already-built unified exe:ghc:
#
#   make -f mk/goal0037-install.mk install-unified PREFIX=/abs/path
#   make -n -f mk/goal0037-install.mk install-unified PREFIX=/abs/path
#       (dry-run: prints the single installer command, runs nothing)
#
# This file is a thin, safe front end only: it exports the make
# variables below and invokes scripts/install_unified.sh (Bash; no
# Python). Values reach the script through the environment, so spaces
# are preserved and no shell ever re-expands them (quote PREFIX when
# it contains spaces). All validation, staging, atomic publish, and
# rollback logic lives in that script; see its header. In short:
#
#   EXE_GHC / GHC_JVM_EXE_GHC            built exe:ghc (see script)
#   GHC_LIBDIR / GHC_JVM_GHC_LIBDIR      pinned GHC libdir
#   GHC_JVM_PRODUCTION_BOOT_JAR          boot jar (else built)
#   GHC_JVM_RTS_CLASSES, GHC_JVM_BCPROV_JAR, GHC_JVM_NATIVE_DIR,
#   GHC_JVM_LICENSES_DIR                 production assets: all or none
#   BUILD_ROOT                           asset staging root
#
# Installed layout (exact; enforced by the script):
#   PREFIX/bin/ghc                                  (byte copy of exe)
#   PREFIX/libexec/ghc-jvm/lib -> pinned GHC libdir (symlink allowed)
#   PREFIX/libexec/ghc-jvm/boot.jar
#   PREFIX/libexec/ghc-jvm/rts-classes/
#   PREFIX/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar
#   PREFIX/libexec/ghc-jvm/nativedir/
#   PREFIX/libexec/ghc-jvm/licenses/
# Nothing outside the owned paths above is deleted or overwritten;
# collisions refuse the install with every original byte retained.
# This file builds no compiler; it only installs validated inputs.

ROOT := $(abspath $(dir $(lastword $(MAKEFILE_LIST)))/..)

# Exported, never interpolated into the recipe: the values travel in
# the environment of the script process exactly as make holds them.
export PREFIX EXE_GHC GHC_JVM_EXE_GHC GHC_LIBDIR GHC_JVM_GHC_LIBDIR
export GHC_JVM_PRODUCTION_BOOT_JAR
export GHC_JVM_RTS_CLASSES GHC_JVM_BCPROV_JAR GHC_JVM_NATIVE_DIR
export GHC_JVM_LICENSES_DIR BUILD_ROOT
# Passthroughs consumed by scripts/production_boot_jar.sh.
export GHC_JVM_BOOT_DOCS_DIR GHC_JVM_PANIC_DOC GHC_JVM_SANDBOX_PROFILE
export PRODUCTION_BOOT_TIMEOUT

.DEFAULT_GOAL := install-unified

.PHONY: install-unified
install-unified: ## Install the built unified ghc plus production assets under PREFIX.
	@bash "$(ROOT)/scripts/install_unified.sh"
