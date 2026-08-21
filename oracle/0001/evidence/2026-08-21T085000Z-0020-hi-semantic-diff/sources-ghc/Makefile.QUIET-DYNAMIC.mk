-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- Makefile lines 88-99
-- QUIET ?= 0; DYNAMIC ?= 0
# Enable dynamic runtime/linking support when DYNAMIC=1 is passed on the make
# command line. This selects the cabal.project.stage2.dynamic project file
# (shared libraries, dynamic executables, dynamic RTS) instead of
# cabal.project.stage2.static, and enables the dynamic-only dist steps below.
# The default remains static to keep rebuild cost low.
DYNAMIC ?= 0

# Suffix selecting the static/dynamic stage2 project file (see CABAL_PROJECT_FILE).
DYNAMIC_SUFFIX := $(if $(filter 1,$(DYNAMIC)),dynamic,static)

# Quiet mode: suppress output unless error (QUIET=1)
QUIET ?= 0
