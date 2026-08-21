-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- Makefile lines 589-602
-- stage1: GHC0 builds stage1; --with-build-compiler=GHC0
STAGE1_CABAL_BUILD = \
	$(CABAL_BUILD) \
	--with-compiler=$(GHC0) \
	--with-build-compiler=$(GHC0) \
	--ghc-options "-ghcversion-file=$(call NORMALIZE_FP,$(CURDIR)/rts/include/ghcversion.h)"

stage1: STAGE=stage1
stage1: stable-cabal $(CONFIGURE_SCRIPTS) $(CONFIGURED_FILES) cabal.project.stage1 cabal.project.common libraries/ghc-boot-th-next | hackage
	$(call PHASE_START,stage1)
	$(call LOG,Starting build of $(STAGE))

	$(call PHASE_START,stage1.executables)
	$(call LOG,Building executables $(STAGE1_EXECUTABLES))
	$(STAGE1_CABAL_BUILD) $(addprefix exe:,$(STAGE1_EXECUTABLES))
