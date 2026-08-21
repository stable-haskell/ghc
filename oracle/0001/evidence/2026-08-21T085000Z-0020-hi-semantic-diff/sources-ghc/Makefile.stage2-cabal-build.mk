-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- Makefile lines 704-735
-- stage2 cabal-build host units
STAGE2_CABAL_BUILD = \
	env \
	DERIVE_CONSTANTS=$(call NORMALIZE_FP,$(CURDIR)/$(STAGE1_PATH)/bin/deriveConstants) \
	GENAPPLY=$(call NORMALIZE_FP,$(CURDIR)/$(STAGE1_PATH)/bin/genapply) \
	NM=$(NM) \
	OBJDUMP=$(OBJDUMP) \
	$(CABAL_BUILD) \
	--with-compiler=$(call NORMALIZE_FP,$(CURDIR)/$(GHC1)) \
	--with-build-compiler=$(GHC0) \
	--ghc-options "-ghcversion-file=$(call NORMALIZE_FP,$(CURDIR)/rts/include/ghcversion.h)" \
	$(foreach dir,$(STAGE2_EXTRA_LIB_DIRS),--extra-lib-dirs=$(dir)) \
	$(foreach dir,$(STAGE2_EXTRA_INCLUDE_DIRS),--extra-include-dirs=$(dir))

stage2: STAGE=stage2
stage2: TARGET_PLATFORM:=$(HOST_PLATFORM)
stage2: $(GHC1) stable-cabal $(CONFIGURE_SCRIPTS) $(CONFIGURED_FILES) cabal.project.stage2.common cabal.project.stage2.static cabal.project.stage2.dynamic cabal.project.common libraries/ghc-boot-th-next | stage1
	$(call PHASE_START,stage2)
	$(call LOG,Starting build of $(STAGE))

	$(call PHASE_START,stage2.rts)
	$(call LOG,Building rts)
	$(STAGE2_CABAL_BUILD) rts
	$(call PHASE_END_OK,stage2.rts)

	$(call PHASE_START,stage2.executables)
	$(call LOG,Building executables $(STAGE2_EXECUTABLES))
	$(STAGE2_CABAL_BUILD) $(addprefix exe:,$(STAGE2_EXECUTABLES))
	$(call PHASE_END_OK,stage2.executables)

	$(call PHASE_START,stage2.libraries)
	$(call LOG,Building libraries $(filter-out rts%,$(STAGE2_LIBRARIES)))
	$(STAGE2_CABAL_BUILD) $(filter-out rts%,$(STAGE2_LIBRARIES))
