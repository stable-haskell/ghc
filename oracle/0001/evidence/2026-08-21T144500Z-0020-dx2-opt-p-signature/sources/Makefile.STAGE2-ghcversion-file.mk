# SPDX-License-Identifier: BSD-3-Clause
# excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/Makefile lines 704-713
# stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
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
