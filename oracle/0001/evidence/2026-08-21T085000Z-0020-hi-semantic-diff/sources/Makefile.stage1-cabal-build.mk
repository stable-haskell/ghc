-- excerpt Makefile lines 547-617
-- stable-cabal USE_SYSTEM_CABAL; stage1 GHC0 both compilers
# temporary workaround. We should eventually require cabal to be provided
# externally (e.g. via ghcup) and drop this target entirely.
.PHONY: stable-cabal
stable-cabal: STAGE=stage0
stable-cabal:
ifeq (,$(USE_SYSTEM_CABAL))
	$(call PHASE_START,cabal)
	$(call LOG,Building $(CABAL))
	$(CABAL_INSTALL_STAGE0) --with-compiler $(GHC0) cabal-install:exe:cabal
	$(call PHASE_END_OK,cabal)
	@touch $(STAGE0_STAMP)
endif

#  ____  _                     _
# / ___|| |_ __ _  __ _  ___  / |
# \___ \| __/ _` |/ _` |/ _ \ | |
#  ___) | || (_| | (_| |  __/ | |
# |____/ \__\__,_|\__, |\___| |_|
#                 |___/

# These are configuration variables for stage one

# TODO we should not need genprimops code here, it is needed by compiler/Setup.hs
# but it is also listed as a build-tool-depends in compiler/ghc.cabal so cabal-install
# will build it automatically. The effect of listing genprimops here is that it
# will be included as a host target rather as a build target. So we end up compiling it
# twice for no reason.
STAGE1_EXECUTABLES = \
	deriveConstants \
	genapply \
	genprimopcode \
	ghc \
	ghc-pkg \
	ghc-toolchain-bin \
	hsc2hs \
	unlit

STAGE1_LIBRARIES =

STAGE1_EXTRA_INCLUDE_DIRS ?=
STAGE1_EXTRA_LIB_DIRS	  ?=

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
	$(call PHASE_END_OK,stage1.executables)

	$(call LOG,Creating $(STORE_DIR)/host/$(HOST_PLATFORM)/lib/settings)
	@$(STORE_DIR)/host/$(HOST_PLATFORM)/bin/ghc-toolchain-bin $(GHC_TOOLCHAIN_ARGS) --triple $(HOST_PLATFORM) --cc $(CC) --cxx $(CXX) --cc-link-opt "$(CC_LINK_OPT)" --output-settings -o $(STORE_DIR)/host/$(HOST_PLATFORM)/lib/settings
ifeq ($(DYNAMIC),1)
	$(SED) -i -e 's/"RTS ways","/"RTS ways","dyn debug_dyn thr_dyn thr_debug_dyn /' $(STORE_DIR)/host/$(HOST_PLATFORM)/lib/settings
endif

	$(call LOG,Creating packagedb in $(STORE_DIR)/host/$(HOST_PLATFORM)/lib/package.conf.d)
	@rm -rf $(STORE_DIR)/host/$(HOST_PLATFORM)/lib/package.conf.d
	@$(STORE_DIR)/host/$(HOST_PLATFORM)/bin/ghc-pkg init $(STORE_DIR)/host/$(HOST_PLATFORM)/lib/package.conf.d

	$(call LOG,Finished building $(STAGE))
	$(call PHASE_END_OK,stage1)
	@touch $(STAGE1_STAMP)
