-- excerpt Makefile lines 297-323
-- CABAL_BUILD --store-dir --builddir
# CABAL_BUILD
#
# Generic "cabal build"
#
# $(1): the cabal binary to use
#
# NOTE: Do not pass --with-ar or --with-ld to cabal! it will screw up things
#
# Cabal project file for the current stage. stage2 has separate static/dynamic
# variants selected by DYNAMIC (see DYNAMIC_SUFFIX); all other stages use a
# single project file.
CABAL_PROJECT_FILE = cabal.project.$(STAGE)$(if $(filter stage2,$(STAGE)),.$(DYNAMIC_SUFFIX))

define CABAL_BUILD_WITH
	$(1) \
		--remote-repo-cache $(call NORMALIZE_FP,$(CURDIR)/$(BUILD_DIR)/packages) \
		--store-dir $(call NORMALIZE_FP,$(CURDIR)/$(STORE_DIR)) \
		--logs-dir $(call NORMALIZE_FP,$(CURDIR)/$(LOGS_DIR)) \
	build \
		--project-file $(CABAL_PROJECT_FILE) \
		--builddir $(call NORMALIZE_FP,$(CURDIR)/$(STAGE_DIR)) \
		$(CABAL_ARGS)
endef

define CABAL_BUILD
	$(call CABAL_BUILD_WITH,$(CABAL))
endef
