# SPDX-License-Identifier: BSD-3-Clause
# excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/Makefile lines 293-295
# stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
define NORMALIZE_FP
$(shell echo $(1) | $(CYGPATH_MIXED))
endef
