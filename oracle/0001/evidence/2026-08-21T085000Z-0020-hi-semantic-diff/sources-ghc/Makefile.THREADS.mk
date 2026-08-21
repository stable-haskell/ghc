-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- Makefile lines 206-209
-- THREADS ?= CPUS+1 (CI does not set THREADS=1)
# Handle CPUS and THREADS
CPUS_DETECT_SCRIPT := ./mk/detect-cpu-count.sh
CPUS := $(shell if [ -x $(CPUS_DETECT_SCRIPT) ]; then $(CPUS_DETECT_SCRIPT); else echo 2; fi)
THREADS ?= $(shell echo $$(( $(CPUS) + 1 )))
