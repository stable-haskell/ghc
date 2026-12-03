# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.

# Upstream `arith001` fixture (GHC testsuite `numeric/should_run`).
#
# Source: https://github.com/ghc/ghc/blob/master/testsuite/tests/numeric/should_run/arith001.hs
# (upstream GHC, same license family as the `upstream-T7689` fixture).
# Expected stdout: the adjacent `arith001.stdout` from the same directory.
#
# `Main.jstg.json` was exported with the pinned frontend at `-O0`:
#
#   .build/frontend/bin/ghc-jvm-frontend --jstg-out <dir> -O0 -no-link \
#     -no-user-package-db -package-env - -outputdir <dir> -i<srcdir> Main.hs
#
# The export is path-free (no absolute paths embedded), so the bytes are
# stable across checkouts running the same pinned frontend.
#
# Shape of interest (P0 Wave 1 `temurin-jar` testsuite slice): `Main.main_sat`
# nests `let`-allocated thunks over a lone-`DEFAULT` suspension and two-field
# `(,)` unpacks. The lexical plan walk admits all of it; the emitter must
# lower the lone-`DEFAULT` and multi-field resumes (See Note [General lexical
# resume unpacking] in `native-hs/plan/ModuleLexicalThunkMethods.hs`).
