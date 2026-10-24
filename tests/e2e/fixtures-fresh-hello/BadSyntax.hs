-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: failure shape (truncated binding).
-- Staged as Main.hs for the failed-fresh leg. This source MUST NOT
-- compile: the build must fail nonzero and leave no JAR, no
-- `.building` partial, no `*.staging-*` dir, and no owned-TMPDIR scratch.
module Main where
main =
