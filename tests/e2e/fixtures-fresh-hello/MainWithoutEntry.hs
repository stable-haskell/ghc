-- SPDX-License-Identifier: Apache-2.0
-- GOAL29 fresh-source acceptance: entry-doc-without-entry fixture.
-- A `module Main` with no program entry point: the entry document
-- carries no entry, so the build must refuse loudly (missing entry):
-- nonzero exit, no JAR, no staging partials, and no owned-TMPDIR
-- scratch.
module Main where
helper :: String
helper = "no entry here"
