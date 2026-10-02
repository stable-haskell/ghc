# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: case alternatives with binders.

A multi-alternative case: the case binder scopes over the
alternatives, each alternative's binders scope over their own RHS
only, and sibling alternatives must not see each other's binders.
Checked over the live frontend output (binder dominance plus the
current validator, zero V4.1).
"""

MODULE = "ScopeCaseAlt"

SOURCE = """module ScopeCaseAlt (calt) where

calt :: Maybe Int -> Int
calt mx = case mx of
  Nothing -> 0
  Just y -> y + 1
"""
