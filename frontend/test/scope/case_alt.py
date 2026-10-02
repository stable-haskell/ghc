# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 scope guard: case alternatives with binders.

G28-R1: QUALIFIED AS-IS -- the unchanged -O1 source already produces
the named form on the parent binary (the only guard that did), so the
source is untouched. A multi-alternative case: the case binder scopes
over the alternatives, each alternative's binders scope over their own
RHS only, and sibling alternatives must not see each other's binders.

Pinned parent form: `calt` scrutinizes `mx` with a `wild` case binder
and a `Just y` alternative whose `y` is used in its RHS.
"""

MODULE = "ScopeCaseAlt"

SOURCE = """module ScopeCaseAlt (calt) where

calt :: Maybe Int -> Int
calt mx = case mx of
  Nothing -> 0
  Just y -> y + 1
"""
