# SPDX-License-Identifier: Apache-2.0
"""The naming acceptor must admit every identity the authority produces.

Review of Goal 0004 step 2. `backend/naming/names.py` restates the
`module.occ` shape as its own regex rather than importing
`patches/ghc/identity/identity.py`, which is the authority (R2.3,
`identity.SCHEME`). Two regexes for one concept, unbound, is the defect class
periodic review 983 found nine times in this tree.

The restatement is defensible -- `backend/` is a deny root for GHC-internal
imports and keeping it self-contained is deliberate -- so the fix is to BIND
the two, not to delete one.

Measured at the time of writing: the backend acceptor is WIDER than the
authority (module `[A-Za-z]` against `[A-Z]`, occ allowing `_` and `$`). Wider
is safe here, since the mapping stays total and injective over the superset.
Narrower would not be, and that is what this test forbids.
"""
from __future__ import annotations

import pathlib
import sys
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "backend"))
sys.path.insert(0, str(ROOT / "patches" / "ghc" / "identity"))

from naming import names  # noqa: E402
import identity  # noqa: E402


class IdentityBindingTests(unittest.TestCase):
    def test_the_authority_still_defines_the_scheme_this_binds_to(self) -> None:
        """Control. If the authority's scheme moved, this test is stale."""
        self.assertEqual(identity.SCHEME, "module.occ")
        self.assertTrue(identity.MODULES, "the corpus module set is empty")

    def test_every_corpus_identity_is_admitted_by_the_backend(self) -> None:
        """The binding. A narrower backend acceptor would refuse real input."""
        digest = "0" * 64
        refused = []
        for module in identity.MODULES:
            for occ in ("f", "size", "addPrim", "T", "Cons"):
                ident = f"{module}.{occ}"
                try:
                    names.name_entity(ident, digest)
                except names.Refusal as exc:
                    refused.append(f"{ident}: {exc}")
        self.assertEqual(
            refused, [],
            "the backend acceptor refuses identities the authority admits, so "
            "real corpus input cannot be named:\n  " + "\n  ".join(refused))

    def test_an_identity_the_AUTHORITY_rejects_is_not_silently_named(self) -> None:
        """The other direction, bounded: no dotted module may slip through.

        `identity.CORPUS_MOD` has no dot in its module part, so `A.B.c` is not
        a v1 identity. The backend must not invent a reading for it.
        """
        with self.assertRaises(names.Refusal):
            names.name_entity("Data.List.map", "0" * 64)


if __name__ == "__main__":
    unittest.main()
