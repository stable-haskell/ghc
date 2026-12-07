# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Pixel ``w182``
optimizer/GHC-minted ``GhostRow`` wave.

Defect: live ``d4`` (``NewSmallArray``) refused
``BadRecord (GhostRow (WorkerIdent ... "$wgo$cslet" ...))`` even though the
entry document binds ``$wgo``. Root cause in
``NativePlanAuto.stripDerivedLayer``: GHC's ``$w``/``$s`` prefixes were
peeled BEFORE the late JSTG optimizer suffixes (``_hot_licm``, ``$cs``,
``_sat``), which sit OUTSIDE the prefixes (``$wgo`` + ``$cslet``). Peeling
``$w`` first stranded the anchor: only ``go`` (unbound) was consulted,
never the bound ``$wgo``. The ``8aec`` clusters are the same family of
GHC-minted shapes the grammar did not know: liberate-case ``$l<base>``
(``$l$wfoo``, ``$lfoo``; pinned GHC 9.14 ``-ddump-stg-final``), GHC static
argument transformation two-level ``<loop>_<owner>_sat`` workers
(``foo_ds_sat``, ``$winner_$wtop_sat``), and instance-method SAT workers
(``$fShowT_$cshowsPrec_sat``).

Fix: ``NativePlanAuto.isDerivedGhcWorkerRow`` peels late suffixes before
GHC prefixes (``$hofspec``/``$lifted``/optimizer layers, then
``$l``/``$w``/``$s``/``_$s``/``_$c``), admits the total ``$l<base>``
liberate rule over top-level or nested anchors, and admits two-level
``<loop>_<owner>_sat`` workers whose owner is document-bound and whose
loop is document-bound or itself derived. Anchorless ``$lit<hex>``
literals, forged bases, digit-suffixed ``_sat``, unlisted families,
cross-unit rows, and selectable/ambiguous lanes for non-document workers
still refuse ``GhostRow`` fail-closed.

Scope: the decider contract, via the real check binaries plus a Python
mirror of the exact name grammar. Full end-to-end pixel acceptance stays
with the pixel campaign.
"""

from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN_AUTO_HS = ROOT / "native-hs" / "plan" / "NativePlanAuto.hs"
PLAN_AUTO_CHECK_HS = ROOT / "native-hs" / "plan" / "NativePlanAutoCheck.hs"
BINS = [ROOT / ".build" / "native-cli" / "bin" / n
        for n in ("plan-auto-check", "plan-auto-ast-check")]


def nat(t: str) -> bool:
    return bool(t) and t.isascii() and t.isdigit() and (t == "0" or t[0] != "0")


def split_last(tag: str, name: str):
    i = name.rfind(tag)
    return None if i < 0 else (name[:i], name[i + len(tag):])


def hofspec(name: str):
    s = split_last("$hofspec", name)
    return s[0] if s and s[0] and nat(s[1]) else None


def lifted(name: str):
    s = split_last("$lifted", name)
    return s[0] if s and s[0] and nat(s[1]) else None


def hot_licm(name: str):
    s = split_last("_hot_licm", name)
    return s[0] if s and s[0] and nat(s[1]) else None


def cs_let(name: str):
    s = split_last("$cs", name)
    if not s or not s[0]:
        return None
    rest = s[1]
    why = rest.rstrip("0123456789")
    digits = rest[len(why):]
    ok = why.isascii() and why.isalpha() and (not digits or nat(digits))
    return s[0] if ok else None


def sat(name: str):
    s = split_last("_sat", name)
    return s[0] if s and s[0] and s[1] == "" else None


def liberate(name: str):
    return name[2:] if name.startswith("$l") and len(name) > 2 else None


def worker(name: str):
    return name[2:] if name.startswith("$w") and len(name) > 2 else None


def spec_prefix(name: str):
    return name[2:] if name.startswith("$s") and len(name) > 2 else None


def spec_anchor(name: str):
    best = None
    for tag in ("_$s", "_$c"):
        i = name.rfind(tag)
        if i >= 0 and (best is None or i > best[0]):
            best = (i, tag)
    if best is None:
        return None
    i, tag = best
    anchor, rest = name[:i], name[i + len(tag):]
    return anchor if anchor and rest else None


def peel(name: str):
    """One peel step; (kind, base) or None.

    Suffix layers strip outside-in, then ``$l`` (liberation sits outside
    the whole ``_$c`` method name), then the ``_$s``/``_$c`` anchor (which
    must precede ``$cs``: GHC ``$cshow*``-family methods such as
    ``$fShowT_$cshowsPrec`` carry the literal substring ``$cs``), then
    the ``$cs``/``$w``/``$s`` prefixes.
    """
    for kind, fn in (("hof", hofspec), ("lifted", lifted),
                     ("licm", hot_licm), ("sat", sat),
                     ("lib", liberate)):
        base = fn(name)
        if base is not None:
            return kind, base
    anchor = spec_anchor(name)
    if anchor is not None:
        return "anc", anchor
    for kind, fn in (("cs", cs_let),
                     ("wor", worker), ("spe", spec_prefix)):
        base = fn(name)
        if base is not None:
            return kind, base
    return None


def derived(name: str, top: set[str], nested: set[str]) -> bool:
    """Mirror of the GHC-worker peel over bound pools."""
    for _ in range(8):
        step = peel(name)
        if step is None:
            return False
        kind, base = step
        if kind == "sat":
            if base in top or base in nested:
                return True
            for i, ch in enumerate(base):
                if ch != "_" or i == 0 or i == len(base) - 1:
                    continue
                loop, owner = base[:i], base[i + 1:]
                if (owner in top or owner in nested) and (
                        loop in top or loop in nested
                        or derived(loop, top, nested)):
                    return True
            name = base
        elif kind in ("hof", "lifted", "licm", "cs", "lib"):
            if base in top or base in nested:
                return True
            name = base
        else:  # wor, spe, anc: top-level document workers only
            if base in top:
                return True
            name = base
    return False


# (row, top pool, nested pool): every live row admitted post-fix.
LIVE = [
    # d4: suffix outside a lone $w anchor (wrapper absent from document).
    ("$wgo$cslet", {"$wgo", "main"}, set()),
    ("$wgo_sat", {"$wgo", "main"}, set()),
    ("$wgo_hot_licm57", {"$wgo", "main"}, set()),
    # d4 nested-only anchor via the float pool.
    ("$wgo$cslet", {"main"}, {"$wgo"}),
    # Suffix outside worker resolving transitively through the wrapper.
    ("$wgo$cslet", {"go", "main"}, set()),
    # 8aec liberate-case cluster.
    ("$lgo", {"go", "main"}, set()),
    ("$l$wgo", {"go", "main"}, set()),
    ("$lgo", {"main"}, {"go"}),
    ("$lapply", {"main"}, {"apply"}),
    ("$l$fShowT_$cshowsPrec", {"$fShowT_$cshowsPrec"}, set()),
    # 8aec two-level SAT cluster.
    ("foo_ds_sat", {"ds"}, {"foo"}),
    ("apply_go_sat", {"go"}, {"apply"}),
    ("$fShowT_$cshowsPrec_sat", {"$fShowT_$cshowsPrec"}, set()),
    ("$winner_$wtop_sat", {"$wtop"}, {"$winner"}),
]
# Rows that must stay refused under the same pools.
FORGED = [
    ("$l", {"go", "main"}, set()),
    ("$levil", {"go", "main"}, set()),
    ("$l$wevil", {"go", "main"}, set()),
    ("$litdeadbeef", {"go", "main"}, set()),
    ("evil_ds_sat", {"ds"}, {"foo"}),
    ("foo_evil_sat", {"ds"}, {"foo"}),
    ("foo_ds_sat0", {"ds"}, {"foo"}),
    ("foo_ds_satx", {"ds"}, {"foo"}),
    ("go_sat01", {"go"}, set()),
    ("$wevil$cslet", {"main"}, set()),
    ("evil$cslet", {"go"}, set()),
    # NOTE: cross-unit forgeries need unit identity and are pinned by the
    # Haskell legs ("cross-unit ... still ghost-refuses"), not this mirror.
]


class PositiveTests(unittest.TestCase):
    def test_check_binaries_pass(self) -> None:
        for b in BINS:
            if not (b.is_file() and os.access(b, os.X_OK)):
                self.skipTest(f"check binary not built here ({b.name})")
            r = subprocess.run([str(b)], stdout=subprocess.PIPE,
                               stderr=subprocess.STDOUT, text=True, cwd=str(ROOT),
                               stdin=subprocess.DEVNULL, timeout=600)
            self.assertEqual(r.returncode, 0, r.stdout)
            self.assertIn("checks passed", r.stdout)

    def test_live_names_admitted(self) -> None:
        for name, top, nested in LIVE:
            self.assertTrue(derived(name, top, nested),
                            f"live row {name} not admitted")

    def test_haskell_legs_present(self) -> None:
        text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("d4 suffix-outside-worker scopes out",
                    "liberate prefix scopes out",
                    "two-level sat scopes out",
                    "sat of instance method scopes out"):
            self.assertIn(leg, text)


class NegativeTests(unittest.TestCase):
    def test_forged_names_refused(self) -> None:
        for name, top, nested in FORGED:
            self.assertFalse(derived(name, top, nested),
                             f"forged row {name} admitted")

    def test_unbound_bases_refused(self) -> None:
        for name, top, nested in (("$wgo$cslet", {"main"}, set()),
                                  ("$lgo", {"main"}, set()),
                                  ("foo_ds_sat", {"main"}, set())):
            self.assertFalse(derived(name, top, nested))

    def test_haskell_refusal_legs_present(self) -> None:
        text = PLAN_AUTO_CHECK_HS.read_text(encoding="utf-8")
        for leg in ("bare liberate prefix still ghost-refuses",
                    "cross-unit liberate forgery still ghost-refuses",
                    "selectable liberate worker still ghost-refuses",
                    "two-level sat with forged loop still ghost-refuses",
                    "selectable two-level sat still ghost-refuses",
                    "forged lone-worker suffix still ghost-refuses"):
            self.assertIn(leg, text)


class RegressionTests(unittest.TestCase):
    def test_suffix_before_prefix_pinned(self) -> None:
        # Pre-fix the $w prefix peeled before the optimizer suffixes.
        src = PLAN_AUTO_HS.read_text(encoding="utf-8")
        for marker in ("liberateBase", "satLoopSplits",
                       "Note [Compiler-derived inert worker rows]",
                       "Note [Derived GHC worker provenance]"):
            self.assertIn(marker, src)
        self.assertIn("Left (BadRecord (GhostRow (workerOf ident)))", src)

    def test_lone_worker_anchor_regression(self) -> None:
        # The d4 shape: only $wgo bound, never the wrapper go.
        self.assertTrue(derived("$wgo$cslet", {"$wgo"}, set()))
        self.assertFalse(derived("$wgo$cslet", set(), set()))


if __name__ == "__main__":
    unittest.main()
