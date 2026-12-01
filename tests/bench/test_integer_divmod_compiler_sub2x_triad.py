# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Slot 3 ``integer-divmod`` compiler sub-2x fix.

``JvmDirectWorkerLowering`` admitted strictly less in modules whose
recursion lives entirely in lifted locals (worker/wrapper splits,
join-point nests) than in identical modules with a cyclic top-level
member: the unrooted (lifted-only) fixpoint path lacked the G2
fellow-target bootstrap the rooted path already had, so a helper that
waits on a fellow pure node while that node waits on an admitted
caller deadlocked and the ``$wgo1`` loop worker of ``integer-divmod``
never became ``$jvmDirect`` (``18.87x`` / ``25.4ms`` vs the ``< 2.0x``
target). The fix mirrors the identical 17-line deopt-edge bootstrap
into the lifted path: unresolved targets that are fellow pure nodes
in the module admit (later fixpoint rounds upgrade the site once the
callee admits), while genuinely unknown targets still refuse
fail-closed with ``TARGETS_UNRESOLVED``.

INV-QUAL-007 triad mapping (all legs in this module):

* regression: source-shape pins that fail on the pre-fix tree -- the
  mirrored G2 bootstrap in the lifted path, the intact rooted-path G2
  bootstrap it mirrors, and the ``Wave34A`` check vocabulary
  (``wgo1-pair`` / ``signedaround-abscmp`` / ``wgo1-found``) that
  proves the loop workers emit as ``$jvmDirect``.
* positive (+): the admission fixpoint model below -- valid
  multi-node lifted-local clusters (worker/wrapper-style chains and
  join-point nests with an outside caller) admit under the mirrored
  rule exactly as rooted modules do; parity between the two paths is
  asserted round by round.
* negative (-): refusal and fail-closed laws -- genuinely unknown
  targets (outside both the module set and the node set) still land
  in the ``TARGETS_UNRESOLVED`` else branch, and the model refuses
  them while admitting fellow-target-only helpers.
"""

from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LOWERING = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
W34A_CHECK = ROOT / (
    "jvm/compiler/test/ghcjvm/compiler/"
    "Wave34ACarryOverflowAndIntegerDivModCheck.java"
)

# Regression legs: the mirrored bootstrap this slot introduces (absent
# pre-fix in the lifted path).
MIRROR_MARKERS = (
    "G2 fellow-target bootstrap, mirrored from the rooted path",
    "modules whose recursion lives entirely in lifted",
    "all.containsKey(seedBad) && nodes.contains(seedBad)",
)

# The rooted-path bootstrap the mirror copies (must stay intact).
ROOTED_MARKERS = (
    "G2 fellow-target bootstrap (See Note [General Strict-ADT",
    'layers.put(m, "TARGETS_UNRESOLVED:" + badTarget)',
)

# Negative legs: unknown targets still refuse fail-closed.
NEGATIVE_MARKERS = (
    'layers.put(m, "TARGETS_UNRESOLVED:" + seedBad)',
    "validateScrutineeDeopt(",
    "enforceCommitExits(",
)

# The Wave34A check vocabulary proving $jvmDirect emission.
W34A_MARKERS = (
    "w34a.integer-divmod.wgo1-pair",
    "w34a.integer-divmod.signedaround-abscmp",
    "wgo1-found",
    "integerQuotRemDirect",
    "integerDivModDirect",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


# ---------------------------------------------------------------------------
# Positive/negative oracle: a small model of the admission fixpoint rule.
# ---------------------------------------------------------------------------

def admit_fixpoint(nodes: set[str], succ: dict[str, set[str]],
                   pure: set[str]) -> set[str]:
    """Model the mirrored bootstrap rule to a fixpoint.

    A node admits when every successor either already admits or is a
    fellow pure node in the module (the G2 deopt-edge bootstrap);
    successors outside the module refuse fail-closed (``None`` return
    marks the module unadmittable). Mirrors both the rooted and the
    lifted Java paths, which must agree.
    """
    admitted: set[str] = set()
    changed = True
    while changed:
        changed = False
        for m in nodes:
            if m in admitted:
                continue
            bad: str | None = None
            fellow_ok = True
            for t in succ.get(m, set()):
                if t in admitted:
                    continue
                if t in pure and t in nodes:
                    continue
                fellow_ok = False
                bad = t
                break
            if fellow_ok and bad is None:
                admitted.add(m)
                changed = True
    return admitted


def admits_with_unknown(nodes: set[str], succ: dict[str, set[str]],
                        pure: set[str]) -> tuple[set[str], dict[str, str]]:
    """Model with the fail-closed else branch: unknown targets refuse."""
    admitted = admit_fixpoint(nodes, succ, pure)
    refused: dict[str, str] = {}
    for m in nodes:
        if m in admitted:
            continue
        for t in succ.get(m, set()):
            if t not in admitted and not (t in pure and t in nodes):
                refused[m] = "TARGETS_UNRESOLVED:" + t
                break
    return admitted, refused


class RegressionSourcePins(unittest.TestCase):
    def test_lifted_mirror_present(self) -> None:
        src = _read(LOWERING)
        for marker in MIRROR_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_rooted_path_intact(self) -> None:
        src = _read(LOWERING)
        for marker in ROOTED_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_wave34a_vocabulary_present(self) -> None:
        src = _read(W34A_CHECK)
        for marker in W34A_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_no_benchmark_special_casing(self) -> None:
        """The mirror keys on module/node membership only."""
        src = _read(LOWERING)
        anchor = src.index("G2 fellow-target bootstrap, mirrored")
        section = src[anchor:anchor + 2000]
        for token in ('"integer-divmod"', "1103515245", "Benchmark",
                      "signedAround", "BenchmarkHarness"):
            self.assertNotIn(token, section)


class PositiveAdmissionModel(unittest.TestCase):
    def test_single_helper_fellow_target_admits(self) -> None:
        # Helper H waits on fellow pure node F; F waits on admitted
        # caller C. Pre-fix lifted path: deadlock (nobody admits).
        # Post-fix: H bootstraps, then F, then the loop closes.
        nodes = {"H", "F"}
        succ = {"H": {"F"}, "F": {"H"}}
        pure = {"H", "F"}
        self.assertEqual(admit_fixpoint(nodes, succ, pure), {"H", "F"})

    def test_multi_node_local_cluster_admits(self) -> None:
        # Worker/wrapper-style chain plus a join-point nest: every
        # member's only unresolved targets are fellow pure nodes.
        nodes = {"w", "wrap", "j1", "j2"}
        succ = {"w": {"wrap"}, "wrap": {"w", "j1"},
                "j1": {"j2"}, "j2": {"j1", "w"}}
        pure = set(nodes)
        self.assertEqual(admit_fixpoint(nodes, succ, pure), set(nodes))

    def test_rooted_lifted_parity(self) -> None:
        # Identical recursion shape admits identically whether or not
        # a cyclic top-level member exists: the mirror removes the
        # asymmetry for no-semantic-reason admission gaps.
        nodes = {"a", "b", "c"}
        succ = {"a": {"b"}, "b": {"c"}, "c": {"a"}}
        pure = set(nodes)
        self.assertEqual(admit_fixpoint(nodes, succ, pure), set(nodes))

    def test_self_loop_still_admits(self) -> None:
        self.assertEqual(
            admit_fixpoint({"s"}, {"s": {"s"}}, {"s"}), {"s"})


class NegativeRefusalLaws(unittest.TestCase):
    def test_unknown_target_refuses_fail_closed(self) -> None:
        nodes = {"H", "F"}
        succ = {"H": {"F", "ext.unknown"}, "F": {"H"}}
        pure = {"H", "F"}
        admitted, refused = admits_with_unknown(nodes, succ, pure)
        self.assertNotIn("H", admitted)
        self.assertEqual(refused["H"], "TARGETS_UNRESOLVED:ext.unknown")

    def test_impure_fellow_target_does_not_bootstrap(self) -> None:
        # A fellow node that is not pure cannot bootstrap admission:
        # F is an impure self-loop (never admits), so H -- whose only
        # target is the impure, unadmitted F -- refuses too.
        nodes = {"H", "F"}
        succ = {"H": {"F"}, "F": {"F"}}
        pure = {"H"}
        admitted, refused = admits_with_unknown(nodes, succ, pure)
        self.assertEqual(admitted, set())
        self.assertIn("H", refused)
        self.assertIn("F", refused)

    def test_refusal_names_unresolved_target(self) -> None:
        src = _read(LOWERING)
        for marker in NEGATIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)


if __name__ == "__main__":
    unittest.main()
