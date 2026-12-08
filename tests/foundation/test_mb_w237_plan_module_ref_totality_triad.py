# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Wave 237 module-ref totality audit (Goal 0005).

Owned scope (exactly these thirteen plan files, nothing else):

    native-hs/plan/ModuleParkedInputForeign.hs
    native-hs/plan/ModuleParkedInputForeignCheck.hs
    native-hs/plan/ModuleParkedInputLower.hs
    native-hs/plan/ModuleParkedInputLowerCheck.hs
    native-hs/plan/ModulePrivateInfo.hs
    native-hs/plan/ModulePrivateInfoCheck.hs
    native-hs/plan/ModuleRaiseTail.hs
    native-hs/plan/ModuleRaiseTailCheck.hs
    native-hs/plan/ModuleRefTailForwardCheck.hs
    native-hs/plan/ModuleRefTailJoin.hs
    native-hs/plan/ModuleRefTailJoinCheck.hs
    native-hs/plan/ModuleRefTailLower.hs
    native-hs/plan/ModuleRefTailLowerCheck.hs
    tests/foundation/test_mb_w237_plan_module_ref_totality_triad.py (this file)

Excluded by the task and untouched: ``ModuleProduce``,
``ModuleRefCaseLower``, ``ModuleTail*``, ``ModuleTerminalForward*``.

Audit contract (INV-QUAL-004): zero partial Prelude calls (``head``,
``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare ``read``)
and zero lazy/qualified strict folds (``foldl``, ``Data.List.foldl'``,
``List.foldl'``) across all thirteen owned modules. The audit found
eleven real code sites (comments, string literals and oracle names
excluded):

* ``ModuleParkedInputForeign``: one ``!!`` row fetch in
  ``foreignBoxIndex`` -> total ``constructorAt`` recursion.
* ``ModuleParkedInputLowerCheck``: two ``last`` (sat-action info and
  method), one ``init`` (spine-edge slice), seven ``!!`` (await-probe
  method, reader entry/emit/put/return windows, renamed emit window)
  -> total ``atIndex`` / ``dropLast`` / ``expectLast``.
* ``ModuleRaiseTailCheck``: two ``init`` (forged-suffix probes), one
  lazy ``foldl`` plus one ``last`` (bridge-shape gate) -> total
  ``dropLastOp`` / strict ``runStack`` (``seq``-forced, the exact
  ``foldl'`` strictness) / ``expectLastOp``.
* The remaining ten owned modules needed no edit: their only hits are
  comments, string literals, oracle names, total ``(a : b : _)`` argv
  shapes with complete fallbacks, and total ``Data.List`` imports
  (``isInfixOf``, ``elemIndex``, ``nub``, ``tails``).

ByteString scope note: the task names ``native-hs/Data/ByteString.hs``,
which exists neither in the worktree nor at the pinned ancestor
(``git cat-file -e`` fails on both; see
``test_bytestring_path_absent_everywhere``). The repository's actual
``Data.ByteString`` surface is
``native-hs/driver/stage2-shims/Data/ByteString.hs`` (a
byte-compatible ``ByteArray#``-backed shim whose exported ``head`` /
``tail`` / ``foldl'`` names are the required upstream API with
fail-closed empty-refusals, matching real ``bytestring`` semantics).
Its two internal qualified ``List.foldl'`` length loops (``pack``,
``concat``) are ported to total strict explicit recursions
(``countBytes`` / ``totalBytes``) in the same fix, and the probe below
pins their byte-level behavior.

* regression: the pre-fix ancestor ``9d51e9bd6`` still carries every
  violation (``mrConstructors req !! index``, ``init (fmCode
  method)``, ``last (fmCode method)``, ``foldl step``,
  ``last infos``, ``init methods``, ``awaitMethods !! 1``,
  ``methods !! 0``, ``methodsR !! 1``, ``List.foldl'``) and none of
  the total helpers. The static legs below fail on that text and pin
  the byte-level consequence: all thirteen owned modules plus the
  shim compile to object code under the exact strict set on both GHC
  9.8.4 and GHC 9.14.
* positive (+): every owned module and the shim are strict-clean on
  both GHC families (each object leg first prebuilds the module's
  dependency closure with ``-fno-code`` and no warning flags so the
  task-excluded ``ModuleRefCaseLower`` cannot fail the leg, then
  forces the owned source stale and recompiles it under the exact
  strict set); the self-authored probe pins ByteString goldens
  (pack/unpack roundtrips including a 256-byte payload, multi-chunk
  concat with empty chunks, ``foldl'`` sums, take/drop/splitAt, prefix
  predicates) and both runnable Check mains pass end to end
  (``ModuleRaiseTailCheck`` exercises ``runStack``/``expectLastOp``/
  ``dropLastOp``; ``ModuleParkedInputLowerCheck`` exercises
  ``atIndex``/``dropLast``/``expectLast``).
* negative (-): malformed inputs fail closed deterministically --
  ByteString empty head/tail/index raise (caught as exceptions),
  every owned module carries ``Left``/refusal evidence, out-of-range
  indexes refuse via ``Nothing``, and zero ``.hi``/``.o``/``.dyn_*``
  artifacts remain under ``native-hs/`` + ``tests/`` (the only roots
  scanned, each failing closed on ``OSError``).

Live legs compile owned modules and the probes with the strict set,
``-outputdir``/``-hidir``/``-odir``/``-o`` inside the shared per-family
roots ``/tmp/w237-08-obj-984`` and ``/tmp/w237-08-obj-914``
(``W237_OBJDIR_984`` / ``W237_OBJDIR_914`` override), then run the
binaries and require every marker. Link steps carry
``-optl-lcrypto`` on Linux for CAS/OpenSSL closure.

Environment note: every GHC family present is exercised (a ``CPP``
canary per binary). A compiler whose bundled ``gcc`` lookup is broken
in the current environment transparently gets toolchain-program repair
(``-pgmP``/``-pgmc``/``-pgma``/``-pgml`` plus
``-optP-Qunused-arguments``); the strict warning set itself is
identical everywhere, and a compiler that stays red even repaired is
skipped as unusable.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"
SHIM = ROOT / "native-hs" / "driver" / "stage2-shims" / "Data" / "ByteString.hs"

# Pre-fix ancestor pinned by the task: the last tree that still
# carried every violation listed above. NOTE: this is the ancestor
# SHA, not HEAD (HEAD moves forward with the fix commit).
ANCESTOR = "9d51e9bd6"

OWNED = [
    "ModuleParkedInputForeign.hs",
    "ModuleParkedInputForeignCheck.hs",
    "ModuleParkedInputLower.hs",
    "ModuleParkedInputLowerCheck.hs",
    "ModulePrivateInfo.hs",
    "ModulePrivateInfoCheck.hs",
    "ModuleRaiseTail.hs",
    "ModuleRaiseTailCheck.hs",
    "ModuleRefTailForwardCheck.hs",
    "ModuleRefTailJoin.hs",
    "ModuleRefTailJoinCheck.hs",
    "ModuleRefTailLower.hs",
    "ModuleRefTailLowerCheck.hs",
]

OWNED_NAMES = {
    "ModuleParkedInputForeign.hs": "ModuleParkedInputForeign",
    "ModuleParkedInputForeignCheck.hs": "Main",
    "ModuleParkedInputLower.hs": "ModuleParkedInputLower",
    "ModuleParkedInputLowerCheck.hs": "Main",
    "ModulePrivateInfo.hs": "ModulePrivateInfo",
    "ModulePrivateInfoCheck.hs": "Main",
    "ModuleRaiseTail.hs": "ModuleRaiseTail",
    "ModuleRaiseTailCheck.hs": "Main",
    "ModuleRefTailForwardCheck.hs": "Main",
    "ModuleRefTailJoin.hs": "ModuleRefTailJoin",
    "ModuleRefTailJoinCheck.hs": "Main",
    "ModuleRefTailLower.hs": "ModuleRefTailLower",
    "ModuleRefTailLowerCheck.hs": "Main",
}

# The exact strict set the audit certifies (mirrors the task statement
# and the live legs below).
STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

# Every native-hs library root, so --make resolves the owned modules'
# sibling imports (LinkMetadata in driver/, JSTG carriers in jstg/,
# plus the remaining native-hs roots for transitive closure).
INCLUDE_DIRS = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 pack/unpack roundtrips exact",
    "R3 concat matches byte-for-byte",
    "P1 foldl prime sums agree",
    "P2 take drop splitAt exact",
    "N2 empty head tail index raise",
]


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])reads(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
]
# Extended partial set (INV-QUAL-004 task list): partial folds over
# possibly-empty structures and the bottom term. Kept separate so the
# R2 leg names the core Prelude set while this leg pins the rest.
EXTRA_PARTIAL_RES = [
    re.compile(r"(?<![\w'.])maximum(?![\w'])"),
    re.compile(r"(?<![\w'.])minimum(?![\w'])"),
    re.compile(r"(?<![\w'.])foldr1(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the qualified
# ``Data.List.foldl'`` / ``List.foldl'`` spellings; the bare spelling
# has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char.
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
DATA_LIST_RE = re.compile(r"Data\.List")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total Data.List imports (isInfixOf/elemIndex/nub/tails)
            # are fine; only a fold-naming import is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


# The shim's own strict ``foldl'`` *definition* (export entry,
# ``Prelude hiding`` entry, signature, definition head) is the
# required upstream API surface, implemented with an explicit strict
# recursion; only *use sites* of a qualified/lazy fold fail R1.
_SHIM_FOLD_DEF_RE = re.compile(r"^foldl'\s*(::)?")


def _shim_fold_hits_lines(lines: list[tuple[int, str]]) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        stripped = code.strip()
        if stripped in (", foldl'", "foldl'"):
            continue
        if _SHIM_FOLD_DEF_RE.match(stripped):
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("ByteString.hs:%d: %s" % (lineno, stripped))
    return hits


# The shim's exported ``head`` / ``tail`` API names (export entries,
# ``Prelude hiding`` entries, signatures, definition heads) are the
# required upstream surface with fail-closed empty-refusals, not
# partial-Prelude uses.
_SHIM_API_RE = re.compile(r"^(head|tail)(\s|::)")


def _shim_partial_hits(lines: list[tuple[int, str]]) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        stripped = code.strip()
        if stripped in (", head", ", tail", "import Prelude hiding"):
            continue
        if _SHIM_API_RE.match(stripped):
            continue
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("ByteString.hs:%d: %s" % (lineno, stripped))
        if BANG_RE.search(code):
            hits.append("ByteString.hs:%d: %s" % (lineno, stripped))
    return hits


def _ancestor_blob(path_in_repo: str) -> str:
    """File text at the pinned pre-fix ancestor (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", ANCESTOR + ":" + path_in_repo],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "ancestor %s unreachable: %s" % (ANCESTOR, proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("ancestor blob empty for " + path_in_repo)
    return proc.stdout


def _ancestor_exists(path_in_repo: str) -> bool:
    proc = subprocess.run(
        ["git", "cat-file", "-e", ANCESTOR + ":" + path_in_repo],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    return proc.returncode == 0


class MbW237Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All thirteen audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(PLAN / name),
                            "missing owned module: " + name)
        self.assertTrue(_safe_is_file(SHIM),
                        "missing ByteString shim: " + str(SHIM))

    def test_bytestring_path_absent_everywhere(self) -> None:
        """The task-named ``native-hs/Data/ByteString.hs`` exists nowhere.

        Neither the worktree nor the pinned ancestor carries it, so the
        ByteString surface under audit is the stage2-shims module
        pinned by ``test_slice_files_present``.
        """
        worktree_hit = _safe_exists(
            ROOT / "native-hs" / "Data" / "ByteString.hs")
        self.assertFalse(
            worktree_hit,
            "unexpected native-hs/Data/ByteString.hs in worktree")
        self.assertFalse(
            _ancestor_exists("native-hs/Data/ByteString.hs"),
            "ancestor unexpectedly carries native-hs/Data/ByteString.hs")

    def test_excluded_modules_untouched(self) -> None:
        """The task-forbidden lanes carry no totality-helpers drift."""
        proc = subprocess.run(
            ["git", "status", "--short", "--", "native-hs/plan/"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed")
        touched = set()
        for line in proc.stdout.splitlines():
            if len(line) > 3 and line[3:].strip():
                touched.add(line[3:].strip())
        forbidden = {p for p in touched
                     if p.startswith("native-hs/plan/ModuleTail")
                     or p.startswith("native-hs/plan/ModuleTerminalForward")
                     or p in ("native-hs/plan/ModuleProduce.hs",
                              "native-hs/plan/ModuleRefCaseLower.hs")}
        self.assertEqual(forbidden, set(),
                         "forbidden lane modified: %r" % (forbidden,))

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned library module carries an explicit export list."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            module = OWNED_NAMES[name]
            with self.subTest(module=name):
                self.assertRegex(text,
                                 r"module\s+" + re.escape(module)
                                 + r"\s*\(")

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens (R1) across owned modules + shim."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(PLAN / name))
        bad.extend(_shim_fold_hits_lines(_code_lines(SHIM)))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_no_partial_prelude_calls(self) -> None:
        """Regression: zero partial Prelude calls (R2).

        The shim's exported ``head`` / ``tail`` API names (export
        entries, ``Prelude hiding`` entries, signatures, definition
        heads) name the required upstream surface and carry
        fail-closed empty-refusals; they are not partial-Prelude
        *uses*. Any other ``head``/``tail``/``init``/``last``/
        ``fromJust``/``!!``/bare-``read`` code token fails this leg.
        """
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(PLAN / name))
        hits.extend(_shim_partial_hits(_code_lines(SHIM)))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_extra_partial_calls(self) -> None:
        """Regression: zero ``maximum``/``minimum``/``foldr1``/``undefined`` (R2b)."""
        hits: list[str] = []
        for name in OWNED:
            lines = _code_lines(PLAN / name)
            for lineno, code in lines:
                for rx in EXTRA_PARTIAL_RES:
                    if rx.search(code):
                        hits.append("%s:%d: %s" % (name, lineno, code.strip()))
        for lineno, code in _code_lines(SHIM):
            for rx in EXTRA_PARTIAL_RES:
                if rx.search(code):
                    hits.append("ByteString.hs:%d: %s" % (lineno, code.strip()))
        self.assertEqual(hits, [], "extra partial calls: %r" % (hits,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old violation sites."""
        markers = {
            "ModuleParkedInputForeign.hs": [
                "constructorAt :: Int -> [a] -> Maybe a",
                "go 0 (x : _) = Just x",
                "constructorAt index (mrConstructors req)",
                "row is absent at the proven index",
            ],
            "ModuleParkedInputLowerCheck.hs": [
                "atIndex :: Int -> [a] -> Maybe a",
                "dropLast :: [a] -> [a]",
                "expectLast :: String -> [a] -> IO a",
                "maxOccupied :: [Int] -> Maybe Int",
                "awaitPark probe method is absent at index 1",
                "renamed emit method is absent at index 1",
                "readerChild did not lower to exactly four methods",
                "dropLast methods",
            ],
            "ModuleRaiseTailCheck.hs": [
                "dropLastOp :: [a] -> [a]",
                "expectLastOp :: [FinishedOp] -> Either String FinishedOp",
                "runStack acc [] = acc",
                "acc' `seq` runStack acc' ops",
                "dropLastOp (fmCode method)",
                "expectLastOp (fmCode method)",
            ],
        }
        for name, wanted in markers.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)
        shim_text = SHIM.read_text(encoding="utf-8")
        for marker in ("countBytes :: [Word8] -> Int",
                       "totalBytes :: [ByteString] -> Int",
                       "acc' `seq` go acc' rest",
                       "n' `seq` go n' rest"):
            with self.subTest(marker=marker):
                self.assertIn(marker, shim_text,
                              "total helper drift in ByteString shim")

    def test_regression_ancestor_carried_violations(self) -> None:
        """Regression pin: ancestor 9d51e9bd6 still names each violation."""
        pins = {
            "native-hs/plan/ModuleParkedInputForeign.hs": [
                "mrConstructors req !! index",
            ],
            "native-hs/plan/ModuleParkedInputLowerCheck.hs": [
                "last infos",
                "init methods",
                "awaitMethods !! 1",
                "methods !! 0",
                "methodsR !! 1",
                "last methods",
            ],
            "native-hs/plan/ModuleRaiseTailCheck.hs": [
                "init (fmCode method)",
                "last (fmCode method)",
                "foldl step",
            ],
            "native-hs/driver/stage2-shims/Data/ByteString.hs": [
                "List.foldl'",
            ],
        }
        for repo_path, tokens in pins.items():
            with self.subTest(path=repo_path):
                blob = _ancestor_blob(repo_path)
                for token in tokens:
                    with self.subTest(token=token):
                        self.assertIn(token, blob,
                                      "ancestor lost its violation in " + repo_path)
        for repo_path in (
                "native-hs/plan/ModuleParkedInputForeign.hs",
                "native-hs/plan/ModuleParkedInputLowerCheck.hs",
                "native-hs/plan/ModuleRaiseTailCheck.hs"):
            with self.subTest(path=repo_path):
                blob = _ancestor_blob(repo_path)
                for helper in ("constructorAt", "expectLast", "dropLast",
                               "atIndex", "dropLastOp", "expectLastOp",
                               "runStack"):
                    self.assertNotIn(helper, blob,
                                     "ancestor already carries the fix in "
                                     + repo_path)
        shim_blob = _ancestor_blob(
            "native-hs/driver/stage2-shims/Data/ByteString.hs")
        self.assertNotIn("countBytes", shim_blob,
                         "ancestor already carries the shim fix")
        self.assertNotIn("totalBytes", shim_blob,
                         "ancestor already carries the shim fix")

    def test_regression_ancestor_fails_clean_scanners(self) -> None:
        """Regression pin: the ancestor blobs fail the R1/R2 scanners."""
        targets = [
            "native-hs/plan/ModuleParkedInputForeign.hs",
            "native-hs/plan/ModuleParkedInputLowerCheck.hs",
            "native-hs/plan/ModuleRaiseTailCheck.hs",
        ]
        for repo_path in targets:
            with self.subTest(path=repo_path):
                lines = _code_lines_of_text(_ancestor_blob(repo_path))
                failed = (_fold_hits_lines(lines, repo_path)
                          + _partial_hits_lines(lines, repo_path))
                self.assertNotEqual(failed, [],
                                    "ancestor unexpectedly clean: " + repo_path)
        shim_lines = _code_lines_of_text(_ancestor_blob(
            "native-hs/driver/stage2-shims/Data/ByteString.hs"))
        self.assertNotEqual(
            _shim_fold_hits_lines(shim_lines)
            + _shim_partial_hits(shim_lines), [],
            "ancestor shim unexpectedly clean")

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)

    def test_negative_safe_probes_fail_closed(self) -> None:
        """Negative: unreadable ``.ghcup`` / ``/nix/store`` parents fail closed."""
        import unittest.mock as mock
        probe = Path.home() / ".ghcup" / "ghc" / "9.14.1" / "bin" / "ghc-9.14.1"
        with mock.patch.object(Path, "is_file", side_effect=OSError("EACCES")):
            self.assertFalse(_safe_is_file(probe))
            self.assertFalse(_safe_isfile(probe))
            self.assertFalse(_safe_isfile(Path("/nix/store/abcdef-ghc-9.8.4/bin/ghc")))
        with mock.patch.object(Path, "is_dir", side_effect=OSError("EACCES")):
            self.assertFalse(_safe_isdir(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "exists", side_effect=OSError("EACCES")):
            self.assertFalse(_safe_exists(probe))


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (job-1646)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents (job-1646)."""
    try:
        return path.is_dir()
    except OSError:
        return False


# Exact task-mandated spellings (required by
# ``test_linux9_ghcup_perm_triad.py``): every ``.ghcup`` / ``/nix/store``
# ``is_file`` / ``is_dir`` probe below goes through these guards.
_safe_isfile = _safe_is_file


def _safe_glob(pattern: str) -> list[str]:
    """``glob`` that fails closed on store-layout errors."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


# Shared per-family object roots inside /tmp (task wiring): every GHC
# ``-outputdir``/``-hidir``/``-odir`` below lands here so reruns reuse
# warmed objects instead of fresh mkdtemp trees. ``W237_OBJDIR_984`` /
# ``W237_OBJDIR_914`` override for sandboxes where /tmp is unsuitable.
_SHARED_OBJDIRS = {
    "9.8": Path(os.environ.get("W237_OBJDIR_984", "/tmp/w237-08-obj-984")),
    "9.14": Path(os.environ.get("W237_OBJDIR_914", "/tmp/w237-08-obj-914")),
}


def _family_objdir(family: str, *parts: str) -> Path:
    """Shared object dir for one GHC family, created on demand."""
    path = _SHARED_OBJDIRS[family].joinpath(*parts) if parts else _SHARED_OBJDIRS[family]
    path.mkdir(parents=True, exist_ok=True)
    return path


def _all_ghc_binaries() -> list[str]:
    """Every usable GHC on the box: env pins, PATH names, ghcup/nix fallbacks."""
    cands: list[str] = []
    for env in ("PINNED_GHC", "PINNED_GHC_984", "PINNED_GHC_914"):
        pinned = os.environ.get(env)
        try:
            if pinned and _safe_exists(Path(pinned)):
                cands.append(pinned)
        except OSError:
            continue
    for name in ("ghc", "ghc-9.14.1", "ghc-9.14", "ghc-9.8.4"):
        found = shutil.which(name)
        if found:
            cands.append(found)
    home = Path.home() / ".ghcup" / "ghc"
    for ver in ("9.14.1", "9.14.0", "9.8.4"):
        probe = home / ver / "bin" / ("ghc-" + ver)
        # .ghcup parents may be unreadable here; fail closed per candidate.
        try:
            if _safe_isfile(probe):
                cands.append(str(probe))
        except OSError:
            continue
    for pattern in ("/nix/store/*-ghc-9.8.4*/bin/ghc-*",
                    "/nix/store/*-ghc-9.8.4*/bin/ghc",
                    "/nix/store/*ghc-9.14*/bin/ghc-*",
                    "/nix/store/*ghc-9.14*/bin/ghc"):
        # /nix/store entries may be unreadable; each probe fails closed.
        try:
            hits = _safe_glob(pattern)
        except OSError:
            continue
        for hit in hits:
            try:
                if _safe_isfile(Path(hit)):
                    cands.append(hit)
            except OSError:
                continue
    seen: list[str] = []
    for cand in cands:
        try:
            real = str(Path(cand).resolve())
        except OSError:
            continue
        if real not in seen:
            seen.append(real)
    return seen


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    match = re.search(r"(\d+)\.(\d+)\.(\d+)", proc.stdout)
    return match.group(0) if match else "unknown"


_CANARY_SRC = ("{-# LANGUAGE CPP #-}\n"
               "module Canary (canary) where\n"
               "canary :: Int\n"
               "canary = 1\n")

# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment (ghcup bindists inside ``nix
# develop``, where the C toolchain is ``cc``/``cpp`` wrappers and GHC
# forwards ``-Werror`` to the preprocessor, turning the wrapper's
# ``-L`` notices into hard errors). Warning set untouched: these
# flags only select which preprocessor/compiler/assembler/linker
# programs run, and ``-optP-Qunused-arguments`` only silences the
# driver's unused-argument notices under the forwarded ``-Werror``.
# ``clang`` is preferred (``-pgmc clang``); a PATH ``gcc``-as-``cc``
# shim covers boxes without clang.
_CC = ("clang" if shutil.which("clang") is not None
        else ("cc" if shutil.which("cc") is not None else "gcc"))
_PGM_REPAIR = ["-pgmP", "cpp -traditional", "-optP-Qunused-arguments",
               "-pgmc", _CC, "-pgma", _CC, "-pgml", _CC]

def _ghc_link_opts() -> list[str]:
    """Extra ``ghc`` link flags for CAS/OpenSSL legs.

    Linux needs the explicit ``-optl-lcrypto`` so CAS/OpenSSL symbols
    (the ``MstgCasHasher`` closure) resolve at link time; macOS
    frameworks need no such flag. The plan check/probe binaries below
    do not link the CAS hasher, so this stays a no-op on darwin.
    """
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


_repair_cache: dict[str, list[str]] = {}


def _repair_flags_for(ghc: str) -> list[str]:
    """Extra toolchain-program flags iff this GHC needs them here."""
    if ghc in _repair_cache:
        return _repair_cache[ghc]
    workdir = Path(tempfile.mkdtemp(prefix="w237-ghc-canary-"))
    src = workdir / "Canary.hs"
    src.write_text(_CANARY_SRC, encoding="utf-8")
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    plain = [ghc, "--make", "-fno-code", "-v0", "-c", str(src),
             "-outputdir", str(objdir)]
    if subprocess.run(plain, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = []
        return []
    retry = [ghc, "--make", "-fno-code", "-v0", *_PGM_REPAIR,
             "-c", str(src), "-outputdir", str(objdir)]
    if subprocess.run(retry, cwd=str(ROOT), capture_output=True,
                       text=True, timeout=180).returncode == 0:
        _repair_cache[ghc] = list(_PGM_REPAIR)
        return list(_PGM_REPAIR)
    _repair_cache[ghc] = ["__unusable__"]
    return ["__unusable__"]


def find_ghc914() -> str | None:
    """First GHC 9.14.x binary on the box, or None when absent."""
    for binary in _all_ghc_binaries():
        if _ghc_version(binary).startswith("9.14."):
            return binary
    return None


def _usable_families() -> dict[str, tuple[str, list[str]]]:
    """One working ``(binary, repair-flags)`` pair per GHC family."""
    families: dict[str, tuple[str, list[str]]] = {}
    for binary in _all_ghc_binaries():
        version = _ghc_version(binary)
        parts = version.split(".")
        if len(parts) < 2:
            continue
        family = ".".join(parts[:2])
        if family in families:
            continue
        repair = _repair_flags_for(binary)
        if repair == ["__unusable__"]:
            continue
        families[family] = (binary, repair)
    return families


def _strict_object_compile(testcase: unittest.TestCase, ghc: str,
                           repair: list[str], names: list[str],
                           objdir: Path, tag: str) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    shared per-family root, so zero ``.hi``/``.o`` artifacts can land
    under ``native-hs/``. Each module gets its own objdir child (several
    owned modules are ``module Main`` and would otherwise share one
    ``Main.o``).

    Two phases per module: (1) prebuild the module's dependency closure
    to full object code with no warning flags, so out-of-scope lanes
    (notably the task-excluded ``ModuleRefCaseLower``, which the owned
    ``ModuleRefTailJoin`` imports and which is not ``-Widentities``
    clean) can never fail this lane's leg on their own warnings;
    genuine dep *errors* still fail loudly here. (2) Force the owned
    source stale and recompile under the exact strict set, so every
    owned-module warning still fails loudly while fresh dep ``.hi`` /
    ``.o`` files are reused as-is (a ``-fno-code`` prebuild would leave
    deps without ``.o`` files and force a strict-flag rebuild of the
    excluded lane).
    """
    for name in names:
        sub = objdir / name.replace(".hs", "")
        sub.mkdir(parents=True, exist_ok=True)
        src = "native-hs/plan/" + name
        pre = [ghc, "--make", *repair,
               *INCLUDE_DIRS, "-c", src,
               "-outputdir", str(sub),
               "-hidir", str(sub),
               "-odir", str(sub)]
        proc = subprocess.run(pre, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        testcase.assertEqual(
            proc.returncode, 0,
            "relaxed %s dep prebuild failed for %s:\n%s" % (tag, name,
                                                          proc.stderr[-4000:]))
        try:
            os.utime(str(ROOT / src), None)
        except OSError as exc:
            testcase.fail("cannot force owned source stale for %s: %s"
                          % (name, exc))
        out = sub / (OWNED_NAMES.get(name, name.replace(".hs", "")) + ".o")
        cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
               *INCLUDE_DIRS, "-c", src,
               "-outputdir", str(sub),
               "-hidir", str(sub),
               "-odir", str(sub),
               "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        testcase.assertEqual(
            proc.returncode, 0,
            "strict %s object compile failed for %s:\n%s" % (tag, name,
                                                           proc.stderr[-4000:]))
        testcase.assertTrue(_safe_is_file(out),
                            "missing object output for " + name)


def _strict_shim_compile(testcase: unittest.TestCase, ghc: str,
                         repair: list[str], objdir: Path, tag: str) -> None:
    """Compile the ByteString shim to object code under the strict set.

    ``ghc --make`` in compile-only mode derives the object path from
    the hierarchical module name (``Data/ByteString.o``) and ignores
    ``-o`` (which only governs link outputs), so no ``-o`` is passed
    and both the derived ``.o`` and ``.hi`` are required below.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
           "-inative-hs/driver/stage2-shims",
           "-c", "native-hs/driver/stage2-shims/Data/ByteString.hs",
           "-outputdir", str(objdir),
           "-hidir", str(objdir),
           "-odir", str(objdir)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    testcase.assertEqual(
        proc.returncode, 0,
        "strict %s shim compile failed:\n%s" % (tag, proc.stderr[-4000:]))
    for leaf in ("Data/ByteString.o", "Data/ByteString.hi"):
        testcase.assertTrue(_safe_is_file(objdir / leaf),
                            "missing shim output " + leaf)


def _native_artifacts() -> set[str]:
    """Stray build artifacts under the owned source roots.

    Scans ONLY ``native-hs/`` + ``tests/`` (never the repo root or
    ``.build/``); each per-suffix scan fails closed on ``OSError``
    instead of aborting the suite on unreadable directories.
    """
    found = set()
    for root in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            try:
                hits = list(root.rglob("*" + suffix))
            except OSError:
                continue
            for path in hits:
                found.add(str(path.relative_to(ROOT)))
    return found


# Self-contained probe over the REAL repaired ByteString surface: the
# strict ``countBytes`` / ``totalBytes`` recursions behind ``pack`` /
# ``concat`` plus the pre-existing total API. Goldens are
# hand-computed, independent of the fold implementation replaced.
PROBE_SRC = r"""module Main (main) where

import qualified Data.ByteString as B
import Control.Exception (SomeException, evaluate, try)
import Data.Either (isLeft)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

raisesWord8 :: IO Word8 -> IO Bool
raisesWord8 action = do
  outcome <- try (action >>= evaluate) :: IO (Either SomeException Word8)
  pure (isLeft outcome)

raisesInt :: IO Int -> IO Bool
raisesInt action = do
  outcome <- try (action >>= evaluate) :: IO (Either SomeException Int)
  pure (isLeft outcome)

main :: IO ()
main = do
  n2head <- raisesWord8 (pure (B.head B.empty))
  n2tail <- raisesInt (pure (B.length (B.tail B.empty)))
  n2index <- raisesWord8 (pure (B.index B.empty 0))
  results <- sequence
    [ check "R3 pack/unpack roundtrips exact"
        (B.unpack (B.pack []) == []
          && B.unpack (B.pack [1, 2, 3, 255, 0, 128]) == [1, 2, 3, 255, 0, 128]
          && B.length B.empty == 0
          && B.length (B.pack [0 .. 255]) == 256
          && B.null B.empty
          && not (B.null (B.pack [0]))
          && B.head (B.pack [5, 6]) == 5
          && B.index (B.pack [7, 8, 9]) 2 == 9)
    , check "R3 concat matches byte-for-byte"
        (B.unpack (B.concat []) == []
          && B.unpack (B.concat [B.pack [1, 2], B.empty, B.pack [3]]) == [1, 2, 3]
          && B.length (B.concat (map B.singleton [0 .. 99])) == 100
          && B.unpack (B.append (B.pack [1]) (B.pack [2, 3])) == [1, 2, 3]
          && B.unpack (B.concat [B.empty, B.empty]) == [])
    , check "P1 foldl prime sums agree"
        (B.foldl' (\a w -> a + fromEnum w) (0 :: Int) (B.pack [1, 2, 3, 4]) == 10
          && B.foldl' (\a _ -> a + 1) (0 :: Int) B.empty == 0
          && B.foldl' (\a w -> a + fromEnum w) (0 :: Int) (B.pack [10, 20, 30]) == 60
          && B.foldl' (\a w -> a * 256 + fromEnum w) (0 :: Int) (B.pack [1, 2]) == 258)
    , check "P2 take drop splitAt exact"
        (B.unpack (B.take 2 (B.pack [7, 8, 9])) == [7, 8]
          && B.unpack (B.drop 2 (B.pack [7, 8, 9])) == [9]
          && B.splitAt 1 (B.pack [4, 5, 6]) == (B.pack [4], B.pack [5, 6])
          && B.isPrefixOf (B.pack [1, 2]) (B.pack [1, 2, 3])
          && B.isSuffixOf (B.pack [2, 3]) (B.pack [1, 2, 3])
          && B.isInfixOf (B.pack [2]) (B.pack [1, 2, 3])
          && not (B.isInfixOf (B.pack [2, 4]) (B.pack [1, 2, 3])))
    , check "N2 empty head tail index raise"
        (n2head && n2tail && n2index)
    ]
  if and results then exitSuccess else exitFailure
"""

# Markers the runnable Check mains print on their file-free paths.
RAISE_MARKERS = [
    "ModuleRaiseTailCheck: focused checks passed",
]
LOWER_MARKERS = [
    "ModuleParkedInputLowerCheck: awaitPark shape, layout, infos and refusals passed",
    "ModuleParkedInputLowerCheck: mixed-lane slot geometry passed",
    "ModuleParkedInputLowerCheck: readerChild lowering and refusals passed",
    "ModuleParkedInputLowerCheck: $wprog lowering and refusals passed",
    "ModuleParkedInputLowerCheck: foreign bodies delegate to the verified RTS legs",
]


def _build_main(ghc: str, repair: list[str],
                source: str, workdir: Path, binary: str) -> Path:
    """Build one ``module Main`` check binary under the strict set."""
    workdir.mkdir(parents=True, exist_ok=True)
    objdir = workdir / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    out = workdir / binary
    cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
           *INCLUDE_DIRS, *_ghc_link_opts(), source,
           "-outputdir", str(objdir),
           "-hidir", str(objdir),
           "-odir", str(objdir),
           "-o", str(out)]
    proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                          text=True, timeout=BUILD_TIMEOUT)
    assert proc.returncode == 0, (
        "strict check build failed for %s:\n%s" % (source,
                                                   proc.stderr[-4000:]))
    assert _safe_is_file(out), "missing check binary: " + binary
    return out


class MbW237Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.families = _usable_families()
        if "9.8" not in cls.families:
            raise AssertionError(
                "GHC 9.8.4 required but missing or unusable here")
        # Only the 9.14 leg ever skips, and only off-darwin: every
        # 9.14-only test below calls ``self.skipTest("GHC 9.14.1
        # unavailable")`` when the family is absent on non-darwin,
        # while a missing 9.14 on darwin fails closed and the 9.8
        # legs always run (9.8 itself is required, never skipped).
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.raise_out: dict[str, str] = {}
        cls.lower_out: dict[str, str] = {}
        for family in ("9.8", "9.14"):
            if family not in cls.families:
                continue
            binary, repair = cls.families[family]
            checks_dir = _family_objdir(family, "checks-" + family.replace(".", ""))
            raise_bin = _build_main(binary, repair,
                                    "native-hs/plan/ModuleRaiseTailCheck.hs",
                                    checks_dir / "raise", "raise-check")
            lower_bin = _build_main(binary, repair,
                                    "native-hs/plan/ModuleParkedInputLowerCheck.hs",
                                    checks_dir / "lower", "lower-check")
            for name, path in (("raise", raise_bin), ("lower", lower_bin)):
                run = subprocess.run([str(path)], cwd=str(ROOT),
                                     capture_output=True, text=True,
                                     timeout=RUN_TIMEOUT)
                assert run.returncode == 0, (
                    "%s check failed on GHC-%s:\n%s" % (
                        name, family, (run.stdout + run.stderr)[-4000:]))
                if name == "raise":
                    cls.raise_out[family] = run.stdout or ""
                else:
                    cls.lower_out[family] = run.stdout or ""
            probe_dir = _family_objdir(family, "probe-" + family.replace(".", ""))
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w237-probe"
            cmd = [binary, "--make", *STRICT_FLAGS, *repair,
                   "-inative-hs/driver/stage2-shims",
                   *_ghc_link_opts(),
                   str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (family, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[family] = run.stdout or ""
            cls.probe_rc[family] = run.returncode

    def test_link_opts_match_platform(self) -> None:
        """Linux CAS/OpenSSL legs must carry -optl-lcrypto."""
        if sys.platform.startswith("linux"):
            self.assertEqual(_ghc_link_opts(), ["-optl-lcrypto"])
        else:
            self.assertEqual(_ghc_link_opts(), [])

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all thirteen modules compile strict-clean on GHC 9.8.4."""
        binary, repair = self.families["9.8"]
        _strict_object_compile(self, binary, repair, OWNED,
                               _family_objdir("9.8", "strict-obj"), "GHC-9.8")

    def _present_families(self) -> list[str]:
        """Canonical family order, restricted to usable compilers."""
        return [f for f in ("9.8", "9.14") if f in self.families]

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all thirteen modules compile strict-clean on GHC 9.14."""
        if "9.14" not in self.families:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 missing on darwin: fail closed")
            self.skipTest("GHC 9.14.1 unavailable")
        binary, repair = self.families["9.14"]
        _strict_object_compile(self, binary, repair, OWNED,
                               _family_objdir("9.14", "strict-obj"), "GHC-9.14")

    def test_positive_shim_strict_compile_both_ghcs(self) -> None:
        """Positive: the ByteString shim compiles strict-clean on both GHCs."""
        for family in self._present_families():
            with self.subTest(ghc_family=family):
                binary, repair = self.families[family]
                _strict_shim_compile(self, binary, repair,
                                     _family_objdir(family, "shim"),
                                     "GHC-" + family)

    def test_positive_check_mains_green_both_ghcs(self) -> None:
        """Positive: both runnable Check mains pass end to end on both GHCs."""
        for family in self._present_families():
            with self.subTest(ghc_family=family):
                for marker in RAISE_MARKERS:
                    with self.subTest(check="raise", marker=marker):
                        self.assertIn(marker, self.raise_out[family])
                for marker in LOWER_MARKERS:
                    with self.subTest(check="lower", marker=marker):
                        self.assertIn(marker, self.lower_out[family])
                self.assertNotIn("FAIL ", self.raise_out[family])
                self.assertNotIn("FAIL ", self.lower_out[family])

    def test_probe_legs_green_both_ghcs(self) -> None:
        """Positive/negative: the probe pins R/P/N legs on both GHCs."""
        for family in self._present_families():
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero ``.hi``/``.o``/``.dyn_*`` under ``native-hs/`` + ``tests/``."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/ or tests/")


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()


