#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w229-01 unified-declscc-part1 strict totality audit.

Across the eight owned ``native-hs/declscc`` modules of the
unified-ghc-single-binary slice (Goal 0037, INV-QUAL-004):

* zero bare ``foldl'`` (no ``import ... Data.List (foldl')`` anywhere;
  the single strict fold in owned code is the qualified
  ``Map.foldl'`` action counter in ``DeclSccAbiCasStore``);
* zero real partial Prelude calls (``head``/``tail``/``init``/``last``/
  ``fromJust``/``!!``/``read``) in code -- comments and string
  literals are stripped before scanning, so prose words such as
  "tail" or "head receipt" cannot false-positive;
* every owned ``.hs`` file compiles warning-clean under
  ``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
  -Wincomplete-record-updates -Widentities -Wredundant-constraints``
  on BOTH GHC 9.8.4 and GHC 9.14, with all ``-outputdir``/``-hidir``/
  ``-odir``/``-o`` products inside a ``tempfile.TemporaryDirectory()``
  and ZERO ``.hi``/``.o`` stray products under ``native-hs/``.

This triad pins:

* regression: the already-total shapes (no bare folds, no partials,
  strict dual-GHC builds green) plus the exact failing-first
  reproducer shapes each check binary carries (naive digest drift,
  single-leaf cutover, SOURCE-breaker waves, granular-cutoff subset);
* positive: the owned libraries' live behavior through the three
  fully-green check binaries (Boot207Oracle 48/48, BootInterface
  39/39, BootWaveBridge 47/47 on both GHCs) and the nine passing
  as-pattern cases;
* negative: fail-closed refusal of truncated/tampered/unknown inputs
  (u32 framing, backend lanes, SHA-256 receipts, regrouped/inverted
  schedules, orphan boots, corrupt module text), pinned both as
  source-level refusal shapes and as green ``negative:`` runtime
  cases.

Known pre-existing finding (out of this wave's owned paths, reported
not fixed): ``DeclSccAsPatternCheck`` seals 9/11 -- the nested-field
and case-alternative as-pattern positives are refused by the
``MstgLint`` "binder rep drift" check on ``DeclSccToMstg``
desugaring output (``MstgLint.hs`` / ``DeclSccToMstg.hs`` are not
owned by w229-01). The triad pins the exact failing subset so any
new failure breaks the gate while the upstream fix is accepted
automatically.

No ``make`` target is used: the strict builds are driven directly so
the exact warning flags are asserted here. Every ``~/.ghcup`` and
``/nix/store`` existence probe is guarded with ``try/except
OSError``.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"

OWNED_LIBS = [
    "DeclSccAbiCasStore.hs",
    "DeclSccBoot207Oracle.hs",
    "DeclSccBootInterface.hs",
    "DeclSccBootWaveBridge.hs",
]

OWNED_MAINS = [
    "DeclSccAsPatternCheck.hs",
    "DeclSccBoot207OracleCheck.hs",
    "DeclSccBootInterfaceCheck.hs",
    "DeclSccBootWaveBridgeCheck.hs",
]

OWNED = OWNED_LIBS + OWNED_MAINS

# Required by the wave contract; the build adds -O1/-threaded/-rtsopts
# (the documented check-binary invocation) on top.
REQUIRED_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

STRICT_FLAGS = [
    "-O1",
    "-threaded",
    "-rtsopts",
    *REQUIRED_FLAGS,
]

INCLUDES = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

# The two known pre-existing as-pattern failures (see module docstring).
KNOWN_ASPATTERN_FAILURES = {
    "positive: as-pattern inside a nested field",
    "positive: as-pattern in a case alternative",
}

# Nine as-pattern cases that must stay green (the two known
# pre-existing failures in KNOWN_ASPATTERN_FAILURES excluded).
ASPATTERN_PASSES = [
    "regression: as-pattern names a nested constructor field",
    "positive: as-pattern on a variable-field constructor",
    "positive: as-pattern failure falls to the later clause",
    "positive: as-pattern over a literal",
    "positive: as-pattern over a wildcard binds the scrutinee",
    "negative: as-pattern over an unknown constructor refused",
    "negative: ill-typed as-binder use refused",
    "negative: qualified as-binder refused",
    "negative: inexhaustive as-pattern is refused at runtime",
]


def safe_isfile(path: str) -> bool:
    try:
        return Path(path).is_file()
    except OSError:
        return False


def safe_isdir(path: str) -> bool:
    try:
        return Path(path).is_dir()
    except OSError:
        return False


def find_ghc(version: str) -> str | None:
    """Resolve ``ghc-<version>``; every probe is OSError-guarded."""
    override = os.environ.get("W229_GHC_" + version.replace(".", ""))
    if override and safe_isfile(override):
        return override
    found = shutil.which("ghc-" + version)
    if found and safe_isfile(found):
        return found
    home = os.environ.get("HOME", "")
    if home:
        cand = str(Path(home) / ".ghcup" / "bin" / ("ghc-" + version))
        if safe_isfile(cand):
            return cand
    try:
        store = Path("/nix/store")
        if not store.is_dir():
            return None
        cands = sorted(store.glob("ghc-" + version + "/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    return None


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def tool_runs(path: str) -> bool:
    try:
        proc = subprocess.run(
            [path, "--version"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=60,
        )
    except OSError:
        return False
    return proc.returncode == 0


def resolve_tool(names: list[str]) -> str | None:
    for name in names:
        found = shutil.which(name)
        if found and safe_isfile(found) and tool_runs(found):
            return found
    return None


def ensure_gcc(env: dict[str, str], tmp: Path) -> dict[str, str]:
    """Provide a working ``gcc`` for GHC's CPP/link phases.

    Some shells (notably ``nix develop`` on macOS) leave only the
    Apple ``/usr/bin/gcc`` shim, which fails with
    ``tool 'gcc' not found``. The devshell always carries a working
    ``cc``/``clang``; expose it under the ``gcc`` name in a tempdir
    shim so GHC's toolchain probing succeeds unchanged.
    """
    if resolve_tool(["gcc"]) is not None:
        return env
    cc = resolve_tool(["cc", "clang"])
    if cc is None:
        return env
    shim = tmp / "shim"
    try:
        shim.mkdir(parents=True, exist_ok=True)
        link = shim / "gcc"
        try:
            if not link.is_symlink() and not link.exists():
                os.symlink(cc, link)
        except OSError:
            pass
    except OSError:
        return env
    env = dict(env)
    env["PATH"] = str(shim) + ":" + env.get("PATH", "")
    return env


class SourceTotalityTest(unittest.TestCase):
    """Regression: already-total shapes pinned at the source level."""

    def test_no_bare_foldl_anywhere(self) -> None:
        for name in OWNED:
            clean = strip_noise((DECLSCC / name).read_text(encoding="utf-8"))
            stripped = clean.replace("Map.foldl'", "")
            for i, line in enumerate(stripped.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertNotIn(
                    "foldl'", line, "bare foldl' at %s:%d" % (name, i))

    def test_no_unqualified_datalist_foldl_import(self) -> None:
        for name in OWNED:
            text = (DECLSCC / name).read_text(encoding="utf-8")
            self.assertNotRegex(
                text, r"(?m)^import (qualified )?Data\.List.*foldl'",
                "Data.List foldl' import in " + name)

    def test_zero_partial_prelude_calls_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise((DECLSCC / name).read_text(encoding="utf-8"))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_strict_fold_stays_map_qualified(self) -> None:
        text = (DECLSCC / "DeclSccAbiCasStore.hs").read_text(encoding="utf-8")
        self.assertIn("import Data.Map.Strict (Map)", text)
        self.assertIn("Map.foldl'", text)

    def test_fail_closed_shapes_present(self) -> None:
        pins = {
            "DeclSccAbiCasStore.hs": [
                "truncated u32 prefix",
                "unknown backend lane",
                "trailing bytes after entry blobs",
                "envelope stamp differs from entry stamp",
            ],
            "DeclSccBootInterface.hs": [
                "orphan .hs-boot",
                "un-broken SOURCE-less mutual cycle",
                "wrong length",
            ],
            "DeclSccBootWaveBridge.hs": [
                "regroups the canonical waves",
                "inverts the canonical wave order",
                "missing lowering hash",
                "unknown declaration",
            ],
            "DeclSccBoot207Oracle.hs": [
                "un-broken",
                "orphan",
                "inverts",
                "not hex",
            ],
        }
        for name, needles in pins.items():
            text = (DECLSCC / name).read_text(encoding="utf-8")
            for needle in needles:
                with self.subTest(module=name, needle=needle):
                    self.assertIn(needle, text)


class StrictDualGhcBuildTest(unittest.TestCase):
    """Regression: every owned file builds warning-clean on both GHCs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc984 = find_ghc("9.8.4")
        cls.ghc914 = find_ghc("9.14.1")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w229-declscc-part1-"))
        cls.env = ensure_gcc(dict(os.environ), cls.tmp)
        cls.builds: dict[str, subprocess.CompletedProcess[str]] = {}
        cls.outputs: dict[str, str] = {}
        cls.returns: dict[str, int | None] = {}
        for tag, ghc in (("984", cls.ghc984), ("914", cls.ghc914)):
            if ghc is None:
                continue
            obj = cls.tmp / ("obj-" + tag)
            bindir = cls.tmp / "bin"
            obj.mkdir(parents=True, exist_ok=True)
            bindir.mkdir(parents=True, exist_ok=True)
            for name in OWNED:
                key = tag + ":" + name
                cmd = [
                    ghc, "--make", *STRICT_FLAGS, *INCLUDES,
                    "native-hs/declscc/" + name,
                    "-outputdir", str(obj),
                    "-hidir", str(obj),
                    "-odir", str(obj),
                ]
                if name in OWNED_MAINS:
                    cmd += [
                        "-main-is", "Main",
                        "-o", str(bindir / (name[:-3] + "-" + tag)),
                    ]
                proc = run(cmd, cls.env, timeout=1500)
                cls.builds[key] = proc
            for name in OWNED_MAINS:
                bkey = name[:-3] + "-" + tag
                bpath = bindir / bkey
                try:
                    exists = bpath.is_file()
                except OSError:
                    exists = False
                if not exists:
                    cls.returns[bkey] = None
                    cls.outputs[bkey] = ""
                    continue
                proc = run([str(bpath)], cls.env, timeout=600)
                cls.returns[bkey] = proc.returncode
                cls.outputs[bkey] = proc.stdout

    def test_both_ghcs_resolved(self) -> None:
        self.assertIsNotNone(self.ghc984, "GHC 9.8.4 not found")
        self.assertIsNotNone(self.ghc914, "GHC 9.14.1 not found")

    def test_ghc_versions_match(self) -> None:
        assert self.ghc984 is not None and self.ghc914 is not None
        p984 = run([self.ghc984, "--version"], self.env, timeout=120)
        p914 = run([self.ghc914, "--version"], self.env, timeout=120)
        self.assertIn("9.8.4", p984.stdout)
        self.assertIn("9.14", p914.stdout)

    def test_required_flags_used(self) -> None:
        for flag in REQUIRED_FLAGS:
            self.assertIn(flag, STRICT_FLAGS)

    def test_build_env_gcc_runs(self) -> None:
        """GHC's CPP/link phases need a working ``gcc`` in the build env."""
        proc = run(["gcc", "--version"], self.env, timeout=120)
        self.assertEqual(proc.returncode, 0)

    def test_strict_build_clean_both_ghcs(self) -> None:
        for tag in ("984", "914"):
            for name in OWNED:
                with self.subTest(ghc=tag, module=name):
                    proc = self.builds[tag + ":" + name]
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="strict build failed for %s on GHC %s:\n%s"
                        % (name, tag, proc.stdout[-4000:]),
                    )

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- regression: failing-first reproducer shapes ------------------
    def test_regression_markers_green(self) -> None:
        markers = {
            "DeclSccBoot207OracleCheck-914": [
                "regression: naive arrival-order digest drifts under permutation",
                "regression: body edit recompiles exactly the leaf SCC",
            ],
            "DeclSccBootInterfaceCheck-914": [
                "regression: SOURCE breaker plans deterministic waves",
                "regression: granular cutoff is a strict subset of coarse",
            ],
            "DeclSccBootWaveBridgeCheck-914": [
                "regression: parallel lowering ignores schedule permutation",
                "regression: granular cutoff is a strict subset of coarse",
            ],
            "DeclSccAsPatternCheck-914": [
                "regression: as-pattern names a nested constructor field",
            ],
        }
        for key, names in markers.items():
            for marker in names:
                with self.subTest(binary=key, case=marker):
                    self.assertIn("ok - " + marker, self.outputs[key])

    # -- positive: owned behavior executes ----------------------------
    def test_positive_full_suites_green(self) -> None:
        expected = {
            "DeclSccBoot207OracleCheck": "48 checks green, 0 failed",
            "DeclSccBootInterfaceCheck": "39 checks green, 0 failed",
            "DeclSccBootWaveBridgeCheck": "47 checks green, 0 failed",
        }
        for tag in ("984", "914"):
            for short, summary in expected.items():
                key = short + "-" + tag
                with self.subTest(binary=key):
                    self.assertEqual(self.returns[key], 0)
                    self.assertIn(summary, self.outputs[key])

    def test_positive_markers_present(self) -> None:
        markers = {
            "DeclSccBoot207OracleCheck-914":
                "positive: cold whole-graph rebuild seals every SCC",
            "DeclSccBootInterfaceCheck-914":
                "positive: matching boot signatures seal",
            "DeclSccBootWaveBridgeCheck-914":
                "positive: deep interface edit invalidates exactly its cone",
        }
        for key, marker in markers.items():
            with self.subTest(binary=key, case=marker):
                self.assertIn("ok - " + marker, self.outputs[key])

    def test_aspattern_nine_passes_held(self) -> None:
        for tag in ("984", "914"):
            out = self.outputs["DeclSccAsPatternCheck-" + tag]
            for marker in ASPATTERN_PASSES:
                with self.subTest(ghc=tag, case=marker):
                    self.assertIn("ok - " + marker, out)

    def test_aspattern_only_known_failures(self) -> None:
        """Pin the pre-existing non-owned defect; new failures break."""
        for tag in ("984", "914"):
            out = self.outputs["DeclSccAsPatternCheck-" + tag]
            fails = [
                line[len("FAIL - "):]
                for line in out.splitlines()
                if line.startswith("FAIL - ")
            ]
            with self.subTest(ghc=tag):
                self.assertTrue(
                    set(fails) <= KNOWN_ASPATTERN_FAILURES,
                    "unexpected as-pattern failures: %s" % sorted(set(fails)),
                )

    # -- negative: fail-closed refusals --------------------------------
    def test_negative_cases_green(self) -> None:
        markers = {
            "DeclSccBoot207OracleCheck-914": [
                "negative: tampered chunk digest refused",
                "negative: corrupt module text fails parsing",
            ],
            "DeclSccBootInterfaceCheck-914": [
                "negative: boot signature mismatch refused",
                "negative: orphan .hs-boot without .hs refused",
            ],
            "DeclSccBootWaveBridgeCheck-914": [
                "negative: regrouped schedule refused",
                "negative: missing lowering hash refused",
            ],
            "DeclSccAsPatternCheck-914": [
                "negative: qualified as-binder refused",
            ],
        }
        for key, names in markers.items():
            for marker in names:
                with self.subTest(binary=key, case=marker):
                    self.assertIn("ok - " + marker, self.outputs[key])

    def test_no_unexpected_fail_lines(self) -> None:
        for tag in ("984", "914"):
            for short in (
                "DeclSccBoot207OracleCheck",
                "DeclSccBootInterfaceCheck",
                "DeclSccBootWaveBridgeCheck",
            ):
                key = short + "-" + tag
                with self.subTest(binary=key):
                    self.assertNotIn("FAIL", self.outputs[key])


if __name__ == "__main__":
    unittest.main()

