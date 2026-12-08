#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w241 MSTG PkgCas / UnifiedGhcdDaemon / PureThParser / DeclScc totality.

Strict totality audit (Goal 0005, INV-QUAL-004) over the twelve owned
modules:

* ``native-hs/mstg/PkgCasFormat.hs``
* ``native-hs/mstg/PkgCasHash.hs``
* ``native-hs/mstg/PkgCasPhaseHook.hs``
* ``native-hs/mstg/PkgCasReader.hs``
* ``native-hs/mstg/PkgCasWriter.hs``
* ``native-hs/mstg/UnifiedGhcdDaemon.hs``
* ``native-hs/mstg/UnifiedMstgDriverMain.hs``
* ``native-hs/mstg/WayDynShim.hs``
* ``native-hs/mstg/AbiReusePlanner.hs``
* ``native-hs/mstg/PureThParser.hs``
* ``native-hs/mstg/UnifiedCliFlags.hs``
* ``native-hs/mstg/GHC/Driver/DeclScc.hs``

Audit outcome (this wave): one genuine defect found and fixed in this
same slice -- ``PkgCasWriter.buildPkgCas`` computed module-record
bounds with the partial ``minimum``/``maximum`` (which throw on
``[]``). The fix replaces them with the total strict tail-recursive
``minMaxRec`` plus an explicit ``[]`` fail-closed arm
(``Left "module records empty"``). Every other owned module was
already total: zero banned partial Prelude calls in code position,
zero lazy ``foldl``, zero bare ``foldl'`` (every strict fold is
module-qualified: ``B.foldl'``/``BS.foldl'``/``Data.List.foldl'``/
``Foldable.foldl'``/``Map.foldl'``/``Map.foldlWithKey'``), and zero
bare ``error`` bottoms.

This triad pins:

* regression: the exact fixed defect (pinned tree still carries
  ``minimum recs``/``maximum recs`` so this gate fails there;
  working tree carries ``minMaxRec``), source-level totality (no
  banned partials, qualified-only strict folds, exact ``Note``
  titles), working-tree owned bytes identical to the pinned tree
  except the single ``PkgCasWriter.hs`` fix, and strict dual-GHC
  builds warning-clean;
* positive: live behavior of the audited paths (DeclScc membership/
  layer queries, strict CLI suffix/backend/response-file verdicts,
  Template-Haskell splice-unit parses, ABI reuse-cone queries);
* negative: fail-closed refusal of malformed inputs (empty/garbage
  splice units, trailing quote payload, unterminated quotes,
  trailing backslashes, empty/unknown backends and targets,
  duplicate layer claims).

Pinned revision: ``602014ea74f5fb162976918a2136376a202e2646``. Every
git expectation is resolved from that revision explicitly -- never
from ``HEAD`` -- so the gate keeps judging the audited tree even
after later commits land.

Known pre-existing finding (outside the owned paths, reported not
fixed): non-owned ``native-hs/mstg/RealGhcHi.hs`` uses GHC 9.14-only
``GHC.*`` APIs (``CompressionIFace``, ``mkIfLclName``,
``sortAvails``, ``IfaceTopEnv``, ...), so the ``UnifiedGhcdDaemon``
dependency closure cannot typecheck under GHC 9.8.4 -- and neither
can the ``UnifiedMstgDriverMain`` closure, which imports the daemon.
Only the daemon root imports ``RealGhcHi`` directly among owned
files (pinned by source grep); the gate asserts the 9.8.4
daemon+driver-closure failure carries zero diagnostics referencing
owned paths instead of weakening the owned 9.8.4 requirement.

Strict checks use ``-fno-code``: every asserted warning fires during
rename/typecheck, so no codegen products are needed and the gate
stays crisp. All ``-outputdir``/``-hidir``/``-odir`` products live in
one shared ``tempfile`` directory per GHC, and the suite asserts ZERO
``.hi``/``.o`` strays under ``native-hs/`` and ``tests/``.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PINNED = "602014ea74f5fb162976918a2136376a202e2646"

OWNED = [
    "native-hs/mstg/PkgCasFormat.hs",
    "native-hs/mstg/PkgCasHash.hs",
    "native-hs/mstg/PkgCasPhaseHook.hs",
    "native-hs/mstg/PkgCasReader.hs",
    "native-hs/mstg/PkgCasWriter.hs",
    "native-hs/mstg/UnifiedGhcdDaemon.hs",
    "native-hs/mstg/UnifiedMstgDriverMain.hs",
    "native-hs/mstg/WayDynShim.hs",
    "native-hs/mstg/AbiReusePlanner.hs",
    "native-hs/mstg/PureThParser.hs",
    "native-hs/mstg/UnifiedCliFlags.hs",
    "native-hs/mstg/GHC/Driver/DeclScc.hs",
]

DAEMON = "native-hs/mstg/UnifiedGhcdDaemon.hs"
DRIVER = "native-hs/mstg/UnifiedMstgDriverMain.hs"

# Owned files whose full dependency closure is strict-clean under
# GHC 9.8.4. Only the daemon root reaches the non-owned 9.14-only
# RealGhcHi.hs directly (pinned by
# test_only_daemon_imports_real_ghc_hi), and the driver root reaches
# it through the daemon (pinned by test_driver_main_imports_daemon).
# Both are covered by
# test_ghc984_daemon_driver_failure_is_external_only.
OWNED_984_CLEAN = [p for p in OWNED if p not in (DAEMON, DRIVER)]

REQUIRED_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-fno-code",
]

INCLUDES = [
    "-inative-hs/clr/",
    "-inative-hs/codegen/",
    "-inative-hs/declscc/",
    "-inative-hs/driver/",
    "-inative-hs/frontend-tools/",
    "-inative-hs/ghcd/",
    "-inative-hs/jstg/",
    "-inative-hs/llvm/",
    "-inative-hs/mstg/",
    "-inative-hs/native-cli/",
    "-inative-hs/plan/",
    "-inative-hs/wasmgc/",
]

PACKAGES = [
    "-package", "ghc",
    "-package", "ghc-boot",
    "-package", "containers",
]

# Banned partials in code position: partial Prelude projections, bare
# read, maximum/minimum, undefined, and the !! index operator. (Lazy
# foldl and bare foldl' are pinned by dedicated fold tests below.)
PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|maximum|minimum|undefined)\b"
    r"|(?<![\w'])read\b"
    r"|(?<![\w'!])!!(?![\w'!=])"
)

# Every strict fold spelling allowed in owned code: module-qualified
# only, so no bare Prelude foldl' can slip in.
QUALIFIED_FOLDS = (
    "B.foldl'",
    "BS.foldl'",
    "Data.List.foldl'",
    "Foldable.foldl'",
    "Map.foldl'",
    "Map.foldlWithKey'",
)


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
    override = os.environ.get("W241_GHC_" + version.replace(".", ""))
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
        cand2 = str(
            Path(home) / ".ghcup" / "ghc" / version / "bin" / ("ghc-" + version))
        if safe_isfile(cand2):
            return cand2
    try:
        store = Path("/nix/store")
        if not safe_isdir(str(store)):
            return None
        cands = sorted(store.glob("ghc-" + version + "/bin/ghc"))
    except OSError:
        return None
    for candp in cands:
        try:
            if candp.is_file():
                return str(candp)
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


def git(args: list[str], timeout: int = 120) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", "-C", str(ROOT), *args],
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def resolve_tool(names: list[str]) -> str | None:
    for name in names:
        found = shutil.which(name)
        if found and safe_isfile(found):
            return found
    return None


def ensure_gcc(env: dict[str, str], tmp: Path) -> dict[str, str]:
    """Provide a working ``gcc`` for GHC's CPP/toolchain probing.

    Some shells leave only a stub ``/usr/bin/gcc``; expose a real
    ``cc``/``clang`` under the ``gcc`` name in a tempdir shim so GHC's
    toolchain probing succeeds unchanged.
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


def read_working(rel: str) -> str:
    try:
        return (ROOT / rel).read_text(encoding="utf-8")
    except OSError as exc:
        raise AssertionError("cannot read %s: %s" % (rel, exc))


class PinnedRevisionTest(unittest.TestCase):
    """Regression: the audit judges the pinned tree, never HEAD."""

    def test_pinned_revision_exists(self) -> None:
        proc = git(["cat-file", "-t", PINNED])
        self.assertEqual(proc.returncode, 0, proc.stdout)
        self.assertEqual(proc.stdout.strip(), "commit")

    def test_diff_vs_pinned_is_only_pkgcaswriter(self) -> None:
        """The single-file fix: only PkgCasWriter.hs differs."""
        proc = git(["diff", "--name-only", PINNED, "--", *OWNED])
        self.assertEqual(proc.returncode, 0, proc.stdout)
        self.assertEqual(sorted(proc.stdout.split()),
                         ["native-hs/mstg/PkgCasWriter.hs"])

    def test_pinned_tree_had_minmax_partial(self) -> None:
        """Failing-first pin: the pinned tree carries the defect."""
        proc = git(["show", PINNED + ":native-hs/mstg/PkgCasWriter.hs"])
        self.assertEqual(proc.returncode, 0, proc.stdout)
        self.assertIn("minimum recs", proc.stdout)
        self.assertIn("maximum recs", proc.stdout)

    def test_working_tree_total_minmax(self) -> None:
        """The fix: total strict minMaxRec, empty list fails closed."""
        text = read_working("native-hs/mstg/PkgCasWriter.hs")
        clean = strip_noise(text)
        self.assertNotIn("minimum", clean)
        self.assertNotIn("maximum", clean)
        self.assertIn("minMaxRec :: Int -> [Int] -> (Int, Int)", text)
        self.assertIn("let (lo, hi) = minMaxRec r0 rs", text)
        self.assertIn('"module records empty"', text)
        self.assertIn('"module records not contiguous"', text)

    def test_only_daemon_imports_real_ghc_hi(self) -> None:
        """Justifies the 9.8.4 split: only the daemon reaches RealGhcHi."""
        importers = []
        for rel in OWNED:
            text = read_working(rel)
            for line in strip_noise(text).splitlines():
                if re.search(r"^import\s+(qualified\s+)?RealGhcHi\b", line):
                    importers.append(rel)
        self.assertEqual(importers, [DAEMON])

    def test_driver_main_imports_daemon(self) -> None:
        """The driver root reaches RealGhcHi through the daemon."""
        text = read_working(DRIVER)
        imports = [line for line in strip_noise(text).splitlines()
                   if re.search(r"^import\s+(qualified\s+)?"
                                r"UnifiedGhcdDaemon\b", line)]
        self.assertEqual(len(imports), 1, imports)


class SourceTotalityTest(unittest.TestCase):
    """Regression: total source shapes pinned at the source level."""

    def test_no_banned_partials_in_code(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = read_working(rel)
                clean = strip_noise(text)
                self.assertEqual(PARTIAL.findall(clean), [],
                                 "partial Prelude call in " + rel)

    def test_scanner_ignores_comments_and_strings(self) -> None:
        # Negative control: the scanner itself must not flag prose.
        sample = (
            '-- head receipt, tail of the list\n'
            'x = "init last fromJust" ++ readFile f\n'
            'y = lsScope -- minimum over binders\n'
        )
        self.assertEqual(PARTIAL.findall(strip_noise(sample)), [])
        # ... while still catching a real partial in code position.
        self.assertEqual(PARTIAL.findall(strip_noise("ys = minimum xs\n")),
                         ["minimum"])

    def test_no_lazy_foldl_no_bare_foldl_prime(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = read_working(rel)
                clean = strip_noise(text)
                for i, line in enumerate(clean.splitlines(), 1):
                    if line.strip().startswith("import"):
                        continue
                    probe = line
                    for spelling in QUALIFIED_FOLDS:
                        probe = probe.replace(spelling, "")
                    self.assertNotIn("foldl", probe,
                                     "lazy/bare fold at %s:%d" % (rel, i))

    def test_every_foldl_prime_is_qualified(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = read_working(rel)
                clean = strip_noise(text)
                code_lines = [line for line in clean.splitlines()
                              if not line.strip().startswith("import")]
                bare = re.findall(r"(?<![\w.'])foldl'",
                                  "\n".join(code_lines))
                self.assertEqual(bare, [],
                                 "bare foldl' in " + rel)

    def test_no_bare_error_bottoms(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                text = read_working(rel)
                clean = strip_noise(text)
                self.assertEqual(
                    re.findall(r"(?<![\w'])error\b", clean), [],
                    "bare error bottom in " + rel)

    def test_fail_closed_shapes_present(self) -> None:
        pins = {
            "native-hs/mstg/PkgCasWriter.hs": [
                "module records empty",
                "module records not contiguous",
            ],
            "native-hs/mstg/PkgCasReader.hs": [
                "ambiguous bucket",
            ],
            "native-hs/mstg/UnifiedCliFlags.hs": [
                "empty --backend name",
                "unknown backend",
                "unterminated single quote in response file",
                "trailing backslash in response file",
            ],
            "native-hs/mstg/UnifiedMstgDriverMain.hs": [
                "error: --show-iface cannot read file",
                "error: input file does not exist",
            ],
            "native-hs/mstg/WayDynShim.hs": [
                "cannot read link",
            ],
            "native-hs/mstg/PkgCasPhaseHook.hs": [
                "PkgCasMiss",
            ],
            "native-hs/mstg/GHC/Driver/DeclScc.hs": [
                "claimed by two layers",
            ],
        }
        for rel, needles in pins.items():
            text = read_working(rel)
            for needle in needles:
                with self.subTest(path=rel, needle=needle):
                    self.assertIn(needle, text)

    def test_note_comments_preserved(self) -> None:
        for rel in OWNED:
            with self.subTest(path=rel):
                working = read_working(rel)
                proc = git(["show", PINNED + ":" + rel])
                self.assertEqual(proc.returncode, 0, proc.stdout)
                want = sorted(re.findall(r"Note \[([^\]]+)\]", proc.stdout))
                got = sorted(re.findall(r"Note \[([^\]]+)\]", working))
                if not want:
                    self.assertEqual(got, [],
                                     "new Note appeared in " + rel)
                else:
                    self.assertEqual(got, want,
                                     "Note comments changed in " + rel)


class StrictDualGhcBuildTest(unittest.TestCase):
    """Regression: owned files compile warning-clean on both GHCs.

    Every asserted warning fires during rename/typecheck, so
    ``-fno-code`` keeps the gate crisp. One shared ``-outputdir`` per
    GHC is reused across the checks in this class.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc984 = find_ghc("9.8.4")
        cls.ghc914 = find_ghc("9.14.1")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w241-mstg-cas-totality-"))
        cls.env = ensure_gcc(dict(os.environ), cls.tmp)
        cls.strict914: subprocess.CompletedProcess[str] | None = None
        cls.strict984: subprocess.CompletedProcess[str] | None = None
        cls.daemon984: subprocess.CompletedProcess[str] | None = None
        if cls.ghc914 is not None:
            obj = cls.tmp / "obj-914"
            try:
                obj.mkdir(parents=True, exist_ok=True)
            except OSError:
                pass
            cls.strict914 = run(
                [cls.ghc914, *REQUIRED_FLAGS, *INCLUDES, *PACKAGES,
                 *OWNED,
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=1200)
        if cls.ghc984 is not None:
            obj = cls.tmp / "obj-984"
            try:
                obj.mkdir(parents=True, exist_ok=True)
            except OSError:
                pass
            cls.strict984 = run(
                [cls.ghc984, *REQUIRED_FLAGS, *INCLUDES, *PACKAGES,
                 *OWNED_984_CLEAN,
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=1200)
            # The daemon+driver closure under 9.8.4: must fail (the
            # pre-existing non-owned RealGhcHi.hs 9.14-only GHC API
            # use, reached directly by the daemon and through it by
            # the driver) with zero diagnostics in owned files.
            cls.daemon984 = run(
                [cls.ghc984, *REQUIRED_FLAGS, *INCLUDES, *PACKAGES,
                 DAEMON, DRIVER,
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=1200)

    def test_ghc984_resolved(self) -> None:
        """Baseline: GHC 9.8.4 is required on every host (fails if absent)."""
        self.assertIsNotNone(self.ghc984, "GHC 9.8.4 not found")

    def test_ghc914_resolved_or_skip(self) -> None:
        """GHC 9.14.1 is optional: skip exactly its legs when absent."""
        if self.ghc914 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        self.assertIsNotNone(self.ghc914)

    def test_strict_ghc914_all_owned(self) -> None:
        if self.strict914 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        self.assertEqual(self.strict914.returncode, 0,
                         self.strict914.stdout[-6000:])

    def test_strict_ghc984_non_daemon(self) -> None:
        self.assertIsNotNone(self.strict984)
        assert self.strict984 is not None
        self.assertEqual(self.strict984.returncode, 0,
                         self.strict984.stdout[-6000:])

    def test_ghc984_daemon_driver_failure_is_external_only(self) -> None:
        self.assertIsNotNone(self.daemon984)
        assert self.daemon984 is not None
        self.assertNotEqual(self.daemon984.returncode, 0,
                            "expected the pre-existing 9.8.4 RealGhcHi "
                            "closure failure; update this gate if "
                            "RealGhcHi was ported")
        owned_hits = [
            line for line in self.daemon984.stdout.splitlines()
            if re.search(r"native-hs/mstg/\S+\.hs:\d+", line)
            and "RealGhcHi.hs" not in line]
        self.assertEqual(owned_hits, [],
                         "9.8.4 diagnostics reference owned files: %r"
                         % owned_hits[:5])
        self.assertIn("RealGhcHi.hs", self.daemon984.stdout)

    def test_no_stray_products(self) -> None:
        strays = []
        for top in ("native-hs", "tests"):
            for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
                try:
                    strays += [str(p) for p in (ROOT / top).rglob(
                        "*" + suffix)]
                except OSError:
                    pass
        self.assertEqual(strays, [])


PROBE_DECL_SCC = r'''import GHC.Driver.DeclScc
main :: IO ()
main = do
  print (sccMemberSet [["a","b"],["c"]])
  print (countLayerMembers [[["a","b"],["c"]],[["d"]]])
  print (layerIndexOf [[["a"],["b"]],[["c"]]])
  print (layerIndexOf [[["a"]],[["a"]]])
  putStrLn "PROBE_DONE"
'''

PROBE_CLI = r'''import UnifiedCliFlags
main :: IO ()
main = do
  print (parseOptSuffix "")
  print (parseOptSuffix "2")
  print (parseOptSuffix "99")
  print (parseOptSuffix "x")
  print (parseBackendName "jvm")
  print (parseBackendName "")
  print (parseBackendName "bogus")
  print (resolveTargetBackend "jvm25")
  print (resolveTargetBackend "bogus")
  print (splitResponseArgs "a \"b c\" 'd e'")
  print (splitResponseArgs "a 'unterminated")
  print (splitResponseArgs "trailing\\")
  print maxResponseDepth
  putStrLn "PROBE_DONE"
'''

PROBE_PARSER = r'''import PureThParser
main :: IO ()
main = do
  print (parseSpliceUnit "[e| 1 |]")
  print (parseSpliceUnit "foo")
  print (parseSpliceUnit "'foo")
  print (parseSpliceUnit "[d| f :: Int |]")
  print (parseSpliceUnit "")
  print (parseSpliceUnit "[e| |]")
  print (parseSpliceUnit "[e| 1 |] trailing")
  putStrLn "PROBE_DONE"
'''

PROBE_ABI = r'''import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import AbiReusePlanner
main :: IO ()
main = do
  let g = DependencyGraph (Map.fromList [("a",["b"]),("c",["b"])])
  print (reverseDependents g)
  print (reverseDependents emptyGraph)
  print (transitiveCone (reverseDependents g) (Set.fromList ["b"]))
  print (transitiveCone (reverseDependents g) Set.empty)
  putStrLn "PROBE_DONE"
'''


class BehaviorProbeTest(unittest.TestCase):
    """Positive/negative live behavior of the audited total paths."""

    @classmethod
    def setUpClass(cls) -> None:
        # GHC 9.14.1 is preferred for the probes, but every probe below
        # is version-agnostic: fall back to GHC 9.8.4 when 9.14.1 is
        # absent, so a 9.8-only host still builds and runs them instead
        # of failing on a hard 9.14 demand.
        cls.ghc = find_ghc("9.14.1") or find_ghc("9.8.4")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w241-mstg-cas-probe-"))
        cls.env = ensure_gcc(dict(os.environ), cls.tmp)
        cls.declscc_out = ""
        cls.cli_out = ""
        cls.parser_out = ""
        cls.abi_out = ""
        if cls.ghc is None:
            return
        probes = {
            "probe_declscc.hs": (PROBE_DECL_SCC, "declscc_out"),
            "probe_cli.hs": (PROBE_CLI, "cli_out"),
            "probe_parser.hs": (PROBE_PARSER, "parser_out"),
            "probe_abi.hs": (PROBE_ABI, "abi_out"),
        }
        obj = cls.tmp / "probe-obj"
        try:
            obj.mkdir(parents=True, exist_ok=True)
        except OSError:
            pass
        for name, (source, attr) in probes.items():
            probe = cls.tmp / name
            try:
                probe.write_text(source, encoding="utf-8")
            except OSError:
                continue
            assert cls.ghc is not None
            proc = run(
                [cls.ghc, "-e", "main",
                 *INCLUDES, *PACKAGES, str(probe),
                 "-outputdir", str(obj), "-hidir", str(obj),
                 "-odir", str(obj)],
                cls.env, timeout=900)
            setattr(cls, attr, proc.stdout)

    def require_probe(self, out: str) -> None:
        self.assertIsNotNone(self.ghc, "no GHC available for probe")
        self.assertIn("PROBE_DONE", out, out[-4000:])

    def test_positive_declscc_queries(self) -> None:
        self.require_probe(self.declscc_out)
        self.assertIn('fromList ["a","b","c"]', self.declscc_out)
        self.assertIn("\n4\n", "\n" + self.declscc_out)
        self.assertIn('Just (fromList [("a",0),("b",0),("c",1)])',
                      self.declscc_out)

    def test_negative_declscc_duplicate_claim(self) -> None:
        self.require_probe(self.declscc_out)
        self.assertIn("\nNothing\n", "\n" + self.declscc_out)

    def test_positive_cli_suffix_and_backends(self) -> None:
        self.require_probe(self.cli_out)
        out_lines = self.cli_out.splitlines()
        self.assertEqual(out_lines[0], "Just 1")
        self.assertEqual(out_lines[1], "Just 2")
        self.assertEqual(out_lines[2], "Just 2")
        self.assertEqual(out_lines[3], "Nothing")
        self.assertEqual(out_lines[4], 'Right "jvm"')
        self.assertEqual(out_lines[5],
                         'Left "empty --backend name '
                         '(want clr|jvm|llvm|ncg|wasmgc)"')
        self.assertEqual(out_lines[6],
                         'Left "unknown backend: bogus '
                         '(want clr|jvm|llvm|ncg|wasmgc)"')
        self.assertEqual(out_lines[7], 'Right "jvm"')
        self.assertEqual(out_lines[8],
                         'Left "unknown target: bogus (want jvm25|clr10|'
                         'wasmgc|llvm-phaseB|aarch64-apple-darwin)"')
        self.assertEqual(out_lines[9], 'Right ["a","b c","d e"]')
        self.assertEqual(out_lines[12], "16")

    def test_negative_cli_refusals(self) -> None:
        self.require_probe(self.cli_out)
        out_lines = self.cli_out.splitlines()
        self.assertEqual(out_lines[10],
                         'Left "unterminated single quote in response file"')
        self.assertEqual(out_lines[11],
                         'Left "trailing backslash in response file"')

    def test_positive_parser_units(self) -> None:
        self.require_probe(self.parser_out)
        out_lines = self.parser_out.splitlines()
        self.assertEqual(
            out_lines[0], "Right (UnitQuoteExp (LitE (IntegerL 1)))")
        self.assertIn("UnitQuoteExp (VarE", out_lines[1])
        self.assertIn("UnitVarQuote", out_lines[2])
        self.assertIn("UnitQuoteDec", out_lines[3])
        self.assertIn("SigD", out_lines[3])

    def test_negative_parser_refusals(self) -> None:
        self.require_probe(self.parser_out)
        out_lines = self.parser_out.splitlines()
        self.assertIn("unexpected end of input", out_lines[4])
        self.assertIn("unexpected end of input", out_lines[5])
        self.assertIn("trailing input after quote", out_lines[6])

    def test_positive_abi_cones(self) -> None:
        self.require_probe(self.abi_out)
        out_lines = self.abi_out.splitlines()
        self.assertEqual(out_lines[0], 'fromList [("b",["c","a"])]')
        self.assertEqual(out_lines[1], "fromList []")
        self.assertEqual(out_lines[2], 'fromList ["a","b","c"]')
        self.assertEqual(out_lines[3], "fromList []")


if __name__ == "__main__":
    unittest.main()
