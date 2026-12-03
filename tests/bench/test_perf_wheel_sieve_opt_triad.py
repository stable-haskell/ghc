# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the general staged-PAP forward-splice slice
(perf-parity-100pct / alpha.1, wheel-sieve1 NoFib warm >2x).

Slice: a new 100% general ``JstgOpt`` pass, ``pap-forward-splice``
(``PapForwardSplicePass`` + ``Note [Pap-forward splice]``), wired into the
default pipeline immediately after ``staged-pap-complete``. A let-staged
partial application whose only use forwards extra arguments splices the
staged arguments into the forwarding call, for any callee including
external imports whose arity no same-document binding proves. Each spliced
site drops one ``Pap`` allocation plus its update traffic and routes the
application through the same entry points Codegen already lowers for the
fused shape instead of the generic staging-thunk apply. The rule is keyed
only on binder keys, formal counts, update markers, tick paths, and
expression shapes.

Profiling (Temurin 25, real pinned-GHC JSTG of
``benchmarks/suite/tier2/wheel-sieve1/Main.hs``): the surviving warm cost
is per-step thunk allocation (a ``mod`` thunk plus a survivor tail thunk
per filter step), ``Pap`` chains (the ``(< bound)`` staging rebuilt per
counting iteration and applied per element through generic apply), and
``Closure`` boxing in the recursive infinite-list/modulo loops. Native GHC
``-O2`` unboxes the filter loop (``remInt#`` + sign-adjustment tower with
join points). The general fix on the compiler side is to splice staged
chains wherever a same-document shape proves it sound. Frontend reality
splits by level: at ``-O0`` the benchmark module itself still carries the
staged ``(< bound)`` chain (single forwarding use through the ``takeWhile``
wrapper) and the pass splices it; at ``-O1`` GHC already eliminates that
chain from the module (the only ``-O1`` candidates are a saturated call
passed as a value and a saturated known self-call, both correctly left
alone), while the shipped ``-O1`` base-library documents still carry
spliceable stagings (``GHC.Internal.List`` sum/product/maximum/minimum
workers, ``Foldable``, ``Real``, and fifteen more). The sieve tower itself
is algorithmically inherent (every prime layer must filter the remaining
stream); case-of-known-con residue after the current pipeline is zero. The
triad pins the ``-O0`` module dump firing (staging count drops, rewrite
counters fire, output verifies), the ``-O1`` library document firing, the
``-O1`` module document staying stably rewrite-free, and the native
small-input oracle.

+ / - / regression:
  * regression: the ``Note [Pap-forward splice]`` marker and the new pass
    exist, the ``PapForwardSpliceCheck`` Java check runs green under
    ``-Xverify:all``, and a staged external import applied through a
    nested wrapper splices exactly once while ``staged-pap-complete``
    alone provably leaves the same document unchanged (external callee
    plus nested-closure use: both vetoes hold). Fails before the slice
    (marker + pass + check absent).
  * positive (+): the check's exec legs agree byte-identically pre/post
    (``entry 10 20 5 = 35``), the wired ``default`` pipeline carries the
    splice end to end, the production ``current`` cost-centre spelling
    splices, the real ``-O0`` wheel-sieve1 document loses its staging
    binding through the pass with verify-clean output, the real ``-O1``
    base-library document loses staging bindings, and the pinned native
    oracle still prints its checksum.
  * negative (-): multi-use fans, value uses, bare enters, self-staging
    cycles, callee self-reference, shadowed staged keys, tick crossings,
    recursive and no-escape groups, jumped-to stagings, top-level staging
    members, dead-end local callees, known-arity mismatches,
    non-application right-hand sides, and constructor callees never
    rewrite (fail closed); the ``-O1`` module document stays stably
    rewrite-free (its only candidates are saturated/value shapes);
    ``none`` (the empty pipeline) stays the identity; the slice adds no
    flags (the audit reports no unregistered flag and no slice-path
    mention); no workload/benchmark/function identity in the slice files.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
OPT = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"
PASS = OPT / "PapForwardSplicePass.java"
CHECK = (
    REPO / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
    / "PapForwardSpliceCheck.java"
)
PIN = REPO / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / "Wave34TTmcSlabJsonSub2xCheck.java"

MARKER = "Note [Pap-forward splice]"
PASS_CHECK = "ghcjvm.compiler.PapForwardSpliceCheck"
PASS_TALLY = "pap-forward-splice-cases ok"
WAVE34T_CHECK = "ghcjvm.compiler.Wave34TTmcSlabJsonSub2xCheck"
WAVE34T_TALLY = "wave34t-checks"

WHEEL_MAIN = REPO / "benchmarks" / "suite" / "tier2" / "wheel-sieve1" / "Main.hs"
WHEEL_HARNESS = REPO / "benchmarks" / "harness"
WHEEL_SHA256 = "a8e64d8eea16ec16189b0ad06ec9f360c84a38c65578324e9488379d826f4728"
NATIVE_SMALL_LAST_LINE = "checksum 973034803"

# Workload/benchmark/function identity tokens: no line carrying one (word
# boundary) may appear in the slice files (INV-QUAL-006). The triad itself
# freely names wheel-sieve1; only the pass + check are scanned.
IDENTITY_TOKENS = (
    "wheel", "sieve", "takewhile", "spin", "prime", "bernoulli", "nofib",
    "mandel", "queens", "spectral", "imaginary", "shootout", "length",
    "filter", "modint", "remint",
)

DRIVER_SRC = r"""
import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Reader;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.file.Files;
import java.nio.file.Path;

public final class PfsRealDoc {
  static long stagings(Jstg.Doc doc) {
    long[] n = {0};
    for (Jstg.Item it : doc.bindings()) {
      if (it instanceof Jstg.BindGroup bg) {
        for (Jstg.Bind b : bg.binds()) {
          if (b.rhs() instanceof Jstg.Closure cl && cl.body() != null) {
            n[0] += count(cl.body());
          }
        }
      }
    }
    return n[0];
  }

  static long count(Jstg.Expr e) {
    if (e == null) return 0;
    if (e instanceof Jstg.LetE l) {
      long n = 0;
      for (Jstg.Bind b : l.binds()) {
        if (b.rhs() instanceof Jstg.Closure c && c.args().isEmpty()
            && "updatable".equals(c.update()) && c.body() instanceof Jstg.App) {
          n++;
        }
        if (b.rhs() instanceof Jstg.Closure c && c.body() != null) {
          n += count(c.body());
        }
      }
      return n + count(l.body());
    }
    if (e instanceof Jstg.CaseE c) {
      long n = count(c.scrut());
      for (Jstg.Alt a : c.alts()) n += count(a.rhs());
      return n;
    }
    if (e instanceof Jstg.TickE t) return count(t.body());
    return 0;
  }

  public static void main(String[] args) throws Exception {
    Jstg.Doc doc = Reader.read(Files.readAllBytes(Path.of(args[0])));
    long pre = stagings(doc);
    OptCtx one = new OptCtx(true, 4);
    Jstg.Doc post = JstgOpt.run(doc, "pap-forward-splice", one);
    long mid = stagings(post);
    OptCtx def = new OptCtx(true, 4);
    Jstg.Doc fin = JstgOpt.run(doc, "default", def);
    long finStag = stagings(fin);
    long rewrote = one.statsFor("pap-forward-splice").counters()
        .getOrDefault("rewrote/pap-forward-splice", 0L);
    long defRewrote = def.statsFor("pap-forward-splice").counters()
        .getOrDefault("rewrote/pap-forward-splice", 0L);
    System.out.println("pre_stagings=" + pre);
    System.out.println("post_stagings=" + mid);
    System.out.println("pass_rewrote=" + rewrote);
    System.out.println("default_stagings=" + finStag);
    System.out.println("default_rewrote=" + defRewrote);
  }
}
"""


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _history_available() -> bool:
    if not (REPO / ".git").exists():
        return False
    proc = subprocess.run(
        ["git", "rev-parse", "--is-inside-work-tree"],
        cwd=str(REPO), capture_output=True, text=True,
        check=False, timeout=60,
    )
    return proc.returncode == 0


def _baseline_ref() -> str | None:
    if not _history_available():
        return None
    proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", MARKER, "--", PASS.relative_to(REPO).as_posix()],
        cwd=str(REPO), capture_output=True, text=True,
        check=False, timeout=60,
    )
    toks = proc.stdout.strip().split()
    return toks[0] if toks else "HEAD"


def _show_at(ref: str, path: Path) -> str | None:
    if not _history_available():
        return None
    try:
        proc = subprocess.run(
            ["git", "show", f"{ref}:{path.relative_to(REPO).as_posix()}"],
            cwd=str(REPO), capture_output=True, text=True,
            check=False, timeout=60,
        )
    except subprocess.CalledProcessError:
        return None
    return proc.stdout if proc.returncode == 0 else None


_BUILT = False


def _ensure_built(test: unittest.TestCase | None = None) -> None:
    """Build compiler + compiler-test once per triad run (-Xlint:all -Werror)."""
    global _BUILT
    if _BUILT:
        return
    if shutil.which("java") is None or shutil.which("javac") is None:
        if test is not None:
            test.skipTest("java+javac not on PATH (non-Nix host); live legs deferred")
        raise unittest.SkipTest("java+javac not on PATH (non-Nix host); live legs deferred")
    for module in ("compiler", "compiler-test"):
        build = REPO / "scripts" / "jvm_module_build_fast.py"
        subprocess.run(
            [sys.executable, str(build), module],
            cwd=str(REPO),
            check=True,
            capture_output=True,
            text=True,
            timeout=900,
        )
    _BUILT = True


def _java_run(check: str, extra_flags: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "compiler-test")
    )
    javac = shutil.which("javac")
    java_home = Path(javac).resolve().parents[1] if javac else None
    java_bin = str(java_home / "bin" / "java") if java_home else "java"
    return subprocess.run(
        [java_bin, "-Xverify:all", "-Xmx2g", "-XX:ActiveProcessorCount=4",
         *(extra_flags or []), "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=600,
    )


def _assert_green(test: unittest.TestCase, check: str, tally: str,
                  extra_flags: list[str] | None = None) -> str:
    _ensure_built(test)
    proc = _java_run(check, extra_flags)
    test.assertEqual(proc.returncode, 0,
                     f"{check} failed flags={extra_flags}\n"
                     f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
    test.assertIn(tally, proc.stdout, f"{check} missing tally")
    test.assertNotIn("FAIL ", proc.stdout, f"{check} leg failed")
    return proc.stdout


def _pinned_ghc() -> str | None:
    try:
        text = (REPO / "Makefile").read_text(encoding="utf-8")
    except OSError:
        return None
    for line in text.splitlines():
        if line.startswith("PINNED_GHC ?="):
            cand = line.split("?=", 1)[1].strip()
            return cand if Path(cand).is_file() else None
    return None


class SpliceRegression(unittest.TestCase):
    """The pass exists and pins the preserved shapes (fails pre-slice)."""

    def test_marker_and_pass_exist(self):
        self.assertTrue(PASS.is_file(), "PapForwardSplicePass.java absent")
        src = _read(PASS)
        self.assertIn(MARKER, src)
        self.assertIn("See Note [Pap-forward splice]", src)
        self.assertIn('"pap-forward-splice"', src)
        self.assertIn("topArities", src)

    def test_check_exists(self):
        self.assertTrue(CHECK.is_file(), "PapForwardSpliceCheck.java absent")
        src = _read(CHECK)
        self.assertIn(PASS_TALLY, src)
        self.assertIn("Pap-forward splice", src)

    def test_wired_into_default(self):
        opt = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt" / "JstgOpt.java"
        src = _read(opt)
        self.assertIn("new PapForwardSplicePass()", src)
        self.assertIn('case "pap-forward-splice"', src)

    def test_probe_runs_green(self):
        _assert_green(self, PASS_CHECK, PASS_TALLY)

    def test_history_prefix_lacks_marker(self):
        ref = _baseline_ref()
        if ref is None:
            self.skipTest("no .git history available; history compare skipped")
        old = _show_at(ref, PASS)
        if old is None:
            # New file: the baseline trivially lacks the marker.
            return
        self.assertNotIn(MARKER, old, "baseline already carries the slice marker")


class SplicePositive(unittest.TestCase):
    """Valid inputs keep working: exact values, wired pipeline, real doc."""

    def test_exec_legs_agree(self):
        out = _assert_green(self, PASS_CHECK, PASS_TALLY)
        for leg in ("ok pfs: pre/post agree",
                    "ok pfs: local nested pre/post agree",
                    "ok loader-pfs-pre",
                    "ok loader-pfs-post"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing + leg {leg}")

    def test_regression_and_default_legs(self):
        out = _assert_green(self, PASS_CHECK, PASS_TALLY)
        for leg in ("ok pfs: regression registers the staging",
                    "ok pfs: regression splices exactly once",
                    "ok pfs: regression drops the staging binding",
                    "ok pfs: regression routes the fused call to the import",
                    "ok pfs: regression repairs the wrapper capture list",
                    "ok pfs: staged-pap-complete alone leaves the chain",
                    "ok pfs: two-level nest splices",
                    "ok pfs: two-level nest drops the staging",
                    "ok pfs: two-level inner capture repaired",
                    "ok pfs: two-level middle capture repaired",
                    "ok pfs: two-level pre/post agree",
                    "ok pfs: current cost centre registers",
                    "ok pfs: current cost centre splices",
                    "ok pfs: current cost centre drops the staging",
                    "ok pfs: default pipeline runs",
                    "ok pfs: default pipeline splices the staging",
                    "ok pfs: local nested staging splices",
                    "ok pfs: local nested capture repaired"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing + leg {leg}")

    def _dump_module_doc(self, tmp: str, opt: str) -> Path:
        """Dump the pinned wheel-sieve1 module at one frontend level."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("PINNED_GHC not found in Makefile")
        frontend = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        if not frontend.is_file():
            self.skipTest("frontend binary absent; real-doc leg deferred")
        libdir = subprocess.run(
            [ghc, "--print-libdir"], capture_output=True, text=True,
            check=False, timeout=60,
        ).stdout.strip()
        if not libdir:
            self.skipTest("pinned GHC libdir unavailable")
        out = Path(tmp) / f"jstg-out-{opt.lower().lstrip('-')}"
        out.mkdir(exist_ok=True)
        dump = subprocess.run(
            [str(frontend), "--ghc-libdir", libdir, "--jstg-out", str(out),
             "--jstg-only", "-no-link", opt,
             "-i" + str(WHEEL_HARNESS),
             "-i" + str(WHEEL_MAIN.parent),
             str(WHEEL_MAIN)],
            cwd=str(REPO), capture_output=True, text=True,
            check=False, timeout=280,
        )
        self.assertEqual(dump.returncode, 0,
                         f"frontend dump {opt} failed\n{dump.stderr[-2000:]}")
        main_json = out / "Main.jstg.json"
        self.assertTrue(main_json.is_file(), "real Main.jstg.json absent")
        return main_json

    def _run_pfs_driver(self, tmp: str, doc: Path) -> dict:
        """Compile and run the staging-census driver on one document.

        The driver runs the pass alone and the wired ``default`` pipeline
        under ``OptCtx(true, ...)``: a scope or capture violation throws,
        so a zero return code is verify-clean output.
        """
        _ensure_built(self)
        drv = Path(tmp) / "PfsRealDoc.java"
        drv.write_text(DRIVER_SRC, encoding="utf-8")
        build_root = REPO / ".build"
        cp = (str(build_root / "jvm" / "compiler") + ":"
              + str(build_root / "jvm" / "rts"))
        javac = shutil.which("javac")
        self.assertIsNotNone(javac, "javac absent")
        subprocess.run(
            [javac, "-cp", cp, "-d", tmp, str(drv)],
            cwd=str(REPO), check=True, capture_output=True, text=True,
            timeout=300,
        )
        java_home = Path(javac).resolve().parents[1]
        proc = subprocess.run(
            [str(java_home / "bin" / "java"), "-Xverify:all", "-Xmx2g",
             "-cp", cp + ":" + tmp, "PfsRealDoc", str(doc)],
            cwd=str(REPO), capture_output=True, text=True,
            check=False, timeout=600,
        )
        self.assertEqual(proc.returncode, 0,
                         f"real-doc driver failed\n{proc.stdout[-2000:]}\n"
                         f"{proc.stderr[-2000:]}")
        stats = dict(re.findall(r"(\w+)=(\d+)", proc.stdout))
        for key in ("pre_stagings", "post_stagings", "pass_rewrote",
                    "default_stagings", "default_rewrote"):
            self.assertIn(key, stats, f"driver missing {key}")
        return stats

    def test_real_wheel_sieve_doc_splices(self):
        with tempfile.TemporaryDirectory(prefix="pfs-wheel-", dir="/tmp") as tmp:
            main_json = self._dump_module_doc(tmp, "-O0")
            stats = self._run_pfs_driver(tmp, main_json)
            self.assertGreaterEqual(int(stats["pass_rewrote"]), 1,
                                    "pass never fires on the real wheel-sieve1 doc")
            self.assertLess(int(stats["post_stagings"]), int(stats["pre_stagings"]),
                            "real-doc staging count does not drop")
            self.assertGreaterEqual(int(stats["default_rewrote"]), 1,
                                    "default pipeline never fires on the real doc")

    def test_real_boot_lib_doc_splices(self):
        list_doc = (REPO / ".build" / "boot-archive" / "docs"
                    / "GHC.Internal.List.jstg.json")
        if not list_doc.is_file():
            self.skipTest("boot-archive List doc absent; production-lib leg deferred")
        with tempfile.TemporaryDirectory(prefix="pfs-boot-", dir="/tmp") as tmp:
            stats = self._run_pfs_driver(tmp, list_doc)
            self.assertGreaterEqual(int(stats["pass_rewrote"]), 1,
                                    "pass never fires on the real -O1 List doc")
            self.assertLess(int(stats["post_stagings"]), int(stats["pre_stagings"]),
                            "boot-lib staging count does not drop")

    def test_real_o1_doc_stays_stable(self):
        with tempfile.TemporaryDirectory(prefix="pfs-wheel-o1-", dir="/tmp") as tmp:
            main_json = self._dump_module_doc(tmp, "-O1")
            stats = self._run_pfs_driver(tmp, main_json)
            self.assertEqual(int(stats["pass_rewrote"]), 0,
                             "pass must not fire on the -O1 module doc: its only "
                             "candidates are a saturated call passed as a value "
                             "and a saturated known self-call")
            self.assertEqual(int(stats["default_rewrote"]), 0,
                             "default pipeline must not splice the -O1 module doc")

    def test_native_oracle_stable(self):
        self.assertTrue(WHEEL_MAIN.is_file(), "wheel-sieve1 Main.hs absent")
        digest = hashlib.sha256(WHEEL_MAIN.read_bytes()).hexdigest()
        self.assertEqual(digest, WHEEL_SHA256, "wheel-sieve1 source drifted")
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC unavailable")
        with tempfile.TemporaryDirectory(prefix="pfs-native-", dir="/tmp") as tmp:
            exe = str(Path(tmp) / "wheel1")
            build = subprocess.run(
                [ghc, "--make", "-O2", "-outputdir", tmp,
                 "-i" + str(WHEEL_HARNESS), "-i" + str(WHEEL_MAIN.parent),
                 str(WHEEL_MAIN), "-o", exe],
                cwd=str(REPO), capture_output=True, text=True,
                check=False, timeout=280,
            )
            self.assertEqual(build.returncode, 0,
                             f"native build failed\n{build.stderr[-2000:]}")
            run = subprocess.run(
                [exe, "--limit", "5000", "--reps", "2"],
                capture_output=True, text=True, check=False, timeout=120,
            )
            self.assertEqual(run.returncode, 0, "native oracle failed")
            last = run.stdout.strip().splitlines()[-1]
            self.assertEqual(last, NATIVE_SMALL_LAST_LINE,
                             f"native oracle drifted: {last!r}")


class SpliceNegative(unittest.TestCase):
    """Refusals fail closed: no rewrite, no new surface."""

    def test_probe_refusal_legs(self):
        out = _assert_green(self, PASS_CHECK, PASS_TALLY)
        for leg in ("ok pfs: multi-use fan never splices",
                    "ok pfs: value use never splices",
                    "ok pfs: bare enter never splices",
                    "ok pfs: self-staging cycle never splices",
                    "ok pfs: callee-self never splices",
                    "ok pfs: shadowed staged key never splices",
                    "ok pfs: shadowed callee never splices",
                    "ok pfs: tick crossing never splices",
                    "ok pfs: recursive group never splices",
                    "ok pfs: no-escape group never splices",
                    "ok pfs: jumped-to staging never splices",
                    "ok pfs: top-level staging never splices",
                    "ok pfs: dead-end local callee never splices",
                    "ok pfs: known-arity mismatch never splices",
                    "ok pfs: constructor right-hand side never splices",
                    "ok pfs: constructor callee never splices",
                    "ok pfs: none is identity",
                    "ok pfs: forName resolves"):
            with self.subTest(leg=leg):
                self.assertIn(leg, out, f"missing - leg {leg}")

    def test_no_workload_identity_in_slice(self):
        for path in (PASS, CHECK):
            lines = _read(path).splitlines()
            hits = [ln for ln in lines
                    if any(re.search(rf"\b{t}\b", ln, re.IGNORECASE)
                           for t in IDENTITY_TOKENS)]
            self.assertEqual(hits, [], f"{path.name}: slice must name no workload identity")

    def test_no_new_flags(self):
        registry = REPO / "docs" / "reports" / "flag-sprawl-registry.json"
        if not registry.is_file():
            have = subprocess.run(
                ["git", "show", "HEAD:docs/reports/flag-sprawl-registry.json"],
                cwd=str(REPO), capture_output=True, text=True,
                check=False, timeout=60,
            )
            if have.returncode == 0:
                self.skipTest(
                    "sparse worktree: flag-sprawl registry is committed at HEAD "
                    "but not checked out; run "
                    "`git sparse-checkout add docs/reports` to enforce this leg")
            self.fail("flag-sprawl registry absent and not committed at HEAD")
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True,
            check=False, timeout=300,
        )
        out = proc.stdout + proc.stderr
        # Slice contract: zero new flags. A sparse checkout reports
        # pre-existing staleness/drift for unscanned dirs, so the leg fails
        # only on what the slice could cause: an unregistered flag, or any
        # audit mention of a slice path.
        self.assertNotIn("unregistered flag", out,
                         f"flag audit reports an unregistered flag\n{out[-2000:]}")
        for token in ("PapForwardSplice", "pap-forward-splice",
                      "test_perf_wheel_sieve_opt_triad"):
            self.assertNotIn(token, out,
                             f"flag audit mentions slice path {token}\n{out[-2000:]}")

    def test_wave34t_pin_stays_green(self):
        _assert_green(self, WAVE34T_CHECK, WAVE34T_TALLY)


if __name__ == "__main__":
    unittest.main()
