# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 JVM CAS hashing and condy perf slice (B3).

Per-node buffer, byte-array, MessageDigest, Stream, and List allocations
removed from the eight owned CAS sources (INV-QUAL-006: no benchmark,
symbol, or workload names anywhere):

* ``Hash256``: the ``byte[]``-tag ``newHasher`` no longer clones its
  argument (the builder copies it immediately), ``hash`` shares one
  single-zero tag array, ``hash64`` uses a pre-encoded tag, ``toHex``
  shares one ``HexFormat``, ``mixAscii`` frames ASCII without a temporary
  array (exact ``US_ASCII`` fallback otherwise), and ``adopt`` /
  ``bytesNoCopy`` move digest arrays without a second copy.
* ``MstgSccHasher``: the canonical key comparator walks code points
  (no per-comparison ``getBytes``; lone surrogates keep the legacy byte
  form), one WL target-color scratch serves every round, top-level encodes
  share one cleared scope and one empty open list, rep names mix without a
  temporary array, adjacency is key-ordered (no per-node copy-plus-sort in
  Tarjan), and the graph walk reuses its bound/reference sets.
* ``TyConHasher``: rep names mix without a temporary array; Tarjan
  iterates the already-sorted successor sets directly.
* ``CasStore``: every operation renders the content-address hex once and
  reuses it for the shard and all file names; JSON builders are pre-sized.
* ``CasCondyEmitter``: every mini-doc rewrite list is pre-sized (no buffer
  regrowth) and the JSON escaper formats control characters without a
  per-character formatter.
* ``CasHotEvalWorker``: the interpreter pre-sizes every per-step list and
  environment, resolves the default target without copying the key set,
  parses literals without trimming copies, and splits request lines
  without a per-line regex.
* ``SymbolSidecar``: source-tick parsing scans indices (no split array or
  label builder; ``parseTickInt`` matches ``Integer.parseInt`` digit for
  digit) and sidecar merges use plain loops.
* ``SccAddress``: already allocation-free; pinned so the lane covers all
  eight CAS sources.

Every canonical byte stream stays byte-identical (differential
pre-fix/post-fix hash dump over plain, shuffled, ticked, and cross-module
variants) and every store read still re-verifies (fail-closed), so this
lane only removes allocations, never bytes. Zero new flags.

INV-QUAL-007 triad mapping (all legs live in ``PerfCasHashB3Check``):

* regression: the pre-fix sources (``HEAD`` while the fix is uncommitted,
  else the parent of the B3-marker commit) carry the inline shapes the
  fix removes (tag clone, per-compare ``getBytes``, per-node WL lists,
  per-node Tarjan copies, ``String.format`` escaper, per-line regex,
  trimming copies, tick ``split``, stream pipelines), so the shape
  assertions fail first on a reintroduction and pass after.
* positive (+): the new ``PerfCasHashB3Check`` is green in all four JVM
  modes (determinism, alpha/declaration-order independence, canonical
  re-hash, tick stripping, TyCon hashing, binder-scoped cost-center ids,
  VEC reps, store and sidecar round-trips, partition determinism,
  evaluation smoke, warm timing), and the retained slice-2 CAS battery
  stays green.
* negative (-): corrupt envelopes and manifests, wrong-hash puts, bad
  hashes, bad artifact names, missing deps, tampered sidecars, unknown
  targets, empty documents, and malformed ticks fail closed with zero
  silent success, and the check refuses CLI misuse.
* scope pins: the pre-fix shapes are pinned from git history, and the bare
  ``git status`` shows zero out-of-lane entries.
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
SCRIPTS = ROOT / "scripts"

CAS_SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler/cas"
HASH256 = CAS_SRC / "Hash256.java"
MSTG = CAS_SRC / "MstgSccHasher.java"
TYCON = CAS_SRC / "TyConHasher.java"
STORE = CAS_SRC / "CasStore.java"
CONDY = CAS_SRC / "CasCondyEmitter.java"
WORKER = CAS_SRC / "CasHotEvalWorker.java"
SCCADDR = CAS_SRC / "SccAddress.java"
SIDECAR = CAS_SRC / "SymbolSidecar.java"
OWNED = (HASH256, MSTG, TYCON, STORE, CONDY, WORKER, SCCADDR, SIDECAR)

TRIAD_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/cas/PerfCasHashB3Check.java"
TRIAD_MODULE = Path(__file__).resolve()

# The B3 Note introduced by the fix; the commit that changes its occurrence
# count in Hash256.java is the fix commit.
B3_MARKER = "Note [B3 CAS Hash Inline Budget]"

# Structural legs that pass on the fixed code (the pre-fix sources carry
# the inline shapes instead, pinned by the regression test below).
REFL_LEGS = (
    "ok b3-refl-compare-keys",
    "ok b3-refl-mix-ascii",
    "ok b3-refl-tick-scan",
    "ok b3-refl-split-line",
    "ok b3-refl-parse-lit",
    "ok b3-refl-escape",
    "ok b3-refl-adopt",
)

# Positive (+) legs every default-mode green run must print.
POSITIVE_LEGS = (
    "ok b3-pos-hash-deterministic",
    "ok b3-pos-alpha-decl-independent",
    "ok b3-pos-canonical-rehash",
    "ok b3-pos-tick-strip",
    "ok b3-pos-tycon-hash",
    "ok b3-pos-costcenter-distinct",
    "ok b3-pos-vec-rep",
    "ok b3-pos-store-roundtrip",
    "ok b3-pos-eval-smoke",
)

# Negative (-) legs every green run must print.
NEGATIVE_LEGS = (
    "ok b3-neg-corrupt-envelope",
    "ok b3-neg-corrupt-manifest",
    "ok b3-neg-bad-inputs",
    "ok b3-neg-eval-misuse",
)

# Timing legs (each paired with a metric below).
TIMING_LEGS = (
    "ok b3-timing-hash-doc",
)

TIMING_METRICS = (
    "hash-ns-per-op=",
    "canonical-bytes=",
)

# Retained battery: the slice-2 CAS condy/hot-eval check covering the same
# package (real Codegen linkage, hidden-class GC, AOT byte-identity).
RETAINED_MAIN = "ghcjvm" + ".compiler.cas.WaveCasSlice2CondyHotEvalCheck"

# JVM modes every leg must survive.
MODES = {
    "default": (),
    "xint": ("-Xint", "-Xverify:all"),
    "tier1": ("-XX:TieredStopAtLevel=1",),
    "compact": ("-XX:+UseCompactObjectHeaders",),
}

# Benchmark/symbol tokens that must never shape the touched CAS code
# (INV-TEST-004 / INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "higher-order-pap",
    "higher_order_pap",
    "opaque-pap",
    "opaque_pap",
    "thunk-sieve",
    "thunk_sieve",
    "nqueens",
    "tak",
    "primes",
    "collatz",
    "nofib",
)

# Paths this lane may touch: the eight owned sources, the compiler test
# tree, and this triad module itself.
ALLOWED_PREFIXES = (
    "jvm/compiler/src/ghcjvm/compiler/cas/Hash256.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/MstgSccHasher.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/TyConHasher.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/CasStore.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/CasCondyEmitter.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/CasHotEvalWorker.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/SccAddress.java",
    "jvm/compiler/src/ghcjvm/compiler/cas/SymbolSidecar.java",
    "jvm/compiler/test/",
    "tests/bench/test_perf_cas_hash_b3_triad.py",
)

# Live generated coordinator output that must never fail the lane pin
# (INV-TEST-003 still fails closed on any dirty tracked code outside
# ALLOWED in jvm/, native-hs/, tests/, scripts/, Makefile, backend/,
# frontend/). The cockpit server continuously rewrites dashboards/reports
# under docs/reports/ and the technical manual under docs/architecture/,
# so those generated paths are exempt from the tracked-status stray check.
IGNORED_LIVE_GENERATED_PREFIXES = (
    "docs/reports/",
    "docs/architecture/",
)

# Pre-fix wasteful shapes: present before the fix, gone after. Each entry
# maps a source file to substrings the regression test requires in the
# pre-fix bytes (and requires absent post-fix).
PREFIX_SHAPES = {
    "Hash256.java": (
        "asciiDomainTag.clone()",
        'newHasher("CAS-CC-v1")',
    ),
    "MstgSccHasher.java": (
        # Exact old body (8-space continuation): the intentional
        # lone-surrogate fallback keeps a 12-space-indented twin.
        "return Arrays.compareUnsigned(\n"
        "        a.getBytes(StandardCharsets.UTF_8), b.getBytes(StandardCharsets.UTF_8));",
        "targetColors = new ArrayList<>(tgts.size())",
        "new ArrayList<>(graph.get(v))",
        "block.stream().mapToInt",
        "HexFormat.of().formatHex",
    ),
    "TyConHasher.java": (
        "succs.sort(MstgSccHasher.KEY_ORDER)",
    ),
    "CasStore.java": (
        '"/mstg/" + shard(h)',
    ),
    "CasCondyEmitter.java": (
        "List<Jstg.Ident> free = new ArrayList<>()",
    ),
    "CasHotEvalWorker.java": (
        'line.split("\\\\s+")',
        "lit.value().trim()",
        "new ArrayList<>(top.keySet())",
    ),
    "SymbolSidecar.java": (
        'rest.split(":", -1)',
        "keys.stream().map(other.entries::get).toList()",
    ),
}


def _load(name: str):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_candidates() -> list[str]:
    """Working javas, preferring PATH then JAVA_HOME then pinned nix JDKs."""
    out: list[str] = []
    found = shutil.which("java")
    if found is not None:
        out.append(found)
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file():
            out.append(str(cand))
    for cand in (
        "/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/java",
        "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java",
    ):
        if Path(cand).is_file():
            out.append(cand)
    seen: list[str] = []
    for cand in out:
        if cand not in seen:
            seen.append(cand)
    return [cand for cand in seen if _java_runs(cand)]


def _java_runs(cand: str) -> bool:
    try:
        proc = subprocess.run([cand, "-version"], capture_output=True, timeout=60)
    except OSError:
        return False
    return proc.returncode == 0


def _java_home_for(cand: str) -> str | None:
    parent = Path(cand).parent
    if parent.name == "bin" and (parent.parent / "bin" / "javac").is_file():
        return str(parent.parent)
    return None


def _git(*args: str) -> str:
    proc = subprocess.run(
        ["git", *args], cwd=str(ROOT), capture_output=True, text=True,
        timeout=60)
    if proc.returncode != 0:
        raise RuntimeError("git %s failed: %s" % (" ".join(args), proc.stderr[-2000:]))
    return proc.stdout.strip()


def _pre_change_base() -> str | None:
    """Resolve the pre-fix base for Hash256.java per the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the base is
    ``HEAD``. After the commit, the base is the first parent of the commit
    that introduces ``B3_MARKER``. Returns ``None`` when history is
    unavailable.
    """
    try:
        dirty = _git("status", "--short", *[str(p.relative_to(ROOT)) for p in OWNED],
                     str(TRIAD_CHECK.relative_to(ROOT)),
                     str(TRIAD_MODULE.relative_to(ROOT)))
    except RuntimeError:
        return None
    if dirty:
        return "HEAD"
    try:
        out = _git("log", "--reverse", "--format=%P", "-S", B3_MARKER,
                   "--", str(HASH256.relative_to(ROOT)))
    except RuntimeError:
        return None
    lines = [line for line in out.splitlines() if line.strip()]
    if not lines:
        return None
    parents = lines[0].split()
    return parents[0] if parents else None


def _show(base: str, rel: str) -> str:
    return _git("show", "%s:%s" % (base, rel))


def _prefix_sources_from_history() -> dict[str, str] | None:
    """Pre-fix source bytes from git history (lane rule)."""
    base = _pre_change_base()
    if base is None:
        return None
    try:
        return {
            name: _show(base, "jvm/compiler/src/ghcjvm/compiler/cas/" + name)
            for name in (
                "Hash256.java", "MstgSccHasher.java", "TyConHasher.java",
                "CasStore.java", "CasCondyEmitter.java",
                "CasHotEvalWorker.java", "SccAddress.java",
                "SymbolSidecar.java")}
    except RuntimeError:
        return None


class AuditScope(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """All owned subjects, the check, and the harness are in place."""
        for path in (*OWNED, TRIAD_CHECK, TRIAD_MODULE):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        try:
            out = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER,
                       "--", str(HASH256.relative_to(ROOT)))
            fix = out.splitlines()[0].strip() if out.splitlines() else ""
        except RuntimeError:
            fix = ""
        if fix:
            try:
                shown = _git("show", "--name-only", "--format=", fix)
            except RuntimeError:
                shown = ""
            names.update(line for line in shown.splitlines() if line.strip())
        else:
            try:
                dirty = _git("status", "--short",
                             *[str(p.relative_to(ROOT)) for p in OWNED],
                             str(TRIAD_CHECK.relative_to(ROOT)),
                             str(TRIAD_MODULE.relative_to(ROOT)))
            except RuntimeError:
                dirty = ""
            for line in dirty.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
        self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name)

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workloads."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-QUAL-006 / INV-TEST-004: no benchmark shapes the fix."""
        for path in (*OWNED, TRIAD_CHECK):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), code),
                    "%s special-cases %r" % (path.name, token))

    def test_regression_source_pins(self) -> None:
        """The Note anchor and its See Note references are present."""
        text = HASH256.read_text(encoding="utf-8")
        defining = [ln for ln in text.splitlines()
                    if B3_MARKER in ln and "See Note" not in ln]
        self.assertEqual(len(defining), 1, "exactly one defining B3 note")
        for path in (MSTG, TYCON, STORE, CONDY, WORKER, SCCADDR, SIDECAR,
                     TRIAD_CHECK):
            body = path.read_text(encoding="utf-8")
            self.assertIn("See " + B3_MARKER, body,
                          "%s lacks the See Note anchor" % path.name)

    def test_owned_files_lint_clean(self) -> None:
        """No note-duplicate/dangling findings for this lane's Note."""
        findings, _ = lint.lint_roots([str(ROOT / "jvm" / "compiler")])
        owned_names = {p.name for p in OWNED} | {TRIAD_CHECK.name}
        own = [f for f in findings
               if f["rule"] in ("note-duplicate", "note-dangling")
               and Path(f["path"]).name in owned_names
               and f["name"] == "B3 CAS Hash Inline Budget"]
        self.assertEqual(own, [], "B3 note findings: %r" % (own,))

    def test_no_new_flags(self) -> None:
        """No new system properties or flags ride this lane."""
        for path in (*OWNED, TRIAD_CHECK):
            text = path.read_text(encoding="utf-8")
            self.assertNotIn("System.getProperty", text,
                             "%s reads a system property" % path.name)
            self.assertNotIn("Boolean.getBoolean", text,
                             "%s reads a boolean flag" % path.name)
            self.assertNotIn("System.getenv", text,
                             "%s reads the environment" % path.name)


def _make_env(java: str) -> dict[str, str]:
    """Environment for ``make`` with a working JAVA_HOME."""
    env = dict(os.environ)
    home = env.get("JAVA_HOME")
    if not home or not Path(home, "bin", "javac").is_file():
        derived = _java_home_for(java)
        if derived is not None:
            env["JAVA_HOME"] = derived
            env["PATH"] = str(Path(derived, "bin")) + os.pathsep + env.get("PATH", "")
    return env


class JavaPerfCasHashB3Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        javas = _java_candidates()
        if not javas:
            raise unittest.SkipTest("no working java on PATH or nix store")
        cls.java = javas[0]
        cls.javac = str(Path(cls.java).parent / "javac")
        if not Path(cls.javac).is_file():
            raise unittest.SkipTest("no javac next to " + cls.java)
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="perf-cas-hash-b3-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        tmp = Path(cls._tmp.name)
        cls.classes = tmp / "classes"
        cls.classes.mkdir()
        cls._make_compiler()
        cls._javac_check(cls.classes)

    @classmethod
    def _make_compiler(cls) -> None:
        """``make compiler-build-fast`` then targeted ``javac`` (task gate)."""
        proc = subprocess.run(
            ["make", "compiler-build-fast"], cwd=str(ROOT),
            env=_make_env(cls.java),
            capture_output=True, text=True, timeout=1200)
        assert proc.returncode == 0, "make compiler-build-fast failed:\n" + (
            proc.stderr[-4000:] + proc.stdout[-4000:])

    @classmethod
    def _javac_check(cls, classes: Path) -> None:
        """Strict targeted javac of the new check against the built tree."""
        build = subprocess.run(
            [cls.javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(ROOT / ".build/jvm/compiler")
             + ":" + str(ROOT / ".build/jvm/rts"),
             "-d", str(classes), str(TRIAD_CHECK)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]

    @staticmethod
    def _fixture_root() -> Path | None:
        """A run root exposing the slice-2 byte-identity fixture.

        The worktree may be sparse (no ``frontend/``); fall back to the
        main checkout located via ``git worktree list``.
        """
        local = ROOT / "frontend/test/scope/expected/ControlSameBA.jstg.json"
        if local.is_file():
            return ROOT
        try:
            out = subprocess.run(
                ["git", "worktree", "list", "--porcelain"], cwd=str(ROOT),
                capture_output=True, text=True, timeout=60)
        except OSError:
            return None
        for line in out.stdout.splitlines():
            if line.startswith("worktree "):
                main = Path(line[len("worktree "):].strip())
                if (main / "frontend/test/scope/expected/ControlSameBA.jstg.json"
                        ).is_file():
                    return main
        return None

    @classmethod
    def _run(cls, classes: Path, main: str, extra: tuple = (),
             args: tuple = (), cwd: Path | None = None,
             timeout: int = 900) -> subprocess.CompletedProcess:
        cmd = [cls.java, "-ea", "-Xmx2g", "-XX:ActiveProcessorCount=4",
               *extra, "-cp",
               str(classes) + ":" + str(ROOT / ".build/jvm/compiler")
               + ":" + str(ROOT / ".build/jvm/rts"),
               main, *args]
        return subprocess.run(cmd, cwd=str(cwd or ROOT), capture_output=True,
                              text=True, timeout=timeout)

    # -- regression: pre-fix sources carry the inline shapes --------

    def test_regression_prefix_from_history(self) -> None:
        """Pre-change git sources carry every pre-fix shape."""
        sources = _prefix_sources_from_history()
        if sources is None:
            self.skipTest("no git history available for pre-fix replay")
        if B3_MARKER in sources["Hash256.java"]:
            self.skipTest("base already carries the B3 note")
        for name, shapes in PREFIX_SHAPES.items():
            for shape in shapes:
                self.assertIn(
                    shape, sources[name],
                    "pre-fix %s lacks the inline shape %r" % (name, shape))

    def test_regression_shapes_gone_post_fix(self) -> None:
        """The fixed sources carry none of the pre-fix shapes."""
        for path in OWNED:
            text = path.read_text(encoding="utf-8")
            for shape in PREFIX_SHAPES.get(path.name, ()):
                self.assertNotIn(
                    shape, text,
                    "post-fix %s still carries %r" % (path.name, shape))

    # -- positive (+): the new check is green in all four modes ----------

    def test_positive_triad_check(self) -> None:
        """The new Java check is green in every JVM mode."""
        main = "ghcjvm" + ".compiler.cas.PerfCasHashB3Check"
        for mode, props in MODES.items():
            proc = self._run(self.classes, main, props)
            self.assertEqual(proc.returncode, 0,
                             "triad check failed (%s):\n%s\n%s" % (
                                 mode, proc.stderr[-4000:],
                                 proc.stdout[-4000:]))
            lines = proc.stdout.splitlines()
            ok_lines = [ln for ln in lines if ln.startswith("ok ")]
            self.assertNotIn("FAIL ", proc.stdout,
                             "triad leg failed (%s):\n%s" % (
                                 mode, proc.stdout[-4000:]))
            tally = [ln for ln in ok_lines
                     if ln.startswith("ok perf-cas-hash-b3-triad (")]
            self.assertEqual(len(tally), 1, "missing tally (%s)" % mode)
            count = int(tally[0].split("(")[1].rstrip(")").split()[0])
            self.assertEqual(len(ok_lines) - 1, count,
                             "tally pins every leg exactly (%s)" % mode)
            self.assertEqual(count, 21, "unexpected tally (%s)" % mode)
            for leg in REFL_LEGS + POSITIVE_LEGS + NEGATIVE_LEGS + TIMING_LEGS:
                self.assertIn(leg, proc.stdout,
                              "missing leg %s (%s)" % (leg, mode))
            for metric in TIMING_METRICS:
                self.assertIn("metric " + metric, proc.stdout,
                              "missing metric %s (%s)" % (metric, mode))

    def test_positive_retained_slice2(self) -> None:
        """The retained slice-2 CAS battery stays green (default mode)."""
        retained = self._tmp_retained()
        root = self._fixture_root()
        if root is None:
            self.skipTest("slice-2 byte-identity fixture unavailable")
        proc = self._run(retained, RETAINED_MAIN, cwd=root, timeout=1200)
        self.assertEqual(proc.returncode, 0,
                         "retained slice-2 failed:\n%s\n%s" % (
                             proc.stderr[-4000:], proc.stdout[-4000:]))
        self.assertNotIn("FAIL ", proc.stdout,
                         "retained slice-2 leg failed:\n%s" % proc.stdout[-4000:])

    @classmethod
    def _tmp_retained(cls) -> Path:
        """Targeted strict javac of the retained slice-2 check."""
        retained = Path(cls._tmp.name) / "retained"
        retained.mkdir(exist_ok=True)
        src = ROOT / ("jvm/compiler/test/ghcjvm/compiler/cas/"
                      "WaveCasSlice2CondyHotEvalCheck.java")
        build = subprocess.run(
            [cls.javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(ROOT / ".build/jvm/compiler")
             + ":" + str(ROOT / ".build/jvm/rts"),
             "-d", str(retained), str(src)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert build.returncode == 0, "retained javac failed:\n" + build.stderr[-4000:]
        return retained

    # -- negative (-): refusals report ok on the fixed code ----------------

    def test_negative_legs_in_tally_run(self) -> None:
        """Every refusal leg reports ok on the fixed code."""
        main = "ghcjvm" + ".compiler.cas.PerfCasHashB3Check"
        proc = self._run(self.classes, main)
        self.assertEqual(proc.returncode, 0,
                         "triad check failed:\n" + proc.stdout[-4000:])
        for leg in NEGATIVE_LEGS:
            self.assertIn(leg, proc.stdout.splitlines(),
                          "missing refusal leg: " + leg)

    def test_check_rejects_cli_args(self) -> None:
        """The check refuses CLI misuse instead of running degenerate."""
        main = "ghcjvm" + ".compiler.cas.PerfCasHashB3Check"
        proc = self._run(self.classes, main, (), ("bogus",))
        self.assertEqual(proc.returncode, 2, "check accepted args")

    # -- scope pins: history evidence and zero out-of-lane status -----

    def test_scope_history_and_status_pins(self) -> None:
        """The lane is pinned: fix commit reachable, or a non-empty in-lane
        working diff while the fix is uncommitted; tracked status stays
        in-lane either way (untracked coordinator clutter ignored)."""
        log = _git("log", "--reverse", "--format=%H", "-S", B3_MARKER, "--",
                   str(HASH256.relative_to(ROOT)))
        commits = [c for c in log.split() if c.strip()]
        if not commits:
            owned = {str(p.relative_to(ROOT)) for p in
                     (*OWNED, TRIAD_CHECK, TRIAD_MODULE)}
            scoped = _git("status", "--porcelain", "--", *sorted(owned))
            dirty = [ln for ln in scoped.splitlines()
                     if ln.strip() and ln.split()[-1].strip().strip('"') in owned]
            self.assertTrue(dirty, "expected a non-empty lane diff pre-commit")
        else:
            fix = commits[0]
            shown = _git("show", "--name-only", "--format=", fix)
            names = [ln.strip().strip('"') for ln in shown.splitlines()
                     if ln.strip()]
            self.assertTrue(names, "introducing commit is empty: " + fix)
            for name in names:
                self.assertTrue(
                    any(name == p or name.startswith(p)
                        for p in ALLOWED_PREFIXES),
                    "out-of-lane touch in %s: %s" % (fix, name))
        # Tracked-only: untracked docs/reports/.cas/HANDOVER clutter never
        # fails the lane, and live generated dashboard/report/architecture
        # updates under docs/reports/ or docs/architecture/ never fail it
        # either; but any dirty tracked file outside ALLOWED (including any
        # code change in jvm/, native-hs/, tests/, scripts/, Makefile,
        # backend/, frontend/) still fails closed per INV-TEST-003.
        status = _git("status", "--porcelain", "--untracked-files=no")
        stray = []
        for line in status.splitlines():
            parts = line.split()
            if len(parts) < 2:
                continue
            name = parts[-1].strip().strip('"')
            if any(name == p or name.startswith(p)
                   for p in IGNORED_LIVE_GENERATED_PREFIXES):
                continue
            if not any(name == p or name.startswith(p)
                       for p in ALLOWED_PREFIXES):
                stray.append(line)
        self.assertEqual(stray, [],
                         "out-of-lane tracked-status entries: %r" % (stray,))

    def test_flag_sprawl_audit_clean(self) -> None:
        """Zero new flags ride this lane.

        ``audit_flag_sprawl.py --check`` distinguishes ``unregistered
        flag`` entries (genuinely new flags, forbidden here) from
        stale/drift entries. A sparse worktree reports pre-existing
        stale/drift problems for files outside the checkout (verified
        identical with and without this lane); what must never appear is
        an ``unregistered flag`` entry.
        """
        proc = subprocess.run(
            [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        output = proc.stdout + proc.stderr
        self.assertNotIn("unregistered flag", output,
                         "new flag introduced by this lane:\n%s" % output[-4000:])


if __name__ == "__main__":
    unittest.main()

