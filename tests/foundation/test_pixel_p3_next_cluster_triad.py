# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the rts pinned-ness
pixel cluster (Batch 73 Slot 3 ``rem-p3-pixel-clusters`` drain).

Defect family: stock-PASS vs ``jvm!=PASS`` rows on ``temurin-jar/normal``
(``runtests:temurin-jar:normal:9b964fb1c`` vs
``runtests:stock-stable-ghc:normal:9dfeef2bf``; See Note [Canonical
variant keys]) whose failure is an object-layout observation the JVM
lane gets wrong or cannot link -- two independent general gaps, one
cluster theme (the retired pre-canonical pair was
``matrix:a285ee726:jvm-temurin:normal`` vs
``runtests:stock-ghc-9.14.1:normal``):

Gap A (runtime observation): ``isMutableByteArrayWeaklyPinned#`` on a
large unpinned array. GHC's RTS answers TRUE (``rts/PrimOps.cmm``
``stg_isByteArrayWeaklyPinnedzh``: weakly-pinned = pinned | compact |
large, large objects live in their own unmoved blocks; see #22255, and
the primop contract "guaranteed not to move"). The lane's
``ByteArray.isWeaklyPinned`` mirrored ``pinned`` unconditionally, so a
1 MiB unpinned array reported FALSE. Upstream oracle
``rts/T13894`` (silent, exit 0) vs lane (prints ``BAD``, exit 0).

Gap B (link closure): ``GHC.Compact.compact`` (used by ``rts/T14900``,
which also observes ``isByteArrayPinned#`` on compacted/large arrays)
has no defining document anywhere in the program -- the 207-document
boot snapshot is Hello-closure derived and ships no Compact support,
and the testsuite closure had no ``ghc-compact`` row. Admission refuses
(``value GHC.Compact.compact from unit ghc-compact-0.1.0.0 is not in
the program``) and the link step refuses the reachable ``main``.

Triage (``scripts/analyze_pixel_clusters.py`` over
``docs/reports/testsuite-pixel-normal.json``; the named
``scripts/pixel_triage_report.py`` does not exist, the analyzer is the
canonical substitute): top general normal-facet families are th
``FAIL:COMPILE`` (drained at HEAD -- the frontend compiles every probed
member with stock-identical output after the TH adapter/flag work),
codeGen runtime ``FAIL`` (4 of 5 probed members pass at HEAD; the fifth,
``CheckBoundsOK``, contradicts a deliberate fail-closed doctrine --
D-122/D-141 empty-range span checks pinned across fixtures and wave
checks -- and stays red pending an architecture decision, documented
below, NOT silently fixed here), and the rts ``FAIL``/``FAIL:COMPILE``
families. The th-link gap (``TH_overloaded_csp``,
``TH_overloaded_extract`` need ``GHC.Internal.TH.Syntax``) is blocked
by the S1 64 KiB constant-pool ceiling (ADR 0012 section 1 "Stage 2:
shard classes"; the closure specs already record the deliberate
absence) and belongs to PureTH/Stage-2, likewise documented below.

The fix (two general rules, zero per-test special-casing, zero new
product CLI flags, zero weakened tests/goldens/timeouts):

1. ``jvm/rts/src/ghcjvm/rts/ByteArray.java``: ``isWeaklyPinned``
   mirrors the GHC rule -- pinned, or capacity at/above
   ``LARGE_OBJECT_THRESHOLD_BYTES`` (``BLOCK_SIZE * 8 / 10`` = 3276 on
   the 64-bit machine model). Smaller arrays keep reporting FALSE;
   ``isPinned`` stays ``BF_PINNED``-only per #22255.
2. ``scripts/build_testsuite_closure.py``: one ``CLOSURE_SPECS`` row
   for ``GHC.Compact`` (unit ``ghc-compact-0.1.0.0``), built through
   the existing out-of-tree batch path like its neighbors.

Regression leg: the pixel rows are exactly the two ids below (stored
``FAIL`` with stock ``PASS``); the live T13894 run flips BAD -> silent
(oracle-identical), and the live T14900 link flips refused -> admitted
(``LoaderCheck`` clean). Both end-to-end legs drive the real lane:
thin compiler jar, ``AssembleExecutable`` merge with the bound
boot archive, ``link-only``, then run -- the T14900 lane additionally
compiles the new ``GHC.Compact`` closure document as a program module
(the batch driver compiles closures into the program the same way).

Positive (+) leg: oracle-parity end-to-end runs (T13894, T12059
control -- the control executes live wherever the toolchain exists
and compares lane against oracle directly, so it stays truthful even
though the stored canonical row for T12059 currently reads FAIL),
Java-level pinned-ness boundary probes (small/large x
pinned/unpinned), and the compact doc shape.

Note [Canonical variant keys]
The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
keys with the coarse upstream verdict vocabulary (``FAIL`` / ``PASS`` /
``EXPECTED_BROKEN`` / ``UNEXPECTED_PASS``).  Pins below name those
canonical rows exactly.

Negative (-) leg: without-doc refusal stays loud and deterministic,
corrupt/garbage inputs fail closed (no crash/hang), compiler sources
carry no test-name special-casing, and the T14900 runtime boundary is
pinned as a clean refusal: ``compact`` of a ``ByteArray#`` needs
compact-region array support (a separate feature, explicitly NOT
claimed here), so the jar must refuse closed instead of running green.

Out of scope, documented (not weakened, not silently skipped):
``CheckBoundsOK`` (D-122/D-141 doctrine), th-link ``Syntax`` (Stage-2
sharding), T17574 (``GHC.Stats`` RTS population), T24081/T21077/T7919
(multimod), ffi/ghc-api/numa/overflow/weak-ref rows (native boundary).
"""
from __future__ import annotations

import importlib.util
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
BCPROV_JAR = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BOOT_ARCHIVE = REPO / ".build" / "boot-archive" / "boot-archive.jar"
BOOT_DOCS_DIR = REPO / ".build" / "boot-archive" / "docs"
BOOT_MANIFEST = REPO / ".build" / "boot-archive" / "boot-archive-manifest.json"
CLOSURE_DIR = REPO / ".build" / "testsuite-closure"
POSI_LIB = (REPO / ".build" / "boot-archive" / "native" / "native"
            / "darwin64" / "libposixsignal.dylib")

# The drained cluster: stock-PASS vs jvm-FAIL rows on jvm-temurin/normal
# sharing the pinned-ness observation theme (verified end-to-end below).
CLUSTER = ("rts:T13894", "rts:T14900")
# Positive control: pinned-ness observer already green (stays green).
CONTROL = "codeGen/should_run:T12059"

COMPACT_SPEC = ("GHC.Compact.jstg.json", "ghc-compact-0.1.0.0",
                "libraries/ghc-compact", "GHC.Compact")


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _frontend():
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _ghc_source():
    override = os.environ.get("GHC_JVM_GHCSOURCE", "")
    if override:
        return Path(override)
    return Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")


def _java():
    """A validated java launcher, or None (mirrors the bucket-18a gate)."""
    cands = []
    override = os.environ.get("GHC_JVM_JAVA", "")
    if override:
        cands.append(override)
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cands.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        cands.append(found)
    for cand in cands:
        try:
            proc = subprocess.run(
                [cand, "-version"], capture_output=True, text=True,
                timeout=60)
        except (OSError, subprocess.SubprocessError):
            continue
        blob = (proc.stdout or "") + (proc.stderr or "")
        if proc.returncode == 0 and (
                "openjdk" in blob.lower() or "java version" in blob.lower()):
            return cand
    return None


def _classes_available():
    return (RTS_CLASSES.is_dir() and COMPILER_CLASSES.is_dir()
            and BCPROV_JAR.is_file())


def _pixel_runs():
    return {r["run_id"]: r["outcomes"] for r in json.loads(
        (REPO / "docs/reports/testsuite-pixel-normal.json").read_text(
            encoding="utf-8"))["runs"]}


def _closure_specs():
    mod = _load("build_testsuite_closure")
    return list(mod.CLOSURE_SPECS)


def _ref_doc_set():
    """Manifest-exact boot set plus the closure minus boot-shipped modules.

    The program composition mirrors the batch driver's own disjointness
    contract (no module in both sets): the boot side is exactly the
    manifest's 207 documents (unmanifested scratch copies never join),
    and the closure side drops the two modules the boot manifest ships
    (``GHC.Internal.Types``, ``GHC.Internal.CString`` -- stale closure
    rows tripping the driver's fail-closed overlap check; a separate
    refresh finding, untouched by this slice). Raises SkipTest when the
    local build tree cannot supply the composition.
    """
    try:
        manifest = json.loads(BOOT_MANIFEST.read_text(encoding="utf-8"))
    except OSError as exc:
        raise unittest.SkipTest(f"boot manifest missing: {exc}")
    boot_names = [d["path"].split("/")[-1] for d in manifest["docs"]]
    boot_docs = []
    for name in boot_names:
        p = BOOT_DOCS_DIR / name
        if not p.is_file():
            raise unittest.SkipTest(f"boot doc absent on disk: {name}")
        boot_docs.append(p)

    def modkey(path):
        m = json.loads(path.read_text(encoding="utf-8"))["module"]
        if isinstance(m, dict):
            return (m["unit"], m["name"])
        return m

    bootmods = set()
    for f in boot_docs:
        try:
            bootmods.add(modkey(f))
        except (OSError, KeyError, json.JSONDecodeError):
            continue
    stale_names = {"GHC.Internal.Types.jstg.json",
                   "GHC.Internal.CString.jstg.json"}
    closure_docs = []
    for f in sorted(CLOSURE_DIR.glob("*.jstg.json")):
        if f.name in stale_names:
            continue
        try:
            if modkey(f) in bootmods:
                continue
        except (OSError, KeyError, json.JSONDecodeError):
            continue
        closure_docs.append(f)
    if not closure_docs:
        raise unittest.SkipTest("testsuite closure empty")
    return boot_docs, closure_docs


def _stage_suite(suite_rel):
    """Copy one upstream suite dir into a fresh stage; return tmp, stage."""
    ghcsrc = _ghc_source()
    src = ghcsrc / "testsuite" / "tests" / suite_rel
    if not src.is_dir():
        raise unittest.SkipTest(f"ghc-source suite missing: {src}")
    tmp = Path(tempfile.mkdtemp(prefix="pixel-p3-next-"))
    stage = tmp / "stage"
    stage.mkdir()
    for p in src.iterdir():
        if p.is_file():
            shutil.copy(p, stage / p.name)
    return tmp, stage


def _run_frontend(stage, entry_name, extra=()):
    """Run the real frontend on one staged test; return (proc, jstg_dir)."""
    jout = stage.parent / ("jstg-" + Path(entry_name).stem)
    jout.mkdir(exist_ok=True)
    ghcout = stage.parent / ("ghc-" + Path(entry_name).stem)
    argv = [str(_frontend()), "--jstg-out", str(jout),
            *extra, "-no-link", "-outputdir", str(ghcout),
            "-i" + str(stage), entry_name, "-v0"]
    return subprocess.run(argv, cwd=str(stage), capture_output=True,
                          text=True, timeout=300), jout


def _run_oracle(stage, entry_name, build_extra=(), run_args=()):
    """Compile and run one staged test with stock GHC; return (rc, out)."""
    binary = stage.parent / (Path(entry_name).stem + ".oracle")
    build = subprocess.run(
        ["ghc", "-o", str(binary), *build_extra, entry_name],
        cwd=str(stage), capture_output=True, text=True, timeout=300)
    if build.returncode != 0:
        # Library modules (no Main) typecheck instead of link.
        build = subprocess.run(
            ["ghc", "-fno-code", *build_extra, entry_name],
            cwd=str(stage), capture_output=True, text=True, timeout=300)
        if build.returncode != 0:
            return build.returncode, build.stderr
        return 0, ""
    run = subprocess.run(
        [str(binary), *run_args], cwd=str(stage), capture_output=True,
        text=True, timeout=120)
    return run.returncode, run.stdout


def _run_main(user_docs, out_jar):
    """Compile user docs with Main over the curated program; return proc.

    Mirrors the batch driver's disjointness contract: a module compiled
    as a program (user) document is dropped from the reference-document
    set, so the same defining document is never both compiled and
    referenced (the T14900 lane compiles the new ``GHC.Compact`` closure
    document as a program module, exactly as the batch driver compiles
    closures once into the shared program).
    """
    boot_docs, closure_docs = _ref_doc_set()
    usermods = set()
    for d in user_docs:
        try:
            m = json.loads(Path(d).read_text(encoding="utf-8"))["module"]
            usermods.add((m["unit"], m["name"]) if isinstance(m, dict) else m)
        except (OSError, KeyError, json.JSONDecodeError):
            continue
    closure_docs = [d for d in closure_docs
                    if _doc_modkey(d) not in usermods]
    java = _java()
    cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                   str(BCPROV_JAR)])
    argv = (["java", "-Xmx4g", "-cp", cp, "ghcjvm.compiler.Main",
             "--jar", str(out_jar)]
            + [a for d in boot_docs for a in ("--ref-doc", str(d))]
            + [a for d in closure_docs for a in ("--ref-doc", str(d))]
            + [str(d) for d in user_docs])
    return subprocess.run(argv, capture_output=True, text=True, timeout=600)


def _doc_modkey(path):
    """(unit, name) key for one JSTG document; unhashable on garbage."""
    m = json.loads(Path(path).read_text(encoding="utf-8"))["module"]
    if isinstance(m, dict):
        return (m.get("unit"), m.get("name"))
    return m


def _run_loader_check(jar):
    java = _java()
    cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                   str(BCPROV_JAR)])
    return subprocess.run(
        ["java", "-cp", cp, "ghcjvm.compiler.LoaderCheck",
         "--program", str(jar)],
        capture_output=True, text=True, timeout=300)


def _assemble(prog_jar, out_jar):
    """Merge a thin compiler jar with the bound boot archive.

    The compiler's ``--jar`` output carries only the user program's
    classes and link manifests; the RTS linker resolves boot-module
    identities from the assembled image, so the real lane merges the
    bound ``boot-archive.jar`` first (same ``AssembleExecutable`` step
    the demo/packaging lane uses). Returns the assembler proc.
    """
    cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                   str(COMPILER_JAR), str(RTS_JAR), str(BCPROV_JAR)])
    return subprocess.run(
        ["java", "-Xmx1g", "-cp", cp, "--enable-native-access=ALL-UNNAMED",
         "ghcjvm.compiler.AssembleExecutable",
         "--program", str(prog_jar), "--program", str(BOOT_ARCHIVE),
         "--rts", str(REPO / ".build/jvm/rts"),
         "--dep", str(BCPROV_JAR),
         "--native", str(REPO / ".build/boot-archive/native"),
         "--licenses", str(REPO / ".build/boot-archive/licenses"),
         "--out", str(out_jar)],
        capture_output=True, text=True, timeout=300)


def _link_and_run(jar, entry, profile_extra=()):
    """Assemble, link, then run a program jar; return (link, run)."""
    java = _java()
    final_jar = Path(str(jar)).with_name(Path(str(jar)).stem + "-final.jar")
    asm = _assemble(jar, final_jar)
    assert asm.returncode == 0, asm.stderr
    assert final_jar.is_file(), asm.stdout
    rtcp = ":".join([str(RTS_CLASSES), str(BCPROV_JAR)])
    base = (["java", "--enable-native-access=ALL-UNNAMED"]
            + ([f"-Dghcjvm.posi.lib={POSI_LIB}"] if POSI_LIB.is_file() else [])
            + ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", rtcp,
               "ghcjvm.rts.Main", "--profile", "native", *profile_extra])
    link = subprocess.run(base + ["--link-only", "--io", str(final_jar), entry],
                          capture_output=True, text=True, timeout=300)
    if link.returncode != 0:
        return link, None
    run = subprocess.run(base + ["--io", str(final_jar), entry],
                         capture_output=True, text=True, timeout=300)
    return link, run


def _assert_no_crash(testcase, proc, what):
    blob = (proc.stdout or "") + (proc.stderr or "")
    testcase.assertNotIn("Exception in thread", blob, what)
    testcase.assertNotIn("at ghcjvm.", blob, what)


PINNED_PROBE = r"""
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
public class PinnedProbe {
  static void check(boolean cond, String name) {
    System.out.println((cond ? "ok " : "FAIL ") + name);
    if (!cond) System.exit(1);
  }
  public static void main(String[] args) {
    ByteArray small = ByteArrayOps.newByteArray(64);
    check(!small.isPinned() && !small.isWeaklyPinned(), "small-unpinned-neither");
    ByteArray large = ByteArrayOps.newByteArray(1000000);
    check(!large.isPinned(), "large-unpinned-not-pinned");
    check(large.isWeaklyPinned(), "large-unpinned-weakly");
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(1000000);
    check(pinned.isPinned() && pinned.isWeaklyPinned(), "large-pinned-both");
    ByteArray tiny = ByteArrayOps.newPinnedByteArray(37);
    check(tiny.isPinned() && tiny.isWeaklyPinned(), "tiny-pinned-both");
    System.out.println("probe-done");
  }
}
"""


def _run_pinned_probe(tmp):
    """Compile and run the pinned-ness boundary probe; return proc."""
    java = _java()
    src = tmp / "PinnedProbe.java"
    src.write_text(PINNED_PROBE, encoding="utf-8")
    cp = ":".join([str(RTS_CLASSES), str(BCPROV_JAR)])
    build = subprocess.run(
        ["javac", "-cp", cp, "-d", str(tmp), str(src)],
        capture_output=True, text=True, timeout=180)
    if build.returncode != 0:
        return build
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-cp",
         str(tmp) + ":" + cp, "PinnedProbe"],
        capture_output=True, text=True, timeout=180)


class P3NextClusterRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first reproducers, fixed in place."""

    def test_cluster_shape_is_exactly_2_pinnedness_rows(self):
        runs = _pixel_runs()
        jvm = runs["runtests:temurin-jar:normal:9b964fb1c"]
        stock = runs["runtests:stock-stable-ghc:normal:9dfeef2bf"]
        for tid in CLUSTER:
            self.assertEqual(stock.get(tid), "PASS", tid)
            self.assertTrue(jvm.get(tid, "").startswith("FAIL"), tid)
        # The same pair feeds the canonical backlog cluster exactly.
        backlog = json.loads(
            (REPO / "docs" / "reports"
             / "remediation-backlog.json").read_text(encoding="utf-8"))
        items = {i["id"]: i for i in backlog["items"]}
        rts = items["ts-cluster-normal-rts-fail"]
        self.assertEqual(rts["evidence"]["affected_count"], 82)
        self.assertEqual(rts["evidence"]["latest_run_id"],
                         "runtests:temurin-jar:normal:9b964fb1c")

    def test_fixes_pinned_in_source(self):
        src = (REPO / "jvm/rts/src/ghcjvm/rts/ByteArray.java").read_text(
            encoding="utf-8")
        self.assertIn("LARGE_OBJECT_THRESHOLD_BYTES", src)
        self.assertIn("stg_isByteArrayWeaklyPinnedzh", src)
        specs = _closure_specs()
        self.assertIn(COMPACT_SPEC, specs)

    def test_no_test_name_special_casing(self):
        for rel in ("jvm/rts/src/ghcjvm/rts/ByteArray.java",
                    "scripts/build_testsuite_closure.py"):
            blob = (REPO / rel).read_text(encoding="utf-8")
            for tid in CLUSTER:
                self.assertNotIn(tid.split(":")[-1], blob, rel)

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_T13894_oracle_parity_end_to_end(self):
        # The failing-first row: matrix FAIL (prints BAD) vs oracle silent.
        # After the LARGE-disjunct fix the lane run is oracle-identical.
        tmp, stage = _stage_suite("rts")
        try:
            proc, jout = _run_frontend(stage, "T13894.hs")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            user_docs = sorted(jout.glob("*.jstg.json"))
            self.assertTrue(user_docs)
            rc, out = _run_oracle(stage, "T13894.hs")
            self.assertEqual(rc, 0, out)
            self.assertEqual(out, "")
            jar = tmp / "T13894.jar"
            compiled = _run_main(user_docs, jar)
            _assert_no_crash(self, compiled, "compile")
            self.assertEqual(compiled.returncode, 0, compiled.stderr)
            blob = (compiled.stdout or "") + (compiled.stderr or "")
            self.assertNotIn("not in the program", blob)
            self.assertTrue(jar.is_file())
            loader = _run_loader_check(jar)
            self.assertEqual(loader.returncode, 0, loader.stderr)
            link, run = _link_and_run(jar, "Main.main")
            self.assertEqual(link.returncode, 0, link.stderr)
            self.assertIsNotNone(run)
            _assert_no_crash(self, run, "run")
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertEqual(run.stdout, out)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_T14900_link_admission_pair(self):
        # Failing-first link gap: without the GHC.Compact defining
        # document Admission refuses the compact reference; with it the
        # same program admits cleanly and the jar passes LoaderCheck.
        # (The jar's *run* needs compact-region array support -- a
        # separate feature tracked in the negative leg below.)
        tmp, stage = _stage_suite("rts")
        try:
            proc, jout = _run_frontend(
                stage, "T14900.hs", extra=("-package", "ghc-compact"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            user_docs = sorted(jout.glob("*.jstg.json"))
            self.assertTrue(user_docs)
            rc, out = _run_oracle(
                stage, "T14900.hs", build_extra=("-package", "ghc-compact"))
            self.assertEqual(rc, 0, out)
            self.assertEqual(out, "0\n0\nFinished\n")
            boot_docs, _ = _ref_doc_set()
            starved = [str(d) for d in boot_docs]
            java = _java()
            cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                           str(BCPROV_JAR)])
            starved_proc = subprocess.run(
                ["java", "-Xmx4g", "-cp", cp, "ghcjvm.compiler.Main",
                 "--jar", str(tmp / "starved.jar")]
                + [a for d in starved for a in ("--ref-doc", d)]
                + [str(d) for d in user_docs],
                capture_output=True, text=True, timeout=600)
            blob = ((starved_proc.stdout or "")
                    + (starved_proc.stderr or ""))
            self.assertIn("GHC.Compact.compact", blob)
            self.assertIn("not in the program", blob)
            jar = tmp / "T14900.jar"
            # The new closure document joins as a program module (the
            # batch driver compiles closures into the program the same
            # way); _run_main drops it from the reference set.
            user_docs = [CLOSURE_DIR / COMPACT_SPEC[0], *user_docs]
            compiled = _run_main(user_docs, jar)
            _assert_no_crash(self, compiled, "compile")
            self.assertEqual(compiled.returncode, 0, compiled.stderr)
            blob = (compiled.stdout or "") + (compiled.stderr or "")
            self.assertNotIn("not in the program", blob)
            self.assertTrue(jar.is_file())
            loader = _run_loader_check(jar)
            self.assertEqual(loader.returncode, 0, loader.stderr)
            link, _ = _link_and_run(jar, "Main.main")
            self.assertEqual(link.returncode, 0, link.stderr)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


class P3NextClusterPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus behavior."""

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_T12059_oracle_parity_control(self):
        # Positive control: a pinned-ness observer that already passes
        # stays oracle-identical after the fix (small-array queries plus
        # the pinned/large matrix on both lanes).
        tmp, stage = _stage_suite("codeGen/should_run")
        try:
            proc, jout = _run_frontend(stage, "T12059.hs")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            user_docs = sorted(jout.glob("*.jstg.json"))
            self.assertTrue(user_docs)
            rc, out = _run_oracle(stage, "T12059.hs")
            self.assertEqual(rc, 0, out)
            jar = tmp / "T12059.jar"
            compiled = _run_main(user_docs, jar)
            _assert_no_crash(self, compiled, "compile")
            self.assertEqual(compiled.returncode, 0, compiled.stderr)
            link, run = _link_and_run(jar, "Main.main")
            self.assertEqual(link.returncode, 0, link.stderr)
            self.assertIsNotNone(run)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertEqual(run.stdout, out)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_pinnedness_boundaries_java_probe(self):
        # Boundary matrix over (small/large) x (unpinned/pinned):
        # small unpinned reports neither; large unpinned reports weakly
        # but NOT pinned (#22255 distinction); pinned reports both at
        # every size. Real JVM gate over the built classes.
        if shutil.which("javac") is None:
            raise unittest.SkipTest("javac missing")
        tmp = Path(tempfile.mkdtemp(prefix="pixel-p3-next-probe-"))
        try:
            proc = _run_pinned_probe(tmp)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            for line in ("ok small-unpinned-neither",
                         "ok large-unpinned-not-pinned",
                         "ok large-unpinned-weakly",
                         "ok large-pinned-both",
                         "ok tiny-pinned-both",
                         "probe-done"):
                self.assertIn(line, proc.stdout)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_compact_doc_shape(self):
        # The defining document exists in the closure, declares module
        # GHC.Compact from unit ghc-compact-0.1.0.0, and provides the
        # compact binding the cluster references.
        doc = CLOSURE_DIR / COMPACT_SPEC[0]
        if not doc.is_file():
            raise unittest.SkipTest(
                "testsuite closure not built here: %s" % doc)
        self.assertTrue(doc.is_file(), doc)
        payload = json.loads(doc.read_text(encoding="utf-8"))
        self.assertEqual(payload["module"],
                         {"name": "GHC.Compact", "unit": "ghc-compact-0.1.0.0"})
        names = set()

        def harvest(scope):
            ident = scope.get("id", {})
            if isinstance(ident, dict) and ident.get("name"):
                names.add(ident["name"])

        for section in ("bindings", "statics", "workers"):
            for entry in payload.get(section, []) or []:
                harvest(entry)
                harvest(entry.get("binder", {}))
                for sub in entry.get("binds", []) or []:
                    harvest(sub.get("binder", {}))
        self.assertIn("compact", names)

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_every_cluster_external_covered(self):
        # Generality: after the fix, every external the cluster's
        # documents reference resolves inside the curated program --
        # the admission pair leaves no "not in the program" behind for
        # either cluster member.
        for suite, entry, extra, extra_users in (
                ("rts", "T13894.hs", (), ()),
                ("rts", "T14900.hs", ("-package", "ghc-compact"),
                 (CLOSURE_DIR / COMPACT_SPEC[0],))):
            tmp, stage = _stage_suite(suite)
            try:
                proc, jout = _run_frontend(stage, entry, extra=extra)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                user_docs = [*extra_users, *sorted(jout.glob("*.jstg.json"))]
                compiled = _run_main(user_docs, tmp / "cov.jar")
                blob = ((compiled.stdout or "")
                        + (compiled.stderr or ""))
                self.assertNotIn("not in the program", blob, entry)
            finally:
                shutil.rmtree(tmp, ignore_errors=True)


class P3NextClusterNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/adversarial inputs fail closed."""

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_without_compact_doc_refusal_is_still_loud(self):
        # The pre-fix failure mode stays loud and deterministic: without
        # the defining document the same program refuses the same value
        # twice identically (fail-closed, no crash, no silent drop).
        tmp, stage = _stage_suite("rts")
        try:
            proc, jout = _run_frontend(
                stage, "T14900.hs", extra=("-package", "ghc-compact"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            user_docs = sorted(jout.glob("*.jstg.json"))
            boot_docs, _ = _ref_doc_set()
            starved = [str(d) for d in boot_docs]
            java = _java()
            cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                           str(BCPROV_JAR)])
            blobs = []
            for _ in range(2):
                starved_proc = subprocess.run(
                    ["java", "-Xmx4g", "-cp", cp, "ghcjvm.compiler.Main",
                     "--jar", str(tmp / "starved.jar")]
                    + [a for d in starved for a in ("--ref-doc", d)]
                    + [str(d) for d in user_docs],
                    capture_output=True, text=True, timeout=600)
                blobs.append((starved_proc.stdout or "")
                             + (starved_proc.stderr or ""))
            for blob in blobs:
                self.assertIn("GHC.Compact.compact", blob)
                self.assertIn("not in the program", blob)
            self.assertEqual(blobs[0], blobs[1])
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_corrupt_defining_doc_fails_closed(self):
        # A truncated defining document must fail closed (nonzero exit,
        # names the offender, emits no jar, never crashes) when a cluster
        # program observes it -- no silent admission of the reference.
        boot_docs, closure_docs = _ref_doc_set()
        compact = [d for d in closure_docs
                   if d.name == COMPACT_SPEC[0]]
        self.assertTrue(compact, "compact doc in curated closure")
        tmp, stage = _stage_suite("rts")
        try:
            proc, jout = _run_frontend(
                stage, "T14900.hs", extra=("-package", "ghc-compact"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            user_docs = sorted(jout.glob("*.jstg.json"))
            self.assertTrue(user_docs)
            raw = compact[0].read_bytes()
            broken = tmp / COMPACT_SPEC[0]
            broken.write_bytes(raw[: len(raw) // 2])
            java = _java()
            cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                           str(BCPROV_JAR)])
            jar = tmp / "broken.jar"
            proc = subprocess.run(
                ["java", "-Xmx4g", "-cp", cp, "ghcjvm.compiler.Main",
                 "--jar", str(jar)]
                + [a for d in boot_docs for a in ("--ref-doc", str(d))]
                + [a for d in closure_docs if d.name != COMPACT_SPEC[0]
                   for a in ("--ref-doc", str(d))]
                + ["--ref-doc", str(broken)]
                + [str(d) for d in user_docs],
                capture_output=True, text=True, timeout=600)
            blob = (proc.stdout or "") + (proc.stderr or "")
            self.assertNotEqual(proc.returncode, 0)
            _assert_no_crash(self, proc, "corrupt doc")
            self.assertIn("compact", blob.lower())
            self.assertFalse(jar.is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_garbage_user_doc_fails_closed(self):
        # A garbage user document fails closed without crashing the tool.
        tmp = Path(tempfile.mkdtemp(prefix="pixel-p3-next-neg-"))
        try:
            bad = tmp / "Garbage.jstg.json"
            bad.write_text("{not json", encoding="utf-8")
            java = _java()
            cp = ":".join([str(RTS_CLASSES), str(COMPILER_CLASSES),
                           str(BCPROV_JAR)])
            jar = tmp / "garbage.jar"
            proc = subprocess.run(
                ["java", "-Xmx1g", "-cp", cp, "ghcjvm.compiler.Main",
                 "--jar", str(jar), str(bad)],
                capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)
            _assert_no_crash(self, proc, "garbage doc")
            self.assertFalse(jar.is_file())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_no_test_name_special_casing_in_compiler(self):
        for rel in ("jvm/compiler/src/ghcjvm/compiler/ByteArrayFamily.java",
                    "jvm/compiler/src/ghcjvm/compiler/Primops.java"):
            blob = (REPO / rel).read_text(encoding="utf-8")
            for tid in CLUSTER:
                self.assertNotIn(tid.split(":")[-1], blob, rel)

    @unittest.skipUnless(_frontend_available(), "ghc-jvm-frontend missing")
    @unittest.skipUnless(_java() is not None, "java runtime missing")
    @unittest.skipUnless(_classes_available(), "rts/compiler classes missing")
    def test_T14900_runtime_boundary_is_fail_closed(self):
        # Honest boundary, NOT a pass: with the link gap closed the jar
        # links, but running ``compact`` on a ``ByteArray#`` needs
        # compact-region array support (a separate feature). The run must
        # refuse closed with the actionable diagnostic -- no crash, no
        # hang, no silent wrong output. Flip this leg to a green
        # oracle-parity run when compact arrays land.
        tmp, stage = _stage_suite("rts")
        try:
            proc, jout = _run_frontend(
                stage, "T14900.hs", extra=("-package", "ghc-compact"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            user_docs = [CLOSURE_DIR / COMPACT_SPEC[0],
                         *sorted(jout.glob("*.jstg.json"))]
            jar = tmp / "T14900.jar"
            compiled = _run_main(user_docs, jar)
            self.assertEqual(compiled.returncode, 0, compiled.stderr)
            link, run = _link_and_run(jar, "Main.main")
            self.assertEqual(link.returncode, 0, link.stderr)
            self.assertIsNotNone(run)
            self.assertNotEqual(run.returncode, 0)
            blob = (run.stdout or "") + (run.stderr or "")
            self.assertIn("REFUSED", blob)
            self.assertIn("compact", blob.lower())
            self.assertNotIn("Exception in thread", blob)
        finally:
            shutil.rmtree(tmp, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
