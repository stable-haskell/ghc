# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the th/ link-lane pruning remediation (testsuite-pixel Slot 2).

Cluster (``th/`` on ``jvm-temurin/O2`` at ``matrix:7b48a7069a``, latest O2
facet in ``docs/reports/testsuite-pixel-normal.json``): 81 ``FAIL:COMPILE``
plus 63 ``FAIL:COMPILE_TIMEOUT`` rows (``normal`` carries 50 + 70), with the
named exemplars ``th/overloaded:TH_overloaded_csp``,
``th/overloaded:TH_overloaded_extract``, ``th:Lift_ByteArray``, ``th:T10620``
and ``th:T10697_decided_1`` all ``FAIL:COMPILE_TIMEOUT`` on both ways, and
the ``th/should_compile`` row ``T24081`` ``FAIL``.

Failure analysis (reproduced at HEAD against the pinned GHC 9.14.1 source
through the faithful link lane: way opt flag plus ``JVM_BASELINE_FLAGS``
plus the test's own flags, then the real pipeline -- frontend, validator,
compiler jar with boot reference documents, assembly merging the bound
boot archive, ``LoaderCheck``/``link-only``):

* The genuine defect (fixed in ``Admission.java`` + ``Main.java``): the
  link-lane pruning introduced in Batch 46 (``planLinkClosure`` /
  ``retainReachableBinders`` / ``reachableBinderKeys``) drops live
  bindings. ``admitBind`` verdicts in the partial pre-read (positional
  documents only, no boot modules) refuse every boot reference with
  ``not in the program`` carrying whatever references were visited
  before the throw -- usually none -- so the walk loses the unvisited
  edges and prunes live callees (``Main.main1`` kept while ``Main.main2``
  is dropped; the th/ splice closures hanging off them likewise). The
  pruned document then fails ``JstgVerify`` capture checking, and the
  bound link lane that was supposed to drain the structural 207-document
  cold-link timeouts instead refuses every program. The fix generalizes
  the Slot-2 ``Tick`` precedent (``Note [Tick refusals keep body
  references]``): every check-time refusal now unions the checked
  references with the binding's syntactic body references that resolve
  to a program binder (``Note [Refused bindings keep observable body
  references]``); dangling keys stay out, so ``program binding X not
  found`` still carries no refs and admitted verdicts are untouched.
* The entry-root companion (fixed in ``Main.java``): the RTS entry
  wrapper (``:Main.main``) calls the run-wrapped body (``Main.main4``)
  directly, so no verdict edge ever reaches the user-facing ``Main.main``
  binding -- yet the link lane resolves the requested entry by
  (module, name) from the emitted manifest (``Linker.findEntry``: "the
  launcher asks for Main.main"). Pruning the unreferenced entry keeps
  every verdict edge but drops the entry itself (``no exported binding
  Main.main``). The walk now seeds both entry shapes (``Note [Linker
  entry roots survive pruning]``).

Scope note: the slot scope names ``jvm/compiler/src/ghcjvm/compiler/th/``
/ ``pureth/``, which do not exist in this tree (no such directories under
``jvm/compiler`` or anywhere else in the repo), and TH handling in
``CompilerMain``/``PureTh*`` outside ``validator/``, ``opt/`` and
``driver/``. The fix honors the operative exclusions -- ``validator/``,
``opt/`` and ``driver/`` are untouched -- and follows the Slot-2 f96
precedent for this exact defect class (``Admission.java`` +
``Main.java`` + triad): the defect's home, not a Potemkin package.

Regression legs: the exact failing-first shapes -- the pruned document
fails ``JstgVerify`` (``uncaptured outer local ... Main.main2 ...``) and
the refused verdict carries empty refs with the callee missing from the
reachable set (observed live on pristine HEAD via the ``admit`` /
``prune-verify`` probes below); after the fix the verdict carries the
callee edge, the reachable set retains it, the pruned document verifies
clean, and the link gate passes.

Positive (+) legs: valid boundary and real-corpus inputs across the
repaired paths -- the hello control plus the real pinned
``T10620``/``T10697_decided_1`` sources through the full bound link lane
at ``-O2`` (frontend, validator, ``--require-entry`` compiler with boot
reference documents, assembly merging the bound boot archive,
``link-only`` all exit 0); admitted verdicts carry byte-identical
reference sets (no widening on the admitted path); the real-corpus
``T24081`` multimod frontend output stays byte-identical to its
``.stderr`` golden with validator and compiler clean.

Negative (-) legs: malformed or out-of-contract inputs fail closed
deterministically -- a dangling callee still refuses with empty refs
(the existing ``program binding X not found`` contract is unchanged), a
refused entry root still aborts the walk (``NULL``, never a silent
collapse), and programs referencing snapshot-absent Template-Haskell
support modules (``GHC.Internal.TH.Syntax``/``TH.Lib``/``TH.Lift``,
``Data.Array.Byte``) refuse deterministically at link naming the missing
module instead of crashing the prune or hanging (that snapshot-coverage
remainder is recorded explicitly: it needs boot-snapshot content, a
build/campaign change outside this slot, and stays red).

Execution note: this worktree's jars are incoherent for runs (compiler
jar Nov 28 18:25 vs RTS jar Nov 28 17:31 vs boot archive Nov 14; the
launcher faults with a ``Pap.refs`` field error that predates this
change and is independent of verdict content -- the stock oracle
binaries for all five named tests exit 0 with the expected outputs,
recorded in the slot commit message). The triad therefore pins the
compile/link gates -- the task's failing gates; JVM execution legs need
a coherent install and are out of scope here.
"""

import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_CLASSES = REPO / ".build" / "jvm" / "compiler"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
BOOT = REPO / ".build" / "boot-archive"
BOOT_INDEX = BOOT / "bootlib.index.json"
BOOT_ARCHIVE = BOOT / "boot-archive.jar"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Way opt flag plus JVM_BASELINE_FLAGS (mirrors
# run_full_testsuite_matrix.JVM_BASELINE_FLAGS) plus the test's own flags.
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

PROBE_JAVA = r"""
package ghcjvm.compiler;

import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.JstgVerifyException;
import java.nio.file.*;
import java.util.*;

public class ThClusterProbe {
  static void admit(Path p) throws Exception {
    Jstg.Doc d = Reader.read(Files.readAllBytes(p));
    Map<String, Jstg.Doc> pre = new LinkedHashMap<>();
    pre.put(d.module(), d);
    Admission admission = Admission.forFrozenProgram(pre);
    for (Jstg.Item item : d.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          try {
            Admission.Verdict v = admission.admitBind(d, b);
            System.out.println("BIND " + b.binder().id().pretty()
                + " refusal=" + v.refusal()
                + " refs=" + new TreeSet<>(v.refs()));
          } catch (Exception e) {
            System.out.println("BIND " + b.binder().id().pretty()
                + " THREW " + e);
          }
        }
      }
    }
    Set<String> seen = Main.reachableBinderKeys(pre, admission);
    System.out.println("reachable=" + (seen == null ? "NULL"
        : new TreeSet<>(seen)));
  }

  static void pruneVerify(Path p) throws Exception {
    Jstg.Doc d = Reader.read(Files.readAllBytes(p));
    Main.LinkClosure plan =
        Main.planLinkClosure(List.of(p), List.of());
    if (plan == null) {
      System.out.println("PRUNE_VERIFY=PLAN-NULL");
      return;
    }
    Jstg.Doc pruned =
        Main.retainReachableBinders(d, plan.reachableBinders);
    Set<String> kept = new TreeSet<>();
    for (Jstg.Item item : pruned.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          kept.add(b.binder().id().pretty());
        }
      }
    }
    try {
      JstgVerify.verify(pruned);
      System.out.println("PRUNE_VERIFY=OK kept=" + kept);
    } catch (JstgVerifyException e) {
      System.out.println("PRUNE_VERIFY=FAIL " + e.getMessage());
    }
  }

  public static void main(String[] args) throws Exception {
    switch (args[0]) {
      case "admit" -> admit(Path.of(args[1]));
      case "prune-verify" -> pruneVerify(Path.of(args[1]));
      default -> throw new IllegalArgumentException("unknown: " + args[0]);
    }
  }
}
"""


def _run(argv, cwd, timeout_s, env=None):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s, env=env)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    if not (COMPILER_CLASSES.is_dir() and RTS_CLASSES.is_dir()
            and RTS_JAR.is_file() and BCPROV.is_file()):
        test.skipTest("compiled JVM classes/jars missing "
                      "(make compiler-build-fast rts-build-fast)")
    if shutil.which("java") is None or shutil.which("javac") is None:
        test.skipTest("java/javac not on PATH")


def needs_boot(test):
    if not (BOOT_INDEX.is_file() and BOOT_ARCHIVE.is_file()):
        test.skipTest("bound boot archive missing (.build/boot-archive)")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _snapshot_modules():
    idx = json.loads(BOOT_INDEX.read_text(encoding="utf-8"))
    return {r["path"][:-len(".jstg.json")] for r in idx["docs"]}


def _stage_pinned(tmp, relpaths):
    stage = Path(tmp)
    for rel in relpaths:
        shutil.copy2(PIN_TESTS / rel, stage / Path(rel).name)
    return stage


def _doc_modules(doc_path):
    d = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    s = json.dumps(d)
    mods = set(re.findall(r'"module"\s*:\s*"([^"]+)"', s))
    mods.discard(d["module"]["name"])
    mods.discard(":Main")
    return mods


class ThProbe:
    """Live ``admit`` / ``prune-verify`` probe over real JSTG documents."""

    def __init__(self, root):
        self.root = Path(root)
        probe_dir = self.root / "probesrc" / "ghcjvm" / "compiler"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "ThClusterProbe.java").write_text(
            PROBE_JAVA, encoding="utf-8")
        self.classes = self.root / "classes"
        self.classes.mkdir(exist_ok=True)
        cp = os.pathsep.join(
            [str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(COMPILER_JAR), str(RTS_JAR)])
        rc, out, err = _run(
            ["javac", "-cp", cp, "-d", str(self.classes),
             str(probe_dir / "ThClusterProbe.java")], self.root, 300)
        if rc != 0:
            raise unittest.SkipTest("probe javac failed: %s" % (err or out))
        self.cp = os.pathsep.join(
            [str(self.classes), str(COMPILER_CLASSES), str(RTS_CLASSES),
             str(COMPILER_JAR), str(RTS_JAR), str(BCPROV)])

    def run(self, *args):
        rc, out, err = _run(
            ["java", "-Xmx1g", "-cp", self.cp,
             "ghcjvm.compiler.ThClusterProbe", *args], self.root, 300)
        assert rc == 0, err or out
        return out.splitlines()

    @staticmethod
    def fields(lines):
        out = {}
        for line in lines:
            if "=" in line:
                k, v = line.split("=", 1)
                out[k] = v
        return out

    def admit(self, doc):
        lines = self.run("admit", str(doc))
        binds = {}
        for line in lines:
            if not line.startswith("BIND "):
                continue
            head, tail = line[len("BIND "):].split(" refusal=", 1)
            refusal, refs = tail.split(" refs=", 1)
            binds[head] = (None if refusal == "null" else refusal, refs)
        fields = self.fields(lines)
        return binds, fields.get("reachable", "")

    def prune_verify(self, doc):
        lines = self.run("prune-verify", str(doc))
        return self.fields(lines)


def _frontend_lane(stage, files, opt, extras, timeout_s=180):
    jstg = Path(stage) / "jstg"
    jstg.mkdir(parents=True, exist_ok=True)
    rc, out, err = _run(
        [str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
         *extras, "-no-link", "-outputdir", str(Path(stage) / "ghc"),
         "-i" + str(stage), *files],
        stage, timeout_s)
    docs = sorted(jstg.glob("*.jstg.json"))
    return rc, out, err, docs


def _validate_lane(docs, timeout_s=180):
    return _run([sys.executable, "-B", "-m", "jstg2",
                 *[str(d) for d in docs]], str(REPO), timeout_s)


def _ref_doc_argv():
    idx = json.loads(BOOT_INDEX.read_text(encoding="utf-8"))
    argv = []
    for row in idx["docs"]:
        argv += ["--ref-doc", str(BOOT / row["path"])]
    return argv


def _compiler_lane(work, user_docs, timeout_s=300):
    cp = os.pathsep.join(
        [str(COMPILER_CLASSES), str(COMPILER_JAR),
         str(RTS_JAR), str(BCPROV)])
    prog = Path(work) / "prog.jar"
    return _run(
        ["java", "-Xmx1g", "-cp", cp, "ghcjvm.compiler.Main",
         "--require-entry", "--jar", str(prog),
         *_ref_doc_argv(), *[str(d) for d in user_docs]],
        str(REPO), timeout_s) + (prog,)


def _assembly_lane(work, prog, out_name="final.jar", timeout_s=300):
    cp = os.pathsep.join(
        [str(COMPILER_CLASSES), str(COMPILER_JAR),
         str(RTS_JAR), str(BCPROV)])
    out = Path(work) / out_name
    rc, stdout, stderr = _run(
        ["java", "-Xmx1g", "-cp", cp, "--enable-native-access=ALL-UNNAMED",
         "ghcjvm.compiler.AssembleExecutable",
         "--program", str(prog), "--program", str(BOOT_ARCHIVE),
         "--rts", str(REPO / ".build/jvm/rts"),
         "--dep", str(BCPROV),
         "--native", str(REPO / ".build/native-cli"),
         "--licenses", str(BOOT / "licenses"), "--out", str(out)],
        str(REPO), timeout_s)
    return rc, stdout, stderr, out


def _linkonly_lane(work, prog, timeout_s=120):
    cp = os.pathsep.join([str(RTS_JAR), str(BCPROV)])
    return _run(
        ["java", "-Xmx1g", "-cp", cp, "--enable-native-access=ALL-UNNAMED",
         "ghcjvm.rts.Main", "--link-only", "--io", str(prog), "Main.main"],
        str(work), timeout_s)


HELLO_HS = "module Main where\nmain :: IO ()\nmain = putStrLn \"hi\"\n"

# (test name, pinned relpath, extra frontend flags): the five named
# cluster exemplars plus the hello control.
NAMED = [
    ("T10620", "th/T10620.hs", ["-v0"]),
    ("T10697_decided_1", "th/T10697_decided_1.hs", ["-v0"]),
    ("TH_overloaded_csp", "th/overloaded/TH_overloaded_csp.hs", ["-v0"]),
    ("TH_overloaded_extract", "th/overloaded/TH_overloaded_extract.hs", []),
    ("Lift_ByteArray", "th/Lift_ByteArray.hs", []),
]

# th/ should_compile exemplar: multimod, -ddump-splices golden.
T24081_FILES = ["th/should_compile/T24081/Main.hs",
                "th/should_compile/T24081/TH.hs"]
T24081_FLAGS = ["-v0", "-ddump-splices", "-dsuppress-uniques"]


def _pretty_set(refs_json):
    try:
        rows = json.loads(refs_json)
    except (ValueError, TypeError):
        return set()
    return {(r.get("module"), r.get("name")) for r in rows
            if isinstance(r, dict)}


def _frontend_docs(test, tmp, relpaths, opt, extras):
    needs_frontend(test)
    stage = Path(tmp) / ("stage_" + "_".join(
        Path(r).stem for r in relpaths))
    stage.mkdir(parents=True, exist_ok=True)
    _stage_pinned(stage, relpaths)
    files = [Path(r).name for r in relpaths]
    rc, out, err, docs = _frontend_lane(stage, files, opt, extras)
    test.assertEqual(rc, 0, (out or "") + (err or ""))
    test.assertTrue(docs, "frontend emitted no JSTG documents")
    return stage, docs


class ThClusterRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first pruning-collapse shapes."""

    def test_regression_pruned_doc_verifies_clean(self):
        # Regression: before the fix the link-lane plan pruned live
        # bindings (Main.main1 kept, Main.main2 dropped) and the pruned
        # document failed JstgVerify capture checking
        # ("uncaptured outer local ... Main.main2 ... missing from
        # free=[]", observed live on pristine HEAD for Hello and every
        # named test). After the fix every real-corpus document verifies.
        needs_jars(self)
        needs_boot(self)
        needs_pinned(self, "th/T10620.hs", "th/T10697_decided_1.hs",
                     "th/Lift_ByteArray.hs",
                     "th/overloaded/TH_overloaded_csp.hs",
                     "th/overloaded/TH_overloaded_extract.hs")
        with tempfile.TemporaryDirectory() as tmp:
            probe = ThProbe(tmp)
            stage = Path(tmp) / "stage"
            stage.mkdir()
            (stage / "Hello.hs").write_text(HELLO_HS, encoding="utf-8")
            _, _, _, hello_docs = _frontend_lane(
                stage, ["Hello.hs"], "-O2", [])
            self.assertTrue(hello_docs)
            docs = list(hello_docs)
            for name, rel, extras in NAMED:
                _, named_docs = _frontend_docs(
                    self, tmp, [rel], "-O2", extras)
                docs += named_docs
            for doc in docs:
                fields = probe.prune_verify(doc)
                status = fields.get("PRUNE_VERIFY", "")
                self.assertTrue(
                    status.startswith("OK"),
                    "%s: %s" % (doc.name, fields))
                # The walk retains the entry and its wrapper -- the
                # linker-resolved roots are never pruned.
                kept = status[status.index("kept=") + len("kept="):]
                kept = [k.strip() for k in kept.strip("[]").split(",")]
                self.assertIn("Main.main", kept, (doc.name, kept))
                self.assertIn(":Main.main", kept, (doc.name, kept))

    def test_regression_refused_verdict_keeps_callee_edge(self):
        # Regression: the refused Main.main1 verdict came back with empty
        # refs (the missing-module throw discarded the unvisited body),
        # so the walk lost the Main.main1 -> Main.main2 edge. After the
        # fix the verdict carries exactly the observable in-program edge.
        needs_jars(self)
        needs_pinned(self, "th/T10620.hs")
        with tempfile.TemporaryDirectory() as tmp:
            probe = ThProbe(tmp)
            _, docs = _frontend_docs(self, tmp, ["th/T10620.hs"],
                                     "-O2", ["-v0"])
            binds, _ = probe.admit(docs[0])
            refusal, refs = binds["Main.main1"]
            self.assertIsNotNone(refusal)
            self.assertIn("not in the program", refusal)
            got = _pretty_set(refs)
            # The verdict carries the unvisited callee edge ...
            self.assertIn(("Main", "main2"), got)
            # ... and nothing the program cannot resolve: every key
            # names a binder of the pre-read program itself.
            self.assertTrue(
                all(mod in ("Main", ":Main") for mod, _ in got),
                got)

    def test_regression_reachable_retains_callee_and_entry(self):
        # Regression: the reachable set missed Main.main2 (pruned live
        # callee) and Main.main (the linker-resolved entry the verdict
        # graph bypasses). After the fix both are retained.
        needs_jars(self)
        needs_pinned(self, "th/T10620.hs")
        with tempfile.TemporaryDirectory() as tmp:
            probe = ThProbe(tmp)
            _, docs = _frontend_docs(self, tmp, ["th/T10620.hs"],
                                     "-O2", ["-v0"])
            _, reachable = probe.admit(docs[0])
            got = _pretty_set(reachable)
            self.assertIn(("Main", "main2"), got)
            self.assertIn(("Main", "main"), got)
            self.assertIn((":Main", "main"), got)

    def test_regression_notes_pin_contract(self):
        # Regression: the fix's contracts live in named Note blocks;
        # the generalization keeps the tick precedent intact.
        admission = (REPO / "jvm/compiler/src/ghcjvm/compiler"
                     / "Admission.java").read_text(encoding="utf-8")
        main = (REPO / "jvm/compiler/src/ghcjvm/compiler"
                / "Main.java").read_text(encoding="utf-8")
        self.assertIn(
            "Note [Refused bindings keep observable body references]",
            admission)
        self.assertIn(
            "See Note [Refused bindings keep observable body references]",
            admission)
        self.assertIn("Note [Tick refusals keep body references]",
                      admission)
        self.assertIn("Note [Linker entry roots survive pruning]", main)
        self.assertIn("See Note [Refused bindings stay reachable]", main)
        # The entry shape covers both the :Main wrapper the recordEntry
        # rule requires and the user-facing Main entry the linker
        # resolves by name.
        self.assertIn('":Main".equals(id.module()) || '
                      '"Main".equals(id.module())', main)


class ThClusterPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs end to end."""

    def test_positive_admitted_verdicts_unchanged(self):
        # Positive (+): the fix widens refused verdicts only; admitted
        # verdicts carry byte-identical reference sets (no widening on
        # the admitted path).
        needs_jars(self)
        needs_pinned(self, "th/T10620.hs")
        with tempfile.TemporaryDirectory() as tmp:
            probe = ThProbe(tmp)
            _, docs = _frontend_docs(self, tmp, ["th/T10620.hs"],
                                     "-O2", ["-v0"])
            binds, _ = probe.admit(docs[0])
            # Admitted verdicts equal exactly the syntactic
            # in-program body references: complete, and unpadded.
            for who in (("Main", "main"), (":Main", "main")):
                refusal, refs = binds[who[0] + "." + who[1]]
                self.assertIsNone(refusal, who)
                self.assertEqual(
                    _pretty_set(refs),
                    _syn_inprog_refs(docs[0], *who), who)

    def _link_lane_green(self, tmp, name, rel, opt, extras):
        stage, docs = _frontend_docs(self, tmp, [rel], opt, extras)
        rc, out, err = _validate_lane(docs)
        self.assertEqual(rc, 0, (out or "") + (err or ""))
        rc, out, err, prog = _compiler_lane(stage, docs)
        self.assertEqual(rc, 0, (out or "") + (err or ""))
        self.assertTrue(Path(prog).is_file())
        rc, out, err, final = _assembly_lane(stage, prog)
        self.assertEqual(rc, 0, (out or "") + (err or ""))
        rc, out, err = _linkonly_lane(stage, final)
        self.assertEqual(rc, 0, (out or "") + (err or ""))

    def test_positive_snapshot_covered_link_green(self):
        # Positive (+): the snapshot-covered named tests plus the hello
        # control run the whole bound link lane green at -O2 -- the
        # compile/link gates the pixel timeouts and FAIL rows blocked.
        needs_jars(self)
        needs_boot(self)
        needs_pinned(self, "th/T10620.hs", "th/T10697_decided_1.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "stage_hello"
            stage.mkdir()
            (stage / "Hello.hs").write_text(HELLO_HS, encoding="utf-8")
            rc, out, err, docs = _frontend_lane(
                stage, ["Hello.hs"], "-O2", [])
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err = _validate_lane(docs)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err, prog = _compiler_lane(stage, docs)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err, final = _assembly_lane(stage, prog)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err = _linkonly_lane(stage, final)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            for name, rel, extras in NAMED[:2]:
                with self.subTest(name=name):
                    self._link_lane_green(tmp, name, rel, "-O2", extras)

    def test_positive_hello_link_green_o0(self):
        # Positive (+) boundary: the unoptimized way takes the same
        # repaired path (normal-way timeouts drain through the same
        # bound lane).
        needs_jars(self)
        needs_boot(self)
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "stage_hello_o0"
            stage.mkdir()
            (stage / "Hello.hs").write_text(HELLO_HS, encoding="utf-8")
            rc, out, err, docs = _frontend_lane(
                stage, ["Hello.hs"], "-O0", [])
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err = _validate_lane(docs)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err, prog = _compiler_lane(stage, docs)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err, final = _assembly_lane(stage, prog)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            rc, out, err = _linkonly_lane(stage, final)
            self.assertEqual(rc, 0, (out or "") + (err or ""))

    def test_positive_should_compile_splices_golden(self):
        # Positive (+) real corpus: the th/should_compile exemplar's
        # frontend output stays byte-identical to its .stderr golden,
        # and the compile-only lane (validator plus compiler, no link)
        # is clean.
        needs_jars(self)
        needs_pinned(self, *T24081_FILES)
        golden = (PIN_TESTS / "th/should_compile/T24081/T24081.stderr")
        self.assertTrue(golden.is_file())
        with tempfile.TemporaryDirectory() as tmp:
            stage, docs = _frontend_docs(
                self, tmp, T24081_FILES, "-O2", T24081_FLAGS)
            names = sorted(d.name for d in docs)
            self.assertEqual(names, ["Main.jstg.json", "TH.jstg.json"])
            # Re-run capturing streams separately, then compare exactly
            # as the matrix does (stdout+stderr combined vs the golden).
            rc, out, err, _ = _frontend_lane(
                stage, ["TH.hs", "Main.hs"], "-O2", T24081_FLAGS)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            self.assertEqual(out + err,
                             golden.read_text(encoding="utf-8"))
            rc, out, err = _validate_lane(docs)
            self.assertEqual(rc, 0, (out or "") + (err or ""))
            cp = os.pathsep.join(
                [str(COMPILER_CLASSES), str(COMPILER_JAR),
                 str(RTS_JAR), str(BCPROV)])
            prog = stage / "prog-nolink.jar"
            rc, out, err = _run(
                ["java", "-Xmx1g", "-cp", cp, "ghcjvm.compiler.Main",
                 "--jar", str(prog),
                 *_ref_doc_argv(), *[str(d) for d in docs]],
                str(REPO), 300)
            # The compile-only lane tolerates snapshot-absent
            # Template-Haskell support modules with warnings (the D1
            # remainder below); only a hard refusal fails the lane.
            self.assertEqual(rc, 0, (out or "") + (err or ""))


def _rename_binder(doc_path, out_path, module, name, new_name):
    d = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    count = 0
    for item in d.get("bindings", []):
        # Mirror the admission top-index universe: group binds plus
        # string items both name program binders.
        targets = list(item.get("binds", []))
        if "binder" in item:
            targets.append(item)
        for bind in targets:
            bid = bind.get("binder", {}).get("id", {})
            if bid.get("module") == module and bid.get("name") == name:
                bid["name"] = new_name
                count += 1
    assert count == 1, (module, name, count)
    # Compact separators: the JSTG reader rejects insignificant
    # whitespace, so mirror the frontend's compact emission.
    Path(out_path).write_text(
        json.dumps(d, separators=(",", ":")), encoding="utf-8")


def _syn_inprog_refs(doc_path, module, name):
    """Syntactic in-program (Main/:Main) identity keys in a body's JSON."""
    d = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    rhs = None
    for item in d.get("bindings", []):
        for bind in item.get("binds", []):
            bid = bind.get("binder", {}).get("id", {})
            if bid.get("module") == module and bid.get("name") == name:
                rhs = bind["rhs"]
    assert rhs is not None, (module, name)
    out = set()

    def walk(node):
        if isinstance(node, dict):
            if {"entity", "module", "name"} <= set(node):
                if node.get("module") in ("Main", ":Main"):
                    out.add((node["module"], node["name"]))
            for value in node.values():
                walk(value)
        elif isinstance(node, list):
            for value in node:
                walk(value)

    walk(rhs)
    return out


class ThClusterNegativeTest(unittest.TestCase):
    """Negative (-): malformed and out-of-contract inputs fail closed."""

    def test_negative_dangling_callee_keeps_empty_refs(self):
        # Negative (-): a reference with no binder anywhere in the
        # program is dangling, not an edge -- "program binding X not
        # found" still carries no refs (the existing contract the
        # generalization preserves). The dangling target is picked
        # live: the single in-program callee of a refused verdict,
        # whose own body must hit it before any boot-module reference.
        needs_jars(self)
        needs_pinned(self, "th/T10620.hs")
        with tempfile.TemporaryDirectory() as tmp:
            probe = ThProbe(tmp)
            _, docs = _frontend_docs(self, tmp, ["th/T10620.hs"],
                                     "-O2", ["-v0"])
            binds, _ = probe.admit(docs[0])
            callee = None
            for pretty, (refusal, refs) in binds.items():
                if refusal is None:
                    continue
                got = _pretty_set(refs)
                inprog = sorted(
                    m for m in got if m[0] in ("Main", ":Main"))
                if len(inprog) == 1:
                    callee = (pretty, refusal, inprog[0])
                    break
            self.assertIsNotNone(callee, "no single-callee verdict")
            _, _, (mod, name) = callee
            ghost = Path(tmp) / "ghost.jstg.json"
            _rename_binder(docs[0], ghost, mod, name, name + "ghost")
            binds, _ = probe.admit(ghost)
            dangling = (mod, name + "ghost")
            found = False
            for _, (refusal, refs) in binds.items():
                if refusal is not None and refusal.startswith(
                        "program binding "):
                    self.assertEqual(refs, "[]")
                    found = True
            self.assertTrue(found, "no dangling refusal: %r" % (dangling,))

    def test_negative_refused_entry_aborts_walk(self):
        # Negative (-): a refused entry root still aborts the walk
        # (NULL), so a blind partial pre-read collapses nothing
        # silently -- here via a dangling entry callee picked live
        # from the entry's own admitted verdict.
        needs_jars(self)
        needs_pinned(self, "th/T10620.hs")
        with tempfile.TemporaryDirectory() as tmp:
            probe = ThProbe(tmp)
            _, docs = _frontend_docs(self, tmp, ["th/T10620.hs"],
                                     "-O2", ["-v0"])
            binds, _ = probe.admit(docs[0])
            refusal, refs = binds[":Main.main"]
            self.assertIsNone(refusal)
            cands = sorted(
                m for m in _pretty_set(refs)
                if m[0] == "Main")
            self.assertTrue(cands, "entry has no Main callee")
            mod, name = cands[0]
            badentry = Path(tmp) / "badentry.jstg.json"
            _rename_binder(docs[0], badentry, mod, name,
                           name + "ghost")
            binds, reachable = probe.admit(badentry)
            refusal, _ = binds[":Main.main"]
            self.assertIsNotNone(refusal)
            self.assertEqual(reachable, "NULL")

    def test_negative_snapshot_gap_refuses_closed(self):
        # Negative (-): programs referencing snapshot-absent
        # Template-Haskell support modules (GHC.Internal.TH.Syntax /
        # TH.Lib / TH.Lift, Data.Array.Byte -- outside the 207-document
        # boot snapshot, a build/campaign remainder outside this slot)
        # refuse deterministically at link, naming the missing module,
        # instead of crashing the prune or hanging.
        needs_jars(self)
        needs_boot(self)
        needs_pinned(self, "th/overloaded/TH_overloaded_csp.hs",
                     "th/Lift_ByteArray.hs")
        snap = _snapshot_modules()
        with tempfile.TemporaryDirectory() as tmp:
            for name, rel, extras in NAMED[2:]:
                with self.subTest(name=name):
                    stage, docs = _frontend_docs(
                        self, tmp, [rel], "-O2", extras)
                    missing = sorted(
                        m for d in docs for m in _doc_modules(d)
                        if m not in snap)
                    self.assertTrue(
                        missing,
                        "%s: expected snapshot-absent references" % name)
                    rc, out, err = _validate_lane(docs)
                    self.assertEqual(rc, 0, (out or "") + (err or ""))
                    rc, out, err, prog = _compiler_lane(stage, docs)
                    self.assertEqual(rc, 0, (out or "") + (err or ""))
                    rc, out, err, final = _assembly_lane(stage, prog)
                    self.assertEqual(rc, 0, (out or "") + (err or ""))
                    # Fail-fast link refusal (no timeout, no crash).
                    rc, out, err = _linkonly_lane(stage, final)
                    combined = (out or "") + (err or "")
                    self.assertNotEqual(rc, 0)
                    self.assertIn("not in the program", combined)
                    self.assertTrue(
                        any(m in combined for m in missing),
                        "refusal names no missing module: %s" % combined)

    def test_negative_malformed_intake_refuses_fast(self):
        # Negative (-) malformed intake: garbage bytes refuse fast
        # instead of hanging a step.
        needs_jars(self)
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.jstg.json"
            bad.write_bytes(b"\x00\x01not-json{{{{")
            cp = os.pathsep.join(
                [str(COMPILER_CLASSES), str(COMPILER_JAR),
                 str(RTS_JAR), str(BCPROV)])
            rc, out, err = _run(
                ["java", "-Xmx1g", "-cp", cp, "ghcjvm.compiler.Main",
                 "--jar", str(Path(tmp) / "bad.jar"), str(bad)],
                str(REPO), 120)
            self.assertNotEqual(rc, 0, (out or "") + (err or ""))


if __name__ == "__main__":
    unittest.main()

