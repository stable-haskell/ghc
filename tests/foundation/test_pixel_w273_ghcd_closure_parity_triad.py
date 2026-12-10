#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w273-s1e: multi-unit --make + boot-archive + closure.

On a multi-unit ``--make`` build the user units reference the bound
boot archive and the ``GHC_JVM_EXTRA_CLOSURE_*`` pair together, so the
pipeline argv must merge each physical document/jar exactly once
(``--ref-doc`` / ``--program``), and the PureTH gate must classify
every sibling unit the frontend will compile -- including siblings
reachable only through a colon-separated ``-i``/``-I`` path list,
which GHC splits (oracle-verified). Edge shapes: RecordDot fields,
GADT constructor signatures, and TH static-pointer splices in
sibling units stay admitted when pure.
* Regression: aliased (symlinked) closure doc/jar vs boot spellings
  duplicated ``--ref-doc``/``--program``; ``-isub:.`` hid an impure
  sibling from the gate. Both clean after the fix.
* Positive (+): edge siblings pass; distinct boot+closure programs
  each ride once; unset closure keeps argv legacy-clean.
* Negative (-): half closure pair refuses naming the variable;
  impure sibling via colon ``-i`` second segment refuses.
"""
from __future__ import annotations

import os, subprocess, sys, tempfile, unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parents[1]
sys.path.insert(0, str(HERE)); sys.path.insert(0, str(REPO / "scripts"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac  # noqa: E402
BUILD = REPO / ".build" / "jvm"
HARNESS = """\
package ghcjvm.compiler.driver;
import ghcjvm.compiler.SourceDriver;
import java.nio.file.*;
import java.time.Duration;
import java.util.List;
public class W273EProbe {
  static Resources fakeRes(Path r) { Path b = r.resolve("x").toAbsolutePath();
    return new Resources(b,b,b,b,b,b,b,b,b,b,List.of(),b,
      List.of(new Resources.BootDoc(b.resolve("boot.jstg.json"), "a".repeat(64))), java.util.Map.of()); }
  static SourceDriver.Request req(String top, Path cwd, List<String> args) {
    return new SourceDriver.Request(top, cwd, cwd.resolve("o.jar"), "-O1",
      Duration.ofSeconds(60), false, false, true, false, false, false, args, List.of()); }
  static String gate(String top, Path cwd, List<String> args) {
    var r = PureThPhaseHook.instance().beforeFrontend(
      new DriverPhaseHooks.FrontendStageContext(req(top, cwd, args)));
    return r.isPresent() ? "REFUSE " + r.get().reason() : "PASS"; }
  public static void main(String[] a) throws Exception {
    Path root = Path.of(a[0]).toAbsolutePath(), docs = root.resolve("docs");
    Files.createDirectories(docs);
    for (String n : List.of("closure_A.jstg.json", "closure_B.jstg.json"))
      Files.writeString(docs.resolve(n), "{}");
    Path jar = root.resolve("closure.jar"); Files.write(jar, new byte[]{1});
    Path alias = root.resolve("alias"); Files.createSymbolicLink(alias, docs);
    Path bootDoc = root.resolve("boot.jstg.json"); Files.writeString(bootDoc, "{}");
    System.setProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP, docs.toString());
    System.setProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP, jar.toString());
    var refDocs = List.of(alias.resolve("closure_A.jstg.json"), bootDoc);
    var link = DriverPipeline.compileToolArgv(root.resolve("p.jar"),
      List.of(root.resolve("u1.jstg.json"), root.resolve("u2.jstg.json")), refDocs, true);
    System.out.println("LINK " + String.join(" ", link));
    var asm = DriverPipeline.assembleToolArgv(fakeRes(root), root.resolve("prog.jar"),
      root.resolve("out.jar"), List.of(root.resolve("boot-archive.jar"), jar));
    System.out.println("ASM " + String.join(" ", asm));
    Path src = root.resolve("src"); Files.createDirectories(src);
    Files.writeString(src.resolve("LibR.hs"),
      "module LibR where\\n$(return [])\\ndata R = R { foo :: Int }\\ngetFoo r = r.foo\\n");
    Files.writeString(src.resolve("LibG.hs"),
      "module LibG where\\n$(return [])\\ndata T a where MkT :: Int -> T Int\\n");
    Files.writeString(src.resolve("LibS.hs"),
      "module LibS where\\nimport GHC.StaticPtr\\n$(return [])\\np :: StaticPtr Int\\np = $$( [|| 42 ||] )\\n");
    Files.writeString(src.resolve("Main.hs"),
      "module Main where\\nimport LibR\\nimport LibG\\nimport LibS\\nmain = print (foo (R 1))\\n");
    System.out.println("EDGES " + gate("Main.hs", src, List.of()));
    Path sub = src.resolve("sub"); Files.createDirectories(sub);
    Files.writeString(sub.resolve("LibImp.hs"), "module LibImp where\\nx = $(runIO (return 1))\\n");
    Files.writeString(src.resolve("Top.hs"), "module Top where\\nimport LibImp\\nmain = print x\\n");
    System.out.println("COLON " + gate("Top.hs", src, List.of("-isub:.")));
    System.out.println("PLAIN " + gate("Top.hs", src, List.of("-isub")));
    System.clearProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP);
    System.clearProperty(SourceDriver.EXTRA_CLOSURE_JAR_PROP);
    var unset = DriverPipeline.compileToolArgv(root.resolve("p.jar"),
      List.of(root.resolve("u.jstg.json")), List.of(bootDoc), true);
    System.out.println("UNSET " + String.join(" ", unset));
    System.setProperty(SourceDriver.EXTRA_CLOSURE_DOCS_PROP, docs.toString());
    try { DriverPipeline.compileToolArgv(root.resolve("p.jar"), List.of(), List.of(), true);
      System.out.println("HALF no-throw"); }
    catch (IllegalStateException e) { System.out.println("HALF REFUSE " + e.getMessage()); } } }
"""


def _gate() -> bool:
    try: resolve_javac()
    except Exception: return False
    return all((BUILD / d).is_dir() for d in ("compiler", "rts", "validator"))


class WiringStaticTest(unittest.TestCase):
    def test_canonical_dedup_and_pathlist_split_present(self):
        pipe = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java").read_text(encoding="utf-8")
        hook = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java").read_text(encoding="utf-8")
        self.assertIn("toRealPath", pipe); self.assertIn("addSplitDirs", hook)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


@unittest.skipUnless(_gate(), "needs javac and .build/jvm/{compiler,rts,validator}")
class MultiUnitClosureParityTest(unittest.TestCase):
    def test_triad(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp); src = root / "W273EProbe.java"; src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src, *sorted((REPO / "jvm/compiler/src").rglob("*.java"))],
                                   classpath=[BUILD / "rts", BUILD / "validator"], timeout_s=900)
            java = str(Path(resolve_javac()).with_name("java"))
            out = subprocess.run([java, "-cp", f"{classes}:{BUILD / 'rts'}:{BUILD / 'validator'}",
                                  "ghcjvm.compiler.driver.W273EProbe", str(root)],
                                 capture_output=True, text=True, timeout=120)
            self.assertEqual(out.returncode, 0, out.stderr[-1000:])
            s = out.stdout
            link = s.split("LINK ")[1].split("\n")[0]
            self.assertEqual(link.count("closure_A.jstg.json"), 1)  # aliased boot spelling wins once
            self.assertEqual(link.count("closure_B.jstg.json"), 1)
            self.assertEqual(link.count("boot.jstg.json"), 1)
            asm = s.split("ASM ")[1].split("\n")[0]
            self.assertEqual(asm.count("--program"), 3)  # user + boot-archive + closure jar once
            self.assertEqual(asm.count("closure.jar"), 1)
            self.assertIn("boot-archive.jar", asm)
            self.assertIn("EDGES PASS", s)  # RecordDot / GADT con sig / TH static pointers pure
            self.assertIn("COLON REFUSE", s); self.assertIn("runIO", s.split("COLON ")[1].split("\n")[0])
            self.assertIn("PLAIN REFUSE", s)
            unset = s.split("UNSET ")[1].split("\n")[0]
            self.assertNotIn("closure_A", unset)
            self.assertIn("HALF REFUSE", s); self.assertIn("GHC_JVM_EXTRA_CLOSURE_JAR", s)


if __name__ == "__main__":
    unittest.main()
