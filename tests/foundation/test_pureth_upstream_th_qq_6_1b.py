# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for follow-up 6-1B: upstream TH/QuasiQuote coverage.

Exercises the ``WO-PURETH-DRIVER-HOOK`` gate (``pureThSpliceHook`` /
``PureThPhaseHook.evaluateSource``) on upstream-style Template Haskell
and QuasiQuote patterns: multi-module splice dependencies, declaration
splices vs type splices vs expression splices, infix splices, typed
splices ``$$(...)`` / typed quotes ``[|| ... ||]``, and blessed vs
unknown quasi-quoters in declaration and expression positions.

The slice is test-only and purely additive: ``PhaseHooks.hs``,
``DriverPipeline.java``, ``DriverPhaseHooks.java`` and both hook
implementations are untouched. The Haskell discriminator and the Java
harness below are generated into scratch directories from the single
``PASS_ITEMS`` / ``REFUSE_ITEMS`` corpus defined here, so both sides
classify byte-identical inputs; Python then asserts the two ``VERDICT``
sequences agree item by item (cross-language parity).

Regression: the marker-free multi-module helper passes untouched
through both gates and through a NOOP chain, and the empty source is
total (IO-heavy marker-free identity stays covered by the driver-hook
triad sibling).

Positive (+): pure upstream shapes pass deterministically on both
sides with no subprocess, no socket, and no ``iserv``.

Negative (-): the same upstream shapes carrying ``runIO`` /
``unsafePerformIO`` / ``iserv`` / ``foreign import`` / clock / process
probes or unknown quoters refuse fail-closed deterministically
(Haskell ``Left PhaseHookRefusal``; Java ``HookRefusal``; end-to-end
pipeline ``REFUSED`` with exit 3 and no published artifact), every
refusal attributed with ``(no iserv)`` per ``INV-COMP-006``.

Zero-``iserv`` (``INV-COMP-006``): static hermetic legs assert the
committed hook sources spawn no processes, open no sockets, never
self-bind, and name ``iserv`` only as the refused banned-table
symbol, in doc markup naming that refused effect, or inside the
``(no iserv)`` attribution; the live legs assert every refusal
carries it.
"""

from __future__ import annotations

import glob
import json
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HS_SEAM = ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"
HS_HOOK = ROOT / "frontend/src/GhcJvm/Frontend/PureThSplice.hs"
JAVA_SEAM = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java"
JAVA_PIPE = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java"
JAVA_HOOK = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"

STRICT_HS_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# (label, module name, source): pure upstream shapes, all must pass.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("use-splice", "Use",
     "module Use where\nimport Helper\nx = $(mkTwo 41)\n"),
    ("decl-splice", "D",
     "module D where\n$(mkDecls [d| data Color = Red |])\n"),
    ("data-quote", "D2",
     "module D2 where\n[d| data Pair a = Pair a a |]\n"),
    ("type-quote", "T",
     "module T where\ng :: [t| Int |]\ng = 1\n"),
    ("typed-splice", "TS",
     "module TS where\nx :: Int\nx = $$(pureCode 41)\n"),
    ("typed-quote", "TQ",
     "module TQ where\nx = [|| 1 + 2 ||]\n"),
    ("infix-splice", "I",
     "module I where\nx = $(a 1) + $(b 2)\n"),
    ("nested-splice", "N",
     "module N where\nx = $(f $(g 1))\n"),
    ("pat-quote", "P",
     "module P where\nf [p| Just y |] = y\n"),
    ("expr-quote", "E",
     "module E where\nx = [e| f 41 |]\n"),
    ("blessed-qq-multi", "Q",
     "module Q where\nq1 = [sql|select 1|]\nq2 = [regex|a+b|]\n"),
    ("qq-decl", "QD",
     "module QD where\n[fmt|{x}|]\n"),
]

# (label, module name, source, banned token, category): impure shapes.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-use-runio", "BadUse",
     "module BadUse where\nimport BadHelper\nx = $(runIO getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-decl-runio", "BadD",
     "module BadD where\n$(runIO mkDecls)\n",
     "runIO", "CatRunIO"),
    ("bad-typed-remote", "BadT",
     "module BadT where\nx :: Int\nx = $$(iserv code)\n",
     "iserv", "CatIservRpc"),
    ("bad-infix-unsafe", "BadI",
     "module BadI where\nx = $(pureA 1) + $(unsafePerformIO y)\n",
     "unsafePerformIO", "CatUnsafePerform"),
    ("bad-qq-decl", "BadQ",
     "module BadQ where\n[evil|payload|]\n",
     "evil", "CatRunIO"),
    ("bad-foreign-splice", "BadF",
     "module BadF where\nforeign import ccall safe \"f\" c_f :: IO ()\ng = $(c_f)\n",
     "foreign import", "CatForeignImport"),
    ("bad-clock-splice", "BadC",
     "module BadC where\nx = $(getCurrentTime)\n",
     "getCurrentTime", "CatClockIO"),
    ("bad-process-splice", "BadP",
     "module BadP where\nx = $(readProcess p args)\n",
     "readProcess", "CatProcessIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABEL = "helper-free"


def _pinned_ghc() -> Path | None:
    """Pinned 9.14 frontend compiler, store path first, PATH fallback."""
    try:
        manifest = json.loads((ROOT / "artifacts/native-ghc/manifest.json").read_text())
        candidate = Path(str(manifest["binary_path"]))
        if candidate.is_file():
            return candidate
    except (OSError, ValueError, KeyError, TypeError):
        pass
    found = shutil.which("ghc")
    return Path(found) if found else None


def _java_home() -> Path | None:
    """JDK 25 home: JAVA_HOME, then PATH java, then the Nix Temurin cellar."""
    raw = os.environ.get("JAVA_HOME", "")
    if raw and Path(raw, "bin", "javac").is_file():
        return Path(raw)
    probed = _gate_path_java(shutil.which("javac"), shutil.which("java"))
    if probed is not None:
        return probed
    for javac in sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/javac")):
        java = str(Path(javac).parent / "java")
        probed = _gate_path_java(javac, java)
        if probed is not None:
            return probed
    return None


def _gate_path_java(javac: str | None, java: str | None) -> Path | None:
    if not javac or not java:
        return None
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    combined = (probe.stdout or "") + (probe.stderr or "")
    if 'version "25' not in combined:
        return None
    return Path(javac).resolve().parents[1]


def _hs_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _hs_check_program() -> str:
    """Generate the Haskell discriminator from the shared corpus."""
    lines = [
        "-- SPDX-License-Identifier: Apache-2.0",
        "-- Discriminator for 6-1B, generated into scratch; never committed.",
        "module Main (main) where",
        "",
        "import GhcJvm.Frontend.PhaseHooks",
        "import GhcJvm.Frontend.PureThSplice",
        "import System.Exit (exitFailure)",
        "import System.IO (hPutStrLn, stderr)",
        "",
        "check :: String -> Bool -> IO ()",
        "check _ok True = pure ()",
        "check label False = do",
        "  hPutStrLn stderr (\"FAIL: \" ++ label)",
        "  exitFailure",
        "",
        "isIn :: String -> String -> Bool",
        "isIn needle hay = any (isPre needle) (tails hay)",
        "  where",
        "    tails [] = [[]]",
        "    tails xs@(_ : rest) = xs : tails rest",
        "    isPre [] _ = True",
        "    isPre _ [] = False",
        "    isPre (a : as) (b : bs) = a == b && isPre as bs",
        "",
    ]
    for label, _mod, src in PASS_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    for label, _mod, src, _tok, _cat in REFUSE_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    lines += [
        "",
        "expectPure :: String -> String -> String -> IO ()",
        "expectPure label modName source = do",
        "  check (label ++ \" has markers\") (hasSpliceMarkers source)",
        "  check (label ++ \" passes\") (pureThSpliceHook modName source == Right source)",
        "  check (label ++ \" deterministic\")",
        "    (pureThSpliceHook modName source == pureThSpliceHook modName source)",
        "  putStrLn (\"VERDICT \" ++ label ++ \" PASS\")",
        "",
        "expectRefused :: String -> String -> String -> String -> String -> IO ()",
        "expectRefused label modName token cat source = case pureThSpliceHook modName source of",
        "  Right kept -> do",
        "    hPutStrLn stderr (\"FAIL (passed impure): \" ++ label ++ \" kept \" ++ kept)",
        "    exitFailure",
        "  Left refusal -> do",
        "    check (label ++ \" names stage\") (phrStage refusal == \"fphSplicePureTh\")",
        "    check (label ++ \" names symbol\") (token `isIn` phrReason refusal)",
        "    check (label ++ \" names category\") (cat `isIn` phrReason refusal)",
        "    check (label ++ \" hermetic\") (\"no iserv\" `isIn` phrReason refusal)",
        "    check (label ++ \" deterministic\")",
        "      (pureThSpliceHook modName source == pureThSpliceHook modName source)",
        "    putStrLn (\"VERDICT \" ++ label ++ \" REFUSE\")",
        "",
        "main :: IO ()",
        "main = do",
        "  check \"noop splice slot identity\"",
        "    (fphSplicePureTh noopFrontendPhaseHooks \"M\" \"src\" == Right \"src\")",
        "  check \"hook marker-free identity\"",
        "    (pureThSpliceHook \"Helper\" src_helper_free == Right src_helper_free)",
        "  check \"hook marker-free not flagged\"",
        "    (not (hasSpliceMarkers src_helper_free))",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh pureThSpliceHooks \"Helper\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  putStrLn \"VERDICT helper-free PASS\"",
        "  putStrLn \"regression: marker-free multi-module helper passes untouched\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label == MARKER_FREE_LABEL:
            continue
        lines.append("  expectPure \"" + label + "\" \"" + mod
                     + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: upstream pure shapes pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: upstream impure shapes refuse fail-closed\"")
    lines.append("  putStrLn \"UpstreamThQqCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _hs_id(label: str) -> str:
    return label.replace("-", "_")


def _java_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _java_harness() -> str:
    """Generate the Java discriminator from the shared corpus."""
    rows = []
    for label, mod, src in PASS_ITEMS:
        kind = "FREE" if label == MARKER_FREE_LABEL else "PASS"
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "' + kind + '", ""}')
    for label, mod, src, tok, cat in REFUSE_ITEMS:
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "REFUSE", "'
                    + _java_escape(tok) + "|" + cat + '"}')
    corpus = ",\n".join(rows)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for 6-1B, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream TH/QQ corpus check for {@link PureThPhaseHook}. */
public final class UpstreamThQqCheck {
  private UpstreamThQqCheck() {}

  public static void main(String[] args) throws Exception {
    List<String[]> corpus = List.of(
""" + corpus + """
    );
    for (String[] row : corpus) {
      String label = row[0];
      String moduleName = row[1];
      String source = row[2];
      String kind = row[3];
      String detail = row[4];
      boolean marked = PureThPhaseHook.hasSpliceMarkers(source);
      Optional<DriverPhaseHooks.HookRefusal> first =
          PureThPhaseHook.evaluateSource(moduleName, source);
      Optional<DriverPhaseHooks.HookRefusal> second =
          PureThPhaseHook.evaluateSource(moduleName, source);
      assertEquals(first, second, label + " deterministic");
      if (kind.equals("FREE")) {
        assertTrue(!marked, label + " marker-free");
        assertTrue(first.isEmpty(), label + " passes");
      } else if (kind.equals("PASS")) {
        assertTrue(marked, label + " has markers");
        assertTrue(first.isEmpty(), label + " passes");
      } else if (kind.equals("REFUSE")) {
        int bar = detail.indexOf('|');
        String token = detail.substring(0, bar);
        String category = detail.substring(bar + 1);
        assertTrue(marked, label + " has markers");
        assertTrue(first.isPresent(), label + " refuses");
        assertEquals("beforeFrontend", first.get().stage(), label + " stage");
        assertTrue(first.get().reason().contains(token), label + " symbol");
        assertTrue(first.get().reason().contains(category), label + " category");
        assertTrue(first.get().reason().contains("no iserv"), label + " hermetic");
      } else {
        throw new IllegalStateException("bad kind: " + kind);
      }
      System.out.println("VERDICT " + label + " " + verdictOf(kind));
    }
    System.out.println("corpus: " + corpus.size() + " upstream shapes agree");
    endToEnd(args);
    System.out.println("UpstreamThQqCheck: all legs green");
  }

  private static String verdictOf(String kind) {
    if (kind.equals("REFUSE")) {
      return "REFUSE";
    }
    if (kind.equals("PASS") || kind.equals("FREE")) {
      return "PASS";
    }
    throw new IllegalStateException("bad kind: " + kind);
  }

  private static void endToEnd(String[] args) throws Exception {
    Path scratch = Path.of(args[0]);
    Path impure = scratch.resolve("BadD.hs");
    Files.write(impure,
        "module BadD where\\n$(runIO mkDecls)\\n".getBytes(StandardCharsets.UTF_8));
    Path output = scratch.resolve("badd-out.jar");
    SourceDriver.Request request = new SourceDriver.Request(
        "BadD.hs",
        scratch.toAbsolutePath(),
        output.toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    SourceDriver.Result refused =
        DriverPipeline.run(request, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, refused.status(), "decl refusal");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.output() == null, "no output");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(output), "no artifact");
    Path pure = scratch.resolve("Use.hs");
    Files.write(pure,
        "module Use where\\nimport Helper\\nx = $(mkTwo 41)\\n"
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pureRequest = new SourceDriver.Request(
        "Use.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("use-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(pureRequest))).isEmpty(),
        "pure multi-module use passes the file gate");
    System.out.println("E2E decl-splice REFUSED exit 3, pure use passes");
  }

  private static void assertTrue(boolean condition, String label) {
    if (!condition) {
      throw new IllegalStateException("FAILED: " + label);
    }
  }

  private static void assertEquals(Object want, Object got, String label) {
    if (!Objects.equals(want, got)) {
      throw new IllegalStateException(
          "FAILED " + label + ": want=" + want + " got=" + got);
    }
  }
}
"""


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


class HaskellUpstreamThQq(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-61b-obj-") as tmp:
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_SEAM), "-o", str(Path(tmp) / "PhaseHooks.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(seed.returncode, 0,
                             "seam seed compile failed:\n" + seed.stderr[-4000:])
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_HOOK), "-o", str(Path(tmp) / "PureThSplice.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict compile failed:\n" + proc.stderr[-4000:])

    def test_check_program_runs_green(self) -> None:
        """Triad on the Haskell side; records VERDICTs for parity."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-61b-check-") as tmp:
            check_src = Path(tmp) / "UpstreamThQqCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "upstream-th-qq-check"
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_SEAM), "-o", str(Path(tmp) / "PhaseHooks.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(seed.returncode, 0,
                             "seam seed compile failed:\n" + seed.stderr[-4000:])
            build = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-O1", "-ifrontend/src", "-outputdir", tmp,
                    str(check_src), "-o", str(binary),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "check program failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "regression: marker-free multi-module helper passes untouched",
            "positive: upstream pure shapes pass deterministically",
            "negative: upstream impure shapes refuse fail-closed",
            "UpstreamThQqCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell verdicts must follow the shared corpus")


class JavaUpstreamThQq(unittest.TestCase):
    def test_check_runs_green_when_toolchain_present(self) -> None:
        """Triad on the Java side; records VERDICTs for parity."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 available: Java run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-61b-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "UpstreamThQqCheck.java"
            harness.write_text(_java_harness(), encoding="utf-8")
            driver_sources = sorted(
                str(p) for p in (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver").glob("*.java"))
            main_sources = [str(ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java"),
                            str(ROOT / "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"),
                            *driver_sources]
            compile_main = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", classpath, "-d", str(main_out), *main_sources],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_main.returncode, 0,
                             "hook compile failed:\n" + compile_main.stderr[-4000:])
            compile_test = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", str(main_out) + ":" + classpath,
                 "-d", str(test_out), str(harness)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_test.returncode, 0,
                             "check compile failed:\n" + compile_test.stderr[-4000:])
            e2e_dir = Path(tmp) / "e2e"
            e2e_dir.mkdir()
            run = subprocess.run(
                [java, "-Xmx1g",
                 "-cp", str(test_out) + ":" + str(main_out) + ":" + classpath,
                 "ghcjvm.compiler.driver.UpstreamThQqCheck", str(e2e_dir)],
                capture_output=True, text=True, timeout=300)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        self.assertIn("UpstreamThQqCheck: all legs green", lines)
        self.assertIn("E2E decl-splice REFUSED exit 3, pure use passes", lines)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java verdicts must follow the shared corpus")
        self.assertNotIn("iserv", run.stdout.replace("(no iserv)", ""),
                         "no interpreter round-trip outside attribution")


class ZeroIservHermetic(unittest.TestCase):
    def test_hook_sources_spawn_nothing_and_bind_nothing(self) -> None:
        """INV-COMP-006: the gate classifies text; it never interprets it."""
        for path in (HS_SEAM, HS_HOOK, JAVA_SEAM, JAVA_PIPE, JAVA_HOOK):
            self.assertTrue(path.is_file(), "missing hook file: " + str(path))
        hook = JAVA_HOOK.read_text(encoding="utf-8")
        for token in ("evaluateSource", "hasSpliceMarkers", "findImpurity",
                      "beforeFrontend", "HookRefusal", "PureThPhaseHook", "no iserv"):
            self.assertIn(token, hook, "hook API missing: " + token)
        for banned in ("ProcessBuilder", "getRuntime().exec", "new Socket(",
                       "java.net.Socket", "java.lang.Process", "SocketChannel",
                       "Runtime.getRuntime", "DriverPhaseHooks.bind"):
            self.assertNotIn(banned, hook,
                             "hook must stay hermetic and opt-in: " + banned)
        # Zero collision: the shared chokepoint files gain no hook wiring.
        self.assertNotIn("PureTh", JAVA_SEAM.read_text(encoding="utf-8"),
                         "seam file must stay PureTH-free")
        self.assertNotIn("PureTh", JAVA_PIPE.read_text(encoding="utf-8"),
                         "pipeline file must stay PureTH-free")
        self.assertNotIn("PureThSplice", HS_SEAM.read_text(encoding="utf-8"),
                         "frontend seam file must stay unwired")
        # Every committed iserv mention is either the hermetic
        # attribution ("no iserv", comment line-wraps normalized), the
        # refusal category (CatIservRpc, same on both sides), the quoted
        # refused symbol in the banned table ("iserv"), or
        # Haddock/Javadoc markup naming the refused effect (@iserv@ /
        # {@code iserv}). Anything else would be an interpreter hookup.
        for path in (HS_HOOK, JAVA_HOOK):
            low = path.read_text(encoding="utf-8").lower()
            start = 0
            while True:
                at = low.find("iserv", start)
                if at < 0:
                    break
                window = re.sub(r"\s+", " ", low[max(0, at - 40):at])
                doc_markup = low[max(0, at - 7):at].endswith(("@", "{@code "))
                quoted_symbol = at > 0 and low[at - 1] == '"'
                category_name = low.startswith("iservrpc", at)
                self.assertTrue("no " in window or quoted_symbol
                                or doc_markup or category_name,
                                "iserv outside attribution/table in " + str(path))
                start = at + 1

    def test_generated_harnesses_share_byte_identical_corpus(self) -> None:
        """Parity oracle: both harnesses embed the same corpus bytes.

        The live Haskell and Java legs each assert their VERDICT stream
        equals EXPECTED_VERDICTS; this static leg closes the loop by
        proving both discriminators were generated from byte-identical
        corpus inputs, so agreement is genuine rather than coincidental.
        """
        self.assertEqual(len(PASS_ITEMS), 13, "positive corpus size pinned")
        self.assertEqual(len(REFUSE_ITEMS), 8, "negative corpus size pinned")
        hs = _hs_check_program()
        java = _java_harness()
        corpus: list[tuple[str, str, str]] = [
            (label, mod, src) for label, mod, src in PASS_ITEMS
        ] + [(label, mod, src) for label, mod, src, _, _ in REFUSE_ITEMS]
        for label, mod, src in corpus:
            self.assertIn(_hs_escape(src), hs,
                          "Haskell harness embeds: " + label)
            self.assertIn(_java_escape(src), java,
                          "Java harness embeds: " + label)
            self.assertIn(label, hs,
                          "Haskell harness labels: " + label)
            self.assertIn(label, java,
                          "Java harness labels: " + label)
            self.assertIn('"' + mod + '"', hs,
                          "Haskell harness modules: " + label)


if __name__ == "__main__":
    unittest.main()

