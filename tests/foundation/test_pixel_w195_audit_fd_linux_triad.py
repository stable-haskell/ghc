# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the w195-02 catchSTM audit-probe and fd Linux fix.

Two regressions caught on ``x86_64-linux-9`` (``job-1615``):

1. ``CompilerFamiliesAuditCheck.registries()`` drives every Codegen-owned
   refusing emitter with ``emit(null, new int[0], new int[0])`` expecting
   ``IllegalStateException("...Codegen...")``. ``CatchStmFamily``,
   ``DelayFamily``, ``ExceptionFamily`` and ``TagFamily`` intercepted that
   ``(0,0)`` shape inside ``checked(...)`` with ``IllegalArgumentException``
   even when ``cb == null``. The ``checked`` gates now let exactly
   ``(cb == null, a = [], r = [])`` reach ``body.emit`` (the
   ``ThreadFamily`` ``killThread#`` precedent) while every non-null
   ``CodeBuilder`` call and every non-``(0,0)`` null call still refuses
   closed with the arity message.
2. ``FdReadyColdCheck`` and ``FdWaitCheck`` iterated
   ``StrerrorOps.LIBRARY_SYMBOL_PAIRS`` for their test-only pipe-call
   binding, failing on NixOS (``no libc for test pipe calls``) where glibc
   lives only under ``/nix/store/...``. Both now route through
   ``PosixLibcLookup.candidates()``, preserving the explicit absolute-path
   ``libraryLookup`` allowlist policy (no ``defaultLookup``, ever).

* Regression: the ``(null, [], [])`` passthrough literal is present now and
  absent at the pre-fix parent; the dynamic probe reaches the Codegen-owned
  refusal on that shape for all eight refusing emitters (pre-fix it
  reported only the arity refusal); both fd checks bind via
  ``PosixLibcLookup.candidates()`` instead of ``LIBRARY_SYMBOL_PAIRS``.
* Positive (+): exact shapes with a real ``CodeBuilder`` still reach the
  owner refusal; off-arity shapes with a real ``CodeBuilder`` still refuse
  with the arity message; both fd checks still use explicit absolute-path
  ``libraryLookup`` and report the winning libc.
* Negative (-): ``(null, non-empty, ...)`` shapes refuse with the arity
  message (never admitted, never the bare owner refusal); null slot arrays
  refuse closed with the arity message (no ``NullPointerException``); the
  ``(0,0)`` shape with a real ``CodeBuilder`` still refuses with the arity
  message (the passthrough is null-``cb``-only); no ``defaultLookup`` /
  ``loadLibrary`` / ``System.load`` bypass in either fd check.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
CATCHSTM = COMP / "CatchStmFamily.java"
DELAY = COMP / "DelayFamily.java"
EXC = COMP / "ExceptionFamily.java"
TAG = COMP / "TagFamily.java"
FD_COLD = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "FdReadyColdCheck.java"
FD_WAIT = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "FdWaitCheck.java"

# (family class, primop, want arg slots, want result slots).
REFUSING_EMITTERS: tuple[tuple[str, str, int, int], ...] = (
    ("CatchStmFamily", "catchSTM#", 2, 0),
    ("DelayFamily", "delay#", 1, 0),
    ("ExceptionFamily", "catch#", 2, 0),
    ("ExceptionFamily", "maskAsyncExceptions#", 1, 0),
    ("ExceptionFamily", "maskUninterruptible#", 1, 0),
    ("ExceptionFamily", "unmaskAsyncExceptions#", 1, 0),
    ("TagFamily", "dataToTagSmall#", 1, 1),
    ("TagFamily", "dataToTagLarge#", 1, 1),
)

PASSTHROUGH = ("if (cb == null && a != null && r != null"
               " && a.length == 0 && r.length == 0) {")

IS_LINUX = sys.platform.startswith("linux")


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _git(*argv: str) -> str:
    proc = subprocess.run(
        ["git", *argv], cwd=str(ROOT), env=_env(),
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        text=True, timeout=120, check=False)
    if proc.returncode != 0:
        raise AssertionError("git %s failed: %s"
                             % (" ".join(argv), proc.stderr[-1000:]))
    return proc.stdout


def _fix_parent(marker: str, rel: str) -> str:
    """Parent commit before the lane's marker landed (sibling-triad pattern)."""
    status = _git("status", "--porcelain", "--", rel)
    if status.strip():
        return "HEAD"
    for line in _git("log", "--reverse", "--format=%P", "-S", marker,
                     "--", rel).splitlines():
        line = line.strip()
        if line:
            return line.split()[0]
    return "HEAD"


def _show(rev: str, rel: str) -> str:
    return _git("show", "%s:%s" % (rev, rel))


def _jdk() -> tuple[str, str] | None:
    """Pinned (or PATH) javac/java pair, or None when unavailable."""
    home = os.environ.get("JAVA_HOME", "")
    if home:
        javac, java = Path(home) / "bin" / "javac", Path(home) / "bin" / "java"
        if javac.is_file() and java.is_file():
            return str(javac), str(java)
    javac, java = shutil.which("javac"), shutil.which("java")
    if javac and java:
        return javac, java
    return None


def _probe_results() -> dict[str, str]:
    """Drive the refusing emitters with null and real CodeBuilders.

    Compiles a scratch probe (tempdir, never committed) against the built
    compiler classes and runs it. Returns ``"fam op mode adesc rdesc"``
    outcome lines, where mode is ``nullcb``/``realcb`` and each desc is
    ``null`` or an array length.
    """
    found = _jdk()
    if found is None:
        raise unittest.SkipTest("no JDK available")
    javac, java = found
    cp = ":".join(str(ROOT / ".build" / "jvm" / m) for m in ("rts", "compiler"))
    for mod in ("rts", "compiler"):
        if not (ROOT / ".build" / "jvm" / mod).is_dir():
            raise unittest.SkipTest("built classes unavailable (.build/jvm/%s)"
                                    % mod)
    probe = (
        "import ghcjvm.compiler.CatchStmFamily;\n"
        "import ghcjvm.compiler.DelayFamily;\n"
        "import ghcjvm.compiler.ExceptionFamily;\n"
        "import ghcjvm.compiler.TagFamily;\n"
        "import ghcjvm.compiler.Primops;\n"
        "import java.lang.classfile.ClassFile;\n"
        "import java.lang.constant.ClassDesc;\n"
        "import java.lang.constant.MethodTypeDesc;\n"
        "import static java.lang.constant.ConstantDescs.CD_void;\n"
        "public final class PixelProbe195 {\n"
        "  static Primops.Emitter emitter(String fam, String op) {\n"
        "    return switch (fam) {\n"
        "      case \"CatchStmFamily\" -> new CatchStmFamily().emitters().get(op);\n"
        "      case \"DelayFamily\" -> new DelayFamily().emitters().get(op);\n"
        "      case \"ExceptionFamily\" -> new ExceptionFamily().emitters().get(op);\n"
        "      case \"TagFamily\" -> new TagFamily().emitters().get(op);\n"
        "      default -> throw new IllegalArgumentException(fam);\n"
        "    };\n"
        "  }\n"
        "  static int[] arr(String desc) {\n"
        "    if (desc.equals(\"null\")) return null;\n"
        "    return new int[Integer.parseInt(desc)];\n"
        "  }\n"
        "  static String outcome(Throwable t) {\n"
        "    String msg = t.getMessage();\n"
        "    if (t instanceof RuntimeException re\n"
        "        && re.getCause() instanceof Throwable c) {\n"
        "      return c.getClass().getSimpleName() + \": \" + c.getMessage();\n"
        "    }\n"
        "    return t.getClass().getSimpleName() + \": \" + msg;\n"
        "  }\n"
        "  static String runNull(String fam, String op,"
        " String ad, String rd) {\n"
        "    Primops.Emitter e = emitter(fam, op);\n"
        "    try {\n"
        "      e.emit(null, arr(ad), arr(rd));\n"
        "      return fam + \" \" + op + \" nullcb \" + ad + \" \" + rd"
        " + \" ADMITTED\";\n"
        "    } catch (Throwable t) {\n"
        "      return fam + \" \" + op + \" nullcb \" + ad + \" \" + rd"
        " + \" \" + outcome(t);\n"
        "    }\n"
        "  }\n"
        "  static String runReal(String fam, String op, int a, int r) {\n"
        "    Primops.Emitter e = emitter(fam, op);\n"
        "    final String[] res = new String[1];\n"
        "    try {\n"
        "      ClassFile.of().build(ClassDesc.of(\"PixelProbe195Dump\"), clb -> {\n"
        "        clb.withMethod(\"m\", MethodTypeDesc.of(CD_void),\n"
        "            ClassFile.ACC_STATIC,\n"
        "            mb -> mb.withCode(cob -> {\n"
        "              try { e.emit(cob, new int[a], new int[r]);"
        " res[0] = \"ADMITTED\"; }\n"
        "              catch (Throwable t) { res[0] = outcome(t); }\n"
        "              cob.return_();\n"
        "            }));\n"
        "      });\n"
        "    } catch (Throwable t) {\n"
        "      res[0] = \"BUILD-\" + t.getClass().getSimpleName();\n"
        "    }\n"
        "    return fam + \" \" + op + \" realcb \" + a + \" \" + r"
        " + \" \" + res[0];\n"
        "  }\n"
        "  public static void main(String[] args) {\n"
    )
    for fam, op, want_a, want_r in REFUSING_EMITTERS:
        probe += ('    System.out.println(runNull("%s", "%s", "0", "0"));\n'
                  % (fam, op))
        probe += ('    System.out.println(runNull("%s", "%s", "%d", "%d"));\n'
                  % (fam, op, want_a + 1, want_r))
        probe += ('    System.out.println(runNull("%s", "%s", "%d", "%d"));\n'
                  % (fam, op, want_a, want_r + 1))
        probe += ('    System.out.println(runNull("%s", "%s", "null", "0"));\n'
                  % (fam, op))
        probe += ('    System.out.println(runNull("%s", "%s", "0", "null"));\n'
                  % (fam, op))
        probe += ('    System.out.println(runReal("%s", "%s", %d, %d));\n'
                  % (fam, op, want_a, want_r))
        probe += ('    System.out.println(runReal("%s", "%s", 0, 0));\n'
                  % (fam, op))
    probe += "  }\n}\n"
    with tempfile.TemporaryDirectory(prefix="pixel-probe-195-") as tmp:
        src = Path(tmp) / "PixelProbe195.java"
        src.write_text(probe, encoding="utf-8")
        build = subprocess.run(
            [javac, "-cp", cp, "-d", tmp, str(src)],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-2000:])
        run = subprocess.run(
            [java, "-cp", cp + ":" + tmp, "PixelProbe195"],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        if run.returncode != 0:
            raise AssertionError("probe run failed: %s" % run.stderr[-2000:])
        out: dict[str, str] = {}
        for line in run.stdout.splitlines():
            parts = line.split(" ", 5)
            if len(parts) == 6:
                key = "%s %s %s %s %s" % (parts[0], parts[1], parts[2],
                                          parts[3], parts[4])
                out[key] = parts[5]
        return out


class PixelRegression(unittest.TestCase):
    """The repaired defects fail these checks before, pass after."""

    def test_passthrough_literal_present(self) -> None:
        for path in (CATCHSTM, DELAY, EXC, TAG):
            self.assertIn(PASSTHROUGH, path.read_text(encoding="utf-8"),
                          "missing audit passthrough in %s" % path.name)

    def test_passthrough_absent_before_fix(self) -> None:
        """Failing-first: the (null,0,0) passthrough postdates the fix."""
        for path in (CATCHSTM, DELAY, EXC, TAG):
            rel = str(path.relative_to(ROOT))
            parent = _fix_parent(PASSTHROUGH, rel)
            old = _show(parent, rel)
            self.assertNotIn("a.length == 0 && r.length == 0", old,
                             "passthrough predates the fix in %s" % path.name)

    def test_null_probe_reaches_owner_refusal(self) -> None:
        """Dynamic leg: (null, [], []) reaches the Codegen-owned refusal.

        Pre-fix every one of these shapes reported only the arity
        refusal, so this leg failed before the fix.
        """
        out = _probe_results()
        for fam, op, _, _ in REFUSING_EMITTERS:
            key = "%s %s nullcb 0 0" % (fam, op)
            self.assertIn(key, out, "probe missing " + key)
            self.assertTrue(
                out[key].startswith("IllegalStateException")
                and "must be emitted by Codegen" in out[key],
                "audit shape over-refused for %s: %s" % (key, out[key]))

    def test_fd_checks_use_shared_candidates(self) -> None:
        for path in (FD_COLD, FD_WAIT):
            text = path.read_text(encoding="utf-8")
            self.assertIn("PosixLibcLookup.candidates()", text,
                          "%s does not route through candidates()" % path.name)
            self.assertNotIn("StrerrorOps.LIBRARY_SYMBOL_PAIRS", text,
                             "%s still iterates LIBRARY_SYMBOL_PAIRS"
                             % path.name)


class PixelPositive(unittest.TestCase):
    """Valid inputs and the repaired behavior keep working."""

    def test_exact_shapes_real_cb_reach_owner_refusal(self) -> None:
        out = _probe_results()
        for fam, op, want_a, want_r in REFUSING_EMITTERS:
            key = "%s %s realcb %d %d" % (fam, op, want_a, want_r)
            self.assertIn(key, out, "probe missing " + key)
            self.assertTrue(
                out[key].startswith("IllegalStateException")
                and "must be emitted by Codegen" in out[key],
                "exact shape over-refused for %s: %s" % (key, out[key]))

    def test_off_arities_real_cb_refuse_with_arity(self) -> None:
        """Off-arity shapes with a real builder keep the arity message."""
        out = _probe_results()
        for fam, op, want_a, want_r in REFUSING_EMITTERS:
            key = "%s %s realcb 0 0" % (fam, op)
            self.assertIn(key, out, "probe missing " + key)
            if (want_a, want_r) == (0, 0):
                continue
            self.assertTrue(
                out[key].startswith("IllegalArgumentException")
                and "emitter physical slot arity" in out[key],
                "zero shape not an arity refusal for %s: %s" % (key, out[key]))

    def test_fd_checks_keep_explicit_lookup(self) -> None:
        """The NixOS route keeps the explicit absolute-path lookup."""
        for path in (FD_COLD, FD_WAIT):
            text = path.read_text(encoding="utf-8")
            self.assertIn("SymbolLookup.libraryLookup(candidate, Arena.global())",
                          text, "%s lost explicit candidate lookup" % path.name)
            self.assertIn("info libc=", text,
                          "%s lost the winning-libc report" % path.name)

    def test_platform_probe_runs(self) -> None:
        """The harness itself runs on both macOS and Linux."""
        self.assertTrue(IS_LINUX or sys.platform == "darwin",
                        "unsupported platform " + sys.platform)
        out = _probe_results()
        self.assertGreater(len(out), 0, "probe produced no outcomes")


class PixelNegative(unittest.TestCase):
    """Corrupt inputs and adversarial variants fail closed."""

    def test_nonzero_null_cb_shapes_refuse_with_arity(self) -> None:
        out = _probe_results()
        for fam, op, want_a, want_r in REFUSING_EMITTERS:
            for key in ("%s %s nullcb %d %d" % (fam, op, want_a + 1, want_r),
                        "%s %s nullcb %d %d" % (fam, op, want_a, want_r + 1)):
                self.assertIn(key, out, "probe missing " + key)
                self.assertTrue(
                    out[key].startswith("IllegalArgumentException")
                    and "emitter physical slot arity" in out[key]
                    and "want (%d,%d)" % (want_a, want_r) in out[key],
                    "non-(0,0) null shape not closed for %s: %s"
                    % (key, out[key]))

    def test_null_arrays_refuse_closed(self) -> None:
        """Null slot arrays refuse with the arity message, never NPE."""
        out = _probe_results()
        for fam, op, _, _ in REFUSING_EMITTERS:
            for key in ("%s %s nullcb null 0" % (fam, op),
                        "%s %s nullcb 0 null" % (fam, op)):
                self.assertIn(key, out, "probe missing " + key)
                self.assertTrue(
                    out[key].startswith("IllegalArgumentException")
                    and "emitter physical slot arity" in out[key],
                    "null array not closed for %s: %s" % (key, out[key]))
                self.assertNotIn("NullPointer", out[key],
                                 "null array trapped for %s: %s" % (key, out[key]))

    def test_no_default_lookup_bypass(self) -> None:
        for path in (FD_COLD, FD_WAIT):
            text = path.read_text(encoding="utf-8")
            self.assertNotRegex(text, r"\.defaultLookup\s*\(",
                                "%s calls defaultLookup" % path.name)
            self.assertNotRegex(text, r"System\.loadLibrary\s*\(",
                                "%s calls loadLibrary" % path.name)
            self.assertNotRegex(text, r"System\.load\s*\(",
                                "%s calls System.load" % path.name)


if __name__ == "__main__":
    unittest.main()
