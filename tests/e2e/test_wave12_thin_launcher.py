# SPDX-License-Identifier: Apache-2.0
"""Thin native launcher stub bypassing double-JVM ``Reexec`` (Wave 12-6).

Acceptance for the ``feat/w12-6`` slice: the compiler-emitted native
stub (``jvm/rts/native/ghcjvm_launcher.c``) passes
``-Xrs -Dghcjvm.reexec.xrs=true`` plus ``Reexec``'s exact resource/JIT
defaults and ``TMPDIR`` forwarding on the *initial* JVM launch, so
``Reexec.ensureGrants`` returns ``CONTINUE_IN_PROCESS`` on the very
first JVM (single JVM startup) while bare ``java -jar`` keeps the
double-JVM ``Reexec`` path. Default ``-o`` output stays pure-JAR bytes.

Legs that compile the stub or probe fixture run anywhere a C compiler
and a JDK 25 are present; legs that drive ``jvm-unknown-java25-ghc``
need only the driver binary except the link legs, which need the full
compile chain and SKIP LOUDLY when it is absent (never acceptance).
"""
from __future__ import annotations

import json
import os
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from agent_env import sanitize_env  # noqa: E402

DRIVER = ROOT / ".build" / "native-cli" / "bin" / "jvm-unknown-java25-ghc"
LAUNCHER_C = ROOT / "jvm" / "rts" / "native" / "ghcjvm_launcher.c"
PURE_MAIN = ROOT / "native-hs" / "classfile-writer" / "PureCompilerMain.hs"
RTS_SRC = ROOT / "jvm" / "rts" / "src"

QUICK_TIMEOUT = 120
COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 300
LINK_TIMEOUT = 1200

HELLO_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)

# The runtime link refusal the current boot archive produces for any
# driver-built executable in this worktree (frontend emits a call of
# GHC.Internal.Fingerprint.fingerprintFingerprints, which the prepared
# boot archive does not carry as a program unit). Pre-existing and
# outside the driver slice: the executable link bytes are unaffected,
# so a run that fails only with this signature is environmental.
KNOWN_ENV_LINK_REFUSAL = "which is not in the program"

MARKER_FLAG = "-Dghcjvm.reexec.xrs=true"

# Probe entry point: calls the real Reexec.ensureGrants first (like
# JarMain), then reports the outcome, PID, tmpdir, full VM input args
# and verbatim program args on stdout, and closes the StartupTimings
# image (which appends exactly one record when the trace property was
# forwarded, and stays silent otherwise).
PROBE_JAVA = """\
// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.Reexec;
import ghcjvm.rts.StartupTimings;
import java.lang.management.ManagementFactory;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public final class LauncherProbe {
  private LauncherProbe() {}

  public static void main(String[] argv) {
    StartupTimings.startImage();
    Path selfJar;
    try {
      selfJar =
          Path.of(
              LauncherProbe.class
                  .getProtectionDomain()
                  .getCodeSource()
                  .getLocation()
                  .toURI());
    } catch (Exception e) {
      System.out.println("reexec=REFUSED");
      System.out.println("refusal=locate:" + e);
      System.out.flush();
      StartupTimings.finish(5);
      System.exit(5);
      return;
    }
    List<String> args = new ArrayList<>();
    for (String a : argv) {
      args.add(a);
    }
    try {
      int grant = Reexec.ensureGrants(selfJar, args);
      System.out.println(
          "reexec=" + (grant == Reexec.CONTINUE_IN_PROCESS ? "CONTINUE" : "UNEXPECTED"));
    } catch (IllegalStateException | NullPointerException e) {
      System.out.println("reexec=REFUSED");
      System.out.println("refusal=" + e.getMessage());
      System.out.flush();
      StartupTimings.finish(5);
      System.exit(5);
      return;
    }
    System.out.println("pid=" + ProcessHandle.current().pid());
    System.out.println("tmpdir=" + System.getProperty("java.io.tmpdir", ""));
    List<String> inputs = ManagementFactory.getRuntimeMXBean().getInputArguments();
    System.out.println("ninput=" + inputs.size());
    for (int i = 0; i < inputs.size(); i++) {
      System.out.println("input" + i + "=" + inputs.get(i));
    }
    System.out.println("nargs=" + argv.length);
    for (int i = 0; i < argv.length; i++) {
      System.out.println("arg" + i + "=" + argv[i]);
    }
    System.out.flush();
    StartupTimings.finish(0);
  }
}
"""

PROBE_ARGS = ["sp ace", "ünïcödé", "", "plain", "q'uote", "back\\slash"]


def need_driver(test: unittest.TestCase) -> str:
    if not DRIVER.is_file():
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): driver binary missing "
            f"({DRIVER}); build it via make native-classfile-writer-check-build"
        )
    return str(DRIVER)


def need_chain(test: unittest.TestCase) -> str:
    """The full compile/link chain, or a LOUD skip (never acceptance)."""
    drv = need_driver(test)
    missing = []
    for path in (
        ROOT / ".build" / "boot-archive" / "frontend" / "bin" / "ghc-jvm-frontend",
        ROOT / ".build" / "boot-archive" / "module-envelope",
        ROOT / ".build" / "boot-archive" / "boot-archive.jar",
        ROOT / ".build" / "boot-archive" / "frontend-tools-path.txt",
        ROOT / ".build" / "boot-archive" / "sha256sum-path.txt",
        ROOT / ".build" / "jvm" / "rts",
        ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar",
    ):
        if not path.exists():
            missing.append(str(path.relative_to(ROOT)))
    if missing:
        test.skipTest(
            "SKIP (NOT ACCEPTANCE): compile chain incomplete; missing "
            + ", ".join(missing)
            + " (run the prepare-demo/prepare-boot-archive chain first)"
        )
    return drv


def find_java(test: unittest.TestCase) -> str:
    """A working `java` launcher, or a LOUD skip (never acceptance)."""
    candidates: list[str] = []
    home = os.environ.get("JAVA_HOME")
    if home:
        candidates.append(str(Path(home) / "bin" / "java"))
    found = shutil.which("java")
    if found:
        candidates.append(found)
    for java in candidates:
        try:
            proc = subprocess.run(
                [java, "-version"], capture_output=True, timeout=120
            )
        except OSError:
            continue
        if proc.returncode == 0:
            return java
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no working java launcher "
        f"(tried {candidates or ['<none found>']})"
    )
    raise AssertionError("unreachable")


def find_javac(test: unittest.TestCase) -> str:
    """A working `javac`, or a LOUD skip (never acceptance)."""
    found = shutil.which("javac")
    if found is not None:
        try:
            proc = subprocess.run(
                [found, "-version"], capture_output=True, timeout=120
            )
        except OSError:
            proc = None
        if proc is not None and proc.returncode == 0:
            java = find_java(test)
            version = subprocess.run(
                [java, "-version"], capture_output=True, text=True, timeout=120
            )
            blob = (version.stderr or "") + (version.stdout or "")
            if '"25' in blob or " 25" in blob or "version \"25" in blob:
                return found
    test.skipTest(
        "SKIP (NOT ACCEPTANCE): no JDK 25 javac/java pair on PATH "
        f"(javac={found!r})"
    )
    raise AssertionError("unreachable")


def find_cc(test: unittest.TestCase) -> str:
    """A C compiler, or a LOUD skip (never acceptance)."""
    for name in ("cc", "clang", "gcc"):
        found = shutil.which(name)
        if found is not None:
            return found
    test.skipTest("SKIP (NOT ACCEPTANCE): no C compiler (cc/clang/gcc) on PATH")
    raise AssertionError("unreachable")


def c_escape(s: str) -> str:
    """C string-literal body escape (mirrors PureCompilerMain.escapeCDef)."""
    out: list[str] = []
    for ch in s:
        if ch == "\\":
            out.append("\\\\")
        elif ch == '"':
            out.append('\\"')
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\r":
            out.append("\\r")
        elif ch == "\t":
            out.append("\\t")
        else:
            out.append(ch)
    return "".join(out)


def compile_launcher(
    cc: str,
    src: Path,
    out: Path,
    jar_rel: str,
    baked: list[str] | None = None,
    default_java: str | None = None,
) -> subprocess.CompletedProcess[str]:
    """Compile the launcher exactly as the driver does (argv, no shell).

    ``baked`` is one C string literal per ``-optjvm`` flag (exact
    boundaries, never re-split); the driver passes the same shape via
    ``-DGHCJVM_BAKED_ARGS``.
    """
    args = [
        cc, str(src), "-O2", "-std=c11", "-Wall", "-Wextra", "-Werror",
        f'-DGHCJVM_JAR_REL_NAME="{jar_rel}"',
    ]
    if baked:
        macro = ", ".join(f'"{c_escape(flag)}"' for flag in baked) + ","
        args.append(f"-DGHCJVM_BAKED_ARGS={macro}")
    if default_java:
        args.append(f'-DGHCJVM_DEFAULT_JAVA="{default_java}"')
    args += ["-o", str(out)]
    return subprocess.run(args, capture_output=True, text=True, timeout=COMPILE_TIMEOUT)


def build_probe_jar(
    test: unittest.TestCase, work: Path, javac: str
) -> tuple[Path, str]:
    """Compile Reexec+StartupTimings+LauncherProbe into an executable JAR."""
    srcdir = work / "probe-src"
    classes = work / "probe-classes"
    (srcdir / "ghcjvm" / "rts").mkdir(parents=True)
    (srcdir / "LauncherProbe.java").write_text(PROBE_JAVA, encoding="utf-8")
    for name in ("Reexec.java", "StartupTimings.java"):
        shutil.copy(RTS_SRC / "ghcjvm" / "rts" / name, srcdir / "ghcjvm" / "rts" / name)
    classes.mkdir()
    proc = subprocess.run(
        [
            javac, "-d", str(classes),
            str(srcdir / "LauncherProbe.java"),
            str(srcdir / "ghcjvm" / "rts" / "Reexec.java"),
            str(srcdir / "ghcjvm" / "rts" / "StartupTimings.java"),
        ],
        capture_output=True, text=True, timeout=COMPILE_TIMEOUT,
    )
    test.assertEqual(proc.returncode, 0, proc.stderr)
    jar = work / "probe.jar"
    manifest = (
        "Manifest-Version: 1.0\n"
        "Main-Class: LauncherProbe\n"
        "Enable-Native-Access: ALL-UNNAMED\n"
        "\n"
    )
    with zipfile.ZipFile(jar, "w", zipfile.ZIP_DEFLATED) as zf:
        zf.writestr("META-INF/MANIFEST.MF", manifest)
        for path in sorted(classes.rglob("*.class")):
            zf.write(path, path.relative_to(classes).as_posix())
    names = zipfile.ZipFile(jar).namelist()
    test.assertIn("ghcjvm/rts/Reexec.class", names)
    test.assertIn("LauncherProbe.class", names)
    java = find_java(test)
    return jar, java


def read_trace(path: Path) -> list[dict]:
    """Parse StartupTimings JSON-lines records (order preserved)."""
    records = []
    for line in path.read_text(encoding="utf-8").splitlines():
        line = line.strip()
        if line:
            records.append(json.loads(line))
    return records


def parse_probe_stdout(stdout: str) -> dict[str, str]:
    """Parse the probe KEY=VALUE lines (first `=` splits)."""
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if "=" in line:
            key, _, value = line.partition("=")
            if key and key not in out:
                out[key] = value
    return out


def decode_embedded_launcher() -> str:
    """Decode the launcherCSource literal embedded in PureCompilerMain.hs."""
    text = PURE_MAIN.read_text(encoding="utf-8")
    try:
        block = text.split("launcherCSource = unlines", 1)[1]
    except IndexError:
        raise AssertionError("launcherCSource literal missing in PureCompilerMain.hs")
    lines: list[str] = []
    for raw in block.splitlines()[1:]:
        if raw == "  ]":
            break
        if not raw.startswith(('  [ "', '  , "')) or not raw.endswith('"'):
            raise AssertionError(f"bad embedded literal line: {raw!r}")
        lines.append(raw[5:-1])
    out: list[str] = []
    for line in lines:
        buf: list[str] = []
        i = 0
        while i < len(line):
            ch = line[i]
            if ch != "\\":
                buf.append(ch)
                i += 1
                continue
            i += 1
            if i >= len(line):
                raise AssertionError("trailing backslash in embedded literal")
            esc = line[i]
            if esc == "\\":
                buf.append("\\")
            elif esc == '"':
                buf.append('"')
            elif esc == "n":
                buf.append("\n")
            elif esc == "r":
                buf.append("\r")
            elif esc == "t":
                buf.append("\t")
            elif esc == "0":
                buf.append("\0")
            else:
                raise AssertionError(
                    f"unexpected escape in embedded literal: \\{esc}"
                )
            i += 1
        out.append("".join(buf))
    return "\n".join(out) + "\n"


class ThinLauncherDirect(unittest.TestCase):
    """Stub behavior against a real Reexec/StartupTimings fixture JAR.

    Needs only a C compiler and a JDK 25: the fixture JAR carries the
    real ``Reexec``/``StartupTimings`` sources plus a probe entry
    point, so no boot archive is required.
    """

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="thin-launcher-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = sanitize_env()

    def launcher_env(self) -> dict[str, str]:
        env = dict(self.env)
        env.pop("GHC_JVM_JAVA", None)
        env.pop("GHC_JVM_EXTRA_JAVA_OPTS", None)
        return env

    def test_c_compiles_warning_free(self) -> None:
        cc = find_cc(self)
        find_javac(self)
        out = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, out, "probe.jar")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, "", "warnings under -Wall -Wextra -Werror")
        self.assertTrue(out.is_file())

    def test_embedded_source_matches_checked_in(self) -> None:
        # The driver embeds ghcjvm_launcher.c for installed binaries
        # and refuses when the two drift: the literal must decode to
        # the checked-in bytes exactly.
        self.assertTrue(LAUNCHER_C.is_file(), f"missing {LAUNCHER_C}")
        decoded = decode_embedded_launcher()
        checked_in = LAUNCHER_C.read_text(encoding="utf-8")
        self.assertEqual(decoded, checked_in, "embedded launcher source drifted")

    def test_java_resolution_order(self) -> None:
        # Which `java` the stub execs, proved without a JVM: fake
        # `java` scripts echo their identity and received args.
        cc = find_cc(self)
        find_javac(self)
        bindir = self.base / "bin"
        (bindir / "from-home" / "bin").mkdir(parents=True)
        (bindir / "from-path").mkdir(parents=True)
        fakes = {
            "override": bindir / "java-override",
            "home": bindir / "from-home" / "bin" / "java",
            "path": bindir / "from-path" / "java",
        }
        for name, fake in fakes.items():
            fake.write_text(
                "#!/bin/sh\n"
                f'echo "picked={name}"\n'
                'echo "nargs=$#"\n'
                'i=0\nfor a in "$@"; do echo "farg$i=$a"; i=$((i+1)); done\n',
                encoding="utf-8",
            )
            fake.chmod(0o755)
        jar = self.base / "probe.jar"
        jar.write_bytes(b"")  # regular file suffices: fakes never read it
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, "probe.jar")
        self.assertEqual(proc.returncode, 0, proc.stderr)

        def run(env: dict[str, str]) -> subprocess.CompletedProcess[str]:
            full = self.launcher_env()
            full.update(env)
            return subprocess.run(
                [str(exe), "hello"], cwd=self.base, env=full,
                capture_output=True, text=True, timeout=RUN_TIMEOUT,
            )

        path_with_fake = (
            str(bindir / "from-path") + os.pathsep + self.env.get("PATH", "")
        )
        # 1. GHC_JVM_JAVA wins over everything.
        proc = run({
            "GHC_JVM_JAVA": str(fakes["override"]),
            "JAVA_HOME": str(bindir / "from-home"),
            "PATH": path_with_fake,
        })
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("picked=override", proc.stdout)
        # 2. $JAVA_HOME/bin/java wins over PATH.
        proc = run({
            "JAVA_HOME": str(bindir / "from-home"),
            "PATH": path_with_fake,
        })
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("picked=home", proc.stdout)
        self.assertIn("farg0=-Xrs", proc.stdout)
        self.assertIn(f"farg1={MARKER_FLAG}", proc.stdout)
        # 3. PATH search is the last resort.
        env3 = self.launcher_env()
        env3.pop("JAVA_HOME", None)
        env3["PATH"] = path_with_fake
        proc = subprocess.run(
            [str(exe), "hello"], cwd=self.base, env=env3,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("picked=path", proc.stdout)

    def test_single_jvm_proof(self) -> None:
        # Bare `java -jar` triggers Reexec (2 image records, one exec);
        # the thin stub runs 1 JVM (CONTINUE on the first image).
        cc = find_cc(self)
        javac = find_javac(self)
        jar, java = build_probe_jar(self, self.base, javac)
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, jar.name)
        self.assertEqual(proc.returncode, 0, proc.stderr)

        owned_tmp = self.base / "owned-tmp"
        owned_tmp.mkdir()
        double_trace = self.base / "double.trace.jsonl"
        env = self.launcher_env()
        env["TMPDIR"] = str(owned_tmp)
        server = subprocess.Popen(
            [java, f"-Dghcjvm.startup.trace={double_trace}", "-jar", str(jar),
             *PROBE_ARGS],
            cwd=self.base, env=env,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        )
        double_pid = server.pid
        stdout, stderr = server.communicate(timeout=RUN_TIMEOUT)
        proc = subprocess.CompletedProcess(
            args=server.args, returncode=server.returncode,
            stdout=stdout, stderr=stderr,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = parse_probe_stdout(proc.stdout)
        self.assertEqual(probe.get("reexec"), "CONTINUE")
        double_records = read_trace(double_trace)
        self.assertEqual(len(double_records), 2, double_records)
        self.assertEqual(double_records[0]["boundary"], "before_exec")
        self.assertEqual(double_records[1]["boundary"], "image_exit")
        # Genuine exec: the PID survives the image replacement.
        self.assertEqual(double_records[0]["pid"], double_records[1]["pid"])
        self.assertEqual(double_records[0]["pid"], double_pid)
        self.assertNotEqual(
            double_records[0]["image_id"], double_records[1]["image_id"]
        )
        self.assertIn("-Xrs", double_records[1]["safe_vm_flags"])
        self.assertIn(MARKER_FLAG, double_records[1]["safe_vm_flags"])

        single_trace = self.base / "single.trace.jsonl"
        env = self.launcher_env()
        env["TMPDIR"] = str(owned_tmp)
        env["GHC_JVM_EXTRA_JAVA_OPTS"] = (
            f"-Dghcjvm.startup.trace={single_trace}"
        )
        single_server = subprocess.Popen(
            [str(exe), *PROBE_ARGS], cwd=self.base, env=env,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
        )
        single_pid = single_server.pid
        single_out, single_err = single_server.communicate(timeout=RUN_TIMEOUT)
        single = subprocess.CompletedProcess(
            args=single_server.args, returncode=single_server.returncode,
            stdout=single_out, stderr=single_err,
        )
        self.assertEqual(single.returncode, 0, single.stderr)
        single_probe = parse_probe_stdout(single.stdout)
        self.assertEqual(single_probe.get("reexec"), "CONTINUE")
        # PID preserved across the stub execv: the record pid is ours.
        single_records = read_trace(single_trace)
        self.assertEqual(len(single_records), 1, single_records)
        self.assertEqual(single_records[0]["boundary"], "image_exit")
        self.assertEqual(single_records[0]["pid"], single_pid)
        flags = single_records[0]["safe_vm_flags"]
        for want in (
            "-Xrs", MARKER_FLAG, "-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-XX:-DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders",
        ):
            self.assertIn(want, flags)
        # TMPDIR forwarded to java.io.tmpdir verbatim.
        self.assertEqual(single_probe.get("tmpdir"), str(owned_tmp))
        # Program argv byte-exact (spaces, UTF-8, empty, quotes).
        self.assertEqual(single_probe.get("nargs"), str(len(PROBE_ARGS)))
        for i, want in enumerate(PROBE_ARGS):
            self.assertEqual(single_probe.get(f"arg{i}"), want)
        self.assertEqual(single_probe.get("ninput"), probe.get("ninput"))
        # -Xrs is real in the single image (marker alone never suffices).
        n = int(single_probe["ninput"])
        inputs = [single_probe[f"input{j}"] for j in range(n)]
        self.assertIn("-Xrs", inputs)
        self.assertIn(MARKER_FLAG, inputs)

    def test_env_overrides_suppress_defaults(self) -> None:
        # Baked/env user caps win per dimension without duplication;
        # an explicit -Djava.io.tmpdir beats TMPDIR forwarding.
        cc = find_cc(self)
        javac = find_javac(self)
        jar, _ = build_probe_jar(self, self.base, javac)
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, jar.name)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        owned_tmp = self.base / "owned-tmp"
        owned_tmp.mkdir()
        env = self.launcher_env()
        env["TMPDIR"] = str(owned_tmp)
        env["GHC_JVM_EXTRA_JAVA_OPTS"] = (
            "-Xmx512m -XX:ActiveProcessorCount=2 -XX:+DontCompileHugeMethods "
            "-XX:-UseCompactObjectHeaders -Djava.io.tmpdir=/custom/tmp"
        )
        proc = subprocess.run(
            [str(exe), "x"], cwd=self.base, env=env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = parse_probe_stdout(proc.stdout)
        self.assertEqual(probe.get("reexec"), "CONTINUE")
        n = int(probe["ninput"])
        inputs = [probe[f"input{j}"] for j in range(n)]
        for want in (
            "-Xmx512m", "-XX:ActiveProcessorCount=2",
            "-XX:+DontCompileHugeMethods", "-XX:-UseCompactObjectHeaders",
        ):
            self.assertIn(want, inputs)
        for dropped in (
            "-Xmx1g", "-XX:ActiveProcessorCount=4",
            "-XX:-DontCompileHugeMethods", "-XX:+UseCompactObjectHeaders",
        ):
            self.assertNotIn(dropped, inputs)
        tmpdirs = [v for v in inputs if v.startswith("-Djava.io.tmpdir=")]
        self.assertEqual(tmpdirs, ["-Djava.io.tmpdir=/custom/tmp"])
        self.assertEqual(probe.get("tmpdir"), "/custom/tmp")

    def test_baked_opts_suppress_matching_defaults(self) -> None:
        # Compile-time -optjvm flags behave like user caps for the
        # dimensions they name; other dimensions keep the defaults.
        cc = find_cc(self)
        javac = find_javac(self)
        jar, _ = build_probe_jar(self, self.base, javac)
        exe = self.base / "probe"
        proc = compile_launcher(
            cc, LAUNCHER_C, exe, jar.name, baked=["-Xmx256m", "-XX:ActiveProcessorCount=8"]
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = subprocess.run(
            [str(exe)], cwd=self.base, env=self.launcher_env(),
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = parse_probe_stdout(proc.stdout)
        self.assertEqual(probe.get("reexec"), "CONTINUE")
        n = int(probe["ninput"])
        inputs = [probe[f"input{j}"] for j in range(n)]
        self.assertIn("-Xmx256m", inputs)
        self.assertIn("-XX:ActiveProcessorCount=8", inputs)
        self.assertNotIn("-Xmx1g", inputs)
        self.assertNotIn("-XX:ActiveProcessorCount=4", inputs)
        self.assertIn("-XX:-DontCompileHugeMethods", inputs)
        self.assertIn("-XX:+UseCompactObjectHeaders", inputs)

    def test_many_program_args_no_overflow(self) -> None:
        # 5000 program arguments pass through verbatim: child_argv is
        # heap-allocated with overflow-checked capacity, so no fixed
        # stack array can smash on a large argc.
        cc = find_cc(self)
        javac = find_javac(self)
        jar, _ = build_probe_jar(self, self.base, javac)
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, jar.name)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        many = [f"arg-{i:05d}" for i in range(5000)]
        proc = subprocess.run(
            [str(exe), *many], cwd=self.base, env=self.launcher_env(),
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = parse_probe_stdout(proc.stdout)
        self.assertEqual(probe.get("reexec"), "CONTINUE")
        self.assertEqual(probe.get("nargs"), "5000")
        self.assertEqual(probe.get("arg0"), "arg-00000")
        self.assertEqual(probe.get("arg2500"), "arg-02500")
        self.assertEqual(probe.get("arg4999"), "arg-04999")

    def test_baked_optjvm_space_preserved(self) -> None:
        # A baked -optjvm flag containing a space stays ONE JVM argument:
        # the driver bakes one C string literal per flag and the stub
        # never re-splits on whitespace.
        cc = find_cc(self)
        javac = find_javac(self)
        jar, _ = build_probe_jar(self, self.base, javac)
        exe = self.base / "probe"
        spaced = "-Djava.io.tmpdir=/tmp/dir with spaces"
        proc = compile_launcher(
            cc, LAUNCHER_C, exe, jar.name, baked=[spaced, "-Xmx256m"]
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        env = self.launcher_env()
        env.pop("TMPDIR", None)
        proc = subprocess.run(
            [str(exe)], cwd=self.base, env=env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        probe = parse_probe_stdout(proc.stdout)
        self.assertEqual(probe.get("reexec"), "CONTINUE")
        n = int(probe["ninput"])
        inputs = [probe[f"input{j}"] for j in range(n)]
        self.assertIn(spaced, inputs)
        self.assertEqual(inputs.count(spaced), 1)
        self.assertIn("-Xmx256m", inputs)
        self.assertNotIn("-Xmx1g", inputs)
        self.assertEqual(probe.get("tmpdir"), "/tmp/dir with spaces")

    def test_missing_java_refuses_exit_5(self) -> None:
        cc = find_cc(self)
        find_javac(self)
        jar = self.base / "probe.jar"
        jar.write_bytes(b"")
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, jar.name)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        empty = self.base / "empty-path"
        empty.mkdir()
        env = self.launcher_env()
        env.pop("JAVA_HOME", None)
        env["PATH"] = str(empty)
        proc = subprocess.run(
            [str(exe)], cwd=self.base, env=env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 5, proc.stdout)
        self.assertIn("no executable java", proc.stderr)

    def test_missing_jar_refuses_exit_5(self) -> None:
        cc = find_cc(self)
        find_javac(self)
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, "definitely-missing-xyz.jar")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = subprocess.run(
            [str(exe)], cwd=self.base, env=self.launcher_env(),
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 5, proc.stdout)
        self.assertIn("companion jar not found", proc.stderr)

    def test_cold_e2e_startup_speedup(self) -> None:
        # 7 paired ABBA cold forks: bare `java -jar` (double JVM)
        # against the thin stub (single JVM). Prints exact medians.
        cc = find_cc(self)
        javac = find_javac(self)
        jar, java = build_probe_jar(self, self.base, javac)
        exe = self.base / "probe"
        proc = compile_launcher(cc, LAUNCHER_C, exe, jar.name)
        self.assertEqual(proc.returncode, 0, proc.stderr)

        def cold_double() -> float:
            start = time.perf_counter()
            proc = subprocess.run(
                [java, "-jar", str(jar)], cwd=self.base,
                env=self.launcher_env(), capture_output=True, timeout=RUN_TIMEOUT,
            )
            elapsed = time.perf_counter() - start
            self.assertEqual(proc.returncode, 0)
            return elapsed

        def cold_thin() -> float:
            start = time.perf_counter()
            proc = subprocess.run(
                [str(exe)], cwd=self.base, env=self.launcher_env(),
                capture_output=True, timeout=RUN_TIMEOUT,
            )
            elapsed = time.perf_counter() - start
            self.assertEqual(proc.returncode, 0)
            return elapsed

        # Warm the page cache once per route so all 14 timed forks
        # start from the same state, then alternate ABBA per pair.
        cold_double()
        cold_thin()
        doubles: list[float] = []
        thins: list[float] = []
        for pair in range(7):
            if pair % 2 == 0:
                doubles.append(cold_double())
                thins.append(cold_thin())
            else:
                thins.append(cold_thin())
                doubles.append(cold_double())
        double_ms = statistics.median(doubles) * 1000.0
        thin_ms = statistics.median(thins) * 1000.0
        print(
            f"\ncold-e2e median over 7 paired forks: "
            f"double_jvm_ms={double_ms:.1f} thin_launcher_ms={thin_ms:.1f} "
            f"speedup={double_ms / thin_ms:.2f}x"
        )
        self.assertLess(
            thin_ms, double_ms,
            f"thin stub should start one JVM, not two: {thins} vs {doubles}",
        )


class ThinLauncherDriver(unittest.TestCase):
    """Driver flag wiring for ``-fjvm-launcher`` (needs the driver).

    Refusal and help legs are driver-only; naming, purity and run legs
    need the full compile chain and SKIP LOUDLY without it.
    """

    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="thin-driver-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)
        self.env = sanitize_env()

    def invoke(
        self,
        drv: str,
        args: list[str],
        cwd: Path | None = None,
        timeout: int = QUICK_TIMEOUT,
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [drv, *args],
            cwd=str(cwd or self.base),
            env=self.env,
            capture_output=True,
            text=True,
            timeout=timeout,
        )

    def write(self, name: str, content: str) -> Path:
        path = self.base / name
        path.write_text(content, encoding="utf-8")
        return path

    # -- flag parsing (driver-only) ------------------------------------

    def test_help_names_launcher_flags(self) -> None:
        drv = need_driver(self)
        proc = self.invoke(drv, ["--help"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("-fjvm-launcher", proc.stdout)
        self.assertIn("-fno-jvm-launcher", proc.stdout)
        self.assertIn("-optjvm", proc.stdout)

    def test_launcher_refused_with_lib_jar(self) -> None:
        drv = need_driver(self)
        for lib in ("--make-lib-jar", "-shared"):
            proc = self.invoke(drv, ["-fjvm-launcher", lib, "Main.hs"])
            self.assertEqual(proc.returncode, 2, proc.stdout)
            self.assertIn(
                "cannot combine -fjvm-launcher with --make-lib-jar", proc.stderr
            )

    def test_launcher_refused_with_stops(self) -> None:
        drv = need_driver(self)
        proc = self.invoke(drv, ["-fjvm-launcher", "-c", "Main.hs"])
        self.assertEqual(proc.returncode, 2, proc.stdout)
        self.assertIn("cannot combine -fjvm-launcher with -c", proc.stderr)
        proc = self.invoke(drv, ["-fjvm-launcher", "-E", "Main.hs"])
        self.assertEqual(proc.returncode, 2, proc.stdout)
        self.assertIn("cannot combine -fjvm-launcher with -E", proc.stderr)

    def test_optjvm_needs_argument(self) -> None:
        drv = need_driver(self)
        proc = self.invoke(drv, ["-optjvm"])
        self.assertEqual(proc.returncode, 2, proc.stdout)
        self.assertIn("-optjvm needs a JVM flag argument", proc.stderr)

    # -- default output purity (needs chain) ----------------------------

    def test_default_output_stays_pure_jar(self) -> None:
        # Default `-o` without flags emits pure ZIP/JAR bytes and no
        # native stub: the pinned shape existing tests rely on.
        drv = need_chain(self)
        self.write("Main.hs", HELLO_SRC)
        jar = self.base / "plain.jar"
        proc = self.invoke(drv, ["-o", str(jar), "Main.hs"], timeout=LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        blob = jar.read_bytes()
        self.assertTrue(blob.startswith(b"PK\x03\x04"), blob[:8])
        self.assertFalse((self.base / "plain").exists())
        # -fno-jvm-launcher resets to the same pure-JAR shape.
        reset = self.base / "reset.jar"
        proc = self.invoke(
            drv, ["-fjvm-launcher", "-fno-jvm-launcher", "-o", str(reset), "Main.hs"],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        reset_blob = reset.read_bytes()
        self.assertTrue(reset_blob.startswith(b"PK\x03\x04"), reset_blob[:8])
        self.assertFalse((self.base / "reset").exists())
        self.assertEqual(reset_blob, blob, "launcher flags must not alter pure JAR bytes")

    # -- launcher link legs (needs chain) -------------------------------

    def run_guarded_exe(
        self, java: str, exe: Path, jar: Path, test: unittest.TestCase
    ) -> subprocess.CompletedProcess[str]:
        self.assertTrue(exe.is_file(), f"missing stub {exe}")
        self.assertTrue(jar.is_file(), f"missing companion {jar}")
        self.assertTrue(os.access(exe, os.X_OK), f"stub not executable: {exe}")
        env = dict(self.env)
        return subprocess.run(
            [str(exe)], cwd=self.base, env=env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )

    def check_hello_run(
        self, proc: subprocess.CompletedProcess[str], test: unittest.TestCase
    ) -> None:
        if (
            proc.returncode != 0
            and "fingerprintFingerprints" in proc.stderr
            and KNOWN_ENV_LINK_REFUSAL in proc.stderr
        ):
            test.skipTest(
                "SKIP (NOT ACCEPTANCE): jar runs but the prepared boot archive "
                f"refuses it at load ({KNOWN_ENV_LINK_REFUSAL!r}); "
                "pre-existing boot-archive skew outside the launcher slice: "
                + proc.stderr.strip().splitlines()[0]
            )
        test.assertEqual(proc.returncode, 0, proc.stderr)
        test.assertEqual(proc.stdout, "Hello JVM!\n")

    def test_launcher_naming_jar_suffix(self) -> None:
        # `-o foo.jar` keeps the JAR there and emits the stub at `foo`.
        drv = need_chain(self)
        java = find_java(self)
        self.write("Main.hs", HELLO_SRC)
        proc = self.invoke(
            drv, ["-fjvm-launcher", "-o", "foo.jar", "Main.hs"], timeout=LINK_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jar = self.base / "foo.jar"
        exe = self.base / "foo"
        self.assertTrue(jar.read_bytes().startswith(b"PK\x03\x04"))
        proc = self.run_guarded_exe(java, exe, jar, self)
        self.check_hello_run(proc, self)

    def test_launcher_naming_bare_name(self) -> None:
        # `-o hello` writes hello.jar plus the stub at hello itself.
        drv = need_chain(self)
        java = find_java(self)
        self.write("Main.hs", HELLO_SRC)
        proc = self.invoke(
            drv, ["-fjvm-launcher", "-o", "hello", "Main.hs"], timeout=LINK_TIMEOUT
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jar = self.base / "hello.jar"
        exe = self.base / "hello"
        self.assertTrue(jar.read_bytes().startswith(b"PK\x03\x04"))
        proc = self.run_guarded_exe(java, exe, jar, self)
        self.check_hello_run(proc, self)

    def test_launcher_default_naming(self) -> None:
        # No `-o`: Main.jar plus the stub at Main.
        drv = need_chain(self)
        java = find_java(self)
        sub = self.base / "noflag"
        sub.mkdir()
        (sub / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        proc = self.invoke(drv, ["-fjvm-launcher", "Main.hs"], cwd=sub,
                           timeout=LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jar = sub / "Main.jar"
        exe = sub / "Main"
        self.assertTrue(jar.read_bytes().startswith(b"PK\x03\x04"))
        proc = self.run_guarded_exe(java, exe, jar, self)
        self.check_hello_run(proc, self)

    def test_driver_optjvm_baked_into_stub(self) -> None:
        # `-optjvm` flags reach the stub JVM without duplication.
        drv = need_chain(self)
        java = find_java(self)
        self.write("Main.hs", HELLO_SRC)
        proc = self.invoke(
            drv,
            ["-fjvm-launcher", "-optjvm", "-Xmx512m", "-o", "optjvm", "Main.hs"],
            timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jar = self.base / "optjvm.jar"
        exe = self.base / "optjvm"
        self.assertTrue(exe.is_file(), "missing stub")
        trace = self.base / "optjvm.trace.jsonl"
        env = dict(self.env)
        env["GHC_JVM_EXTRA_JAVA_OPTS"] = f"-Dghcjvm.startup.trace={trace}"
        proc = subprocess.run(
            [str(exe)], cwd=self.base, env=env,
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        if (
            proc.returncode != 0
            and "fingerprintFingerprints" in proc.stderr
            and KNOWN_ENV_LINK_REFUSAL in proc.stderr
        ):
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): stub runs but the prepared boot archive "
                f"refuses it at load ({KNOWN_ENV_LINK_REFUSAL!r}): "
                + proc.stderr.strip().splitlines()[0]
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        records = read_trace(trace)
        self.assertEqual(len(records), 1, records)
        self.assertEqual(records[0]["boundary"], "image_exit")
        flags = records[0]["safe_vm_flags"]
        self.assertIn("-Xmx512m", flags)
        self.assertNotIn("-Xmx1g", flags)
        self.assertIn("-Xrs", flags)
        self.assertIn(MARKER_FLAG, flags)

    def test_launcher_relative_output_paths(self) -> None:
        # `-o bin/hello` from a parent cwd writes bin/hello(.jar) exactly
        # there (not bin/bin/hello): outputs are canonicalized before the
        # C compiler runs with its own working directory.
        drv = need_chain(self)
        parent = self.base / "parent"
        (parent / "bin").mkdir(parents=True)
        (parent / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        proc = self.invoke(
            drv, ["-fjvm-launcher", "-o", "bin/hello", "Main.hs"],
            cwd=parent, timeout=LINK_TIMEOUT,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        jar = parent / "bin" / "hello.jar"
        exe = parent / "bin" / "hello"
        self.assertTrue(jar.is_file(), f"missing companion {jar}")
        self.assertTrue(exe.is_file(), f"missing stub {exe}")
        self.assertTrue(os.access(exe, os.X_OK), f"stub not executable: {exe}")
        self.assertFalse(
            (parent / "bin" / "bin").exists(), "stub doubled the output dir"
        )
        proc = subprocess.run(
            [str(exe)], cwd=parent, env=dict(self.env),
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.check_hello_run(proc, self)


if __name__ == "__main__":
    unittest.main()
