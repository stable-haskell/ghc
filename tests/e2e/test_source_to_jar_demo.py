# SPDX-License-Identifier: Apache-2.0
"""Source-to-JAR demo E2E: installed `jvm-unknown-java25-ghc` -> `java -jar`.

Acceptance for docs/demo-source-to-jar.md (EARLY DEMO, no broad claim):
a fresh Main.hs OUTSIDE the checkout compiles via the installed target
command; ONLY the jar is copied elsewhere; clean-environment `java -jar`
prints exactly 11 bytes `Hello JVM!\\n`, empty stderr, exit 0.

Legs (all real execution; every leg SKIPS LOUDLY when the installed
command is absent, and a skip is NOT acceptance):

  01  fresh hello outside checkout -> installed compile -> ONLY the jar
      copied elsewhere -> clean-env `java -jar`: exact 11B, empty
      stderr, rc 0.
  02  changed-greeting recompile: the NEW jar is RUN and the changed
      RUN OUTPUT bytes are asserted (not just "jar bytes differ").
  03a `-o` flag with spaces in paths; the jar is run, output asserted.
  03b program-args fixture (`args/Main.hs`): run with argv, output asserted.
  03c local-import fixture (`localimport/Main.hs` + `Greeting.hs` in the
      same dir): run, output asserted.
  03d args element boundaries: the args program run with an argv
      element containing a space (`["hello world", "x"]`): the space
      stays INSIDE one element; exact output asserted. (Source103
      lane C; the program bytes are this module's ARGS_SRC constant,
      written inline: the `fixtures/source-to-jar-demo/args` dir is
      not materialized in sparse lane windows, and this leg must stay
      executable there. Fixture drift is owned by leg 03b in full
      checkouts.)
  04a syntax error -> nonzero rc + NO final jar + loud (nonempty)
      refusal on stderr.
  04e unsupported shape (a module with no `main` entry): nonzero rc
      + NO final jar + loud (nonempty) refusal on stderr. The
      installed product records an entry identity for every admitted
      executable (entry.json: io true, declaring_module Main); a
      main-less Main.hs is outside the admitted shape.
  04b unknown option -> rc 2 exactly.
  04c failed fresh build (with `-o OUT`) leaves no OUT, no OUT.building,
      no `*.staging-*` assembler staging dir, no jar/building partials,
      and no scratch in the owned TMPDIR.
  04d failed rebuild preserves the previous successful artifact bytes,
      and the preserved jar still runs; the failed compile is loud
      (nonempty) on stderr.
  07  result-case (Source103 lane C fixture `fixtures-source103-
      result-case/Main.hs`): NOINLINE worker with branches called by
      Main; exact multi-line result output, empty stderr, rc 0.
  08  literal-IO-branch (Source103 lane C fixture
      `fixtures-source103-literal-branch/Main.hs`): case on integer
      literals selecting string literals printed via IO; exact
      output, empty stderr, rc 0.
  09  success-path stray-file scan: after a successful fresh
      compile+run the work dir holds EXACTLY {Main.hs, Main.jar} and
      the run dir EXACTLY {copied jar}; no assembler/building/scratch
      residue beside the admitted jar, and no owned-TMPDIR/HOME
      residue after the run.
  10  owned-tempdir removability probe: owned work/tmp/home dirs carry
      the registered per-leg cleanup (the same shutil.rmtree call the
      cleanups use, asserted registered below) and are explicitly
      removable and gone afterwards; the parent temp dir carries no
      residue of them. This proves removability + registration, NOT
      that any cleanup callback ran.
  S1  static lane-C contract (no toolchain): new fixture bytes exact,
      honesty markers present, child-env Python-discovery absence
      (no PYTHONPATH/JAVA_HOME/GHC_JVM_* overrides reach children),
      and the Make install surface as legacy-plus-native truth:
      legacy demo targets provide their bin command paths (ordering,
      'experimental' labels, and Python driver assets are NOT pinned
      and are NOT required of Goal29); the native command surface
      (install-native-command -> install-native-cli providing the
      native command names under a new PREFIX with a provenance gate,
      plus planner + envelope records) is pinned as behavior.
  S2  installed-command presence (missing-don't-fail): each
      Make-provided command path found on PATH (or via its env
      override) must be a file and executable; a path not installed
      yet SKIPS LOUDLY naming the installing Make target as blocker
      (never asserted to pass or fail).
  05  two-launch cleanup: the copied jar runs twice (both rc 0 + exact
      output); no leftover owned processes or extracted native-asset
      dirs attributable to the runs. Leftover detection is `pgrep -f
      <marker>` (pattern-matched PIDs directly; the marker is the
      unique per-run copied-jar filename), validated by a POSITIVE
      CONTROL (an owned marker-carrying child is detected while live,
      then terminated+reaped and gone). Owned TMPDIR/HOME scoping +
      owned-dir inspection + procgroup reaping always execute; the
      marker sweep is OWED with its exact reason ONLY when pgrep
      itself is unusable. Owned facts only are logged (owned PIDs,
      marker boolean, counts), never the host table.
  06  OWED-OUTER runtime independence: the copied jar runs with reads
      of checkout/install/boot-cache/scratch denied via a
      jvm_sandbox-style deny profile, under an owned HOME (this JDK
      crashed with HOME unset) with TMPDIR scoped to the launch's
      private work dir. The leg ATTEMPTS the sandbox probe and, when
      `sandbox-exec` is unusable (nested sandbox:
      `sandbox_apply: Operation not permitted`), skips WITH REASON
      labeled OWED-OUTER; Root runs it outside. The owned HOME rides
      the `jvm_sandbox.launch` `env_extra` seam (HOME-only); if the
      seam ever regresses, the leg records BLOCKED-ON-SHARED instead.

Infrastructure: children go through scripts/procgroup.py (a timeout
ends the whole process group; the direct child is reaped or the run
raises). EVERY `java -jar` run is prefixed with a deny-default
sandbox-exec profile built by scripts/jvm_sandbox.py `profile()`
(the copied jar FILE plus the observed JDK readable; the leg-owned
TMPDIR writable; the child env with owned HOME + TMPDIR unchanged),
so leak assertions inspect the owned dirs AFTER child exit. Observed
bound, not hidden: this path gets the wall timeout, the
process-group kill, and the launcher's own -Xmx1g /
-XX:ActiveProcessorCount=4 defaults (Reexec caps uncapped
dimensions), but no RLIMIT_CPU -- that stays a `launch()`-only
feature, used by leg 06's direct probe-gated launch. Child
environments go through scripts/agent_env.py sanitize_env (no
HELLO_* vars, no manual classpath, dev-tree GHC_JVM_* overrides
stripped) plus owned TMPDIR/HOME scoping. Bounded timeouts
everywhere. Each leg gets an exact log dir (argv/cwd/stdout/stderr/rc).
No network. No historical /tmp artifacts at runtime: every leg uses
fresh mkdtemp dirs.
"""
from __future__ import annotations

from contextlib import ExitStack
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import unittest
import uuid
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- scripts/agent_env.py: clean child env

FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "source-to-jar-demo"

DEMO_CMD = os.environ.get("GHC_JVM_DEMO_CMD") or shutil.which("jvm-unknown-java25-ghc")

COMPILE_TIMEOUT = 1800
RUN_TIMEOUT = 120
PROBE_TIMEOUT = 60

# Exact fixture bytes, asserted before use (fixtures carry an SPDX header
# comment line above the semantic source; run output is unaffected).
HELLO_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)
HELLO_OUT = b"Hello JVM!\n"
assert len(HELLO_OUT) == 11

CHANGED_GREETING = "Hello Again!"
CHANGED_OUT = b"Hello Again!\n"

ARGS_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import System.Environment (getArgs)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  args <- getArgs\n"
    "  mapM_ putStrLn args\n"
)
ARGS_ARGV = ["alpha", "beta"]
ARGS_OUT = b"alpha\nbeta\n"

LOCAL_MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import Greeting (greeting)\n"
    "main :: IO ()\n"
    "main = putStrLn greeting\n"
)
LOCAL_GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello Local!"\n'
)
LOCAL_OUT = b"Hello Local!\n"

BAD_SRC = "module Main where\nmain = \n"

# A module with no `main` entry: valid Haskell, but outside the admitted
# executable shape (every admitted jar records an entry identity with
# io true and declaring_module Main). The installed compile must refuse
# it loudly: nonzero rc, NO final jar. Exact refusal WORDING is
# product-owned (recorded to the leg log, never fabricated here); only
# its presence on stderr is pinned.
NOENTRY_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "helper :: Int -> Int\n"
    "helper n = n + 1\n"
)

# Source103 lane-C result-case program: a NOINLINE worker with branches
# CALLED BY Main; Main prints the computed results. Plain Haskell
# (no unboxed primops), the same envelope the installed command
# already admits for NOINLINE worker programs. Outputs hand-verified:
# classify 41 -> 1; classify (-7) -> -1; classify 0 -> 0.
RESULT_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "{-# NOINLINE classify #-}\n"
    "classify :: Int -> Int\n"
    "classify n = if n > 0 then 1 else if n < 0 then -1 else 0\n"
    "\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print (classify 41)\n"
    "  print (classify (-7))\n"
    "  print (classify 0)\n"
)
RESULT_OUT = b"1\n-1\n0\n"

# Source103 lane-C literal-IO-branch program: a case on integer
# literals selecting string literals, printed via IO. Outputs
# hand-verified: pick 0 -> "zero"; pick 1 -> "one"; pick 7 -> "many".
BRANCH_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "pick :: Int -> String\n"
    "pick n = case n of\n"
    "  0 -> \"zero\"\n"
    "  1 -> \"one\"\n"
    "  _ -> \"many\"\n"
    "\n"
    "main :: IO ()\n"
    "main = do\n"
    "  putStrLn (pick 0)\n"
    "  putStrLn (pick 1)\n"
    "  putStrLn (pick 7)\n"
)
BRANCH_OUT = b"zero\none\nmany\n"

# Args element-boundary edge: one argv element carries a space, proving
# propagation preserves element boundaries (not just element count).
SPACE_ARGV = ["hello world", "x"]
SPACE_OUT = b"hello world\nx\n"

# Source103 lane-C fixture dirs (created by this lane; present on disk
# in lane windows). Exact bytes are pinned by the static contract and
# re-asserted by install_fixture at each leg.
SOURCE103_RESULT = ROOT / "tests" / "e2e" / "fixtures-source103-result-case"
SOURCE103_BRANCH = ROOT / "tests" / "e2e" / "fixtures-source103-literal-branch"

# Installed command paths the root Make install targets provide
# (read-only contract; the Makefile is never modified by this lane):
#   make install-demo          -> bin/jvm-unknown-java25-ghc
#                                (env override: GHC_JVM_DEMO_CMD, else PATH)
#   make install-demo-java     -> bin/jvm-unknown-java25-ghc-java
#                                (EXPERIMENTAL, needs install-demo first;
#                                env override: GHC_JVM_JAVA_TOOLCHAIN_CMD)
#   make install-native-command -> bin/jvm-unknown-java25-ghc-native
#                                (EXPERIMENTAL: fresh PREFIX + envelope
#                                provenance gate; scoped USAGE evidence)
# A path not installed yet is missing-don't-fail (LOUD SKIP naming the
# installing target), never asserted to pass or fail.
INSTALL_COMMANDS = (
    ("jvm-unknown-java25-ghc", "GHC_JVM_DEMO_CMD", "install-demo"),
    ("jvm-unknown-java25-ghc-java", "GHC_JVM_JAVA_TOOLCHAIN_CMD",
     "install-demo-java (experimental; needs install-demo first)"),
    ("jvm-unknown-java25-ghc-native", "NATIVE_CLI",
     "install-native-command (experimental; fresh PREFIX + provenance gate)"),
)

# Must match NativeAssets.DIR_STEM ("ghcjvm-native-"): extraction dirs are
# <stem><pid>-<nonce> under the observed java.io.tmpdir.
NATIVE_DIR_STEM = "ghcjvm-native-"
SANDBOX_EXEC = "/usr/bin/sandbox-exec"

_LOG_ROOT: Path | None = None


def log_root() -> Path:
    """Session log root (created lazily; printed once)."""
    global _LOG_ROOT
    if _LOG_ROOT is None:
        _LOG_ROOT = Path(tempfile.mkdtemp(prefix="demo-e2e-"))
        print(f"[demo] LOG_ROOT={_LOG_ROOT}", flush=True)
    return _LOG_ROOT


def case_log(test: unittest.TestCase) -> Path:
    """Fresh per-leg log dir; its path is printed and asserted with."""
    base = log_root() / f"{type(test).__name__}.{test._testMethodName}"
    path, n = base, 0
    while path.exists():
        n += 1
        path = base.parent / f"{base.name}-{n}"
    path.mkdir(parents=True)
    print(f"[demo] case log: {path}", flush=True)
    return path


def write_run_log(logdir: Path, name: str, *, argv: list[str],
                  cwd: Path, returncode: object, stdout: bytes,
                  stderr: bytes,
                  env: dict[str, str] | None = None) -> None:
    """Write the FULL record of one child run: argv/cwd/stdout/stderr/rc."""
    logdir.mkdir(parents=True, exist_ok=True)
    (logdir / f"{name}.command.txt").write_text(
        " ".join(argv) + f"\nreturncode: {returncode}\n"
        f"cwd: {cwd}\nstdout_bytes: {len(stdout)}\n"
        f"stderr_bytes: {len(stderr)}\n", encoding="utf-8")
    (logdir / f"{name}.stdout.bin").write_bytes(stdout)
    (logdir / f"{name}.stderr.bin").write_bytes(stderr)
    if env is not None:
        (logdir / f"{name}.env-keys.txt").write_text(
            "\n".join(sorted(env)) + "\n", encoding="utf-8")


def need_cmd(test: unittest.TestCase) -> str:
    """The installed demo command, or a LOUD skip (a skip is NOT acceptance)."""
    if not DEMO_CMD:
        msg = ("SKIP (NOT ACCEPTANCE): no installed jvm-unknown-java25-ghc "
               "(GHC_JVM_DEMO_CMD/PATH); install the demo command first")
        print(f"[demo] {msg}", flush=True)
        test.skipTest(msg)
    assert DEMO_CMD is not None
    return DEMO_CMD


def clean_env(*, tmpdir: Path, homedir: Path) -> dict[str, str]:
    """Minimal child env: sanitized, owned TMPDIR/HOME, no dev overrides."""
    env = sanitize_env()
    # Acceptance is of the INSTALLED command and the STANDALONE jar:
    # dev-tree discovery overrides would invalidate both.
    for var in ("GHC_JVM_HOME", "GHC_JVM_SRC", "GHC_JVM_PROFILE"):
        env.pop(var, None)
    # Self-contained install discovery: the install records its own
    # validator path (validator-pythonpath.txt) and JDK (jdk-home.txt),
    # and the shared driver falls back to those records when the env
    # vars are absent. Popping them here PROVES that fallback: a pass
    # under an inherited Nix PYTHONPATH or JAVA_HOME would mask missing
    # automatic discovery. If a leg fails for lack of ambient discovery,
    # that is a real BLOCKED-ON-SHARED finding, never a reason to
    # re-add these vars.
    env.pop("PYTHONPATH", None)
    env.pop("JAVA_HOME", None)
    env["TMPDIR"] = str(tmpdir)
    env["HOME"] = str(homedir)
    env["XDG_CONFIG_HOME"] = str(homedir / ".config")
    env["XDG_CACHE_HOME"] = str(homedir / ".cache")
    for key in env:
        assert not key.upper().startswith("HELLO"), f"HELLO_* leaked: {key}"
        assert key not in ("CLASSPATH", "JAVA_TOOL_OPTIONS",
                           "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS"), key
    return env


def is_java_jar_run(argv: list[str]) -> bool:
    """True when argv is a generated-program run: `java -jar ...`."""
    return (len(argv) >= 1 and os.path.basename(argv[0]) == "java"
            and "-jar" in argv)


_JDK_CACHE: dict[str, Path | None] = {}


def cached_jdk_home(java: str, logdir: Path,
                    env: dict[str, str]) -> Path | None:
    """The JDK's home, observed once per java binary.

    The first observation per binary goes through `jdk_home_of`
    (exact logs, written once, so no two runs in one leg collide on
    the log filenames); later runs reuse the cached home.
    """
    if java not in _JDK_CACHE:
        _JDK_CACHE[java] = jdk_home_of(java, logdir, env)
    return _JDK_CACHE[java]


def sandboxed_argv(test: unittest.TestCase, logdir: Path, name: str,
                   argv: list[str], cwd: Path,
                   env: dict[str, str]) -> list[str]:
    """Prefix a `java -jar` run with its deny-profile sandbox wrapper.

    The profile is built by the committed `jvm_sandbox.profile()`
    (file entries in `readable` get `literal` rules, dirs `subpath`):
    readable covers ONLY the copied jar FILE plus the observed JDK,
    the leg-owned TMPDIR is the writable work dir, the owned cwd is
    allowed as ITSELF only (`literals`, so getcwd works without
    opening any descendant), and the child env (owned HOME + TMPDIR)
    passes through unchanged, so leak assertions inspect the owned
    dirs AFTER child exit. The profile is written to the leg log dir
    as `{name}.sb`.
    """
    import jvm_sandbox  # noqa: E402  -- scripts/jvm_sandbox.py, sandbox branch only
    java = argv[0]
    if not os.path.isabs(java):
        found = shutil.which(java)
        test.assertIsNotNone(found, f"{name}: cannot resolve {java!r} on "
                                   f"PATH for the profile exec rule\n"
                                   f"log: {logdir}")
        assert found is not None
        java = found
    jdk = cached_jdk_home(argv[0], logdir, env)
    test.assertIsNotNone(jdk, f"{name}: cannot observe java.home for "
                             f"{argv[0]}\nlog: {logdir}")
    assert jdk is not None
    jar_at = argv.index("-jar")
    if jar_at + 1 >= len(argv):
        test.fail(f"{name}: `-jar` without a jar in {argv}\nlog: {logdir}")
    jar = Path(argv[jar_at + 1])
    if not jar.is_absolute():
        jar = cwd / jar
    # Resolved (macOS TMPDIRs hide behind /var -> /private/var): the
    # committed launch() resolves the same way before pasting paths
    # into profile literals.
    text = jvm_sandbox.profile(work=Path(env["TMPDIR"]).resolve(),
                               executable=Path(java).resolve(),
                               readable=[jar.resolve()], jdk=jdk,
                               literals=(cwd.resolve(),))
    profile_path = logdir / f"{name}.sb"
    profile_path.write_text(text, encoding="utf-8")
    (logdir / f"{name}.sandboxed.txt").write_text(
        f"jar={jar}\n"
        f"jdk={jdk}\n"
        f"work={env['TMPDIR']}\n"
        f"owned-home={env['HOME']}\n"
        f"cwd-literal={cwd.resolve()}\n"
        f"profile={profile_path}\n",
        encoding="utf-8")
    return [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *argv]


def _write_raw(sink, raw: bytes) -> None:
    """Write all actual bytes or fail; a short write must never hide output."""
    pending = memoryview(raw)
    while pending:
        count = sink.write(pending)
        if not isinstance(count, int) or count <= 0 or count > len(pending):
            raise OSError("compiler output sink made no valid progress")
        pending = pending[count:]
    sink.flush()


def run_child(test: unittest.TestCase, logdir: Path, name: str,
              argv: list[str], cwd: Path, timeout: int,
              env: dict[str, str], *, tee_output: bool = False) -> subprocess.CompletedProcess:
    """One owned, reaped, logged child run (procgroup: timeout kills the group).

    `java -jar ...` runs (generated programs) are prefixed with a
    deny-default sandbox-exec profile (see `sandboxed_argv`); every
    other child (demo-cmd compiles, pgrep, java probes) runs on bare
    procgroup exactly as before. The run log records the effective
    argv (identical to argv for non-jar children). Compiler acceptance can
    opt in to forwarding actual raw bytes and flushing their retained files
    before exit. This emits no status messages or synthetic progress.
    """
    exec_argv = argv
    if is_java_jar_run(argv):
        exec_argv = sandboxed_argv(test, logdir, name, argv, cwd, env)
    try:
        with ExitStack() as stack:
            options = {}
            if tee_output:
                logdir.mkdir(parents=True, exist_ok=True)
                retained = {stream: stack.enter_context((logdir / f"{name}.{stream}.bin").open("wb"))
                            for stream in ("stdout", "stderr")}

                def observed(stream, raw):
                    # Retain first: a failed outer sink still leaves the exact
                    # received prefix. procgroup kills/reaps on callback failure.
                    _write_raw(retained[stream], raw)
                    target = sys.stdout if stream == "stdout" else sys.stderr
                    target.flush()
                    _write_raw(target.buffer, raw)

                options["output_callback"] = observed
            proc = procgroup.run(exec_argv, timeout=timeout, cwd=str(cwd),
                                 env=env, text=False, capture_output=True, **options)
    except subprocess.TimeoutExpired as exc:
        out = exc.output if isinstance(exc.output, bytes) else b""
        err = exc.stderr if isinstance(exc.stderr, bytes) else b""
        write_run_log(logdir, name, argv=exec_argv, cwd=cwd,
                      returncode="TIMEOUT", stdout=out, stderr=err, env=env)
        test.fail(f"{name}: timed out after {timeout}s (group killed)\n"
                  f"log: {logdir}")
        raise AssertionError("unreachable")
    assert isinstance(proc.stdout, bytes) and isinstance(proc.stderr, bytes)
    write_run_log(logdir, name, argv=exec_argv, cwd=cwd,
                  returncode=proc.returncode, stdout=proc.stdout,
                  stderr=proc.stderr, env=env)
    return proc


def retain_build(logdir: Path, name: str, *paths: Path) -> None:
    """Copy built jars/sources into the case log BEFORE any runtime step.

    Work dirs are removed by cleanup even on failure; only the case log
    (which has no cleanup) survives. Missing paths are recorded as
    `<name>.retained-<base>.ABSENT` (never fatal: failure legs
    legitimately produce no jar).
    """
    for src in paths:
        if src.is_file():
            shutil.copy(src, logdir / f"{name}.retained-{src.name}")
        else:
            (logdir / f"{name}.retained-{src.name}.ABSENT").write_text(
                f"absent after {name}: {src}\n", encoding="utf-8")


def fresh_work(test: unittest.TestCase, prefix: str) -> Path:
    """Fresh work dir OUTSIDE the checkout (asserted), removed on cleanup."""
    work = Path(tempfile.mkdtemp(prefix=prefix)).resolve()
    test.addCleanup(shutil.rmtree, work, ignore_errors=True)
    test.assertFalse(work == ROOT or ROOT in work.parents,
                     f"work dir inside checkout: {work}")
    test.assertFalse(work in ROOT.parents,
                     f"checkout inside work dir: {work}")
    return work


def install_fixture(test: unittest.TestCase, fixture: Path, dest: Path,
                    expected: str) -> None:
    """Copy a fixture after asserting its EXACT bytes (drift fails the leg)."""
    actual = fixture.read_text(encoding="utf-8")
    test.assertEqual(actual, expected, f"fixture drifted: {fixture}")
    dest.write_text(actual, encoding="utf-8")


def resolve_java() -> str:
    """The java under test: inherited JAVA_HOME's, else PATH's, else `java`."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java") or "java"


def snapshot_tree(root: Path) -> set[str]:
    """All entries under root, relative posix paths (owned-dir inspection)."""
    if not root.is_dir():
        return set()
    return {p.relative_to(root).as_posix() for p in root.rglob("*")}


def without_jvm_admin(entries: set[str]) -> list[str]:
    """Entries minus JVM-administrative residue (`hsperfdata_*`): the stock
    JVM writes its perf buffer under java.io.tmpdir on every run. That is
    HotSpot's, not ours, and the run adds no -XX flags to hide it (the
    sandbox-exec prefix grants the deny profile, not JVM flags).
    Native-asset dirs and all other residue are still asserted absent."""
    return sorted(p for p in entries
                  if not p.split("/")[0].startswith("hsperfdata_"))


def jdk_home_of(java: str, logdir: Path,
                env: dict[str, str]) -> Path | None:
    """The JDK's home, observed from the binary itself (never inherited)."""
    proc = procgroup.run([java, "-XshowSettings:properties", "-version"],
                         capture_output=True, text=True,
                         timeout=PROBE_TIMEOUT, env=env)
    (logdir / "jdk-home.stdout.txt").write_text(proc.stdout or "",
                                                encoding="utf-8")
    (logdir / "jdk-home.stderr.txt").write_text(proc.stderr or "",
                                                encoding="utf-8")
    combined = (proc.stderr or "") + "\n" + (proc.stdout or "")
    for line in combined.splitlines():
        match = re.match(r"\s*java\.home\s*=\s*(.+?)\s*$", line)
        if match:
            return Path(match.group(1)).resolve()
    return None


def pgrep_marker(marker: str) -> tuple[bool, list[str] | str]:
    """PIDs whose full command line matches `marker`; (ok, pids-or-reason).

    `pgrep -f <pattern>` prints ONLY pattern-matched PIDs, so the
    marker filter CANNOT be vacuous the way filtering a PID-only
    `pgrep -f .` listing was: a non-empty list is marker-attributed
    PIDs, rc 1 is a clean gone. Only these owned facts (owned PIDs,
    marker boolean, counts) are ever logged -- never the host table.
    """
    pgrep = shutil.which("pgrep")
    if pgrep is None:
        return False, "pgrep not on PATH"
    # ERE-escape: every metacharacter becomes a literal class, so the
    # unique marker matches only itself (plus deliberately suffixed
    # control argv such as "<marker>-control").
    pattern = "".join(f"[{c}]" if c in ".^$*+?{}()|[]\\" else c
                      for c in marker)
    try:
        proc = procgroup.run([pgrep, "-f", pattern],
                             timeout=PROBE_TIMEOUT, text=True,
                             capture_output=True)
    except subprocess.TimeoutExpired:
        return False, "pgrep -f timed out"
    except OSError as exc:
        return False, f"pgrep exec failed: {exc}"
    if proc.returncode not in (0, 1):
        return False, (f"pgrep rc={proc.returncode}: "
                       f"{(proc.stderr or '').strip()}")
    if proc.returncode == 1:
        return True, []
    return True, (proc.stdout or "").split()


def kill_group_and_reap(proc: subprocess.Popen) -> int | None:
    """End an owned control child's process group and reap it.

    procgroup parity (scripts/procgroup.py): the child runs in its own
    session; the group is SIGKILLed and the direct child reaped within
    CLEANUP_TIMEOUT, else ProcessGroupNotReapedError. Returns the exit
    status once reaped.
    """
    try:
        os.killpg(proc.pid, signal.SIGKILL)
    except ProcessLookupError:
        pass
    try:
        return proc.wait(timeout=procgroup.CLEANUP_TIMEOUT)
    except subprocess.TimeoutExpired as exc:
        raise procgroup.ProcessGroupNotReapedError(proc.pid) from exc


class DemoSourceToJar(unittest.TestCase):
    maxDiff = 4096

    # -- leg 01: the core acceptance ------------------------------------

    def test_01_fresh_hello_clean_env(self) -> None:
        """Fresh Main.hs outside checkout -> installed compile -> ONLY the
        jar copied elsewhere -> clean-env `java -jar`: exact 11B stdout,
        empty stderr, rc 0."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-src-")
        tmp = fresh_work(self, "demo-tmp-")
        home = fresh_work(self, "demo-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-run-")
        shutil.copy(jar, elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, HELLO_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 11)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    # -- leg 02: recompile changes RUN output ----------------------------

    def test_02_changed_greeting_rerun_output(self) -> None:
        """Changed-greeting recompile: the NEW jar is RUN and its changed
        RUN OUTPUT bytes are asserted (not just jar bytes)."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-re-")
        tmp = fresh_work(self, "demo-re-tmp-")
        home = fresh_work(self, "demo-re-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        java = resolve_java()
        c1 = run_child(self, logdir, "compile-1", [cmd, "Main.hs"], work,
                       COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-1", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c1.returncode, 0)
        jar1 = (work / "Main.jar").read_bytes()
        run1 = run_child(self, logdir, "run-1", [java, "-jar", "Main.jar"],
                         work, RUN_TIMEOUT, env)
        self.assertEqual((run1.returncode, run1.stdout), (0, HELLO_OUT))
        (work / "Main.hs").write_text(
            HELLO_SRC.replace("Hello JVM!", CHANGED_GREETING), encoding="utf-8")
        c2 = run_child(self, logdir, "compile-2", [cmd, "Main.hs"], work,
                       COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-2", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c2.returncode, 0)
        jar2 = (work / "Main.jar").read_bytes()
        self.assertNotEqual(jar1, jar2, "recompile did not change jar bytes")
        run2 = run_child(self, logdir, "run-2", [java, "-jar", "Main.jar"],
                         work, RUN_TIMEOUT, env)
        self.assertEqual(run2.returncode, 0)
        self.assertEqual(run2.stdout, CHANGED_OUT,
                         f"changed run output={run2.stdout!r}\nlog: {logdir}")
        self.assertNotEqual(run1.stdout, run2.stdout,
                            "RUN OUTPUT did not change after recompile")

    # -- legs 03: -o/spaces, program args, local import ------------------

    def test_03a_output_flag_and_spaces(self) -> None:
        """`-o` with spaces in paths: compiles, and the spaced jar runs
        with exact output."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        base = fresh_work(self, "demo space-")
        work = base / "my dir"
        work.mkdir()
        tmp = fresh_work(self, "demo-sp-tmp-")
        home = fresh_work(self, "demo-sp-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile",
                        [cmd, "-o", "spaced name.jar", "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "spaced name.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "spaced name.jar"
        self.assertTrue(jar.is_file(), f"spaced jar missing\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-sp-run-")
        shutil.copy(jar, elsewhere / "spaced name.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "spaced name.jar"],
                        elsewhere, RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")

    def test_03b_program_args(self) -> None:
        """Args fixture: `java -jar` with argv forwards args; exact output."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-args-")
        tmp = fresh_work(self, "demo-args-tmp-")
        home = fresh_work(self, "demo-args-home-")
        install_fixture(self, FIXTURES / "args" / "Main.hs",
                        work / "Main.hs", ARGS_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-args-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar", *ARGS_ARGV],
                        elsewhere, RUN_TIMEOUT, env)
        self.assertEqual(run.returncode, 0, f"rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, ARGS_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_03c_local_import(self) -> None:
        """Local-import fixture: Main.hs + helper module in the same dir
        compile and run with exact output."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-local-")
        tmp = fresh_work(self, "demo-local-tmp-")
        home = fresh_work(self, "demo-local-home-")
        install_fixture(self, FIXTURES / "localimport" / "Main.hs",
                        work / "Main.hs", LOCAL_MAIN_SRC)
        install_fixture(self, FIXTURES / "localimport" / "Greeting.hs",
                        work / "Greeting.hs", LOCAL_GREETING_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Greeting.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-local-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, LOCAL_OUT, b""), f"log: {logdir}")

    def test_03d_program_args_element_boundaries(self) -> None:
        """Args element boundaries: an argv element containing a space
        stays ONE element through `java -jar`; exact output asserted.

        Leg 03b proves argv COUNT propagates; this leg proves element
        BOUNDARIES survive (a space must not split or merge elements).
        The program bytes are this module's ARGS_SRC constant written
        inline (same bytes the args fixture carries): the
        `fixtures/source-to-jar-demo/args` dir is not materialized in
        sparse lane windows, so install_fixture cannot run here;
        fixture drift stays owned by leg 03b in full checkouts."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-argsbd-")
        tmp = fresh_work(self, "demo-argsbd-tmp-")
        home = fresh_work(self, "demo-argsbd-home-")
        (work / "Main.hs").write_text(ARGS_SRC, encoding="utf-8")
        self.assertEqual((work / "Main.hs").read_text(encoding="utf-8"),
                         ARGS_SRC, f"inline args source drifted\nlog: {logdir}")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue((work / "Main.jar").is_file(),
                        f"spaced-args jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-argsbd-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar", *SPACE_ARGV],
                        elsewhere, RUN_TIMEOUT, env)
        self.assertEqual(run.returncode, 0, f"rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, SPACE_OUT,
                         f"stdout={run.stdout!r} want={SPACE_OUT!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    # -- legs 04: failures close loudly and leave no partials -------------

    def test_04a_syntax_error_no_jar(self) -> None:
        """Syntax error -> nonzero rc + NO final jar + loud stderr refusal.

        The diagnostic WORDING is product-owned (kept whole in the leg
        log); only its presence on stderr is pinned: a silent nonzero
        exit is not an acceptable refusal."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-bad-")
        tmp = fresh_work(self, "demo-bad-tmp-")
        home = fresh_work(self, "demo-bad-home-")
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT,
                        clean_env(tmpdir=tmp, homedir=home))
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertNotEqual(cpl.returncode, 0, "bad source must fail")
        self.assertTrue(cpl.stderr,
                        "syntax refusal was silent: nonzero rc with empty "
                        f"stderr is not a diagnostic\nlog: {logdir}")
        self.assertFalse((work / "Main.jar").exists(),
                         f"failed build left a FINAL jar\nlog: {logdir}")

    def test_04b_unknown_option_rc2(self) -> None:
        """Unknown option -> rc 2 exactly (never guess)."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-opt-")
        tmp = fresh_work(self, "demo-opt-tmp-")
        home = fresh_work(self, "demo-opt-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        unk = run_child(self, logdir, "unknown-option",
                        [cmd, "--frobnicate", "Main.hs"], work,
                        COMPILE_TIMEOUT,
                        clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(unk.returncode, 2,
                         f"unknown option rc={unk.returncode}\nlog: {logdir}")

    def test_04c_failed_fresh_build_no_partials(self) -> None:
        """Failed fresh build (with `-o OUT`) leaves no OUT, no
        OUT.building, no `*.staging-*` assembler staging dir, no
        jar/building partials, and no owned-TMPDIR scratch."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-part-")
        tmp = fresh_work(self, "demo-part-tmp-")
        home = fresh_work(self, "demo-part-home-")
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        tmp_before = snapshot_tree(tmp)
        cpl = run_child(self, logdir, "compile",
                        [cmd, "-o", "OUT.jar", "Main.hs"], work,
                        COMPILE_TIMEOUT,
                        clean_env(tmpdir=tmp, homedir=home))
        retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0, "bad source must fail")
        self.assertFalse((work / "OUT.jar").exists(),
                         f"failed build left OUT\nlog: {logdir}")
        self.assertFalse((work / "OUT.jar.building").exists(),
                         f"failed build left OUT.building\nlog: {logdir}")
        # ".staging-" catches the integrator's unique owned
        # `<out>.staging-<token>/` assembler staging dir on the output
        # filesystem (the dir itself and anything under it).
        leftovers = sorted(p for p in snapshot_tree(work)
                           if p.endswith(".jar") or p.endswith(".building")
                           or ".staging-" in p
                           or "scratch" in p.lower() or p.startswith("tmp"))
        (logdir / "work-listing.txt").write_text(
            "\n".join(sorted(snapshot_tree(work))) + "\n", encoding="utf-8")
        self.assertEqual(leftovers, [],
                         f"failed build left partials: {leftovers}\nlog: {logdir}")
        tmp_after = snapshot_tree(tmp)
        tmp_new = without_jvm_admin(tmp_after - tmp_before)
        self.assertEqual(tmp_new, [],
                         f"failed build left owned-TMPDIR scratch: "
                         f"{tmp_new}\nlog: {logdir}")

    def test_04d_failed_rebuild_preserves_artifact(self) -> None:
        """Failed rebuild preserves the previous successful artifact bytes,
        and the preserved jar still runs; the failed compile is loud
        (nonempty) on stderr."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-neg-")
        tmp = fresh_work(self, "demo-neg-tmp-")
        home = fresh_work(self, "demo-neg-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        ok = run_child(self, logdir, "compile-ok", [cmd, "Main.hs"], work,
                       COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-ok", work / "Main.hs", work / "Main.jar")
        self.assertEqual(ok.returncode, 0)
        good = (work / "Main.jar").read_bytes()
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        bad = run_child(self, logdir, "compile-bad", [cmd, "Main.hs"],
                        work, COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile-bad", work / "Main.hs", work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0)
        self.assertTrue(bad.stderr,
                        "failed rebuild was silent: nonzero rc with empty "
                        f"stderr is not a diagnostic\nlog: {logdir}")
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         f"failed rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        run = run_child(self, logdir, "run-preserved",
                        [resolve_java(), "-jar", "Main.jar"], work,
                        RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")

    def test_04e_unsupported_shape_no_entry_refused(self) -> None:
        """Unsupported shape (module without `main`) -> nonzero rc +
        NO final jar + loud stderr refusal.

        Valid Haskell, but outside the admitted executable shape: every
        admitted jar records an entry identity (io true,
        declaring_module Main), so a main-less Main.hs cannot link to
        an executable. The diagnostic WORDING is product-owned (kept
        whole in the leg log); only its presence on stderr is pinned."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-noentry-")
        tmp = fresh_work(self, "demo-noentry-tmp-")
        home = fresh_work(self, "demo-noentry-home-")
        (work / "Main.hs").write_text(NOENTRY_SRC, encoding="utf-8")
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT,
                        clean_env(tmpdir=tmp, homedir=home))
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertNotEqual(cpl.returncode, 0,
                            "main-less module must be refused")
        self.assertTrue(cpl.stderr,
                        "unsupported-shape refusal was silent: nonzero rc "
                        f"with empty stderr is not a diagnostic\nlog: {logdir}")
        self.assertFalse((work / "Main.jar").exists(),
                         f"refused shape left a FINAL jar\nlog: {logdir}")

    # -- leg 05: two-launch cleanup ----------------------------------------

    def test_05_two_launch_cleanup(self) -> None:
        """Run the copied jar twice (both rc 0 + exact output); no leftover
        owned processes or extracted native-asset dirs attributable to the
        runs. Leftover detection is `pgrep -f <marker>` (pattern-matched
        PIDs directly, never PID-string filtering), validated first by a
        POSITIVE CONTROL: an owned child carrying the marker in its argv
        must be detected while live, then terminated+reaped and gone.
        Owned-dir inspection + procgroup reaping always execute; the
        marker sweep is OWED with its exact reason ONLY when pgrep
        itself is unusable."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-cl-")
        tmp = fresh_work(self, "demo-cl-tmp-")
        home = fresh_work(self, "demo-cl-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0)
        elsewhere = fresh_work(self, "demo-cl-run-")
        # Unique per leg run: no stale carrier from an earlier crashed
        # run can pollute either the control or the final sweep.
        marker = f"CleanupDemo-{uuid.uuid4().hex[:8]}.jar"
        shutil.copy(work / "Main.jar", elsewhere / marker)
        java = resolve_java()

        # -- positive control: prove the detector sees an owned live
        # carrier, then prove terminate+reap removes it. Only owned
        # facts are logged (owned PIDs, marker boolean, counts).
        owed_reason: str | None = None
        if shutil.which("pgrep") is None:
            owed_reason = "pgrep not on PATH"
        else:
            bash = shutil.which("bash")
            self.assertIsNotNone(
                bash, "positive control needs bash (pgrep IS usable, "
                      "so this fails loudly instead of going OWED)")
            assert bash is not None
            # Absolute /bin/sleep: a PATH-resolved `sleep` may be a
            # multi-call binary (measured: Nix coreutils dispatches on
            # argv[0] and dies with "unknown program '<marker>'"), while
            # the macOS base-system /bin/sleep ignores argv[0]. The
            # suite is macOS-only already (SANDBOX_EXEC, pgrep).
            sleep = "/bin/sleep"
            self.assertTrue(
                os.path.isfile(sleep) and os.access(sleep, os.X_OK),
                f"positive control needs an executable {sleep}")
            control = subprocess.Popen(
                [bash, "-c", f'exec -a "$0" {sleep} 120',
                 f"{marker}-control"],
                cwd=str(elsewhere), env=env, stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                start_new_session=True)
            try:
                detected = False
                deadline = time.monotonic() + 15.0
                while time.monotonic() < deadline:
                    ok, found = pgrep_marker(marker)
                    if not ok:
                        # pgrep itself unusable (e.g. nested sandbox
                        # denies it): the sweep is OWED, with reason.
                        assert isinstance(found, str)
                        owed_reason = found
                        break
                    assert isinstance(found, list)
                    if str(control.pid) in found:
                        detected = True
                        break
                    if control.poll() is not None:
                        break
                    time.sleep(0.2)
                live_at_detect = control.poll() is None
                (logdir / "positive-control.txt").write_text(
                    f"control-pid={control.pid}\n"
                    f"detected-while-live={detected}\n"
                    f"live-at-detect={live_at_detect}\n"
                    f"owed-reason={owed_reason}\n",
                    encoding="utf-8")
                if owed_reason is None:
                    self.assertTrue(
                        live_at_detect,
                        f"control child died before detection\nlog: {logdir}")
                    # pgrep ran fine but never listed our live owned
                    # child: the detector is broken, a real finding,
                    # never OWED.
                    self.assertTrue(
                        detected,
                        f"POSITIVE CONTROL FAILED: pgrep -f <marker> "
                        f"never listed live owned pid {control.pid}\n"
                        f"log: {logdir}")
            finally:
                status = kill_group_and_reap(control)
            if owed_reason is None:
                self.assertIsNotNone(
                    status, f"control pid {control.pid} not reaped\n"
                            f"log: {logdir}")
                gone_ok, gone = pgrep_marker(marker)
                self.assertTrue(
                    gone_ok,
                    f"pgrep proved usable by the control, now failing: "
                    f"{gone}\nlog: {logdir}")
                assert isinstance(gone, list)
                (logdir / "positive-control-gone.txt").write_text(
                    f"reaped-status={status}\nmarker-matches={len(gone)}\n",
                    encoding="utf-8")
                self.assertEqual(
                    gone, [],
                    f"control still listed after terminate+reap: {gone}\n"
                    f"log: {logdir}")
        for i in (1, 2):
            tmp_before = snapshot_tree(tmp)
            home_before = snapshot_tree(home)
            run = run_child(self, logdir, f"run-{i}",
                            [java, "-jar", marker], elsewhere,
                            RUN_TIMEOUT, env)
            # procgroup.run returned: the direct child exited AND was
            # reaped (else ProcessGroupNotReapedError). rc is reap
            # evidence. The jar ran under the deny profile with owned
            # TMPDIR/HOME, so the owned-dir inspection below observes
            # post-exit leaks.
            self.assertEqual(run.returncode, 0,
                             f"run-{i} rc={run.returncode}\nlog: {logdir}")
            self.assertEqual(run.stdout, HELLO_OUT,
                             f"run-{i} stdout={run.stdout!r}\nlog: {logdir}")
            self.assertEqual(run.stderr, b"",
                             f"run-{i} stderr={run.stderr!r}\nlog: {logdir}")
            new_tmp = without_jvm_admin(snapshot_tree(tmp) - tmp_before)
            new_home = sorted(snapshot_tree(home) - home_before)
            (logdir / f"owned-new-{i}.txt").write_text(
                f"tmp: {new_tmp}\nhome: {new_home}\n", encoding="utf-8")
            self.assertEqual(new_tmp, [],
                             f"run-{i} left owned-TMPDIR entries: {new_tmp}\n"
                             f"log: {logdir}")
            self.assertEqual(new_home, [],
                             f"run-{i} left owned-HOME entries: {new_home}\n"
                             f"log: {logdir}")
        natives = sorted(p for p in snapshot_tree(tmp)
                         if Path(p).name.startswith(NATIVE_DIR_STEM))
        self.assertEqual(natives, [],
                         f"leaked extracted native-asset dirs: {natives}\n"
                         f"log: {logdir}")

        if owed_reason is None:
            # The control proved pgrep usable, so a sweep error now is
            # a real anomaly and fails loudly; only marker-attributed
            # PIDs (owned facts) are ever logged.
            sweep_ok, sweep = pgrep_marker(marker)
            self.assertTrue(
                sweep_ok,
                f"pgrep proved usable by the control, now failing: "
                f"{sweep}\nlog: {logdir}")
            assert isinstance(sweep, list)
            (logdir / "process-scan-after.txt").write_text(
                f"marker-matches={len(sweep)}\nmatch-pids={sweep}\n",
                encoding="utf-8")
            self.assertEqual(sweep, [],
                             f"owned java processes still listed after reap: "
                             f"{sweep}\nlog: {logdir}")
        else:
            owed = ("OWED: marker leftover-process sweep unexecutable here "
                    f"({owed_reason}); owned-dir inspection + procgroup "
                    "reaping above DID execute. Root re-runs this leg "
                    "where pgrep works.")
            print(f"[demo] {owed}", flush=True)
            (logdir / "OWED-process-sweep.txt").write_text(
                owed + "\n", encoding="utf-8")

    # -- leg 06: runtime independence (OWED-OUTER when sandboxed) -----------

    def test_06_runtime_independence(self) -> None:
        """OWED-OUTER: the copied jar runs with reads of checkout, install,
        boot cache, and scratch DENIED (jvm_sandbox-style deny profile),
        under an owned HOME (the leg-06 sandbox env has HOME unset and
        this JDK crashed without it; cf. the owned-HOME pin in
        test_jar_packaged_hello.sanitized_env) with TMPDIR scoped to the
        launch's private work dir. The leg attempts the sandbox probe
        first; when `sandbox-exec` is unusable (nested sandbox), it
        skips WITH REASON labeled OWED-OUTER and Root runs it outside.
        The owned HOME rides the `jvm_sandbox.launch` `env_extra` seam
        (HOME-only); if the seam ever regresses, the leg records
        BLOCKED-ON-SHARED instead (integrator owns shared files)."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-rt-")
        tmp = fresh_work(self, "demo-rt-tmp-")
        home = fresh_work(self, "demo-rt-home-")
        install_fixture(self, FIXTURES / "hello" / "Main.hs",
                        work / "Main.hs", HELLO_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0)
        elsewhere = fresh_work(self, "demo-rt-run-")
        jar = elsewhere / "Main.jar"
        shutil.copy(work / "Main.jar", jar)

        java = resolve_java()
        jdk = jdk_home_of(java, logdir, env)
        self.assertIsNotNone(jdk, f"cannot observe java.home for {java}\n"
                                  f"log: {logdir}")
        assert jdk is not None
        # Containment: the deny profile will allow ONLY the run dir (jar)
        # and the JDK. No sensitive root may sit UNDER an allow (which
        # would re-grant it), and the jar must not live under one either.
        install_prefix = Path(cmd).resolve().parent.parent
        sensitives = {"checkout": ROOT.resolve(),
                      "install-prefix": install_prefix,
                      "home": Path.home().resolve()}
        allows = [elsewhere.resolve(), jdk]
        for label, sens in sensitives.items():
            for allow in allows:
                self.assertFalse(
                    sens == allow or allow in sens.parents,
                    f"allow {allow} would re-grant sensitive {label} {sens}")
            self.assertFalse(
                jar.resolve() == sens or sens in jar.resolve().parents,
                f"jar lives under sensitive {label} {sens}")
        (logdir / "containment.txt").write_text(
            f"allows={[str(a) for a in allows]}\n"
            f"sensitives={ {k: str(v) for k, v in sensitives.items()} }\n",
            encoding="utf-8")

        probe_profile = logdir / "probe.sb"
        probe_profile.write_text("(version 1)\n(allow default)\n",
                                 encoding="utf-8")
        try:
            probe = procgroup.run(
                [SANDBOX_EXEC, "-f", str(probe_profile),
                 "/bin/echo", "probe-ok"],
                timeout=PROBE_TIMEOUT, text=True, capture_output=True)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(
                f"OWED-OUTER: sandbox-exec probe failed ({exc}); Root runs "
                "this leg outside the nested sandbox")
        if probe.returncode != 0 or (probe.stdout or "").strip() != "probe-ok":
            self.skipTest(
                f"OWED-OUTER: sandbox-exec unusable here "
                f"(rc={probe.returncode}, "
                f"stderr={(probe.stderr or '').strip()!r}); Root runs this "
                "leg outside the nested sandbox")

        import inspect  # noqa: E402  -- stdlib, probe passed
        import jvm_sandbox  # noqa: E402  -- scripts/jvm_sandbox.py, probe passed
        # Owned-HOME seam check: the shared launch() merges
        # env_extra (HOME-only allowlist) over its fixed env; if the
        # seam ever regresses, record BLOCKED-ON-SHARED instead of
        # failing obscurely. TMPDIR scoping needs no seam (launch
        # already pins TMPDIR to its private work dir; overriding it
        # to the leg tmp would break the profile, whose only writable
        # path is work/).
        seam = ("jvm_sandbox.launch(..., env_extra: "
                "Mapping[str, str] | None = None), merged as "
                "env = {**ENVIRONMENT, 'TMPDIR': str(work), "
                "**dict(env_extra or {})}")
        if "env_extra" not in inspect.signature(
                jvm_sandbox.launch).parameters:
            blocked = ("BLOCKED-ON-SHARED: no launch env seam for the "
                       f"owned HOME; need {seam} (integrator owns "
                       "scripts/jvm_sandbox.py)")
            print(f"[demo] {blocked}", flush=True)
            (logdir / "BLOCKED-ON-SHARED-home-seam.txt").write_text(
                blocked + "\n", encoding="utf-8")
            self.skipTest(blocked)
        seen: dict[str, str] = {}
        rec = jvm_sandbox.launch(
            [java, "-jar", str(jar)], readable=[elsewhere],
            timeout=float(RUN_TIMEOUT), cpu_seconds=300, jdk=jdk,
            env_extra={"HOME": str(home)},  # type: ignore[call-arg]
            started=lambda _proc, work: seen.setdefault(
                "work", str(work)))
        # Deny preserved: readable covers ONLY the run dir (jar); the
        # default profile denies checkout/install/cache/scratch reads
        # and network. TMPDIR scoping evidence: the launch work dir is
        # owned-fresh and outside every sensitive root.
        launch_work = Path(seen["work"]).resolve()
        for label, sens in sensitives.items():
            self.assertFalse(
                launch_work == sens or sens in launch_work.parents,
                f"launch work lives under sensitive {label} {sens}")
        (logdir / "sandboxed-run.txt").write_text(
            f"status={rec.status}\nended={rec.ended}\n"
            f"stdout={rec.stdout!r}\nstderr={rec.stderr!r}\n"
            f"fatal_error_report={rec.fatal_error_report!r}\n"
            f"owned-home={home}\nlaunch-work={launch_work}\n",
            encoding="utf-8")
        self.assertIsNone(rec.ended, f"sandboxed run ended: {rec.ended}\n"
                                     f"log: {logdir}")
        self.assertEqual(rec.status, 0, f"status={rec.status}\nlog: {logdir}")
        self.assertEqual(rec.stdout, HELLO_OUT,
                         f"stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"",
                         f"stderr={rec.stderr!r}\nlog: {logdir}")

    # -- legs 07/08: Source103 lane-C case programs ------------------------

    def test_07_result_case_exact(self) -> None:
        """Result-case: NOINLINE worker with branches called by Main;
        ONLY the jar copied elsewhere; clean-env `java -jar` prints the
        exact hand-verified result bytes, empty stderr, rc 0."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-result-")
        tmp = fresh_work(self, "demo-result-tmp-")
        home = fresh_work(self, "demo-result-home-")
        install_fixture(self, SOURCE103_RESULT / "Main.hs",
                        work / "Main.hs", RESULT_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue((work / "Main.jar").is_file(),
                        f"Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-result-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, RESULT_OUT,
                         f"stdout={run.stdout!r} want={RESULT_OUT!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_08_literal_io_branch_exact(self) -> None:
        """Literal-IO-branch: case on integer literals selecting string
        literals printed via IO; ONLY the jar copied elsewhere;
        clean-env `java -jar` prints the exact hand-verified bytes,
        empty stderr, rc 0."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-branch-")
        tmp = fresh_work(self, "demo-branch-tmp-")
        home = fresh_work(self, "demo-branch-home-")
        install_fixture(self, SOURCE103_BRANCH / "Main.hs",
                        work / "Main.hs", BRANCH_SRC)
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue((work / "Main.jar").is_file(),
                        f"Main.jar missing after rc 0\nlog: {logdir}")
        elsewhere = fresh_work(self, "demo-branch-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, clean_env(tmpdir=tmp, homedir=home))
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, BRANCH_OUT,
                         f"stdout={run.stdout!r} want={BRANCH_OUT!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    # -- legs 09/10: ownership and cleanup ---------------------------------

    def test_09_success_leaves_no_stray_files(self) -> None:
        """Success-path stray-file scan: after a successful fresh
        compile+run the work dir holds EXACTLY {Main.hs, Main.jar} and
        the run dir EXACTLY {copied jar}; no assembler/building/scratch
        residue beside the admitted jar, and no owned-TMPDIR/HOME
        residue after the run (modulo JVM hsperfdata).

        Leg 04c proves the same for FAILED builds; this leg proves the
        success path is equally clean. The full listings are written
        to the leg log first, so Root adjudicates any product-owned
        sidecar explicitly instead of failing blind."""
        cmd = need_cmd(self)
        logdir = case_log(self)
        work = fresh_work(self, "demo-clean-")
        tmp = fresh_work(self, "demo-clean-tmp-")
        home = fresh_work(self, "demo-clean-home-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        self.assertEqual((work / "Main.hs").read_text(encoding="utf-8"),
                         HELLO_SRC, f"inline hello source drifted\nlog: {logdir}")
        env = clean_env(tmpdir=tmp, homedir=home)
        cpl = run_child(self, logdir, "compile", [cmd, "Main.hs"], work,
                        COMPILE_TIMEOUT, env)
        retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        work_files = sorted(snapshot_tree(work))
        (logdir / "work-listing.txt").write_text(
            "\n".join(work_files) + "\n", encoding="utf-8")
        self.assertEqual(work_files, ["Main.hs", "Main.jar"],
                         f"success left stray work files: {work_files}\n"
                         f"log: {logdir}")
        elsewhere = fresh_work(self, "demo-clean-run-")
        shutil.copy(work / "Main.jar", elsewhere / "Main.jar")
        tmp_before = snapshot_tree(tmp)
        home_before = snapshot_tree(home)
        run = run_child(self, logdir, "run",
                        [resolve_java(), "-jar", "Main.jar"], elsewhere,
                        RUN_TIMEOUT, env)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")
        run_files = sorted(snapshot_tree(elsewhere))
        (logdir / "run-listing.txt").write_text(
            "\n".join(run_files) + "\n", encoding="utf-8")
        self.assertEqual(run_files, ["Main.jar"],
                         f"run left stray run-dir files: {run_files}\n"
                         f"log: {logdir}")
        new_tmp = without_jvm_admin(snapshot_tree(tmp) - tmp_before)
        new_home = sorted(snapshot_tree(home) - home_before)
        self.assertEqual(new_tmp, [],
                         f"run left owned-TMPDIR entries: {new_tmp}\nlog: {logdir}")
        self.assertEqual(new_home, [],
                         f"run left owned-HOME entries: {new_home}\nlog: {logdir}")

    def test_10_owned_tmpdirs_removed(self) -> None:
        """Owned-tempdir removability probe (NOT a cleanup qualification).

        Each owned work/tmp/home dir carries the registered per-leg
        cleanup (fresh_work registers the same shutil.rmtree call the
        cleanups use); this leg asserts that registration, then
        explicitly removes the dirs and asserts they are gone with no
        parent residue. That proves the dirs are removable and the
        product cleanup path is registered for them — it does NOT
        prove any cleanup callback ran.

        No toolchain needed: this leg runs anywhere, install or not.
        The per-leg cleanups stay registered as a backstop (they
        tolerate an already-removed dir)."""
        logdir = case_log(self)
        parent = Path(tempfile.gettempdir()).resolve()
        dirs = [fresh_work(self, "demo-rm-") for _ in range(3)]
        registered = list(self._cleanups)
        for owned in dirs:
            self.assertTrue(owned.is_dir(), f"owned dir missing: {owned}")
            (owned / "probe.txt").write_text("owned\n", encoding="utf-8")
            self.assertIn(
                (shutil.rmtree, (owned,), {"ignore_errors": True}),
                registered,
                f"owned dir lacks the registered per-leg cleanup: {owned}")
        (logdir / "owned-dirs.txt").write_text(
            "\n".join(str(d) for d in dirs) + "\n", encoding="utf-8")
        for owned in dirs:
            shutil.rmtree(owned)
            self.assertFalse(owned.exists(),
                             f"owned dir not removed: {owned}")
        after = {p.name for p in parent.iterdir()}
        for owned in dirs:
            self.assertNotIn(owned.name, after,
                             f"residue of {owned.name} in {parent}")


class Source103StaticContract(unittest.TestCase):
    """Lane-C static contract: no toolchain, runs anywhere.

    Fixture bytes, honesty markers, the child-env Python-discovery
    absence seam, and the Make install-surface truth pins. None of
    these executes a compiler, JVM, make, or helper."""

    maxDiff = 4096

    def test_s1a_result_fixture_bytes_exact(self) -> None:
        logdir = case_log(self)
        self.assertEqual((SOURCE103_RESULT / "Main.hs").read_text(
            encoding="utf-8"), RESULT_SRC,
            f"result-case fixture drifted: {SOURCE103_RESULT}")
        readme = (SOURCE103_RESULT / "README.md").read_text(encoding="utf-8")
        for marker in ("Source103", "skip is not acceptance", "UNRUN",
                       "fresh originals"):
            self.assertIn(marker, readme,
                            f"README missing honesty marker: {marker}")
        (logdir / "result-fixture.txt").write_text(
            f"bytes={len(RESULT_SRC)} want-out={RESULT_OUT!r}\n",
            encoding="utf-8")

    def test_s1b_branch_fixture_bytes_exact(self) -> None:
        logdir = case_log(self)
        self.assertEqual((SOURCE103_BRANCH / "Main.hs").read_text(
            encoding="utf-8"), BRANCH_SRC,
            f"literal-branch fixture drifted: {SOURCE103_BRANCH}")
        readme = (SOURCE103_BRANCH / "README.md").read_text(encoding="utf-8")
        for marker in ("Source103", "skip is not acceptance", "UNRUN",
                       "fresh originals"):
            self.assertIn(marker, readme,
                            f"README missing honesty marker: {marker}")
        (logdir / "branch-fixture.txt").write_text(
            f"bytes={len(BRANCH_SRC)} want-out={BRANCH_OUT!r}\n",
            encoding="utf-8")

    def test_s1c_child_env_carries_no_python_discovery(self) -> None:
        """Child-env Python-discovery absence: the child environment the
        driver legs hand to the installed compiler carries no
        PYTHONPATH/JAVA_HOME/GHC_JVM_* overrides, so a pass cannot mask
        missing self-contained install discovery behind an inherited
        production Python or JDK.

        This pins the ENV seam only (the actual dict handed to
        children). Full exec-denial proof (no interpreter reachable at
        exec, absolute paths included) is staged in the Java-toolchain
        lane's milestone legs, owned elsewhere: this lane invents no
        second denial harness and weakens nothing to source screening."""
        logdir = case_log(self)
        tmp = Path(tempfile.mkdtemp(prefix="demo-s1c-tmp-")).resolve()
        self.addCleanup(shutil.rmtree, tmp, ignore_errors=True)
        home = Path(tempfile.mkdtemp(prefix="demo-s1c-home-")).resolve()
        self.addCleanup(shutil.rmtree, home, ignore_errors=True)
        env = clean_env(tmpdir=tmp, homedir=home)
        for var in ("PYTHONPATH", "JAVA_HOME", "GHC_JVM_HOME",
                    "GHC_JVM_SRC", "GHC_JVM_PROFILE"):
            self.assertNotIn(var, env,
                             f"child env leaks discovery override {var}: "
                             "a pass would mask missing install discovery")
        self.assertEqual(env["TMPDIR"], str(tmp))
        self.assertEqual(env["HOME"], str(home))
        (logdir / "child-env-keys.txt").write_text(
            "\n".join(sorted(env)) + "\n", encoding="utf-8")

    def test_s1d_make_install_surface_contract(self) -> None:
        """Install-surface truth, legacy-scoped plus native-behavior
        (Makefile read-only, never modified here).

        Legacy scope (Python-based demo surface, NOT Goal29): the
        install-demo and install-demo-java targets exist and provide
        their recorded bin command paths. Target ordering,
        'experimental' labels, refusal wording, and Python driver
        assets (validator-pythonpath and friends) are
        current-implementation facts of that legacy surface: this leg
        pins NONE of them, and none is required of the Goal29 native
        direction.

        Native-behavior scope: install-native-command exists, requires
        a NEW PREFIX, delegates to install-native-cli for both native
        command names, and installs the native metadata-planner and
        module-envelope records. Those are installed-surface behaviors
        (command paths + provenance gate), not Python paths."""
        logdir = case_log(self)
        make = (ROOT / "Makefile").read_text(encoding="utf-8")
        for target in ("install-demo:", "install-demo-java:",
                       "install-demo-resources:",
                       "install-native-command:", "install-native-cli:"):
            self.assertIn(target, make, f"Make target missing: {target}")
        legacy_demo = make[make.index("install-demo:"):
                           make.index("install-demo-java:")]
        self.assertIn("bin/jvm-unknown-java25-ghc", legacy_demo)
        legacy_java = make[make.index("install-demo-java:"):]
        self.assertIn("bin/jvm-unknown-java25-ghc-java", legacy_java)
        native_span = make[make.index("install-native-command:"):]
        self.assertIn("PREFIX must be new", native_span)
        self.assertIn("install-native-cli", native_span)
        self.assertIn("NATIVE_CMD_NAME=jvm-unknown-java25-ghc-native",
                      native_span)
        self.assertRegex(native_span,
                         r"NATIVE_CMD_NAME=jvm-unknown-java25-ghc\n")
        self.assertIn("metadata-planner", native_span)
        self.assertIn("module-envelope", native_span)
        resources = make[make.index("install-demo-resources:"):
                         make.index("install-demo:")]
        self.assertIn("jdk-home.txt", resources)
        (logdir / "install-surface.txt").write_text(
            "legacy install-demo -> bin/jvm-unknown-java25-ghc "
            "(legacy Python-based surface; NOT Goal29)\n"
            "legacy install-demo-java -> bin/jvm-unknown-java25-ghc-java "
            "(legacy; needs install-demo first)\n"
            "install-native-command -> install-native-cli "
            "(jvm-unknown-java25-ghc-native + jvm-unknown-java25-ghc; "
            "new PREFIX + provenance gate; planner + envelope records)\n",
            encoding="utf-8")


class InstallSurfacePresence(unittest.TestCase):
    """Installed-command presence, missing-don't-fail.

    Each Make-provided command path (INSTALL_COMMANDS) found on PATH
    (or via its env override) must be a file and executable. A path
    not installed yet SKIPS LOUDLY naming the installing Make target
    as the blocker: never asserted to pass, never asserted to fail."""

    def test_s2_each_provided_command_present_or_skipped(self) -> None:
        logdir = case_log(self)
        missing: list[str] = []
        present: list[str] = []
        for prog, override, target in INSTALL_COMMANDS:
            forced = os.environ.get(override)
            found = forced or shutil.which(prog)
            if found is None:
                missing.append(
                    f"{prog} (override {override} unset, not on PATH): "
                    f"BLOCKED on `make {target} PREFIX=<dir>`")
                continue
            with self.subTest(command=prog):
                self.assertTrue(Path(found).is_file(),
                                f"{prog} at {found} is not a file")
                self.assertTrue(os.access(found, os.X_OK),
                                f"{prog} at {found} is not executable")
            present.append(f"{prog} -> {found}")
        (logdir / "install-presence.txt").write_text(
            "present:\n" + "\n".join(present + [""])
            + "missing:\n" + "\n".join(missing + [""]),
            encoding="utf-8")
        if missing:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): installed command(s) missing:\n"
                + "\n".join(missing))


if __name__ == "__main__":
    unittest.main(verbosity=2)

