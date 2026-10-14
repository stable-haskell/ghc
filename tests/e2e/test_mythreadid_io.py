# SPDX-License-Identifier: Apache-2.0
"""Thread2 --io differential: myThreadId# + threadStatus# value equivalence.

Builds ``fixtures/mythreadid/Main.hs`` (module Main, explicit NOINLINE
``probeAction`` entry) through the real pipeline (frontend -> jstg2 ->
compiler -> jar) at -O0 and -O1 and runs ``Main.probeAction`` via
``ghcjvm.rts.Main --io``. The action reads myThreadId# twice, snapshots
both holders with threadStatus#, and writes the pinned bytes ``0,0,0``
iff both triples are exactly (status 0, cap 0, unlocked 0), else FAIL
(the H1 write shim accepts STATIC literals only, so the assertion is by
control flow). Both primops are verified present x2 in the emitted JSTG
at both levels, so the test cannot pass vacuously.

Native oracle (pinned GHC 9.14 rev 2c2ebfa8, binary SHA256
4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483,
libiconv -L/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib):
the same source prints ``0,0,0`` at -O0 and -O1, deterministic across
runs; the JVM must print byte-identical bytes at both levels.

The JVM launch here uses direct ``java`` (the H1 precedent,
tests/e2e/test_h1_hello_io.py): the sandboxed driver path needs a host
route where the outer SDK sandbox permits ``sandbox-exec``. Toolchain
setup mirrors test_stableptrcell_exec (verified jsonschema closure;
honest offline frontend reuse, freshness heuristic only, never an
identity claim).
"""

from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))

sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "primops"))
import ghc_jvm  # noqa: E402
import procgroup  # noqa: E402
from test_stableptrcell_exec import JSONSCHEMA_CLOSURE  # noqa: E402

FIXTURE = ROOT / "tests" / "primops" / "fixtures" / "mythreadid" / "Main.hs"
ENTRY = "Main.probeAction"
WANT = b"0,0,0\n"
TIMEOUT = 120

RTS_JAR = ghc_jvm.RTS_JAR
BCPROV_JAR = ghc_jvm.BCPROV_JAR


def _tool(name: str) -> str:
    exe = shutil.which(name)
    if exe is None:
        raise AssertionError(f"required tool missing from PATH: {name}")
    return exe


def _ensure_jsonschema_closure() -> None:
    missing = [p for p in JSONSCHEMA_CLOSURE if not Path(p).is_dir()]
    if missing:
        raise AssertionError(
            "verified jsonschema closure absent from store:\n" + "\n".join(missing)
        )
    prior = os.environ.get("PYTHONPATH", "")
    want = ":".join(JSONSCHEMA_CLOSURE)
    if want not in prior.split(":"):
        os.environ["PYTHONPATH"] = want + (":" + prior if prior else "")


def _ensure_toolchain() -> None:
    r = subprocess.run(
        ["make", "--no-print-directory", "frontend", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )
    if r.returncode == 0:
        return
    first_failure = f"make frontend jvm failed:\n{r.stderr[-4000:]}\n{r.stdout[-2000:]}"
    frontend_bin = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
    if not (frontend_bin.is_file() and os.access(frontend_bin, os.X_OK)):
        raise AssertionError(first_failure + "\nno executable prebuilt frontend to reuse")
    dirty = subprocess.run(
        ["git", "status", "--porcelain", "--", "frontend"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=60,
    )
    if dirty.returncode != 0 or dirty.stdout.strip():
        raise AssertionError(
            first_failure + "\nfrontend/ tree dirty or uninspectable; refusing reuse"
        )
    last = subprocess.run(
        ["git", "log", "-1", "--format=%H %ct", "--", "frontend"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=60,
    )
    if last.returncode != 0:
        raise AssertionError(first_failure + "\nfrontend history uninspectable; refusing reuse")
    commit, _, ctime = last.stdout.strip().partition(" ")
    if not commit or not ctime.isdigit():
        raise AssertionError(first_failure + "\nfrontend history unparseable; refusing reuse")
    mtime = int(frontend_bin.stat().st_mtime)
    if mtime < int(ctime):
        raise AssertionError(
            first_failure
            + f"\nprebuilt frontend older than last frontend commit {commit}; refusing reuse"
        )
    r2 = subprocess.run(
        ["make", "--no-print-directory", "jvm"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=900,
    )
    if r2.returncode != 0:
        raise AssertionError(
            first_failure
            + f"\nmake jvm fallback also failed:\n{r2.stderr[-4000:]}\n{r2.stdout[-2000:]}"
        )
    print(
        "OFFLINE-TOOLCHAIN: reusing prebuilt frontend "
        f"{frontend_bin} (mtime {mtime}, last frontend commit {commit}); "
        "jvm modules rebuilt from current sources via make jvm fallback; "
        "original failure preserved above."
    )
    print(first_failure)


def _build_and_run(level: str) -> bytes:
    work = Path(tempfile.mkdtemp(prefix="mtid-io-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry=ENTRY,
            opt=level,
            io=True,
            modules=[str(FIXTURE)],
            timeout=300,
            initial_unique=None,
            unique_increment=None,
            steps=None,
        )
        rc = ghc_jvm.build(ns)
        if rc != 0:
            raise AssertionError(f"ghc_jvm build {level} failed with status {rc}")
        docs = sorted((out / "jstg").glob("*.jstg.json"))
        blob = "".join(p.read_text(encoding="utf-8") for p in docs)
        for primop in ("myThreadId#", "threadStatus#"):
            if blob.count(primop) < 2:
                raise AssertionError(
                    f"{primop} occurs {blob.count(primop)}x in {level} JSTG (want 2 calls)"
                )
        java = _tool("java")
        cp = os.pathsep.join((str(RTS_JAR), str(BCPROV_JAR)))
        run = procgroup.run(
            [java, "-Xverify:all", "-XX:-UsePerfData", "-Xmx1g",
             "-cp", cp, "ghcjvm.rts.Main", "--io",
             str(out / "program.jar"), ENTRY],
            capture_output=True,
            timeout=TIMEOUT,
        )
        if run.returncode != 0:
            err = run.stderr
            tail = err[-4000:] if isinstance(err, str) else err[-4000:].decode("utf-8", "replace")
            raise AssertionError(f"JVM {level} exit {run.returncode}: {tail}")
        return run.stdout if isinstance(run.stdout, bytes) else run.stdout.encode("ascii")
    finally:
        shutil.rmtree(work, ignore_errors=True)


class MyThreadIdIo(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jsonschema_closure()
        _ensure_toolchain()

    def test_O0_prints_pinned_bytes(self) -> None:
        self.assertEqual(_build_and_run("-O0"), WANT)

    def test_O1_prints_pinned_bytes(self) -> None:
        self.assertEqual(_build_and_run("-O1"), WANT)


if __name__ == "__main__":
    unittest.main()
