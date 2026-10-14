# SPDX-License-Identifier: Apache-2.0
"""L-STABLEPTR execution: 12 StablePtr cell primops, native/JVM value equivalence.

Builds ``fixtures/stableptrcell/StablePtrCellEntry.hs`` (+ Slice) through
the real pipeline (frontend -> jstg2 -> compiler -> jar) at -O0 and -O1
and launches ``StablePtrCellEntry.entry`` for arms 0-18 per level. Each
arm folds deRef'd payload Ints and eqStablePtr# results into one Int#;
raw StablePtr words/ids are never observed (they differ across legs by
construction). All 12 primops are verified present in the emitted JSTG
at both levels, so the test cannot pass vacuously if GHC ever drops a
call (the O1 offaddr-index pin: index addresses derive from post-write
freeze + byteArrayContents#, never self-subtraction, which O1 folds).

Native oracle (pinned GHC 9.14 rev 2c2ebfa8, binary SHA256
4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483,
libiconv -L/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib):
StablePtrCellNativeMain prints identical arms at -O0 and -O1; the JVM
must print byte-identical lines at both levels (4-way equivalence).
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

# Verified six-package jsonschema closure for the pinned python3.12.14
# (/tmp/ROOT-MUSE-JSONSCHEMA-W5-SETUP-20261014.txt): the jstg2 validator
# child inherits this process env, so the test installs the exact
# declared store paths (fail closed if any entry is absent).
JSONSCHEMA_CLOSURE = [
    "/nix/store/cxjfmi5ml9zlrci0f90fdbxa8p0r6xf4-python3.12-jsonschema-4.26.0/lib/python3.12/site-packages",
    "/nix/store/f5x1f5zvd72nqwv7ckq2b5y7mrjh3jy3-python3.12-jsonschema-specifications-2025.9.1/lib/python3.12/site-packages",
    "/nix/store/9ikkb8byv2dqqmsi8ryyidzdi8cihjra-python3.12-referencing-0.37.0/lib/python3.12/site-packages",
    "/nix/store/bqa5ina8a9hz4nh7ayqhxzazf2gakyi5-python3.12-rpds-py-2026.6.3/lib/python3.12/site-packages",
    "/nix/store/7fis320wx39c1k4f7qwablaqs7hhfk3b-python3.12-attrs-26.1.0/lib/python3.12/site-packages",
    "/nix/store/ygajyx3v02ysdfdavfajy9chqimmnqkx-python3.12-typing-extensions-4.16.0/lib/python3.12/site-packages",
]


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

sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

FIXTURES = Path(__file__).resolve().parent / "fixtures" / "stableptrcell"
ENTRY = "StablePtrCellEntry.entry"

WANT = {
    0: "82\n",
    1: "0\n",
    2: "-14\n",
    3: "15\n",
    4: "19\n",
    5: "7\n",
    6: "23\n",
    7: "11\n",
    8: "-7\n",
    9: "27\n",
    10: "35\n",
    11: "5\n",
    12: "6\n",
    13: "1\n",
    14: "124\n",
    15: "101\n",
    16: "13\n",
    17: "17\n",
    18: "987654321\n",
}

PRIMOPS = [
    "indexStablePtrArray#",
    "readStablePtrArray#",
    "writeStablePtrArray#",
    "indexWord8ArrayAsStablePtr#",
    "readWord8ArrayAsStablePtr#",
    "writeWord8ArrayAsStablePtr#",
    "indexStablePtrOffAddr#",
    "readStablePtrOffAddr#",
    "writeStablePtrOffAddr#",
    "indexWord8OffAddrAsStablePtr#",
    "readWord8OffAddrAsStablePtr#",
    "writeWord8OffAddrAsStablePtr#",
]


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
    # Honest offline path: `make frontend` has no fallback and shells
    # straight to nix. When nix is unreachable the prebuilt frontend
    # binary may be reused ONLY if it exists, executes, the frontend/
    # tree is clean, and no frontend commit postdates the binary; the
    # JVM modules are always rebuilt from current sources via the
    # sanctioned `make jvm` fallback (host javac, NOT-QUALIFIED marked).
    # Anything else fails closed with the original packaging failure.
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


def _launch(jar: Path, arg: str) -> tuple[int, str, str]:
    record = ghc_jvm.launch(
        [ghc_jvm.RTS_JAR],
        "ghcjvm.rts.Main",
        [],
        [str(jar), ENTRY, arg],
        [jar],
        timeout=120,
        cpu_seconds=240,
    )
    if record.ended is not None:
        raise AssertionError(f"JVM run ended by the {record.ended}")
    err = record.stderr.decode("utf-8", "replace") if record.stderr else ""
    outs = record.stdout.decode("utf-8", "replace") if record.stdout else ""
    if isinstance(outs, bytes):
        outs = outs.decode("utf-8", "replace")
    return record.status, outs, err


def _build_and_run(level: str) -> dict[int, tuple[int, str, str]]:
    work = Path(tempfile.mkdtemp(prefix="spc-exec-"))
    try:
        out = work / "out"
        out.mkdir()
        ns = argparse.Namespace(
            out=str(out),
            entry=ENTRY,
            opt=level,
            modules=[
                str(FIXTURES / "StablePtrCellEntry.hs"),
                str(FIXTURES / "StablePtrCellSlice.hs"),
            ],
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
        for primop in PRIMOPS:
            if primop not in blob:
                raise AssertionError(
                    f"{primop} eliminated from {level} JSTG; test would be vacuous"
                )
        jar = out / "program.jar"
        return {arm: _launch(jar, str(arm)) for arm in sorted(WANT)}
    finally:
        shutil.rmtree(work, ignore_errors=True)


class StablePtrCellExec(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure_jsonschema_closure()
        _ensure_toolchain()

    def _check_level(self, level: str) -> None:
        results = _build_and_run(level)
        for arm, want in sorted(WANT.items()):
            status, outs, err = results[arm]
            self.assertEqual(status, 0, f"arm {arm}: stdout={outs!r} stderr={err[-2000:]}")
            self.assertEqual(outs, want, f"arm {arm} at {level}: stdout={outs!r}")

    def test_O0_entry_values(self) -> None:
        self._check_level("-O0")

    def test_O1_entry_values(self) -> None:
        self._check_level("-O1")


if __name__ == "__main__":
    unittest.main()
