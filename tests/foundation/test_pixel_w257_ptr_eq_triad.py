#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w257-03 ClosurePtrOps RTS legs (job-1692 fallout).

Live P0 (Pixel ``temurin-jar`` sweep, ``job-1692``): 29 programs died at
link time with the ``refused ... primcall operation aToWordzh`` needle.
``GHC.Internal.Heap.Closures`` needs four pointer-view primops —
``aToWord#`` (``(lifted) -> [word]``), ``reallyUnsafePtrEqualityUpToTag#``
(``(lifted, lifted) -> [int]``), ``addrToWord#`` and ``wordToAddr#`` — and
the RTS owned no leg for them, so admission refused them at link.

This slice creates ``ghcjvm.rts.ClosurePtrOps``: a deterministic
identity-hash/handle-table-backed ``aToWord`` (same live object answers
the same word, distinct live objects answer distinct words, never ``0``),
a ``reallyUnsafePtrEqualityUpToTag`` delegating to the single
``HeapClosureOps.pointerEqualityUpToTag`` semantics (plain ``==``; the JVM
has no GC tag bits to mask), and bounded ``Addr`` conversion helpers
(PURE/NATIVE words only; MANAGED/STATIC refuse; ``wordToAddr`` mints PURE
tokens only). INV-HEAP-005 holds: the table is private and weak-keyed and
there is deliberately NO ``Word -> Object`` inverse.

* regression: the ``aToWordzh``/``UpToTag``/``addrToWord``/``wordToAddr``
  legs exist with their exact public surface, no resurrection API leaks a
  referent, and the full RTS tree (including the new leg) compiles clean
  under ``javac --release 25 -Xlint:all -Werror`` — the missing-leg link
  refusal cannot recur.
* positive (+): a live Java probe exercises determinism (repeat calls,
  ``System.gc`` stability), uniqueness across equal-valued closures and
  thunks, ``==`` semantics with null discipline, PURE round-trips
  (``wordToAddr``/``addrToWord``, ``0`` <-> ``nullAddr``), and every
  ``Fiber`` entry (``RETURN`` + result register). The probe thunks carry
  exploding ``Code`` so any enter is a loud failure, never a silent pass.
* negative (-): null, ``String``/``Long``/``Addr`` carriers, MANAGED and
  STATIC addresses, and non-``Addr`` carriers refuse deterministically
  with the ``REFUSED`` needle (raw) or ``FAULT`` (``Fiber`` entries).

Portability: the probes compile scratch sources (tempdir, never
committed) with ``javac -Xlint:all -Werror`` and run on the build JVM
with no network. Toolchain order is fixed: a working ``JAVA_HOME`` pair
first, then ``shutil.which`` ``javac``/``java``, then matching Nix-store
Temurin 25 binaries, and only then a single ``nix develop --offline``
prefix — a test inside an active Nix shell never spawns a nested ``nix``
evaluation. The full-tree ``javac`` holds
``/tmp/jvm-ghc-local-build.lock`` via ``fcntl.flock`` (one heavy build at
a time). BouncyCastle comes from the pinned Nix-store jar (needed only
for the pre-existing ``FingerprintMd5`` unit). No Haskell compilation is
involved.
"""

from __future__ import annotations

import fcntl
import glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
OPS = RTS_SRC / "ClosurePtrOps.java"
LOCK_PATH = Path("/tmp/jvm-ghc-local-build.lock")

_JDK: tuple[list[str], list[str], str] | None | bool = None

PROBE_JAVA = """\
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ClosurePtrOps;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Thunk;

public final class W257Probe {
  static final class BoomCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("probe thunk was entered");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  static void check(boolean cond, String msg) {
    if (!cond) {
      throw new AssertionError(msg);
    }
  }

  static void expectRefused(Runnable r, String needle, String label) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"),
          label + ": refusal lacks REFUSED needle: " + e.getMessage());
      check(e.getMessage().contains(needle),
          label + ": wrong needle, want " + needle + ", got: " + e.getMessage());
      return;
    }
    throw new AssertionError(label + ": expected REFUSED, returned normally");
  }

  static Info ci() {
    return Info.constructor(null, 1, new byte[0]);
  }

  static Thunk freshThunk() {
    return new Thunk(Info.thunk(new BoomCode(), 0, "probe.thunk"));
  }

  static void positive() {
    Con a = new Con.C0(ci());
    Con b = new Con.C0(ci());
    Thunk t = freshThunk();
    Thunk t2 = freshThunk();

    long wa = ClosurePtrOps.aToWord(a);
    check(wa == ClosurePtrOps.aToWord(a), "aToWord not stable across calls");
    check(wa != 0L, "aToWord must never answer reserved 0");
    long wb = ClosurePtrOps.aToWord(b);
    check(wb != wa, "distinct equal-valued closures share a word");
    check(wb == ClosurePtrOps.aToWord(b), "aToWord(b) not stable");
    long wt = ClosurePtrOps.aToWord(t);
    check(wt != wa && wt != wb, "thunk word collides");
    System.gc();
    check(ClosurePtrOps.aToWord(a) == wa, "word not stable across gc");
    check(ClosurePtrOps.aToWord(t) == wt, "thunk word not stable across gc");

    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, a) == 1, "self != 1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, b) == 0, "distinct == 1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(t, t) == 1, "thunk self != 1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(t, t2) == 0, "distinct thunks == 1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, t) == 0, "cross == 1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(null, null) == 1, "null,null != 1");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(a, null) == 0, "a,null != 0");

    Addr p = Addr.pure(0x1234L);
    check(ClosurePtrOps.addrToWord(p) == 0x1234L, "pure token roundtrip");
    check(ClosurePtrOps.addrToWord(Addr.nullAddr()) == 0L, "nullAddr != 0");
    Addr back = ClosurePtrOps.wordToAddr(0x1234L);
    check(back.profile() == Addr.Profile.PURE, "wordToAddr not PURE");
    check(ClosurePtrOps.addrToWord(back) == 0x1234L, "word->addr->word");
    check(ClosurePtrOps.wordToAddr(0L) == Addr.nullAddr(), "wordToAddr(0) not nullAddr");
    check(ClosurePtrOps.wordToAddr(-1L).profile() == Addr.Profile.PURE, "wordToAddr(-1)");

    Fiber f = new Fiber(1_000_000L, 1024, false);
    check(ClosurePtrOps.aToWordzh(f, a) == Abi.RETURN, "aToWordzh status");
    check(f.w[0] == wa, "aToWordzh register");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(f, a, b) == Abi.RETURN, "eq status");
    check(f.w[0] == 0L, "eq register");
    check(ClosurePtrOps.reallyUnsafePtrEqualityUpToTag(f, a, a) == Abi.RETURN
        && f.w[0] == 1L, "eq self");
    check(ClosurePtrOps.addrToWord(f, p) == Abi.RETURN && f.w[0] == 0x1234L, "addrToWord entry");
    Fiber g = new Fiber(1_000_000L, 1024, false);
    check(ClosurePtrOps.wordToAddr(g, 7L) == Abi.RETURN, "wordToAddr status");
    check(g.r[0] instanceof Addr, "wordToAddr register");
    check(ClosurePtrOps.addrToWord((Addr) g.r[0]) == 7L, "wordToAddr payload");
    System.out.println("W257-PROBE-POS-OK");
  }

  static void negative() {
    Con a = new Con.C0(ci());
    expectRefused(() -> ClosurePtrOps.aToWord(null), "aToWord#", "aToWord(null)");
    expectRefused(() -> ClosurePtrOps.aToWord("nope"), "aToWord#", "aToWord(String)");
    expectRefused(() -> ClosurePtrOps.aToWord(Long.valueOf(1L)), "aToWord#", "aToWord(Long)");
    expectRefused(() -> ClosurePtrOps.aToWord(Addr.pure(1L)), "aToWord#", "aToWord(Addr)");
    expectRefused(() -> ClosurePtrOps.addrToWord(null), "addrToWord#", "addrToWord(null)");
    expectRefused(() -> ClosurePtrOps.addrToWord(Addr.managedAddr(a)), "addrToWord#",
        "addrToWord(MANAGED)");
    expectRefused(() -> ClosurePtrOps.addrToWord(Addr.staticBytes(new byte[] {1})),
        "addrToWord#", "addrToWord(STATIC)");

    Fiber h = new Fiber(1_000_000L, 1024, false);
    check(ClosurePtrOps.aToWordzh(h, null) == Abi.FAULT, "aToWordzh(null) not FAULT");
    check(ClosurePtrOps.aToWordzh(h, "nope") == Abi.FAULT, "aToWordzh(String) not FAULT");
    check(ClosurePtrOps.addrToWord(h, "nope") == Abi.FAULT, "addrToWord(String) not FAULT");
    check(ClosurePtrOps.addrToWord(h, null) == Abi.FAULT, "addrToWord(null) not FAULT");
    check(ClosurePtrOps.addrToWord(h, Addr.managedAddr(a)) == Abi.FAULT, "addrToWord(MANAGED)");
    check(ClosurePtrOps.addrToWord(h, Addr.staticBytes(new byte[] {1})) == Abi.FAULT,
        "addrToWord(STATIC)");
    check(h.faultMessage() != null && h.faultMessage().contains("REFUSED"), "fault needle");
    System.out.println("W257-PROBE-NEG-OK");
  }

  public static void main(String[] argv) {
    if (argv.length == 1 && argv[0].equals("pos")) {
      positive();
      return;
    }
    if (argv.length == 1 && argv[0].equals("neg")) {
      negative();
      return;
    }
    throw new IllegalArgumentException("want pos|neg");
  }
}
"""


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY", "AUTH")
    env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _safe_isfile(path: str | Path) -> bool:
    """Fail-closed existence probe (stays green under stat denial)."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


def _runnable(cmd: list[str]) -> bool:
    try:
        proc = subprocess.run(
            cmd, env=_env(), stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            timeout=120, check=False)
    except OSError:
        return False
    return proc.returncode == 0


def _jdk() -> tuple[list[str], list[str], str]:
    """Verified (javac prefix, java prefix, bcprov jar), or raise SkipTest.

    Toolchain order is fixed so a test inside an active Nix shell never
    spawns a nested ``nix`` evaluation: working ``JAVA_HOME`` first, then
    ``shutil.which`` binaries, then Nix-store Temurin 25 binaries, and only
    then a single ``nix develop --offline`` prefix.
    """
    global _JDK
    if isinstance(_JDK, tuple):
        return _JDK
    if _JDK is not None:
        raise unittest.SkipTest("no JDK available")
    pairs: list[tuple[list[str], list[str]]] = []
    home = os.environ.get("JAVA_HOME", "")
    if home:
        pairs.append(([str(Path(home) / "bin" / "javac")],
                      [str(Path(home) / "bin" / "java")]))
    if shutil.which("javac") and shutil.which("java"):
        pairs.append(([str(shutil.which("javac"))], [str(shutil.which("java"))]))
    try:
        stores = sorted(glob.glob("/nix/store/*-temurin-bin-25*/bin/java"))
    except OSError:
        stores = []
    for java in stores:
        if _safe_isfile(java):
            parent = str(Path(java).parent)
            pairs.append(([str(Path(parent) / "javac")], [java]))
    bcprov = ""
    try:
        cands = sorted(glob.glob("/nix/store/*-bcprov-jdk18on-*.jar"))
    except OSError:
        cands = []
    for cand in cands:
        if _safe_isfile(cand) and not cand.endswith(".drv"):
            bcprov = cand
            break
    if not bcprov:
        raise unittest.SkipTest("no pinned bcprov jar in the Nix store")
    for javac, java in pairs:
        if _runnable([*javac, "-version"]) and _runnable([*java, "-version"]):
            _JDK = (javac, java, bcprov)
            return _JDK
    if shutil.which("nix"):
        javac = ["nix", "develop", "--offline", "--command", "javac"]
        java = ["nix", "develop", "--offline", "--command", "java"]
        if _runnable([*javac, "-version"]) and _runnable([*java, "-version"]):
            _JDK = (javac, java, bcprov)
            return _JDK
    _JDK = False
    raise unittest.SkipTest("no runnable JDK (need Temurin 25 javac+java)")


def _locked_build(argv: list[str]) -> subprocess.CompletedProcess[str]:
    """Run one heavy javac holding the single-build lock (fail closed)."""
    LOCK_PATH.parent.mkdir(parents=True, exist_ok=True)
    with open(LOCK_PATH, "w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        try:
            return subprocess.run(
                argv, cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=600, check=False)
        finally:
            fcntl.flock(lock, fcntl.LOCK_UN)


class ClosurePtrOpsSurfaceTest(unittest.TestCase):
    """Regression: the job-1692 legs exist, exactly, with no leak."""

    def test_leg_file_and_markers(self) -> None:
        """The leg landed with all four primop entries."""
        self.assertTrue(OPS.is_file(), "ClosurePtrOps.java missing")
        src = OPS.read_text(encoding="utf-8")
        for marker in ("aToWordzh", "reallyUnsafePtrEqualityUpToTag",
                       "addrToWord", "wordToAddr", "INV-HEAP-005"):
            self.assertIn(marker, src, marker)

    def test_exact_public_surface(self) -> None:
        """Exactly the eight intended entries: four raw, four Fiber."""
        src = OPS.read_text(encoding="utf-8")
        sigs = re.findall(r"public static \S+ \w+\([^)]*\)", src)
        norm = sorted(re.sub(r"\s+", " ", s) for s in sigs)
        self.assertEqual(
            norm,
            sorted([
                "public static long aToWord(Object closure)",
                "public static int reallyUnsafePtrEqualityUpToTag(Object a, Object b)",
                "public static long addrToWord(Addr addr)",
                "public static Addr wordToAddr(long word)",
                "public static int aToWordzh(Fiber f, Object closure)",
                ("public static int reallyUnsafePtrEqualityUpToTag"
                 "(Fiber f, Object a, Object b)"),
                "public static int addrToWord(Fiber f, Object carrier)",
                "public static int wordToAddr(Fiber f, long word)",
            ]))

    def test_no_word_to_object_resurrection(self) -> None:
        """No ``Word -> Object`` inverse exists; the table is private+weak."""
        src = OPS.read_text(encoding="utf-8")
        for leaked in ("fromWord", "toObject", "wordToClosure", "objectForWord",
                       "lookupWord", "derefWord"):
            self.assertNotIn(leaked, src, leaked)
        self.assertIn("private static final Map<HandleKey, Long> TABLE", src)
        self.assertIn("extends WeakReference<Object>", src)
        self.assertNotIn("public static Object", src)
        self.assertIn("HeapClosureOps.pointerEqualityUpToTag", src)


class ClosurePtrOpsLiveTest(unittest.TestCase):
    """Live (+/-) probe: compiled RTS leg plus scratch probe, strict flags."""

    @classmethod
    def setUpClass(cls) -> None:
        javac, java, bcprov = _jdk()
        cls._java = java
        tmp = tempfile.TemporaryDirectory(prefix="w257-ptr-eq-")
        cls._tmp = tmp
        cls.addClassCleanup(tmp.cleanup)
        tmpdir = Path(tmp.name)
        rts_out = tmpdir / "rts-classes"
        rts_out.mkdir()
        sources = sorted(RTS_SRC.glob("*.java"))
        assert sources, "no RTS sources"
        build = _locked_build(
            [*javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", bcprov, "-d", str(rts_out),
             *(str(s) for s in sources)])
        if build.returncode != 0:
            raise AssertionError("RTS javac failed: %s" % build.stderr[-3000:])
        probe_src = tmpdir / "W257Probe.java"
        probe_src.write_text(PROBE_JAVA, encoding="utf-8")
        probe_out = tmpdir / "probe-classes"
        probe_out.mkdir()
        build = _locked_build(
            [*javac, "--release", "25", "-Xlint:all", "-Werror",
             "-cp", str(rts_out) + os.pathsep + bcprov,
             "-d", str(probe_out), str(probe_src)])
        if build.returncode != 0:
            raise AssertionError("probe javac failed: %s" % build.stderr[-3000:])
        cls._cp = (str(probe_out) + os.pathsep + str(rts_out)
                   + os.pathsep + bcprov)

    def _run_probe(self, mode: str, needle: str) -> None:
        proc = subprocess.run(
            [*self._java, "-Xmx512m", "-cp", self._cp, "W257Probe", mode],
            cwd=str(ROOT), env=_env(), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=300, check=False)
        self.assertEqual(proc.returncode, 0,
                         "probe %s failed: %s%s" % (mode, proc.stderr[-2000:],
                                                    proc.stdout[-1000:]))
        self.assertIn(needle, proc.stdout)

    def test_positive_ptr_ops(self) -> None:
        """(+) determinism, uniqueness, == semantics, round-trips, entries."""
        self._run_probe("pos", "W257-PROBE-POS-OK")

    def test_negative_refusals(self) -> None:
        """(-) corrupt/out-of-contract inputs refuse closed, never throw."""
        self._run_probe("neg", "W257-PROBE-NEG-OK")


if __name__ == "__main__":
    unittest.main()
