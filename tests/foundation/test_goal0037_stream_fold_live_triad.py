#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Counted stream under a strict fold: live triad.

Regression: -O1 ``foldl' (+) 0 [mix w | w <- 0:maxBound:minBound:gen]`` with
``gen = take n (drop 1 (iterate nextWord seed))`` (the ``word-bitops`` kernel)
reaches a recursive producer allocating a cons cell plus paired updatable
next/tail thunks per element (pre-fusion ``Main.lifted`` producer closure).
The draft stream-fold fusion merges producer+single-use strict consumer into
a counted loop carrying ``(count, cur)``: it may allocate the per-step
next-value thunk but never a cons cell. There is no ``main*`` method: the
backend emits ``Code.run(int, Fiber)`` whose tableswitch dispatches to
``b<number>`` wrappers, each calling its ``b<number>$direct``. Discriminator
is the direct-invoke graph from ``run`` -- instruction lines only, methods
and edges keyed by (name, descriptor), never AST/binder or ``b`` labels:
producer = reachable ``new Con$R2`` plus a thunk allocation (``new
Thunk[...]`` or a ``Thunk.of*`` factory); fused loop = reachable thunk
allocation, no ``Con$R2``, with a tail-entry shape (direct self-call, or
``pushContinuation`` + ``enterForCaseReturn``). Reachability claims only
direct invokes from ``run``; thunk-info/continuation entries are not direct
edges and are not claimed. Positive requires producer absent AND a fused
loop reachable (no vacuous pass when the kernel disappears). Fails pre-fix
(corpus+minimal).

Positive (+): corpus-shaped minimal fixture vs Python Word64 oracle and
native GHC, Temurin+GraalVM 25, ``-Xverify:all``, counts/seeds incl.
0/negative/extremum. Negative (-): multi-use shared producer and a paired
thunk under ``let`` (both pair components force the shared stream) keep
sharing -- the law is single-use, duplicating would recompute shared
updatable thunks; a spine-only consumer over a bottom seed never forces
elements, and ``take 0`` over bottom step/seed short-circuits to empty.
Sharing/laziness are semantic preconditions, not budget declines.
"""
import os, re, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

ROOT = Path(__file__).resolve().parents[2]
SUITE = ROOT / "benchmarks/suite/tier2/word-bitops/Main.hs"
HARNESS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"
MASK64 = 2**64 - 1
PREFIX = 64 + 0xFF + 0xFFFF  # mixWord maxBound; mixWord 0 = mixWord minBound = 0
NEW_CONS = re.compile(r"new\s+#\d+\s+// class ghcjvm/rts/Con\$R2\b")
NEW_THUNK = re.compile(r"new\s+#\d+\s+// class ghcjvm/rts/Thunk(?:\$[A-Za-z0-9_]+)?\b")
THUNK_FACT = re.compile(r"// (?:Interface)?Method ghcjvm/rts/Thunk\.of[A-Za-z0-9]*:")
ENTER_TAIL = re.compile(r"// (?:Interface)?Method ghcjvm/rts/Thunk\.enterForCaseReturn:")
PUSH_CONT = re.compile(r"// (?:Interface)?Method ghcjvm/rts/Fiber\.pushContinuation:")
# Same-class invokes appear bare (`// Method b12:(...)I`) or qualified.
INVOKE_SAME = re.compile(r'// (?:Interface)?Method (?:hs/main/Main\.)?"?([A-Za-z0-9_$]+)"?:([^\s]+)')
INVOKE_DYN = re.compile(r'InvokeDynamic #[0-9]+:(?:[\w$]+\.)?"?([A-Za-z0-9_$]+)"?:([^\s]+)')

HEAD = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.Bits (popCount)
import Data.Word (Word16, Word64, Word8)
import qualified Data.List as List
import System.Environment (getArgs)
nextWord :: Word64 -> Word64
nextWord x = 6364136223846793005 * x + 1442695040888963407
mixWord :: Word64 -> Int
mixWord w = popCount w + fromIntegral (fromIntegral w :: Word8) + fromIntegral (fromIntegral w :: Word16)
"""
POS_SRC = HEAD + """{-# NOINLINE streamKernel #-}
streamKernel :: Int -> Word64 -> Int
streamKernel count seed =
  List.foldl' (+) 0 [mixWord w | w <- xs]
  where
    gen = take count (drop 1 (iterate nextWord seed))
    xs = 0 : maxBound : minBound : gen
main :: IO ()
main = do
  (cs : ss : _) <- getArgs
  print (streamKernel (read cs) (read ss :: Word64))
"""
NEG_SRC = HEAD + """spineCount :: [Word64] -> Int
spineCount [] = 0
spineCount (_ : xs) = 1 + spineCount xs
{-# NOINLINE sharedKernel #-}
sharedKernel :: Int -> Word64 -> Int
sharedKernel count seed =
  let xs = [mixWord w | w <- take count (drop 1 (iterate nextWord seed))]
  in List.foldl' (+) (List.foldl' (+) 0 xs) xs
{-# NOINLINE pairedKernel #-}
pairedKernel :: Int -> Word64 -> Int
pairedKernel count seed =
  let xs = [mixWord w | w <- take count (drop 1 (iterate nextWord seed))]
      both = (List.foldl' (+) 0 xs, List.foldl' (+) 0 xs)
  in uncurry (+) both
{-# NOINLINE lazyKernel #-}
lazyKernel :: Int -> Int
lazyKernel count = spineCount (take count (drop 1 (iterate nextWord (error "poison-seed"))))
main :: IO ()
main = do
  (mode : cs : ss : _) <- getArgs
  case mode of
    "shared" -> print (sharedKernel (read cs) (read ss :: Word64))
    "paired" -> print (pairedKernel (read cs) (read ss :: Word64))
    "lazy0" -> print (spineCount (take (read cs) (iterate (error "poison-step") (error "poison-seed"))))
    _ -> print (lazyKernel (read cs))
"""

def stream_oracle(count, seed):
    acc, cur = 0, seed
    for _ in range(max(count, 0)):
        cur = (6364136223846793005 * cur + 1442695040888963407) & MASK64
        acc += bin(cur).count("1") + (cur & 0xFF) + (cur & 0xFFFF)
    return acc

def pos_oracle(count, seed):
    return f"{PREFIX + stream_oracle(count, seed)}\n".encode()

def _javap_graph(text):
    """(producers, fused) (name, descriptor) keys reachable by direct invokes
    from ``run`` in ``javap -c -p -s`` text. No label values are assumed."""
    methods, cur, pending = {}, None, None
    for raw in text.splitlines():
        ln = raw.strip()
        if ln.startswith("descriptor:") and pending is not None:
            cur = (pending, ln.split(":", 1)[1].strip())
            methods.setdefault(cur, []); pending = None
        elif ln.endswith(";") and "(" in ln and not ln.startswith(
                ("//", "descriptor:", "flags:", "Code:", "stack=")) \
                and not re.match(r"\d+:", ln):
            pending, cur = ln.split("(", 1)[0].split()[-1].strip('"'), None
        elif cur is not None and re.match(r"\d+:", ln):
            methods[cur].append(ln)
    if not methods: raise AssertionError("no javap methods parsed")
    keys = set(methods)
    targets = {}
    for k, ls in methods.items():
        body = "\n".join(ls)
        targets[k] = {t for t in set(INVOKE_SAME.findall(body)) | set(INVOKE_DYN.findall(body))
                      if t in keys}
    seen, stack = set(), [k for k in methods if k[0] == "run"]
    if not stack: raise AssertionError("no run root parsed from javap")
    while stack:
        n = stack.pop()
        if n in seen: continue
        seen.add(n); stack.extend(targets.get(n, ()))
    producers, fused = [], []
    for k in seen:
        body = "\n".join(methods[k])
        cons = NEW_CONS.search(body) is not None
        thunk = NEW_THUNK.search(body) is not None or THUNK_FACT.search(body) is not None
        if cons and thunk:
            producers.append(k)
        elif thunk and (k in targets[k]
                        or (ENTER_TAIL.search(body) and PUSH_CONT.search(body))):
            fused.append(k)
    return sorted(producers), sorted(fused)

class StreamFoldLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms, cls._built = (temurin, graal), {}
    def _compile(self, name, files):
        if name in self._built: return self._built[name]
        land = self.workdir(name)
        for src, dst in files:
            data = Path(src).read_bytes() if isinstance(src, Path) else src.encode()
            (land / dst).write_bytes(data)
        names = [d for _, d in files]
        self.compile(self.ghc, ["-O1", "--make", "--target=jvm", "--rts-abi=production",
            "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
            "-o", "app.jar", *names], "app.jar", land)
        native = land / "native_app"
        c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), *names],
                           cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(c.returncode, 0, c.stderr[-2000:])
        return self._built.setdefault(name, (land / "app.jar", land, native))
    def _check(self, built, rows):  # rows: (argv, want_stdout_bytes)
        jar, _land, native = built
        for argv, wantb in rows:
            want = (0, wantb, b"")
            for java in self.vms:
                r = self.run_program([str(java), "-Xverify:all", "-Xmx256m",
                    "--enable-native-access=ALL-UNNAMED", f"-Djava.io.tmpdir={self.cwd}",
                    "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", str(jar), *argv])
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self.run_program([str(native), *argv])
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")
    def _graph(self, built):
        jar, land, _n = built
        clsdir = land / "cls"
        (clsdir / "hs/main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs/main/Main.class").write_bytes(z.read("hs/main/Main.class"))
        r = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        return _javap_graph(r.stdout.decode())
    def _producers(self, built):
        return self._graph(built)[0]
    def test_regression_corpus_and_minimal_producer_eliminated(self):
        built = [("corpus", self._compile("suite", [(HARNESS, "BenchmarkHarness.hs"), (SUITE, "Main.hs")])),
                 ("minimal", self._compile("pos", [(POS_SRC, "Main.hs")]))]
        for tag, b in built:
            producers, fused = self._graph(b)
            self.assertEqual(producers, [], f"{tag} producer remains")
            self.assertTrue(fused, f"{tag} stream loop not reachable")
    def test_positive_stream_fold_boundaries(self):
        cases = [(0, 0), (1, 0), (2, 1), (5, 12345), (1000, 7), (-3, 9),
                 (3, MASK64), (17, 2**63)]
        rows = [((str(c), str(s)), pos_oracle(c, s)) for c, s in cases]
        self._check(self._compile("pos", [(POS_SRC, "Main.hs")]), rows)
    def test_negative_cases_keep_producer(self):
        neg = self._compile("neg", [(NEG_SRC, "Main.hs")])
        self.assertTrue(self._producers(neg), "negative producers must stay reachable")
        rows = [(("shared", str(c), str(s)), f"{2 * stream_oracle(c, s)}\n".encode())
                for c, s in [(0, 0), (1, 5), (4, 99), (50, MASK64)]]
        rows += [(("paired", str(c), str(s)), f"{2 * stream_oracle(c, s)}\n".encode())
                 for c, s in [(0, 0), (3, 7), (40, MASK64)]]
        rows += [(("lazy", str(c), "0"), f"{max(c, 0)}\n".encode()) for c in (0, 1, 5, 40)]
        rows += [(("lazy0", str(c), "0"), b"0\n") for c in (0, -2)]
        self._check(neg, rows)
if __name__ == "__main__": unittest.main()
