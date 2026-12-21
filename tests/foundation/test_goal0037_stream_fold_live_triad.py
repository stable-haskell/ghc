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
next-value thunk but never a cons cell. The strict-next specialization then
sinks that thunk away on branches where the next value is proven a scalar,
so post-fix the scalar loop allocates no per-step thunk at all (other,
unproved methods may still allocate thunks -- that is not a failure). There
is no ``main*`` method: the backend emits ``Code.run(int, Fiber)`` whose
tableswitch dispatches to ``b<number>`` wrappers, each calling its
``b<number>$direct``. Discriminator is the direct-invoke graph from ``run``
-- instruction lines only, methods and edges keyed by (name, descriptor),
never AST/binder or ``b`` labels: producer = reachable ``new Con$R2`` plus
a thunk allocation (``new Thunk[...]`` or a ``Thunk.of*`` factory). The old
fused leg (reachable thunk allocation with tail-entry shape -- direct
self-call, or ``pushContinuation`` + ``enterForCaseReturn``) is retained as
``_javap_graph`` for compatibility but no longer gates: it passes the
pre-strict graph and fails the post-strict one. Positive now requires,
for both corpus and minimal POS_SRC, all of: no producer; a clean reachable
strict scalar loop (tail-entry, scalar arithmetic, a primitive scalar
descriptor parameter -- ``I``/``J``/``D``/``F`` unboxed count/cur, which
rules out ``(Fiber;)I`` administrative continuation stubs -- allocating
neither thunk nor ``Con$R2``); no scalar-parameter tail-entry loop
allocating a thunk (the per-step-thunk detector); and a reachable step
method doing multiply+add scalar arithmetic (``lmul``/``imul`` and
``ladd``/``iadd``) allocating ``Con$W1`` with neither thunk nor ``Con$R2``.
Loop and step witnesses may be different methods (the count loop
tail-enters a continuation performing the step); the conjunction is over
run-reachable methods. Reachability claims only direct invokes from
``run``; thunk-info/continuation entries are not direct edges and are not
claimed. No vacuous pass when the kernel disappears. Fails pre-fix
(pre-both and pre-strict, corpus+minimal).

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
NEW_W1 = re.compile(r"new\s+#\d+\s+// class ghcjvm/rts/Con\$W1\b")
NEW_THUNK = re.compile(r"new\s+#\d+\s+// class ghcjvm/rts/Thunk(?:\$[A-Za-z0-9_]+)?\b")
THUNK_FACT = re.compile(r"// (?:Interface)?Method ghcjvm/rts/Thunk\.of[A-Za-z0-9]*:")
ENTER_TAIL = re.compile(r"// (?:Interface)?Method ghcjvm/rts/Thunk\.enterForCaseReturn:")
PUSH_CONT = re.compile(r"// (?:Interface)?Method ghcjvm/rts/Fiber\.pushContinuation:")
# Same-class invokes appear bare (`// Method b12:(...)I`) or qualified.
INVOKE_SAME = re.compile(r'// (?:Interface)?Method (?:hs/main/Main\.)?"?([A-Za-z0-9_$]+)"?:([^\s]+)')
INVOKE_DYN = re.compile(r'InvokeDynamic #[0-9]+:(?:[\w$]+\.)?"?([A-Za-z0-9_$]+)"?:([^\s]+)')
ARITH = re.compile(r"\b(ladd|lmul|lsub|ldiv|lrem|lxor|land|lor|"
                   r"iadd|imul|isub|idiv|irem|ixor|iand|ior)\b")
MUL_OPS, ADD_OPS = {"lmul", "imul"}, {"ladd", "iadd"}
SCALAR_PARAMS = frozenset("IJDF")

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

def _reachable(text):
    """(methods, targets, seen): (name, descriptor) keys parsed from
    ``javap -c -p -s`` text and reachable by direct invokes from ``run``.
    No label values are assumed."""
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
    return methods, targets, seen

def _alloc_flags(body):
    cons = NEW_CONS.search(body) is not None
    thunk = NEW_THUNK.search(body) is not None or THUNK_FACT.search(body) is not None
    tail = ENTER_TAIL.search(body) is not None and PUSH_CONT.search(body) is not None
    return cons, thunk, tail

def _javap_graph(text):
    """Legacy (producers, fused): producer = reachable Con$R2+thunk; fused =
    thunk-allocating tail-entry without Con$R2. Kept for the stream-step
    module's ``_producers`` caller; the strict gate is _javap_strict_graph."""
    methods, targets, seen = _reachable(text)
    producers, fused = [], []
    for k in seen:
        cons, thunk, tail = _alloc_flags("\n".join(methods[k]))
        if cons and thunk:
            producers.append(k)
        elif thunk and (tail or k in targets[k]):
            fused.append(k)
    return sorted(producers), sorted(fused)

def _scalar_param(descriptor):
    """True iff the descriptor parameter list carries a primitive scalar
    (``I``/``J``/``D``/``F``); array/object types are skipped whole, so a
    ``(Fiber;)I`` administrative stub does not qualify. Malformed -> False."""
    try:
        inner = descriptor[descriptor.index("(") + 1:descriptor.index(")")]
        i = 0
        while i < len(inner):
            c = inner[i]
            if c == "[":
                while i < len(inner) and inner[i] == "[":
                    i += 1
                i = inner.index(";", i) + 1 if inner[i:i + 1] == "L" else i + 1
            elif c == "L":
                i = inner.index(";", i) + 1
            elif c in SCALAR_PARAMS:
                return True
            else:
                i += 1
    except (ValueError, IndexError):
        return False
    return False

def _javap_strict_graph(text):
    """(producers, clean_scalar, thunk_scalar, steps), each sorted
    (name, descriptor) keys reachable by direct invokes from ``run``:

    * producers: Con$R2 + thunk allocation in one method (unchanged proof).
    * clean_scalar: tail-entry (direct self-call, or pushContinuation +
      enterForCaseReturn) with scalar arithmetic and a scalar descriptor
      parameter, allocating neither thunk nor Con$R2 -- the strict loop.
    * thunk_scalar: same scalar loop shape but allocating a thunk -- the
      per-step thunk that strict-next eliminates. Non-scalar or non-tail
      thunk allocations elsewhere do not appear here.
    * steps: multiply+add scalar arithmetic (an ``*`` step and its ``+``
      increment, not merely a count ``sub``) allocating Con$W1 (the scalar
      rebox) with neither thunk nor Con$R2.
    """
    methods, targets, seen = _reachable(text)
    producers, clean, thunk_scalar, steps = [], [], [], []
    for k in sorted(seen):
        body = "\n".join(methods[k])
        cons, thunk, tail = _alloc_flags(body)
        tail = tail or k in targets[k]
        arith = set(ARITH.findall(body))
        if cons and thunk:
            producers.append(k)
        if tail and arith and not cons and _scalar_param(k[1]):
            (thunk_scalar if thunk else clean).append(k)
        if not cons and not thunk and NEW_W1.search(body) \
                and arith & MUL_OPS and arith & ADD_OPS:
            steps.append(k)
    return sorted(producers), sorted(clean), sorted(thunk_scalar), sorted(steps)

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
    def _javap_text(self, built):
        jar, land, _n = built
        clsdir = land / "cls"
        (clsdir / "hs/main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs/main/Main.class").write_bytes(z.read("hs/main/Main.class"))
        r = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        return r.stdout.decode()
    def _graph(self, built):
        return _javap_graph(self._javap_text(built))
    def _strict_graph(self, built):
        return _javap_strict_graph(self._javap_text(built))
    def _producers(self, built):
        return self._graph(built)[0]
    def test_regression_corpus_and_minimal_producer_eliminated(self):
        built = [("corpus", self._compile("suite", [(HARNESS, "BenchmarkHarness.hs"), (SUITE, "Main.hs")])),
                 ("minimal", self._compile("pos", [(POS_SRC, "Main.hs")]))]
        for tag, b in built:
            producers, clean, thunk_scalar, steps = self._strict_graph(b)
            self.assertEqual(producers, [], f"{tag} producer remains")
            self.assertTrue(clean, f"{tag} strict scalar loop not reachable")
            self.assertEqual(thunk_scalar, [], f"{tag} scalar loop still allocates per-step thunk")
            self.assertTrue(steps, f"{tag} multiply/add Con$W1 step not reachable")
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
        rows += [(("lazy", str(c), "0"), f"{max(c, 0)}\n".encode()) for c in (0, 1, 5, 40, -2)]
        rows += [(("lazy0", str(c), "0"), b"0\n") for c in (0, -2)]
        self._check(neg, rows)
# --- synthetic javap parser triad (no JDK/compiler): the strict classifier's
# verdicts on graph shapes mirroring the saved pre/post-strict javap inputs.
# Behavioral oracle = exact expected (producers, clean, thunk_scalar, steps)
# presence per shape; the thunk-loop case is the regression the legacy
# _javap_graph passes and the strict graph must refuse.

def _sm(name, desc, *insns):
    lines = [f"  public int {name}(x);", f"    descriptor: {desc}", "    Code:"]
    lines += [f"         {i * 10}: {s}" for i, s in enumerate(insns)]
    return "\n".join(lines)

def _sgraph(*ms):
    return "public final class hs.main.Main extends ghcjvm.rts.Code {\n" \
        + "\n\n".join(ms) + "\n}\n"

_RUN_DESC = "(ILghcjvm/rts/Fiber;)I"
_LOOP_DESC = "(Lghcjvm/rts/Fiber;J)I"
_ENTER = "invokevirtual #9 // Method ghcjvm/rts/Fiber.pushContinuation:(Lghcjvm/rts/Info;)V"
_TAIL = "invokestatic #9 // Method ghcjvm/rts/Thunk.enterForCaseReturn:(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
_THUNK = ("invokestatic #4 // Method ghcjvm/rts/Thunk.ofRef1:"
          "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;")
_STEP_DESC = "(Lghcjvm/rts/Fiber;)I"
_STEP = _sm("step", _STEP_DESC, "lload_1", "ldc2_w #2 // long 31l", "lmul", "ladd",
            "new #3 // class ghcjvm/rts/Con$W1")

def _srun(*targets):
    ins = ["iload_1"] + [f"invokevirtual #1 // Method {n}:{d}" for n, d in targets]
    return _sm("run", _RUN_DESC, *ins)

def _sloop(*extra):
    return _sm("loop", _LOOP_DESC, "lload_2", "lsub", *extra, _ENTER, _TAIL)

class StreamFoldStrictParserTriad(unittest.TestCase):
    def _strict_ok(self, text):
        p, c, t, s = _javap_strict_graph(text)
        return (not p and bool(c) and not t and bool(s)), (p, c, t, s)
    def test_positive_clean_scalar_loop_and_step(self):
        # An unrelated non-scalar thunk allocation elsewhere must not fail it.
        other = _sm("other", _STEP_DESC, _THUNK)
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC), ("other", _STEP_DESC)),
                       _sloop(), _STEP, other)
        ok, (p, c, t, s) = self._strict_ok(text)
        self.assertTrue(ok, (p, c, t, s))
        self.assertEqual([k[0] for k in c], ["loop"])
        self.assertEqual([k[0] for k in s], ["step"])
    def test_positive_self_call_loop(self):
        loop = _sm("loop", _LOOP_DESC, "lsub",
                   f"invokevirtual #1 // Method loop:{_LOOP_DESC}")
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC)), loop, _STEP)
        ok, _r = self._strict_ok(text)
        self.assertTrue(ok, _r)
    def test_regression_thunk_scalar_loop_refused(self):
        # Pre-strict shape: legacy fused passes, strict must refuse.
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC)),
                       _sloop(_THUNK), _STEP)
        _p, fused = _javap_graph(text)
        self.assertTrue(fused, "legacy discriminator should pass pre-strict shape")
        ok, (_p, c, t, s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual(c, [])
        self.assertEqual([k[0] for k in t], ["loop"])
        self.assertTrue(s)
    def test_negative_producer_cons_and_thunk(self):
        prod = _sm("prod", _LOOP_DESC, "new #5 // class ghcjvm/rts/Con$R2", _THUNK)
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC), ("prod", _LOOP_DESC)),
                       _sloop(), _STEP, prod)
        ok, (p, _c, _t, _s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual([k[0] for k in p], ["prod"])
    def test_negative_stub_loop_and_lazy_fallback_shapes(self):
        # (Fiber;)I administrative stubs and a boxed (Object) lazy loop carry
        # no primitive scalar parameter: neither is a strict scalar loop.
        stub = _sm("stub", _STEP_DESC, "lsub", _ENTER, _TAIL)
        lazy = _sm("lazy", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I", "lsub", _ENTER, _TAIL)
        text = _sgraph(_srun(("stub", _STEP_DESC), ("lazy", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"),
                             ("step", _STEP_DESC)), stub, lazy, _STEP)
        ok, (_p, c, t, _s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual((c, t), ([], []))
    def test_negative_step_needs_multiply_add_and_w1(self):
        mul_only = _sm("step", _STEP_DESC, "lmul", "new #3 // class ghcjvm/rts/Con$W1")
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC)), _sloop(), mul_only)
        ok, (_p, _c, _t, s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual(s, [])
        r1_step = _sm("step", _STEP_DESC, "lmul", "ladd", "new #3 // class ghcjvm/rts/Con$R1")
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC)), _sloop(), r1_step)
        ok, (_p, _c, _t, s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual(s, [])
    def test_negative_unreachable_loop_and_cons_loop(self):
        text = _sgraph(_srun(("step", _STEP_DESC)), _sloop(), _STEP)
        ok, (_p, c, _t, _s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual(c, [])
        text = _sgraph(_srun(("loop", _LOOP_DESC), ("step", _STEP_DESC)),
                       _sloop("new #5 // class ghcjvm/rts/Con$R2"), _STEP)
        ok, (_p, c, _t, _s) = self._strict_ok(text)
        self.assertFalse(ok)
        self.assertEqual(c, [])
    def test_negative_malformed_and_scalar_param_edges(self):
        self.assertRaises(AssertionError, _javap_strict_graph, "")
        self.assertRaises(AssertionError, _javap_strict_graph, "no methods here\n")
        self.assertTrue(_scalar_param("(Lghcjvm/rts/Fiber;[JJI)I"))
        self.assertFalse(_scalar_param("(Lghcjvm/rts/Fiber;[Ljava/lang/Object;)I"))
        self.assertFalse(_scalar_param("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"))
        self.assertFalse(_scalar_param("junk"))
        self.assertFalse(_scalar_param("(Lunterminated)I"))

if __name__ == "__main__": unittest.main()
