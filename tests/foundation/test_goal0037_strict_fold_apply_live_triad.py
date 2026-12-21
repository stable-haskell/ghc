#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Opaque closure application in a strict invariant fold: live triad.

Regression: a strict fold whose step applies a per-element local
closure through a NOINLINE eta forwarder ``fwd g x = g x`` must link
both ``Thunk.strictFoldReady`` and ``Thunk.strictFoldApplyReady`` in
the recursive fold worker, with exactly three ``I#`` charge legs and
one fuel debit of 3 in the fast prefix. The strict argument is
important. A suspended addition must stay on the ordinary path.
A is ``relayE`` in its own file and B is ``stepFwd`` (same genuine
2-argument eta shape) in a separate file, so GHC cannot CSE the two
identical forwarders into one. Each positive closure captures only
the repeatable invariant/element leaves, expanded inline (no floated
let-bound coefficient). Negatives: NOINLINE helpers / whole NOINLINE
step, closures escaping as list elements, and an impure step each
link neither marker despite a compiled recursive worker.
"""
import json, os, re, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

FOLD_NAME = b"strictFoldReady"; APPLY_NAME = b"strictFoldApplyReady"
SPOOFED_NAME = FOLD_NAME[:-1] + b"X"; SPOOFED_APPLY = APPLY_NAME[:-1] + b"X"
FOLD_LINK = "Thunk.strictFoldReady:"; APPLY_LINK = "Thunk.strictFoldApplyReady:"
CHARGE_LINK = "AllocationCharge.chargeAfterSuccess:"; CHARGE_BYTES = "Info.chargeBytes:J"
FUEL_FIELD = "Fiber.fuel:J"; BOX_INT_LINK = "Con.boxIntW1:"
METHOD_RE = re.compile(r"\bb(\d+)(\$direct|\$sdirect)?\(")
CONS_INDEX_RE = re.compile(r"\b(?:iconst_(\d+)|bipush\s+(-?\d+)|sipush\s+(-?\d+))\b")
LONG_RE = re.compile(r"// long (-?\d+)l$")
LINKAGE_ERRORS = (b"NoSuchMethodError", b"IncompatibleClassChangeError", b"AbstractMethodError")
NOT_LINKAGE = (b"VerifyError", b"ClassFormatError", b"hs_sigsegv", b"Internal Error", b"fatal error")
MAX_I = 2**63 - 1; MIN_I = -2**63

def W(n): return ((n + 2**63) % 2**64) - 2**63

# (box_s, box_i, p_s, p_i, mul, q_s, q_i, sign): term = (box + p)*mul + sign*q
CA = (1, 1, 1, 733, 47, 41, 2099731, 1)
CB = (7, -1, 7, 389, 43, 1, -12289, -1)
CNA = (1, 1, 1, 613, 53, 37, 1299709, 1)
CNB = (3, 1, 3, -271, 29, 1, 8191, -1)

def ora(s, xs, c):
    bs, bi, ps, pi, m, qs, qi, sgn = c; acc = 0
    for i in xs:
        term = W(W(W(bs*s + bi*i) + W(ps*s + pi*i)) * m + sgn * W(qs*s + qi*i))
        acc = W(acc + term)
    return acc

def ora_esc(s, ps):
    acc = 0
    for p in ps: acc = W(acc + W(W(W(s + p) * 53) + W(307 * p + 11)))
    return acc

def lazy_ora(s, k):
    return b"caught\n" if k >= 2 else f"{ora(s, [10][:max(k, 0)], CA)}\n".encode()

def pos_src(fwd, run, tag, box, body, extra):
    return """{-# LANGUAGE BangPatterns #-}
module Main where
import Control.Exception (SomeException, try)
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE FWD #-}
FWD :: (Int -> Int) -> Int -> Int
FWD g x = g x
{-# NOINLINE RUN #-}
RUN :: Int -> [Int] -> IO Int
RUN s xs = pure $! foldl' (\\acc i -> let !box = BOX; g = \\x -> BODY in acc + FWD g box) 0 xs
main :: IO ()
main = do
  a <- getArgs
  case a of
    ("TAG" : s : vs : _) -> RUN (read s) (read vs) >>= print
EXTRA    _ -> putStrLn "usage"
""".replace("FWD", fwd).replace("RUN", run).replace("TAG", tag).replace("BOX", box).replace("BODY", body).replace("EXTRA", extra)

SRC_A = pos_src("relayE", "runA", "a", "s + i",
                "(x + (s + 733 * i)) * 47 + (s * 41 + 2099731 * i)",
                """    ("aempty" : _) -> runA (error "poison-seed") [] >>= print
    ("alazy" : s : ks : _) -> do
      r <- (try (runA (read s) (take (read ks) [10, error "demanded-poison", 30])) :: IO (Either SomeException Int))
      case r of { Left _ -> putStrLn "caught"; Right v -> print v }
""")
SRC_B = pos_src("stepFwd", "runB", "b", "s * 7 - i",
                "(x + (s * 7 + 389 * i)) * 43 - (s - 12289 * i)",
                """    ("bempty" : _) -> runB (error "poison-seed") [] >>= print
""")
SRC_NOI = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE calcE #-}
calcE :: Int -> Int -> Int -> Int
calcE p q x = (x + p) * 53 + q
{-# NOINLINE relayE #-}
relayE :: (Int -> Int) -> Int -> Int
relayE g x = g x
{-# NOINLINE calcF #-}
calcF :: Int -> Int -> Int -> Int
calcF p q x = (x + p) * 29 - q
{-# NOINLINE stepCore #-}
stepCore :: Int -> Int -> Int -> Int
stepCore s acc i = let box = s * 3 + i; g = calcF (s * 3 - 271 * i) (s + 8191 * i) in acc + relayE g box
{-# NOINLINE stepFwd #-}
stepFwd :: Int -> Int -> Int -> Int
stepFwd s acc i = stepCore s acc i
runA :: Int -> [Int] -> Int
runA s xs = foldl' (\\acc i -> let box = s + i; g = mkA s i in acc + relayE g box) 0 xs
  where mkA s i = calcE (s + 613 * i) (s * 37 + 1299709 * i)
runB :: Int -> [Int] -> Int
runB s xs = foldl' (stepFwd s) 0 xs
main :: IO ()
main = do
  a <- getArgs
  case a of
    ("a" : s : vs : _) -> print (runA (read s) (read vs))
    ("b" : s : vs : _) -> print (runB (read s) (read vs))
    _ -> putStrLn "usage-noi"
"""
SRC_ESC = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.List (foldl')
import System.Environment (getArgs)
{-# NOINLINE calcE #-}
calcE :: Int -> Int -> Int -> Int
calcE p q x = (x + p) * 53 + q
{-# NOINLINE relayE #-}
relayE :: (Int -> Int) -> Int -> Int
relayE g x = g x
{-# NOINLINE escList #-}
escList :: [Int] -> [Int -> Int]
escList ps = map (\\p -> calcE p (307 * p + 11)) ps
escRun :: Int -> [Int] -> Int
escRun s ps = foldl' (\\acc g -> acc + relayE g s) 0 (escList ps)
main :: IO ()
main = do
  a <- getArgs
  case a of
    (s : vs : _) -> print (escRun (read s) (read vs))
    _ -> putStrLn "usage-esc"
"""
SRC_IMP = """{-# LANGUAGE BangPatterns #-}
module Main where
import Data.List (foldl')
import System.Environment (getArgs)
import System.IO.Unsafe (unsafePerformIO)
{-# NOINLINE calcE #-}
calcE :: Int -> Int -> Int -> Int
calcE p q x = (x + p) * 53 + q
{-# NOINLINE relayE #-}
relayE :: (Int -> Int) -> Int -> Int
relayE g x = g x
{-# NOINLINE hitE #-}
hitE :: Int -> Int -> Int
hitE i v = if i == 999 then seq (unsafePerformIO (putStrLn "hit999")) v else v
impRun :: Int -> [Int] -> Int
impRun s xs = foldl' (\\acc i -> let box = s + i; g = mkI s i in acc + hitE i (relayE g box)) 0 xs
  where mkI s i = calcE (s + 613 * i) (s * 37 + 1299709 * i)
main :: IO ()
main = do
  a <- getArgs
  case a of
    (s : vs : _) -> print (impRun (read s) (read vs))
    _ -> putStrLn "usage-imp"
"""

def ref_name(r): return r.get("name") if isinstance(r, dict) else r

class StrictFoldApplyLiveTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal); cls._built = {}; cls._javap = {}

    def _compile(self, name, src):
        if name in self._built: return self._built[name]
        land = self.workdir(name); (land / "Main.hs").write_text(src, encoding="utf-8")
        self.compile(self.ghc, ["-O1", "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"), "--entry", "main",
                "-o", "app.jar", "Main.hs"], "app.jar", land)
        native = land / "native_app"
        c = subprocess.run([str(self.native_ghc), "-O1", "-o", str(native), "Main.hs"],
                           cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(c.returncode, 0, c.stderr[-2000:])
        return self._built.setdefault(name, (land / "app.jar", land, native))

    def _run_vm(self, java, jar, *a):
        return self.run_program([str(java), "-Xverify:all", "-Xmx256m",
            "--enable-native-access=ALL-UNNAMED", f"-Djava.io.tmpdir={self.cwd}",
            "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData", "-jar", str(jar), *a])

    def _check(self, built, rows):
        jar, _land, native = built
        for argv, wantb in rows:
            want = (0, wantb, b"")
            for java in self.vms:
                r = self._run_vm(java, jar, *argv)
                self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: {java}")
            r = self.run_program([str(native), *argv])
            self.assertEqual((r.returncode, r.stdout, r.stderr), want, f"{argv}: native")

    def _inspect(self, built):
        jar, land, _native = built
        if str(jar) in self._javap: return self._javap[str(jar)]
        clsdir = land / "cls"; (clsdir / "hs/main").mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(jar) as z:
            (clsdir / "hs/main/Main.class").write_bytes(z.read("hs/main/Main.class"))
            bindings = json.loads(z.read("hs/main/Main.link.json"))["bindings"]
        r = self.run_program([str(self.jdk / "javap"), "-J-Xmx192m",
            "-J-XX:ActiveProcessorCount=2", "-J-XX:-UsePerfData",
            "-c", "-p", "-s", "-cp", str(clsdir), "hs.main.Main"])
        self.assertEqual(r.returncode, 0, r.stderr[-1000:])
        methods, fold_linked, apply_linked, bodies, current = set(), set(), set(), {}, None
        for ln in (x.strip() for x in r.stdout.decode().splitlines()):
            m = METHOD_RE.search(ln) if ln.endswith(");") and "(" in ln else None
            if m: current = m.group(0)[:-1]
            elif ln.endswith(");") and "(" in ln: current = ln.split("(")[0].split()[-1]
            if current:
                methods.add(current); bodies.setdefault(current, []).append(ln)
                if FOLD_LINK in ln: fold_linked.add(current)
                if APPLY_LINK in ln: apply_linked.add(current)
        return self._javap.setdefault(str(jar), (fold_linked, apply_linked, methods, bindings, bodies))

    def _label_methods(self, b):
        n = b.get("label")
        return {f"b{n}", f"b{n}$direct", f"b{n}$sdirect"} if isinstance(n, int) else set()

    def _workers(self, bindings):
        out = []
        for b in bindings:
            refs = {ref_name(x) for x in b.get("refs", [])}
            cons = {ref_name(x) for x in b.get("refs", []) if isinstance(x, dict) and x.get("entity") == "constructor"}
            if b.get("kind") == "function" and {"[]", ":", "I#"} <= cons and ref_name(b.get("id")) in refs: out.append(b)
        return out

    def _assert_fast_prefix(self, worker_id, method, lines):
        # Slice from the apply gate to its fuel debit, before the loop-back
        # and the resumed eager code; charges in that tail never count here.
        def cons_ix_before(pos):
            for j in range(pos - 1, max(-1, pos - 7), -1):
                if "aaload" in lines[j]:
                    for k in range(j - 1, max(-1, j - 3), -1):
                        m = CONS_INDEX_RE.search(lines[k])
                        if m: return int(next(g for g in m.groups() if g is not None))
                    return None
            return None
        apply_at = [i for i, ln in enumerate(lines) if APPLY_LINK in ln]
        self.assertTrue(apply_at, f"{worker_id}/{method}: no strictFoldApplyReady gate in body")
        start = apply_at[0]; debits = []
        for i in range(start, len(lines) - 2):
            m = LONG_RE.search(lines[i])
            if m and "lsub" in lines[i + 1] and "putfield" in lines[i + 2] and FUEL_FIELD in lines[i + 2]:
                debits.append((i, int(m.group(1))))
        self.assertTrue(debits, f"{worker_id}/{method}: no fuel debit after strictFoldApplyReady")
        fuel_at, fuel_amt = debits[0]
        self.assertEqual(fuel_amt, 3, f"{worker_id}/{method}: fast-prefix fuel debit is {fuel_amt}, want exactly 3 (2 collapsed hops + tail)")
        prefix = lines[start:fuel_at + 3]
        charges = [start + j for j, ln in enumerate(prefix) if CHARGE_LINK in ln]
        self.assertEqual(len(charges), 3, f"{worker_id}/{method}: fast prefix has {len(charges)} chargeAfterSuccess legs, want 3 separate")
        boxes = [i for i, ln in enumerate(lines) if BOX_INT_LINK in ln and i > fuel_at]
        self.assertTrue(boxes, f"{worker_id}/{method}: no Con.boxIntW1 rebox after the fast prefix")
        int_ix = cons_ix_before(boxes[0])
        self.assertIsNotNone(int_ix, f"{worker_id}/{method}: boxIntW1 cons index unreadable")
        for c in charges:
            near = [j for j in range(max(start, c - 3), c) if CHARGE_BYTES in lines[j]]
            self.assertTrue(near, f"{worker_id}/{method}: charge at body line {c} lacks a preceding Info.chargeBytes load")
            self.assertEqual(cons_ix_before(near[-1]), int_ix, f"{worker_id}/{method}: charge at body line {c} does not charge cons[{int_ix}] (the I# descriptor)")

    def _assert_emitted(self, built, names):
        _fold, _apply, methods, bindings, _bodies = self._inspect(built)
        for name in names:
            hit = [b for b in bindings if isinstance(b.get("id"), dict) and b["id"].get("name") == name]
            self.assertTrue(hit, f"binding {name} not compiled")
            self.assertTrue(any(self._label_methods(b) & methods for b in hit), f"binding {name} no longer emitted as a method")

    def _assert_fastpath(self, built, fwd):
        fold_linked, apply_linked, _methods, bindings, bodies = self._inspect(built)
        workers = self._workers(bindings)
        self.assertTrue(workers, "no recursive strict-fold worker binding compiled")
        def linked(b, links): return bool(self._label_methods(b) & links)
        def refs(b): return {ref_name(x) for x in b.get("refs", [])}
        fwd_workers = [b for b in workers if fwd in refs(b)]
        self.assertTrue(fwd_workers, f"no fold worker references {fwd}")
        lacking = [ref_name(b.get("id")) for b in fwd_workers
                   if not (linked(b, fold_linked) and linked(b, apply_linked))]
        self.assertEqual(lacking, [], f"{fwd} fold workers lack BOTH strictFoldReady+strictFoldApplyReady: {lacking}")
        stray = [ref_name(b.get("id")) for b in workers if linked(b, apply_linked) and fwd not in refs(b)]
        self.assertEqual(stray, [], f"strictFoldApplyReady in non-{fwd} workers: {stray}")
        for b in fwd_workers:
            for method in sorted(self._label_methods(b) & apply_linked):
                self._assert_fast_prefix(ref_name(b.get("id")), method, bodies.get(method, []))
        self._assert_emitted(built, (fwd,))

    def _assert_no_link(self, built):
        fold_linked, apply_linked, _methods, bindings, _bodies = self._inspect(built)
        self.assertTrue(self._workers(bindings), "no recursive fold worker compiled; refusal would be unrelated")
        self.assertEqual(fold_linked, set(), f"unexpected strictFoldReady in {sorted(fold_linked)}")
        self.assertEqual(apply_linked, set(), f"unexpected strictFoldApplyReady in {sorted(apply_linked)}")

    def test_regression_opaque_pap_worker_and_lazy_fallback(self):
        built = self._compile("a", SRC_A); self._assert_fastpath(built, "relayE")
        seeds = [(0, []), (1, [0]), (7, [1, -2, 3]), (-5, [10, -20]), (2**62, [3]),
                 (MAX_I, [1]), (MAX_I, [MAX_I]), (MIN_I, [1]), (MIN_I, [-1, 2]), (2**62, [2**62, 2**62])]
        rows = [(("a", str(s), str(xs)), f"{ora(s, xs, CA)}\n".encode()) for s, xs in seeds]
        rows.append((("aempty",), b"0\n"))
        rows += [(("alazy", str(s), str(k)), lazy_ora(s, k))
                 for s, k in ((7, -1), (7, 0), (7, 1), (7, 2), (7, 3), (MAX_I, 1), (MIN_I, 2))]
        self._check(built, rows)

    def test_positive_eta_forwarded_step(self):
        built = self._compile("b", SRC_B); self._assert_fastpath(built, "stepFwd")
        rows = [(("b", str(s), str(xs)), f"{ora(s, xs, CB)}\n".encode())
                for s, xs in ((0, []), (3, [4, -5]), (MAX_I, [2]), (MIN_I, [-3]), (2**61, [7, 8]))]
        rows.append((("bempty",), b"0\n"))
        self._check(built, rows)

    def test_negative_suspended_argument_declines(self):
        # The same producer with an unevaluated box captures two lifted
        # values. Eliminating its application could skip a demanded thunk.
        lazy = SRC_A.replace("let !box =", "let box =")
        self.assertNotEqual(lazy, SRC_A)
        built = self._compile("lazy", lazy)
        self._assert_no_link(built)
        self._assert_emitted(built, ("relayE",))
        self._check(built, [
            (("a", "7", "[10]"), lazy_ora(7, 1)),
            (("alazy", "7", "2"), b"caught\n"),
            (("aempty",), b"0\n"),
        ])

    def test_negative_noinline_helpers_decline(self):
        built = self._compile("noi", SRC_NOI); self._assert_no_link(built)
        self._assert_emitted(built, ("relayE", "calcE", "stepFwd", "stepCore", "calcF"))
        rows = [(("a", str(s), str(xs)), f"{ora(s, xs, CNA)}\n".encode())
                for s, xs in ((0, []), (1, [0]), (7, [1, -2, 3]), (MAX_I, [MAX_I]), (MIN_I, [-1]))]
        rows += [(("b", str(s), str(xs)), f"{ora(s, xs, CNB)}\n".encode())
                 for s, xs in ((0, []), (3, [4, -5]), (MAX_I, [2]), (MIN_I, [-3]))]
        self._check(built, rows)

    def test_negative_escape_declines(self):
        built = self._compile("esc", SRC_ESC); self._assert_no_link(built)
        self._assert_emitted(built, ("relayE", "calcE", "escList"))
        rows = [((str(s), str(ps)), f"{ora_esc(s, ps)}\n".encode())
                for s, ps in ((0, []), (1, [0]), (-7, [1, -2, 3]), (MAX_I, [MAX_I]),
                              (MIN_I, [MIN_I, -1]), (5, [2**62, 12345, -999]))]
        self._check(built, rows)

    def test_negative_impure_step_declines(self):
        built = self._compile("imp", SRC_IMP); self._assert_no_link(built)
        rows = []
        for s, xs in ((11, [1, 2, 3]), (11, [999]), (11, [5, 999, 7]), (MAX_I, [999, 1]), (4, [])):
            hit = b"hit999\n" if 999 in xs else b""
            rows.append(((str(s), str(xs)), hit + f"{ora(s, xs, CNA)}\n".encode()))
        self._check(built, rows)

    def test_negative_spoofed_endpoint_load_bearing(self):
        jar, land, _native = self._compile("a", SRC_A)
        bad = land / "spoofed.jar"
        with zipfile.ZipFile(jar) as zin, zipfile.ZipFile(bad, "w") as zout:
            for it in zin.infolist():
                data = zin.read(it.filename)
                if it.filename == "hs/main/Main.class":
                    for nm, spoofed in ((FOLD_NAME, SPOOFED_NAME), (APPLY_NAME, SPOOFED_APPLY)):
                        self.assertGreaterEqual(data.count(nm), 1, f"{nm!r} cannot spoof endpoint")
                        data = data.replace(nm, spoofed)
                zout.writestr(it, data)
        for java in self.vms:
            r = self._run_vm(java, bad, "a", "7", "[1,2,3]"); err = r.stderr[-2000:]
            self.assertGreater(r.returncode, 0, f"{java}: died by signal: {err!r}")
            self.assertEqual(r.stdout, b"", f"{java}: spoofed run printed output")
            self.assertTrue(SPOOFED_NAME in r.stderr or SPOOFED_APPLY in r.stderr, f"{java}: refusal lacks a spoofed name: {err!r}")
            self.assertTrue(any(m in r.stderr for m in LINKAGE_ERRORS), f"{java}: refusal is not a linkage error: {err!r}")
            for marker in NOT_LINKAGE:
                self.assertNotIn(marker, r.stderr, f"{java}: shows {marker!r}, not clean linkage: {err!r}")

if __name__ == "__main__": unittest.main()
