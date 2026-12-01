# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for slice B: Pap-free LAZY2 atomically + single-cap fused publish.

Context: every ``atomically#`` pushed a materialized-``Pap`` frame whose pop
left a stale range-unwind side-stack entry (funneling the next special push
into the ``noteSpecialPushCold`` detour), probed the async inbox with an
unconditional virtual ``hasPendingAsync`` call, resumed worker-loop
continuations through the generic ``finishInlineReturnFrame`` fallback, and
re-verified the single-carrier gate once per TVar inside every
``applyWriteSingleCap`` call. This slice adds (1) the additive Pap-free
``LAZY2_FRAME`` (``pushLazy2`` / ``finishInlineLazy2``) for single-use
``[VOID]`` ``atomically#`` with ``<= 2`` ref captures and zero word
captures — the hot commit pops the frame unread and allocates no ``Pap``,
which materializes only on the cold conflict/retry/async/stack-unwind legs;
(2) ``dropTopSpecialIf`` after every atomically pop so stale specials never
accumulate; (3) the ``isNoAsyncThrow`` gate around ``hasPendingAsync``;
(4) direct/loop-return inlining of the pushed continuation before the
``finishInlineReturnFrame`` fallback; and (5) ``TVar.publishWriteSingleCap``
with one carrier check per batch (release publication strictly before the
watcher census, per INV-RTS-004). See Note [Slice-B Pap-Free Lazy Atomically
Frame] and Note [Slice-B Single-Capability Fused Publish Ordering].

+ / - / regression:
  * regression: every new symbol is absent on the pre-change tree (verified
    against ``git show HEAD:``), the slot-12-owned ``emitDirectCallHead``
    and ``finishInlineReturnFrame`` bodies are byte-identical to HEAD, and
    the new runtime legs below fail before the slice (symbols/properties
    absent).
  * positive (+): LAZY2 hot commits (0/1/2 captures) conserve funds with the
    frame popped and no ``Pap`` materialized; cold RETRY through ``run`` and
    through ``unwind`` parks (BLOCK) with an equal ``Pap`` (same entry, same
    captures, canonical descriptor) re-pushed under the standard frame;
    ``specialTop`` hygiene holds with a ``catch#`` below (stale entries
    dropped, not accumulated); ``publishWriteSingleCap`` publishes
    value-then-version with a post-release census; retained STM checks stay
    green; the slice adds zero benchmark-name lines (INV-QUAL-006) and zero
    flags.
  * negative (-): ``pushLazy2`` refuses null/non-function entries, counts
    outside ``0..2``, and negative arity; ``materializeLazyPap`` returns
    null outside budget; ``finishInlineLazy2`` declines (RETURN, stack
    untouched) on wrong depth/geometry; ``publishWriteSingleCap`` reports
    ``COMMIT_ABORTED`` by identity on version mismatch; the compiler lazy
    gate refuses mask-wrappers, non-void/non-local actions, ``> 2`` refs,
    and word captures; the Loader still refuses ``java/lang/Throwable``
    for ``hs/*`` classes (INV-TEST-003, never relaxed); ``audit_flag_sprawl``
    stays clean.
  * job-0283 regression: the ``tryInlineAtomicallyReturnFrame`` inline leg
    emits no dead ``ldc/ireturn`` before the ``returnSt2`` join (dead bytes
    would be rewritten with ``athrow`` plus an implicit ``Throwable``
    ``StackMapTable`` frame); the exact pre-fix trailer bytes are asserted
    absent above.
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
COMP = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
ATOM = RT / "AtomicallyFrame.java"
ASYNC = RT / "AsyncUnwind.java"
STMTXN = RT / "StmTxn.java"
TVAR = RT / "TVar.java"
STMFAM = COMP / "StmFamily.java"
CODEGEN = COMP / "Codegen.java"
PROBE_DIR = Path("/tmp/slice_b_probe")


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _head_source(path: Path) -> str:
    """Committed (pre-Slice-B) bytes of a tracked file for fail-first proof."""
    rel = path.relative_to(REPO).as_posix()
    rev = "HEAD"
    has_pre = subprocess.run(
        ["git", "cat-file", "-e", f"a340b9f27:{rel}"],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if has_pre.returncode == 0:
        rev = "a340b9f27"
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
    )
    return proc.stdout


def _method_body(src: str, signature: str) -> str:
    """Body of the first method starting with `signature` (2-space indent)."""
    start = src.index(signature)
    brace = src.index("{", start)
    # Body ends at the first "\n  }" closing the 2-space-indented method.
    end = src.index("\n  }", brace)
    return src[brace:end]


_BUILT = False


def _ensure_built() -> None:
    """Build rts-test once per triad run (fulljavac is minutes, not seconds)."""
    global _BUILT
    if _BUILT:
        return
    build = REPO / "scripts" / "jvm_module_build_fast.py"
    subprocess.run(
        [sys.executable, str(build), "rts-test"],
        cwd=str(REPO),
        check=True,
        capture_output=True,
        text=True,
        timeout=600,
    )
    _BUILT = True


def _rts_classes() -> str:
    return str(REPO / ".build" / "jvm" / "rts")


def _java_run(check: str, extra_flags: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all", *(extra_flags or []),
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


# A throwaway runtime probe (regenerable under /tmp, never committed: the
# durable check is this file). It lives in package ghcjvm.rts so it can use
# the same package-visible frame/txn APIs the generated code uses.
PROBE_SRC = r"""// Throwaway slice-B probe (see test_slice_b_stm_contended_bank_triad.py).
package ghcjvm.rts;

public final class SliceBProbe {
  static int failures = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok slice-b: " : "FAIL slice-b: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  static Info voidEntry() {
    Code code = new Code() {
      @Override
      public int run(int label, Fiber f) {
        return f.fault("probe entry run");
      }

      @Override
      public Info info(int label) {
        return null;
      }
    };
    return Info.block(code, 0, Abi.FUNCTION, "<probe-action>", 0, 0, 0, 0);
  }

  /** Hot LAZY2 commit with `n` captures conserves funds and pops cleanly. */
  static void hotCommit(int n) {
    Fiber f = fiber();
    int d0 = f.stackDepthRefs();
    TVar from = new TVar(1000L, StmTxn.NO_TRACE);
    TVar to = new TVar(0L, StmTxn.NO_TRACE);
    Info entry = voidEntry();
    Object c0 = n > 0 ? from : null;
    Object c1 = n > 1 ? to : null;
    boolean pushed = AtomicallyFrame.pushLazy2(f, entry, c0, c1, n, 1);
    check("lazy2 hot commit/" + n + " pushes", pushed, "pushLazy2 declined");
    if (!pushed) {
      return;
    }
    int d1 = f.stackDepthRefs();
    check("lazy2 hot commit/" + n + " reserves 5 refs",
        d1 == d0 + 5, "d0=" + d0 + " d1=" + d1);
    StmTxn txn = f.currentTxn;
    long va = (Long) txn.read(from);
    long vb = (Long) txn.read(to);
    txn.write(from, va - 100);
    txn.write(to, vb + 100);
    int st = AtomicallyFrame.finishInlineLazy2(f, d1);
    check("lazy2 hot commit/" + n + " returns", st == Abi.RETURN, "st=" + st);
    check("lazy2 hot commit/" + n + " pops frame", f.stackDepthRefs() == d0,
        "depth=" + f.stackDepthRefs());
    check("lazy2 hot commit/" + n + " restores parent", f.currentTxn == null, "leaked txn");
    long fa = (Long) from.readRaw();
    long ta = (Long) to.readRaw();
    check("lazy2 hot commit/" + n + " conserves", fa == 900L && ta == 100L,
        "from=" + fa + " to=" + ta);
  }

  /** Cold RETRY through the given path parks with a materialized equal Pap. */
  static void coldRetry(String path) {
    Fiber f = fiber();
    TVar from = new TVar(1000L, StmTxn.NO_TRACE);
    Info entry = voidEntry();
    boolean pushed = AtomicallyFrame.pushLazy2(f, entry, from, null, 1, 1);
    check("lazy2 cold retry/" + path + " pushes", pushed, "pushLazy2 declined");
    if (!pushed) {
      return;
    }
    int d1 = f.stackDepthRefs();
    StmTxn txn = f.currentTxn;
    txn.read(from);
    txn.requestRetry();
    int st;
    if (path.equals("run")) {
      st = f.topInfo().code.run(0, f);
    } else {
      f.raised = new HsException(HsException.STM_RETRY, null);
      st = f.topInfo().code.unwind(f);
    }
    check("lazy2 cold retry/" + path + " parks", st == Abi.BLOCK, "st=" + st);
    check("lazy2 cold retry/" + path + " resumes parked",
        f.next == AtomicallyResume.frame(), "next=" + f.next);
    check("lazy2 cold retry/" + path + " re-pushes standard frame",
        f.topInfo() == AtomicallyFrame.frame(), "top=" + f.topInfo());
    f.popR();
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    check("lazy2 cold retry/" + path + " restores parent", parent == null, "parent leaked");
    boolean papOk = action instanceof Pap
        && ((Pap) action).wordCount() == 0
        && ((Pap) action).refCount() == 1
        && ((Pap) action).refAt(0) == from
        && ((Pap) action).info() == Pap.derivedInfo(entry);
    check("lazy2 cold retry/" + path + " materializes equal Pap", papOk,
        "action=" + action);
    check("lazy2 cold retry/" + path + " restores depth",
        f.stackDepthRefs() == d1 - 5, "depth=" + f.stackDepthRefs());
  }

  /** Popping beside a catch drops the stale special instead of accumulating. */
  static void specialHygiene(boolean lazy) {
    Fiber f = fiber();
    boolean ok = CatchFrame.push(f, voidEntry(), 0);
    check("special hygiene/" + lazy + " catch pushes", ok, "catch push declined");
    if (!ok) {
      return;
    }
    int base = f.specialTop;
    Info entry = voidEntry();
    boolean pushed;
    if (lazy) {
      pushed = AtomicallyFrame.pushLazy2(f, entry, null, null, 0, 1);
    } else {
      pushed = AtomicallyFrame.push(f, entry);
    }
    check("special hygiene/" + lazy + " pushes", pushed, "push declined");
    if (!pushed) {
      return;
    }
    check("special hygiene/" + lazy + " records special", f.specialTop == base + 1,
        "top=" + f.specialTop + " base=" + base);
    int d1 = f.stackDepthRefs();
    StmTxn txn = f.currentTxn;
    txn.read(new TVar(1L, StmTxn.NO_TRACE));
    int st = lazy ? AtomicallyFrame.finishInlineLazy2(f, d1) : AtomicallyFrame.finishInline(f, d1);
    check("special hygiene/" + lazy + " commits", st == Abi.RETURN, "st=" + st);
    check("special hygiene/" + lazy + " drops stale special", f.specialTop == base,
        "top=" + f.specialTop + " base=" + base);
  }

  static void fusedPublish() {
    TVar tv = new TVar(5L, StmTxn.NO_TRACE);
    java.util.List<TVar.Watch> out = tv.publishWriteSingleCap(1L, 6L, null, 1);
    check("fused publish commits", out == null, "expected null deferred, got " + out);
    check("fused publish value", tv.readRaw().equals(6L), "value=" + tv.readRaw());
    check("fused publish version", tv.version() == 2L, "version=" + tv.version());
    java.util.List<TVar.Watch> abort = tv.publishWriteSingleCap(1L, 7L, null, 1);
    check("fused publish mismatch aborts", abort == TVar.COMMIT_ABORTED, "no abort");
    check("fused publish abort writes nothing", tv.readRaw().equals(6L), "torn publish");
  }

  static void refusals() {
    Fiber f = fiber();
    int d0 = f.stackDepthRefs();
    Info entry = voidEntry();
    Info nonFun = Info.block(new Code() {
      @Override
      public int run(int label, Fiber ff) {
        return ff.fault("x");
      }

      @Override
      public Info info(int label) {
        return null;
      }
    }, 0, Abi.RETURN_POINT, "<probe-nonfun>", 0, 0, 0, 0);
    check("refuse null entry", !AtomicallyFrame.pushLazy2(f, null, null, null, 0, 1), "pushed");
    check("refuse non-function entry",
        !AtomicallyFrame.pushLazy2(f, nonFun, null, null, 0, 1), "pushed");
    check("refuse count 3", !AtomicallyFrame.pushLazy2(f, entry, null, null, 3, 1), "pushed");
    check("refuse negative arity",
        !AtomicallyFrame.pushLazy2(f, entry, null, null, 0, -1), "pushed");
    check("refuse materialize count 3",
        AtomicallyFrame.materializeLazyPap(entry, null, null, 3, 1) == null, "built");
    check("stack untouched by refusals", f.stackDepthRefs() == d0, "depth moved");
    // Decline legs run on a live stack (topInfo raw-indexes by design, same
    // as the standard frame): wrong depth and wrong geometry decline with
    // the stack untouched, then the same frame still commits.
    boolean pushed = AtomicallyFrame.pushLazy2(f, entry, null, null, 0, 1);
    check("refuse finish setup pushes", pushed, "pushLazy2 declined");
    if (!pushed) {
      return;
    }
    int d1 = f.stackDepthRefs();
    int st = AtomicallyFrame.finishInlineLazy2(f, d1 + 7);
    check("refuse finish off-depth",
        st == Abi.RETURN && f.stackDepthRefs() == d1, "st=" + st);
    int st2 = AtomicallyFrame.finishInline(f, d1);
    check("refuse finish off-geometry",
        st2 == Abi.RETURN && f.stackDepthRefs() == d1, "st=" + st2);
    int st3 = AtomicallyFrame.finishInlineLazy2(f, d1);
    check("refuse finish then commits",
        st3 == Abi.RETURN && f.stackDepthRefs() == d0, "st=" + st3);
  }

  public static void main(String[] args) {
    hotCommit(0);
    hotCommit(1);
    hotCommit(2);
    coldRetry("run");
    coldRetry("unwind");
    specialHygiene(true);
    specialHygiene(false);
    fusedPublish();
    refusals();
    if (failures != 0) {
      System.out.println("slice-b probe failures: " + failures);
      System.exit(1);
    }
    System.out.println("slice-b probe done");
  }
}
"""


def _probe_classes() -> str:
    return str(PROBE_DIR / "classes")


def _tool(name: str) -> str:
    """Resolve a JDK tool via JAVA_HOME first, else PATH (nix or ambient)."""
    import os
    import shutil
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cand = str(Path(home) / "bin" / name)
        if Path(cand).is_file():
            return cand
    found = shutil.which(name)
    if found:
        return found
    raise AssertionError(f"no JDK {name}: set JAVA_HOME to pinned Temurin 25")


def _ensure_probe() -> None:
    """Materialize and compile the throwaway runtime probe under /tmp."""
    _ensure_built()
    src_dir = PROBE_DIR / "src" / "ghcjvm" / "rts"
    src_dir.mkdir(parents=True, exist_ok=True)
    probe_java = src_dir / "SliceBProbe.java"
    probe_java.write_text(PROBE_SRC, encoding="utf-8")
    out_dir = PROBE_DIR / "classes"
    out_dir.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [_tool("javac"), "-cp", _rts_classes(), "-d", str(out_dir), str(probe_java)],
        cwd=str(REPO), capture_output=True, text=True, timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"probe javac failed:\nstdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")


def _probe_run() -> subprocess.CompletedProcess[str]:
    _ensure_probe()
    return subprocess.run(
        [_tool("java"), "--enable-native-access=ALL-UNNAMED", "-Xmx1g",
         "-XX:ActiveProcessorCount=4",
         "-cp", _rts_classes() + ":" + _probe_classes(),
         "ghcjvm.rts.SliceBProbe"],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class SliceBRegression(unittest.TestCase):
    """Every new symbol exists now and is absent pre-change."""

    NEW_TOKENS = (
        "LAZY2_FRAME",
        "pushLazy2",
        "finishInlineLazy2",
        "materializeLazyPap",
        "publishWriteSingleCap",
        "applySingleCapSlotsVerified",
        "applyBankPairSingleCap",
        "applyGeneralSingleCap",
        "tryInlineAtomicallyReturnFrame",
        "isLazy2AtomicallyAction",
        "Note [Slice-B Pap-Free Lazy Atomically Frame]",
        "Note [Slice-B Single-Capability Fused Publish Ordering]",
    )

    def test_new_symbols_absent_pre_change(self):
        old = {
            ATOM: _head_source(ATOM),
            ASYNC: _head_source(ASYNC),
            STMTXN: _head_source(STMTXN),
            TVAR: _head_source(TVAR),
            STMFAM: _head_source(STMFAM),
            CODEGEN: _head_source(CODEGEN),
        }
        for token in self.NEW_TOKENS:
            for path, src in old.items():
                self.assertNotIn(token, src, f"{token} already in HEAD:{path.name}")

    def test_lazy2_geometry(self):
        src = _read(ATOM)
        self.assertIn(
            'Info.block(CODE, 0, Abi.RETURN_POINT, "<atomically-lazy2>", 0, 0, 1, 4)', src)
        # Same Code singleton: code-dispatched walks reach AtomicallyFrame.
        self.assertIn("private static final Info LAZY2_FRAME =", src)
        self.assertIn("public static boolean isFrame(Info info)", src)

    def test_slot12_methods_untouched(self):
        # Strict disjointness: slot-12-owned bodies are byte-identical to HEAD.
        for sig in ("private DirectCallSite emitDirectCallHead(",
                    "void finishInlineReturnFrame("):
            with self.subTest(sig=sig):
                self.assertEqual(_method_body(_read(CODEGEN), sig),
                                 _method_body(_head_source(CODEGEN), sig),
                                 f"{sig} changed; owned by slot12")

    def test_probe_runs_green(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("slice-b probe done", proc.stdout)


class SliceBPositive(unittest.TestCase):
    """Hot commits allocate no Pap; cold parks materialize an equal one."""

    def test_hot_commit_legs(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slice-b: lazy2 hot commit/0 pushes",
                    "ok slice-b: lazy2 hot commit/1 pushes",
                    "ok slice-b: lazy2 hot commit/2 pushes",
                    "ok slice-b: lazy2 hot commit/2 conserves",
                    "ok slice-b: lazy2 hot commit/2 pops frame",
                    "ok slice-b: lazy2 hot commit/2 restores parent"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_hot_path_allocates_no_pap(self):
        # The synchronous commit completes with the captures discarded
        # unread: no Pap construction on the hot path.
        body = _method_body(_read(ATOM), "public static int finishInlineLazy2(")
        self.assertNotIn("new Pap", body)
        self.assertNotIn("materializeLazyPap", body.split("Outcome.COMMITTED")[0])
        # Conflict/retry legs materialize exactly once before reenter/park.
        tail = body.split("Outcome.COMMITTED", 1)[1]
        self.assertIn("materializeLazyPap(", tail)

    def test_cold_retry_materializes_equal_pap(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slice-b: lazy2 cold retry/run parks",
                    "ok slice-b: lazy2 cold retry/run materializes equal Pap",
                    "ok slice-b: lazy2 cold retry/unwind parks",
                    "ok slice-b: lazy2 cold retry/unwind materializes equal Pap",
                    "ok slice-b: lazy2 cold retry/run re-pushes standard frame"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_special_hygiene_beside_catch(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slice-b: special hygiene/true drops stale special",
                    "ok slice-b: special hygiene/false drops stale special"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_fused_publish_ordering(self):
        # INV-RTS-004: release publication strictly precedes the census read.
        body = _method_body(_read(TVAR), "List<Watch> publishWriteSingleCap(")
        value_at = body.index("VALUE.setRelease")
        version_at = body.index("VERSION.setRelease")
        census_at = body.index("watcherCount")
        self.assertLess(value_at, version_at, "value must publish before version")
        self.assertLess(version_at, census_at, "census must follow both releases")
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slice-b: fused publish commits",
                    "ok slice-b: fused publish value",
                    "ok slice-b: fused publish version"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_single_carrier_check_once_per_batch(self):
        # One gate per batch lives in the outlined helpers (the hot entry
        # stays under the Wave 29AX <250B inline budget); verified batches
        # publish check-free, unverified ones keep the legacy path.
        entry = _method_body(_read(STMTXN), "private Outcome finishInlineSingleCap(")
        self.assertIn("applyBankPairSingleCap()", entry)
        self.assertIn("applyGeneralSingleCap(wm)", entry)
        bank = _method_body(_read(STMTXN), "private List<TVar.Watch> applyBankPairSingleCap(")
        self.assertIn("RtsSwitchPoints.isSingleCarrierCapability()", bank)
        self.assertIn("publishWriteSingleCap(", bank)
        self.assertIn("applyWriteSingleCap(", bank)
        general = _method_body(_read(STMTXN), "private List<TVar.Watch> applyGeneralSingleCap(")
        self.assertIn("RtsSwitchPoints.isSingleCarrierCapability()", general)
        self.assertIn("applySingleCapSlotsVerified(wm, Integer.bitCount(wm))", general)
        # The unverified fallback keeps the per-slot re-checking path.
        self.assertIn("applySingleCapSlots(wm, Integer.bitCount(wm))", general)

    def test_continuation_inline_wired(self):
        src = _read(STMFAM)
        self.assertIn('"pushLazy2"', src)
        self.assertIn('"finishInlineLazy2"', src)
        self.assertIn("tryInlineAtomicallyReturnFrame(retFrame, k, m)", src)
        # Fallback preserved: decline still resumes through the pushed frame.
        self.assertIn("cg.finishInlineReturnFrame(retFrame, stSlot, k, m)", src)
        helper = _method_body(_read(CODEGEN), "boolean tryInlineAtomicallyReturnFrame(")
        self.assertIn("directReturnInlineEligible(", helper)
        self.assertIn("loopReturnInlineEligible(", helper)
        self.assertEqual(helper.count("markColdBounce("), 2)
        self.assertNotIn("leaveDirect", helper)

    def test_async_probe_gated(self):
        body = _method_body(_read(ATOM), "public static int finishInline(")
        self.assertIn("RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync()", body)
        lazy = _method_body(_read(ATOM), "public static int finishInlineLazy2(")
        self.assertIn("RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync()", lazy)

    def test_retained_stm_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmCheck",
                      "ghcjvm.rts.StmFusedPublishCheck",
                      "ghcjvm.rts.StmOrElseUpdateBoundaryCheck",
                      "ghcjvm.rts.Slot5StmContendedBankSub2xCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_specific_prose_in_slice(self):
        # INV-QUAL-006: capture-shape gates only; zero new benchmark-name lines.
        tokens = ("pingpong", "thread-ring", "thread_ring", "contended-bank",
                  "stm-contended", "mvar-pingpong")
        for path in (ATOM, ASYNC, STMTXN, TVAR, STMFAM, CODEGEN):
            current = [l for l in _read(path).splitlines()
                       if any(t in l for t in tokens)]
            old = [l for l in _head_source(path).splitlines()
                   if any(t in l for t in tokens)]
            with self.subTest(path=path.name):
                self.assertEqual(current, old,
                                 f"{path.name} adds benchmark-name lines")


class SliceBNegative(unittest.TestCase):
    """Out-of-contract inputs fail closed: refusals, aborts, no new flags."""

    def test_push_and_materialize_refusals(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slice-b: refuse null entry",
                    "ok slice-b: refuse non-function entry",
                    "ok slice-b: refuse count 3",
                    "ok slice-b: refuse negative arity",
                    "ok slice-b: refuse materialize count 3",
                    "ok slice-b: stack untouched by refusals",
                    "ok slice-b: refuse finish off-depth",
                    "ok slice-b: refuse finish off-geometry",
                    "ok slice-b: refuse finish then commits"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_version_mismatch_aborts_by_identity(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slice-b: fused publish mismatch aborts",
                    "ok slice-b: fused publish abort writes nothing"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_compiler_gate_refuses_wide_shapes(self):
        src = _read(STMFAM)
        body = _method_body(src, "private static boolean isLazy2AtomicallyAction(")
        # Word captures refused; > 2 refs refused; mask wrappers refused.
        self.assertIn("!fl.ref()", body)
        self.assertIn("frees.size() > 2", body)
        self.assertIn("maskedDirectActions.containsKey", body)
        self.assertIn("isVoidAction()", body)

    def test_async_unwind_covers_lazy_geometry(self):
        src = _read(ASYNC)
        self.assertEqual(src.count("AtomicallyFrame.lazy2Frame()"), 2)
        self.assertIn("materializeLazyPap", src)

    def test_flag_sprawl_stays_clean(self):
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")


class SliceBThrowableLoaderTriad(unittest.TestCase):
    """INV-QUAL-007 triad for job-0283: ``hs/main/Main`` Throwable frame.

    Live failure (darwin-4 ``job-0283`` AFTER ``refresh_boot_archive.py``):
    the wired-image emitter exited 5 with ``ghc-jvm: load failed:
    hs/main/Main: references java/lang/Throwable, outside its module, the
    runtime allowlist and the java.lang allowlist``. ``javap -v`` showed
    ``java/lang/Throwable`` ONLY in a ``StackMapTable full_frame`` (stack
    ``[ class java/lang/Throwable ]``, locals ``[hs/main/Main, Fiber,
    Object, Object, Pap, int, top, int, top, int]``): the JDK ``ClassFile``
    builder rewrites dead bytes before a bound label with ``athrow`` plus an
    implicit ``Throwable`` handler frame. The dead bytes were the trailing
    ``ldc(RETURN); ireturn()`` emitted after ``tryInlineAtomicallyReturnFrame``
    inlined the continuation (every inlined path already terminates in the
    continuation transfer), immediately before the ``returnSt2`` binding.
    The fix emits nothing after a successful inline (the
    ``emitDirectReturnEpilogue`` inline-leg discipline); the fallback keeps
    its trailer because its immediate leg is subsumed by tryInline's wider
    direct gate, so it always takes the live bounce path. The Loader
    allowlist is never relaxed per INV-TEST-003.
    """

    LOADER = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Loader.java"

    # Exact dead trailer bytes that failed on darwin-4 (pre-fix dirty tree):
    # the then-branch after a successful tryInline ended with an unreachable
    # ldc/ireturn before the returnSt2 join.
    _BUGGY_THEN = (
        "} else if (cg.tryInlineAtomicallyReturnFrame(retFrame, k, m)) {\n"
        "      // Slice B: the continuation was inlined above (cold bounce marked);\n"
        "      // same unreachable-but-valid trailer as the fallback path below.\n"
        "      cb.ldc(Abi.RETURN);\n"
        "      cb.ireturn();"
    )

    def test_regression_dead_trailer_absent(self):
        """The job-0283 dead bytes are gone from the inline leg."""
        src = _read(STMFAM)
        self.assertIn("tryInlineAtomicallyReturnFrame(retFrame, k, m)", src,
                      "lazy inline leg vanished")
        self.assertNotIn(self._BUGGY_THEN, src,
                         "job-0283 dead ldc/ireturn trailer still present: "
                         "ClassFile would rewrite it with athrow+Throwable")
        # The fixed leg emits nothing but comments before the fallback else.
        start = src.index("} else if (cg.tryInlineAtomicallyReturnFrame(retFrame, k, m)) {")
        else_at = src.index("} else {", start)
        leg = src[start:else_at]
        self.assertNotIn("cb.ldc(", leg, "inline leg must emit no dead ldc")
        self.assertNotIn("cb.ireturn()", leg, "inline leg must emit no dead ireturn")
        self.assertNotIn("cb.athrow", leg, "inline leg must never athrow")
        self.assertIn("Emit nothing", leg, "fix comment documents the discipline")

    def test_positive_inline_leg_terminates_cleanly(self):
        """Successful inline needs no trailer: deliver already terminates."""
        full = _read(CODEGEN)
        doc_start = full.index("Slice B: atomically# variant of the direct-return epilogue")
        helper = _method_body(full, "boolean tryInlineAtomicallyReturnFrame(")
        self.assertIn("every inlined path", full[doc_start:doc_start + 2000],
                      "helper must document the terminating contract")
        self.assertIn("terminates in the continuation transfer", full[doc_start:doc_start + 2000])
        self.assertEqual(helper.count("markColdBounce("), 2,
                         "both inline legs mark the cold bounce (no re-inline)")
        self.assertNotIn("leaveDirect", helper,
                         "atomically inline holds no direct grant (grant-free popFrame+deliver)")
        # The join stays live via the if_icmpne jump; the fallback trailer
        # below is the only ldc/ireturn before the returnSt2 binding.
        src = _read(STMFAM)
        self.assertIn("if_icmpne(returnSt2)", src)
        self.assertIn("cb.labelBinding(returnSt2)", src)
        # No Throwable emission anywhere on the hs/* path: comments may name
        # the refusal, but no ClassDesc/constant may reference it.
        for path in (STMFAM, CODEGEN):
            body = _read(path)
            self.assertNotIn('ClassDesc.of("java/lang/Throwable")', body)
            self.assertNotIn("CD_Throwable", body)
            self.assertNotIn(".athrow()", body)
            self.assertNotIn(".tryCatch(", body)

    def test_negative_loader_still_refuses_throwable(self):
        """INV-TEST-003: the Loader still fails this exact class closed."""
        loader = _read(self.LOADER)
        self.assertIn(
            "outside its module, the runtime allowlist and the java.lang allowlist",
            loader, "exact job-0283 refusal message must stay intact")
        self.assertIn('Set.of("java/lang/Object", "java/lang/String"',
                      loader.replace("\n", " ").replace("  ", " "),
                      "java.lang allowlist shape changed")
        for allow in ("JAVA_ALLOWLIST", "RTS_ALLOWLIST"):
            start = loader.index(allow)
            # The allowlist literal ends at the first ");" after its start.
            end = loader.index(");", start)
            self.assertNotIn("Throwable", loader[start:end],
                             f"{allow} must never admit java/lang/Throwable")


if __name__ == "__main__":
    unittest.main()

