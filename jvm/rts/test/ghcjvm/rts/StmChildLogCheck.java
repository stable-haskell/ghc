// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Focused checks for STM child-log inheritance and inconsistent merges. */
public final class StmChildLogCheck {
  private static int passed;

  private StmChildLogCheck() {}

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void externalWrite(TVar tv, Object value, List<String> trace) {
    TVar.Snapshot expected = tv.snapshot();
    List<TVar.Watch> deferred = new ArrayList<>();
    tv.commitLock.lock();
    try {
      check("external write applied", tv.applyWriteLocked(expected.version, value, deferred), tv);
    } finally {
      tv.commitLock.unlock();
    }
    TVar.wakeDeferred(deferred, trace);
  }

  private static void ancestorAndGrandparentValues() {
    List<String> trace = new ArrayList<>();
    TVar grandparent = new TVar("initial-grandparent", trace);
    TVar nearest = new TVar("initial-nearest", trace);
    TVar nullWrite = new TVar("initial-null", trace);
    StmTxn root = new StmTxn(trace);
    root.write(grandparent, "grandparent-pending");
    root.write(nearest, "grandparent-nearest");
    root.write(nullWrite, null);

    StmTxn parent = root.beginOrElse();
    parent.write(nearest, "parent-pending");
    StmTxn child = parent.beginOrElse();
    check("read inherits grandparent write", "grandparent-pending".equals(child.read(grandparent)), child.readsSnapshot());
    check("read selects nearest pending write", "parent-pending".equals(child.read(nearest)), child.readsSnapshot());
    check("read preserves pending null", child.read(nullWrite) == null, child.readsSnapshot());
    check("null pending write has a read dependency", child.readsSnapshot().containsKey(nullWrite), child.readsSnapshot());
    check("inherited grandparent value is cached in child log", "grandparent-pending".equals(child.writesSnapshot().get(grandparent)), child.writesSnapshot());
    check("inherited null update is cached by key presence", child.writesSnapshot().containsKey(nullWrite) && child.writesSnapshot().get(nullWrite) == null, child.writesSnapshot());
    check("inherited snapshot identity", child.readsSnapshot().get(grandparent) == root.readsSnapshot().get(grandparent), "snapshot was not copied");

    child.write(grandparent, "child-pending");
    parent.mergeChild(child);
    check("child write visible in parent", "child-pending".equals(parent.read(grandparent)), parent.writesSnapshot());
    root.mergeChild(parent);
    check("merged child write visible at root", "child-pending".equals(root.read(grandparent)), root.writesSnapshot());
    check("merged nearest parent write visible at root", "parent-pending".equals(root.read(nearest)), root.writesSnapshot());
    check("merged null write remains null", root.read(nullWrite) == null, root.writesSnapshot());
    check("nested merge commits", root.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, trace);
    check("grandparent TVar committed", "child-pending".equals(grandparent.readRaw()), grandparent.readRaw());
    check("nearest TVar committed", "parent-pending".equals(nearest.readRaw()), nearest.readRaw());
    check("null TVar write committed", nullWrite.readRaw() == null, nullWrite.readRaw());
  }

  private static void discardedChildWritesStayLocal() {
    List<String> trace = new ArrayList<>();
    TVar tv = new TVar("initial", trace);
    StmTxn parent = new StmTxn(trace);
    parent.write(tv, "parent-pending");
    StmTxn discarded = parent.beginOrElse();
    discarded.write(tv, "discarded-child");
    check("child reads its local write", "discarded-child".equals(discarded.read(tv)), discarded.readsSnapshot());
    check("unmerged child does not change parent", "parent-pending".equals(parent.read(tv)), parent.writesSnapshot());
    check("discarded child leaves parent commit valid", parent.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, trace);
    check("discarded child write was not published", "parent-pending".equals(tv.readRaw()), tv.readRaw());
  }

  private static void inheritedSnapshotSurvivesExternalCommit() {
    List<String> trace = new ArrayList<>();
    TVar tv = new TVar("base", trace);
    StmTxn parent = new StmTxn(trace);
    check("parent initial read", "base".equals(parent.read(tv)), parent.readsSnapshot());
    TVar.Snapshot expected = parent.readsSnapshot().get(tv);
    externalWrite(tv, "external-commit", trace);

    StmTxn child = parent.beginOrElse();
    check("child reads inherited snapshot value", "base".equals(child.read(tv)), child.readsSnapshot());
    check("child copied exact inherited snapshot", child.readsSnapshot().get(tv) == expected, child.readsSnapshot().get(tv));
    child.write(tv, "child-write");
    parent.mergeChild(child);
    check("stale inherited snapshot aborts commit", parent.finish(fiber(), false) == StmTxn.Outcome.ABORTED, trace);
    check("external commit remains published", "external-commit".equals(tv.readRaw()), tv.readRaw());
  }

  /** Builds a condemned parent: stale old-branch read merged with a new-branch write. */
  private static StmTxn condemnedParent(TVar tv, List<String> trace) {
    StmTxn parent = new StmTxn(trace);
    StmTxn oldBranch = parent.beginOrElse();
    StmTxn newBranch = parent.beginOrElse();
    check("old branch read", "before".equals(oldBranch.read(tv)), oldBranch.readsSnapshot());
    externalWrite(tv, "after", trace);
    check("new branch read", "after".equals(newBranch.read(tv)), newBranch.readsSnapshot());
    newBranch.write(tv, "invalid-child-write");
    parent.mergeReads(oldBranch);
    parent.mergeChild(newBranch);
    check("inconsistent child write was rejected", !parent.writesSnapshot().containsKey(tv), parent.writesSnapshot());
    return parent;
  }

  private static void conflictingMergeCannotCommitOrPark() {
    // ABORTED path uses its own condemned parent: finish() is consumptive
    // (W17-4/W21-3 pool scrub), so reusing one root across two terminal
    // outcomes observes the scrubbed empty log instead of the condemnation.
    List<String> traceAbort = new ArrayList<>();
    TVar tvAbort = new TVar("before", traceAbort);
    StmTxn parentAbort = condemnedParent(tvAbort, traceAbort);
    check("condemned transaction cannot commit", parentAbort.finish(fiber(), false) == StmTxn.Outcome.ABORTED, traceAbort);
    check("abort leaves concurrent value intact", "after".equals(tvAbort.readRaw()), tvAbort.readRaw());

    // CONFLICT/retry paths use a fresh condemned parent that has never finished.
    List<String> trace = new ArrayList<>();
    TVar tv = new TVar("before", trace);
    StmTxn parent = condemnedParent(tv, trace);
    Fiber retryFiber = fiber();
    check("condemned retry conflicts rather than parks", parent.finish(retryFiber, true) == StmTxn.Outcome.CONFLICT, trace);
    check("invalid retry registered no blocked TVar", retryFiber.blockedOn == null, retryFiber.blockedOn);
    check("invalid retry registered no watches", retryFiber.stmWatchTokens == null || retryFiber.stmWatchTokens.isEmpty(), retryFiber.stmWatchTokens);
    parent.requestRetry();
    check("condemned requested retry conflicts", parent.finish(fiber(), false) == StmTxn.Outcome.CONFLICT, trace);
    check("conflict leaves concurrent value intact", "after".equals(tv.readRaw()), tv.readRaw());
  }

  /**
   * INV-QUAL-007 triad for the consumptive-finish pool contract (regression:
   * reusing a root after ABORTED no longer observes CONFLICT; positive: a
   * fresh condemned root still conflicts; negative: an empty retry aborts
   * rather than parking forever).
   */
  private static void consumptiveFinishTriad() {
    List<String> trace = new ArrayList<>();
    TVar tv = new TVar("before", trace);
    StmTxn parent = condemnedParent(tv, trace);
    check("triad: condemned aborts",
        parent.finish(fiber(), false) == StmTxn.Outcome.ABORTED, trace);
    check("triad: + abort scrubs reads",
        parent.readsSnapshot().isEmpty(), parent.readsSnapshot());
    check("triad: + abort scrubs writes",
        parent.writesSnapshot().isEmpty(), parent.writesSnapshot());
    // Regression: reuse after a terminal ABORTED sees the scrubbed empty
    // log (empty-read retry => ABORTED via M9), never the old CONFLICT.
    Fiber reuseFiber = fiber();
    check("triad: regression reuse after abort stays ABORTED",
        parent.finish(reuseFiber, true) == StmTxn.Outcome.ABORTED, trace);
    // Positive: a fresh condemned root still conflicts on retry.
    List<String> trace2 = new ArrayList<>();
    TVar tv2 = new TVar("before", trace2);
    StmTxn fresh = condemnedParent(tv2, trace2);
    check("triad: + fresh condemned conflicts",
        fresh.finish(fiber(), true) == StmTxn.Outcome.CONFLICT, trace2);
    // Negative: an empty read set retry aborts rather than parking forever.
    StmTxn empty = new StmTxn(new ArrayList<>());
    check("triad: - empty retry aborts",
        empty.finish(fiber(), true) == StmTxn.Outcome.ABORTED, "parked");
  }

  private static void mergeReadsFindsConflictingGrandparentEntry() {
    List<String> trace = new ArrayList<>();
    TVar tv = new TVar("grandparent-before", trace);
    StmTxn root = new StmTxn(trace);
    root.recordRead(tv, tv.snapshot());
    externalWrite(tv, "grandparent-after", trace);

    StmTxn intermediate = root.beginOrElse();
    StmTxn leaf = intermediate.beginOrElse();
    leaf.recordRead(tv, tv.snapshot());
    check("intermediate initially has no local snapshot", !intermediate.readsSnapshot().containsKey(tv), intermediate.readsSnapshot());
    intermediate.mergeReads(leaf);
    check("conflict condemns grandparent owner", root.finish(fiber(), false) == StmTxn.Outcome.ABORTED, trace);
    Fiber retryFiber = fiber();
    check("intermediate retry detects grandparent condemnation", intermediate.finish(retryFiber, true) == StmTxn.Outcome.CONFLICT, trace);
    check("grandparent conflict retry leaves TVar unblocked", retryFiber.blockedOn == null, retryFiber.blockedOn);
    check("grandparent conflict retry registers no watches", retryFiber.stmWatchTokens == null || retryFiber.stmWatchTokens.isEmpty(), retryFiber.stmWatchTokens);
    check("grandparent remains unchanged by merge", "grandparent-after".equals(tv.readRaw()), tv.readRaw());
  }

  private static void compatibleMergeWritesBackOriginal() {
    List<String> trace = new ArrayList<>();
    Object original = new Object();
    TVar tv = new TVar(original, trace);
    StmTxn parent = new StmTxn(trace);
    parent.write(tv, "temporary-parent-write");
    StmTxn child = parent.beginOrElse();
    child.write(tv, original);
    parent.mergeChild(child);
    check("compatible child write replaces parent pending write", parent.read(tv) == original, parent.writesSnapshot());
    check("compatible merge commits", parent.finish(fiber(), false) == StmTxn.Outcome.COMMITTED, trace);
    check("write back to original value was retained", tv.readRaw() == original, tv.readRaw());
  }

  public static void main(String[] args) {
    ancestorAndGrandparentValues();
    discardedChildWritesStayLocal();
    inheritedSnapshotSurvivesExternalCommit();
    conflictingMergeCannotCommitOrPark();
    mergeReadsFindsConflictingGrandparentEntry();
    compatibleMergeWritesBackOriginal();
    consumptiveFinishTriad();
    System.out.println("stm-child-log-cases " + passed);
  }
}
