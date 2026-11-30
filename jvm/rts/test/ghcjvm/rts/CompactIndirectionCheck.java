// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Settled ordinary-indirection copy controls through the real compact session.
 * Synthetic publications use the existing claim/UPDATE seam; no thunk body
 * runs. These are target-contract expectations, not executed native evidence.
 */
public final class CompactIndirectionCheck {
  private CompactIndirectionCheck() {}

  private static int checks;
  private static int bodyEntries;
  private static int infoReads;
  private static final Info LEAF = Info.constructor("Ind.Leaf", 1,
      new byte[] {Abi.REP_INT}, new String[] {"int"});
  private static final Info PAIR = Info.constructor("Ind.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  private static final Info NODE = Info.constructor("Ind.Node", 1,
      new byte[] {Abi.REP_REF}, new String[] {"lifted"});

  private record Target(Object region, CompactGraphStorage storage) {}
  private record Copy(int status, Fiber fiber) {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static Target target() {
    Object region = CompactRegionOps.newRegion(0);
    return new Target(region, new CompactGraphStorage(region));
  }

  private static Con leaf(long value) {
    return Con.make(LEAF, new long[] {value}, new Object[0]);
  }

  private static Con pair(Object left, Object right) {
    return Con.make(PAIR, new long[0], new Object[] {left, right});
  }

  private static final class NeverEntered extends Code {
    @Override public int run(int label, Fiber f) {
      bodyEntries++;
      throw new AssertionError("compact entered an ordinary thunk body");
    }

    @Override public Info info(int label) {
      infoReads++;
      throw new AssertionError("compact requested ordinary thunk code info");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name));
  }

  /** Claim and complete the existing UPDATE frame without executing the body. */
  private static void settle(Thunk thunk, Object payload) {
    Fiber publisher = new Fiber(1000, 1000, false);
    check("publication claims thunk", thunk.enter(publisher) == Abi.CONTINUE);
    check("publication owner", thunk.blackholeOwner() == publisher);
    publisher.r[0] = payload;
    Info update = ThunkUpdate.frame();
    check("publication update", update.code.run(update.label, publisher) == Abi.RETURN);
    check("publication balanced stack", publisher.depthWords() == 0 && publisher.depthRefs() == 0);
    check("publication settled", thunk.stateAcquire() == Thunk.INDIRECTION
        && thunk.payload() == payload && thunk.blackholeOwner() == null);
  }

  private static Thunk settled(String name, Object payload) {
    Thunk thunk = thunk(name);
    settle(thunk, payload);
    return thunk;
  }

  private static Copy copy(Target target, Object root, boolean sharing) {
    Fiber fiber = new Fiber(1000, 1000, false);
    fiber.r[0] = new Object();
    int status = CompactGraphOps.copyInto(fiber, target.region(), root,
        sharing ? CompactGraphOps.FLAG_SHARING : 0);
    check("copy preserves stack", fiber.depthWords() == 0 && fiber.depthRefs() == 0);
    check("copy installs no continuation", fiber.next == null);
    check("copy does not enter body", bodyEntries == 0 && infoReads == 0);
    return new Copy(status, fiber);
  }

  private static void refused(Target target, Object root, String diagnostic) {
    long words = target.storage().usedWords();
    int members = target.storage().memberCount();
    Copy result = copy(target, root, true);
    check("refusal status", result.status() == Abi.FAULT);
    check("refusal diagnostic", result.fiber().faultMessage() != null
        && result.fiber().faultMessage().contains(diagnostic));
    check("refusal clears result", result.fiber().r[0] == null);
    check("refusal restores storage", target.storage().usedWords() == words
        && target.storage().memberCount() == members);
  }

  private static void rootAndChild() {
    Target direct = target();
    Con source = leaf(42);
    Copy control = copy(direct, source, true);
    check("direct constructor control", control.status() == Abi.RETURN
        && control.fiber().r[0] instanceof Con.W1 word && word.w0 == 42);
    check("direct charge", direct.storage().usedWords() == 2 && direct.storage().memberCount() == 1);

    Target indirect = target();
    Thunk root = settled("Ind.root", source);
    Copy result = copy(indirect, root, true);
    check("settled root copied", result.status() == Abi.RETURN
        && result.fiber().r[0] instanceof Con.W1 word && word.w0 == 42 && word != source);
    check("wrapper uncharged", indirect.storage().usedWords() == direct.storage().usedWords()
        && indirect.storage().memberCount() == direct.storage().memberCount());
    check("source state unchanged", root.stateAcquire() == Thunk.INDIRECTION && root.payload() == source);
    check("source membership unchanged", source.compactOwner() == null);

    Target childTarget = target();
    Con childRoot = Con.make(NODE, new long[0], new Object[] {root});
    Copy child = copy(childTarget, childRoot, true);
    check("settled child copied", child.status() == Abi.RETURN
        && child.fiber().r[0] instanceof Con.R1);
    Con.R1 copied = (Con.R1) child.fiber().r[0];
    check("settled child value", copied.r0 instanceof Con.W1 word && word.w0 == 42);
    check("child exact charge", childTarget.storage().usedWords() == 4
        && childTarget.storage().memberCount() == 2);
  }

  private static void aliases() {
    for (boolean sharing : new boolean[] {false, true}) {
      Target target = target();
      Con value = leaf(7);
      Thunk first = settled("Ind.alias1", value);
      Thunk second = settled("Ind.alias2", value);
      Copy result = copy(target, pair(first, second), sharing);
      check("aliases return", result.status() == Abi.RETURN && result.fiber().r[0] instanceof Con.R2);
      Con.R2 root = (Con.R2) result.fiber().r[0];
      check("aliases values", root.r0 instanceof Con.W1 left && left.w0 == 7
          && root.r1 instanceof Con.W1 right && right.w0 == 7);
      check("aliases identity follows flag", (root.r0 == root.r1) == sharing);
      check("aliases exact words", target.storage().usedWords() == (sharing ? 5 : 7));
      check("aliases exact members", target.storage().memberCount() == (sharing ? 2 : 3));
      check("alias payloads untouched", first.payload() == value && second.payload() == value
          && first.stateAcquire() == Thunk.INDIRECTION && second.stateAcquire() == Thunk.INDIRECTION);
    }
  }

  private static void quantumAndCapturedPayload() {
    Target target = target();
    Con original = leaf(10);
    // Wave 33O publish unwraps an already-settled thunk (slots never point
    // at an evaluated thunk), so the outer/inner chain is built the way real
    // lazy returns build it: the outer alias publishes while the inner is
    // still unevaluated, then the inner settles. Hops and retention below
    // are unchanged.
    Thunk inner = thunk("Ind.inner");
    Thunk outer = settled("Ind.outer", inner);
    settle(inner, original);
    CompactCopySession session = new CompactCopySession(target.storage(), outer, true);
    CompactCopyResume resume = session.advance(1);
    check("first hop suspends", resume != null && resume.session() == session && session.totalSteps() == 1);
    check("first hop no placement", target.storage().usedWords() == 0 && target.storage().memberCount() == 0);
    resume = resume.resume(1);
    check("second hop suspends", resume != null && session.totalSteps() == 2);
    check("second hop no placement", target.storage().usedWords() == 0 && target.storage().memberCount() == 0);
    // A between-calls publication model, not an intrahop race: the queued
    // Visit must retain the payload already acquired from inner.
    Con replacement = leaf(99);
    inner.publish(replacement);
    resume = resume.resume(1);
    check("constructor visit places", resume != null && session.totalSteps() == 3
        && target.storage().usedWords() == 2 && target.storage().memberCount() == 0);
    check("last build completes", resume.resume(1) == null && session.totalSteps() == 4
        && !session.isFault());
    check("queued payload retained", session.result() instanceof Con.W1 word && word.w0 == 10);
    check("later publication untouched", inner.stateAcquire() == Thunk.INDIRECTION
        && inner.payload() == replacement && outer.payload() == inner);
  }

  private static void betweenHopApStack() {
    Target target = target();
    // Same Wave 33O chain construction as above: alias first, settle after.
    Thunk inner = thunk("Ind.republish");
    Thunk outer = settled("Ind.before-republish", inner);
    settle(inner, leaf(1));
    CompactCopySession session = new CompactCopySession(target.storage(), outer, true);
    CompactCopyResume resume = session.advance(1);
    check("republish first hop", resume != null && session.totalSteps() == 1);
    ApStack ap = new ApStack(List.of());
    inner.publishApStack(ap);
    resume = resume.resume(1);
    check("republish second hop", resume != null && session.totalSteps() == 2 && !ap.isEntered());
    check("republished AP_STACK refuses", resume.resume(1) == null && session.isFault()
        && session.totalSteps() == 3 && session.faultMessage().contains("non-constructor"));
    check("republished AP_STACK not reclaimed", !ap.isEntered() && inner.payload() == ap
        && inner.stateAcquire() == Thunk.INDIRECTION && inner.blackholeOwner() == null);
    check("republish no copy state", session.result() == null && target.storage().usedWords() == 0
        && target.storage().memberCount() == 0);
  }

  private static void refusals() {
    Target target = target();
    Thunk lazy = thunk("Ind.lazy");
    refused(target, lazy, "unevaluated thunk");
    check("UNEVALUATED unchanged", lazy.stateAcquire() == Thunk.UNEVALUATED && lazy.payload() == null);
    Thunk busy = thunk("Ind.busy");
    Fiber owner = new Fiber(1000, 1000, false);
    check("BLACKHOLE setup", busy.enter(owner) == Abi.CONTINUE);
    refused(target, busy, "unevaluated thunk");
    check("BLACKHOLE unchanged", busy.stateAcquire() == Thunk.BLACKHOLE
        && busy.blackholeOwner() == owner && owner.depthRefs() == 2 && busy.payload() == null);
    busy.revertBlackhole();
    check("BLACKHOLE cleanup frame", owner.popR() == ThunkUpdate.frame() && owner.popR() == busy);

    Thunk holder = Thunk.linkHolder();
    refused(target, holder, "unpublished link holder");
    check("unpublished holder unchanged", holder.stateAcquire() == Thunk.UNEVALUATED && holder.payload() == null);
    ApStack ap = new ApStack(List.of());
    Object[] unsupported = {null, ap, new Thunk.RaiseClosure(new HsException(HsException.USER, leaf(3))), "scalar"};
    for (Object payload : unsupported) {
      Thunk root = settled("Ind.unsupported", payload);
      refused(target, root, "non-constructor");
      check("unsupported publication unchanged", root.stateAcquire() == Thunk.INDIRECTION
          && root.payload() == payload && root.blackholeOwner() == null);
    }
    check("AP_STACK never entered", !ap.isEntered());
  }

  private static void constructorCycle() {
    Target target = target();
    Thunk back = thunk("Ind.backedge");
    Con source = Con.make(NODE, new long[0], new Object[] {back});
    settle(back, source);
    Copy result = copy(target, back, true);
    check("constructor cycle returns", result.status() == Abi.RETURN && result.fiber().r[0] instanceof Con.R1);
    Con.R1 root = (Con.R1) result.fiber().r[0];
    check("constructor cycle preserved", root != source && Thunk.isLinkHolder(root.r0)
        && Thunk.derefLinkHolder(root.r0) == root);
    check("constructor cycle charge", target.storage().usedWords() == 2 && target.storage().memberCount() == 1);
    check("constructor cycle source unchanged", back.payload() == source
        && back.stateAcquire() == Thunk.INDIRECTION && source.compactOwner() == null);
  }

  private static void indirectionCycleRollback() {
    for (boolean sharing : new boolean[] {false, true}) {
      Target target = target();
      Copy kept = copy(target, leaf(100), true);
      check("rollback baseline", kept.status() == Abi.RETURN && kept.fiber().r[0] instanceof Con);
      Con keptValue = (Con) kept.fiber().r[0];
      long beforeWords = target.storage().usedWords();
      int beforeMembers = target.storage().memberCount();
      Thunk cycle = thunk("Ind.self-cycle");
      settle(cycle, cycle);
      CompactCopySession session = new CompactCopySession(target.storage(), pair(leaf(1), cycle), sharing);
      CompactCopyResume resume = session.advance(3);
      check("rollback sibling copied first", resume != null && target.storage().usedWords() == beforeWords + 5
          && target.storage().memberCount() == beforeMembers + 1);
      long cursor = target.storage().groupFreeOffset(0);
      for (long batches = 0; resume != null && batches <= CompactGraphOps.MAX_TOTAL_STEPS / 1024 + 1; batches++) {
        resume = resume.resume(1024);
      }
      check("IND-only cycle bounded", resume == null && session.isFault()
          && session.totalSteps() == CompactGraphOps.MAX_TOTAL_STEPS + 1);
      check("IND-only cycle diagnostic", session.faultMessage().contains("steps"));
      check("IND-only cycle no result", session.result() == null);
      check("rollback preserves prior session", target.storage().usedWords() == beforeWords
          && target.storage().memberCount() == beforeMembers && target.storage().isMember(keptValue)
          && keptValue.compactOwner() == target.region());
      check("rollback retains physical holes", target.storage().groupFreeOffset(0) == cursor);
      check("cycle state unchanged", cycle.stateAcquire() == Thunk.INDIRECTION
          && cycle.payload() == cycle && cycle.blackholeOwner() == null);
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CompactIndirectionCheck");
    }
    rootAndChild();
    aliases();
    quantumAndCapturedPayload();
    betweenHopApStack();
    refusals();
    constructorCycle();
    indirectionCycleRollback();
    check("no body or info entered", bodyEntries == 0 && infoReads == 0);
    System.out.println("compact-indirection-checks " + checks);
  }
}
