// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * JSTG-level admission coverage for the Revision 3 tail-bottom exemption
 * (Goal 0024): a tail {@code App} that is an exact-saturated call to a
 * resolved top-level FUNCTION whose defining closure carries {@code
 * dead_end:true} is exempt from the result-representation check, because
 * the callee never returns to the tail context.
 *
 * <p>Every case builds real {@code Doc}/expression shapes by hand and drives
 * them through {@link Admission#admitBind} only: no builds, no GHC, no
 * pipeline runs. Positives assert admission (a null verdict refusal);
 * negatives pin the exact longstanding diagnostic text, byte-for-byte.
 *
 * <p>Contract source: the delegation brief's adopted narrow extension. The
 * brief's TAIL-BOTTOM-ADOPTED / TAIL-BOTTOM-WIRING goal lines and the
 * {@code $wfit166Bits} corpus geometry are absent from this checkout
 * (verified at the base commit: no TAIL-BOTTOM marker and no fit166 string
 * anywhere in the tree), so names, arities, and reps below are pinned from
 * the brief itself and cite it per case.
 *
 * <p>Status: RED / unverified. Source-only authoring, checked by re-reading
 * against the {@link Admission} signatures; no javac/java run was performed
 * (none permitted for this slice). The coordinator's assembled batch runs
 * this check; intake findings are fixed on this same file.
 */
public final class DeadEndTailCallCheck {
  private DeadEndTailCallCheck() {}

  private static int checks;

  public static void main(String[] args) {
    tailBottomPositive();
    tupleThrowerPositive();
    identicalShapeWithoutClaimRefuses();
    ordinaryMismatchUnchanged();
    underSaturatedDeadEndKeepsPapPath();
    overSaturatedDeadEndKeepsApplyPath();
    papPrefixStillChecked();
    emptyAltsDeadEndAdmits();
    emptyAltsWithoutClaimRefuses();
    scrutineeMismatchStillRefuses();
    capacityResultsBoundaryAdmits();
    capacityResultsWordOverflowRefuses();
    capacityResultsRefOverflowRefuses();
    capacityArgsBoundaryAdmits();
    capacityArgsWordOverflowRefuses();
    capacityArgsRefOverflowRefuses();
    System.out.println("DeadEndTailCallCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("PASS " + name);
  }

  /**
   * Admits {@code bind} and returns the verdict refusal (null when admitted).
   * An unexpected {@link Admission.Inconsistent} fails loudly with its text.
   */
  private static String admit(Doc doc, Bind bind) {
    try {
      return new Admission(Map.of(doc.module(), doc)).admitBind(doc, bind).refusal();
    } catch (Admission.Inconsistent e) {
      throw new AssertionError("unexpected Inconsistent: " + e.getMessage(), e);
    }
  }

  /**
   * Admits {@code bind}, which must throw {@link Admission.Inconsistent}, and
   * returns the exact diagnostic text. Admission (with or without a per-binding
   * refusal) fails.
   */
  private static String inconsistent(Doc doc, Bind bind) {
    try {
      String refusal = new Admission(Map.of(doc.module(), doc)).admitBind(doc, bind).refusal();
      throw new AssertionError("admitted (refusal " + refusal + "), expected Inconsistent");
    } catch (Admission.Inconsistent e) {
      return e.getMessage();
    }
  }

  private static Ident gid(String name) {
    return new Ident("M:" + name, "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    return new Ident("local:" + name, "binding", null, null, "v", name, null, 0);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  private static Lit nullAddr() {
    return new Lit("null-addr", null, null, null, null, null, null, null);
  }

  /** A top-level re-entrant function binding with binder reps equal to its result reps. */
  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, boolean deadEnd, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "dont-care", List.of(), formals, body, typeReps, deadEnd));
  }

  private static Doc doc(List<Bind> binds) {
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Jstg.Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc docWithCtors(List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        ctors, Map.of(), Map.of(), new Jstg.Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** The caller binding of the two-binding documents built below (callee first, caller second). */
  private static Bind secondBind(Doc doc) {
    return ((BindGroup) doc.bindings().get(0)).binds().get(1);
  }

  /**
   * Brief section 1 geometry: the unchanged compact 5-result
   * {@code $wfit166Bits} / {@code patError} shape. The caller is a re-entrant
   * worker whose result type is [int,lifted,lifted,int,int]; its body is a
   * tail {@code App} that is an exact-saturated call (one {@code addr}
   * actual for one {@code addr} formal) to the resolved top-level FUNCTION
   * {@code patError} with {@code typeReps [lifted]}. Only the
   * {@code dead_end} claim varies between the positive and the negative.
   */
  private static Doc fiveResultDoc(boolean deadEnd) {
    Ident callee = gid("patError");
    Ident caller = gid("$wfit166Bits");
    Bind bottom = fun(callee, List.of(localBinder(lid("a"), List.of(Rep.ADDR))),
        List.of(Rep.LIFTED), deadEnd, new LitE(intLit("0")));
    Ident msg = lid("msg");
    List<Rep> want = List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.INT, Rep.INT);
    Bind worker = fun(caller, List.of(localBinder(msg, List.of(Rep.ADDR))), want, false,
        new App(callee, List.of(new VarArg(msg))));
    return doc(List.of(bottom, worker));
  }

  private static void tailBottomPositive() {
    Doc lifted = fiveResultDoc(true);
    check("tail-bottom positive admits the saturated dead_end 5-result tail call",
        admit(lifted, secondBind(lifted)) == null);
  }

  private static void identicalShapeWithoutClaimRefuses() {
    Doc plain = fiveResultDoc(false);
    check("identical shape without dead_end refuses with the ordinary mismatch",
        ("M.$wfit166Bits: call of M.patError returns representations [lifted],"
            + " and its caller returns [int, lifted, lifted, int, int]")
            .equals(inconsistent(plain, secondBind(plain))));
  }

  private static void tupleThrowerPositive() {
    // Brief section 2: a throwing partial function returning an unboxed
    // tuple (# Word#, r #). The caller scrutinises a saturated call on the
    // normal path (the multi continuation takes the tuple apart with
    // matching reps: ordinary admission, no exemption needed), takes the
    // tuple apart in a data alternative whose right-hand side is a normal
    // non-throwing branch, and tail-calls the same dead_end callee from the
    // default branch against the mismatched concrete tail want [int]. The
    // throw escapes the caller: no handler wraps the tail call, so any
    // catch sits outside the caller.
    Ident callee = gid("tuplePartial");
    Ident caller = gid("tupleCaller");
    List<Rep> tuple = List.of(Rep.WORD, Rep.LIFTED);
    Bind partial = fun(callee, List.of(localBinder(lid("d"), List.of(Rep.INT))),
        tuple, true, new LitE(intLit("0")));
    Ident conId = new Ident("tuple2", "constructor", "u", "M", "d", "(#, #)", null, -1);
    Constructor tupleCon = new Constructor(conId, null, 0, 2, tuple, "tuple");
    CaseE body = new CaseE(
        new App(callee, List.of(new LitArg(intLit("1")))),
        localBinder(lid("c"), tuple),
        new AltType("multi", 2, null, null),
        List.of(
            new Alt("data", conId, null,
                List.of(localBinder(lid("w"), List.of(Rep.WORD)),
                    localBinder(lid("r"), List.of(Rep.LIFTED))),
                new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new App(callee, List.of(new LitArg(intLit("2")))))));
    Bind top = fun(caller, List.of(localBinder(lid("n"), List.of(Rep.INT))),
        List.of(Rep.INT), false, body);
    Doc mixed = docWithCtors(List.of(partial, top), Map.of(conId.key(), tupleCon));
    check("tuple thrower admits the matching scrutinee, the normal branch, and the dead_end tail call",
        admit(mixed, top) == null);
  }

  private static void ordinaryMismatchUnchanged() {
    // Brief section 4: an ordinary (non-dead-end) callee with a concrete
    // tail mismatch refuses with the longstanding message, pinned
    // byte-for-byte apart from names and reps.
    Ident callee = gid("nOrd");
    Ident caller = gid("cOrd");
    Bind normal = fun(callee, List.of(localBinder(lid("x"), List.of(Rep.INT))),
        List.of(Rep.WORD), false, new LitE(intLit("0")));
    Ident n = lid("n");
    Bind top = fun(caller, List.of(localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), false, new App(callee, List.of(new VarArg(n))));
    Doc d = doc(List.of(normal, top));
    check("ordinary tail mismatch refuses with the unchanged message",
        "M.cOrd: call of M.nOrd returns representations [word], and its caller returns [int]"
            .equals(inconsistent(d, top)));
  }

  private static void underSaturatedDeadEndKeepsPapPath() {
    // Brief section 5: an under-saturated dead_end-marked call keeps the PAP
    // path with no result check: it admits exactly as before even though the
    // callee's concrete [word] result mismatches the [int] tail want.
    Ident callee = gid("qPap");
    Ident caller = gid("cPap");
    Bind q = fun(callee,
        List.of(localBinder(lid("a"), List.of(Rep.INT)), localBinder(lid("b"), List.of(Rep.INT))),
        List.of(Rep.WORD), true, new LitE(intLit("0")));
    Ident n = lid("n");
    Bind top = fun(caller, List.of(localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), false, new App(callee, List.of(new VarArg(n))));
    Doc d = doc(List.of(q, top));
    check("under-saturated dead_end call keeps the PAP path (no result check)",
        admit(d, top) == null);
  }

  private static void overSaturatedDeadEndKeepsApplyPath() {
    // Brief section 5: an over-saturated dead_end-marked call keeps the
    // APPLY path with no result check: the surplus argument is retained and
    // the concrete [word]/[int] result mismatch is not consulted.
    Ident callee = gid("qAp");
    Ident caller = gid("cAp");
    Bind q = fun(callee, List.of(localBinder(lid("a"), List.of(Rep.INT))),
        List.of(Rep.WORD), true, new LitE(intLit("0")));
    Ident n = lid("n");
    Bind top = fun(caller, List.of(localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), false,
        new App(callee, List.of(new VarArg(n), new LitArg(intLit("7")))));
    Doc d = doc(List.of(q, top));
    check("over-saturated dead_end call keeps the APPLY path (no result check)",
        admit(d, top) == null);
  }

  private static void papPrefixStillChecked() {
    // Brief section 5: the PAP path still checks the supplied argument
    // prefix even when the callee carries dead_end. A mismatched prefix
    // throws the ordinary argument diagnostic, pinned byte-for-byte.
    Ident callee = gid("qPapArg");
    Ident caller = gid("cPapArg");
    Bind q = fun(callee,
        List.of(localBinder(lid("a"), List.of(Rep.INT)), localBinder(lid("b"), List.of(Rep.INT))),
        List.of(Rep.WORD), true, new LitE(intLit("0")));
    Bind top = fun(caller, List.of(localBinder(lid("n"), List.of(Rep.INT))),
        List.of(Rep.INT), false, new App(callee, List.of(new LitArg(wordLit("1")))));
    Doc d = doc(List.of(q, top));
    check("under-saturated dead_end call still checks its argument prefix",
        "M.cPapArg: call of M.qPapArg passes representations [word], and the binding takes [int]"
            .equals(inconsistent(d, top)));
  }

  /**
   * Brief section 5 empty-alts legs: a case with no alternatives over a
   * saturated call whose binder reps equal the callee's concrete [lifted]
   * result. Only the {@code dead_end} claim varies between the legs.
   */
  private static Doc emptyAltsDoc(boolean deadEnd) {
    Ident callee = gid("eBottom");
    Ident caller = gid("cEmpty");
    Bind bottom = fun(callee, List.of(localBinder(lid("a"), List.of(Rep.LIFTED))),
        List.of(Rep.LIFTED), deadEnd, new LitE(intLit("0")));
    Ident x = lid("x");
    CaseE body = new CaseE(new App(callee, List.of(new VarArg(x))),
        localBinder(lid("e"), List.of(Rep.LIFTED)), new AltType("poly", 0, null, null), List.of());
    Bind top = fun(caller, List.of(localBinder(x, List.of(Rep.LIFTED))),
        List.of(Rep.INT), false, body);
    return doc(List.of(bottom, top));
  }

  private static void emptyAltsDeadEndAdmits() {
    Doc d = emptyAltsDoc(true);
    check("empty-alts case over a dead_end call still admits", admit(d, secondBind(d)) == null);
  }

  private static void emptyAltsWithoutClaimRefuses() {
    Doc d = emptyAltsDoc(false);
    check("empty-alts case without a dead_end claim still refuses with the rule text",
        "case with no alternatives calls M.eBottom, which carries no dead_end claim"
            .equals(admit(d, secondBind(d))));
  }

  private static void scrutineeMismatchStillRefuses() {
    // Brief section 5 tail-only scoping discriminator: a scrutinee-position
    // call to a dead_end-marked callee whose concrete [lifted] result
    // mismatches the case continuation's [int] STILL refuses with the
    // ordinary scrutinee diagnostic, pinned byte-for-byte. The exemption is
    // tail-only; this leg must never start admitting.
    Ident callee = gid("sBottom");
    Ident caller = gid("cScrut");
    Bind bottom = fun(callee, List.of(localBinder(lid("x"), List.of(Rep.INT))),
        List.of(Rep.LIFTED), true, new LitE(intLit("0")));
    CaseE body = new CaseE(new App(callee, List.of(new LitArg(intLit("1")))),
        localBinder(lid("s"), List.of(Rep.INT)), new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    Bind top = fun(caller, List.of(localBinder(lid("n"), List.of(Rep.INT))),
        List.of(Rep.INT), false, body);
    Doc d = doc(List.of(bottom, top));
    check("scrutinee-position dead_end mismatch still refuses (tail-only exemption)",
        ("M.cScrut: call of M.sBottom returns representations [lifted],"
            + " and its case continuation takes [int]")
            .equals(inconsistent(d, top)));
  }

  /** A lane bank: {@code words} INT lanes followed by {@code refs} LIFTED lanes. */
  private static List<Rep> bank(int words, int refs) {
    List<Rep> out = new ArrayList<>();
    for (int i = 0; i < words; i++) {
      out.add(Rep.INT);
    }
    for (int i = 0; i < refs; i++) {
      out.add(Rep.LIFTED);
    }
    return List.copyOf(out);
  }

  private static List<Binder> params(List<Rep> reps) {
    List<Binder> out = new ArrayList<>();
    for (int i = 0; i < reps.size(); i++) {
      out.add(localBinder(lid("a" + i), List.of(reps.get(i))));
    }
    return List.copyOf(out);
  }

  /**
   * Brief section 6 shape: a caller with the given argument and result banks
   * whose body is a mismatched dead_end tail call (a null-address literal
   * for the {@code addr} formal, so no parameter is consumed). The capacity
   * gates must fire identically to the pre-exemption logic: the exemption
   * raises, lowers, or bypasses no capacity.
   */
  private static Doc capDoc(String callerName, List<Rep> argReps, List<Rep> typeReps) {
    Ident callee = gid("capBot");
    Bind bottom = fun(callee, List.of(localBinder(lid("f"), List.of(Rep.ADDR))),
        List.of(Rep.LIFTED), true, new LitE(intLit("0")));
    Bind top = fun(gid(callerName), params(argReps), typeReps, false,
        new App(callee, List.of(new LitArg(nullAddr()))));
    return doc(List.of(bottom, top));
  }

  private static void capacityResultsBoundaryAdmits() {
    // 64 word + 64 ref results: exactly at capacity in each lane, so the
    // result gate passes and the dead_end tail mismatch is exempt: ADMIT.
    Doc d = capDoc("cCapRes", List.of(Rep.INT), bank(64, 64));
    check("64+64 result lanes with a dead_end tail mismatch admit", admit(d, secondBind(d)) == null);
  }

  private static void capacityResultsWordOverflowRefuses() {
    // 65 word results: the frozen result-capacity refusal fires before the
    // body is ever reached, even with a dead_end tail call in the body.
    Doc d = capDoc("cCapResW", List.of(Rep.INT), bank(65, 0));
    check("65 word results refuse on capacity despite the dead_end tail call",
        "more results than registers (64 per lane)".equals(admit(d, secondBind(d))));
  }

  private static void capacityResultsRefOverflowRefuses() {
    Doc d = capDoc("cCapResR", List.of(Rep.INT), bank(0, 65));
    check("65 ref results refuse on capacity despite the dead_end tail call",
        "more results than registers (64 per lane)".equals(admit(d, secondBind(d))));
  }

  private static void capacityArgsBoundaryAdmits() {
    // 64 word + 64 ref arguments: exactly at capacity in each lane, so the
    // argument gate passes and the dead_end tail mismatch is exempt: ADMIT.
    Doc d = capDoc("cCapArg", bank(64, 64), List.of(Rep.INT));
    check("64+64 argument lanes with a dead_end tail mismatch admit", admit(d, secondBind(d)) == null);
  }

  private static void capacityArgsWordOverflowRefuses() {
    Doc d = capDoc("cCapArgW", bank(65, 0), List.of(Rep.INT));
    check("65 word arguments refuse on capacity despite the dead_end tail call",
        "more arguments than registers (64 per lane)".equals(admit(d, secondBind(d))));
  }

  private static void capacityArgsRefOverflowRefuses() {
    Doc d = capDoc("cCapArgR", bank(0, 65), List.of(Rep.INT));
    check("65 ref arguments refuse on capacity despite the dead_end tail call",
        "more arguments than registers (64 per lane)".equals(admit(d, secondBind(d))));
  }
}
