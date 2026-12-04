// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-direct-worker-b3}: tight recursive and scalar
 * direct-worker lowering (see Note [Tight scalar worker materialization]
 * in {@link PureWorkerLowering} and {@link JvmDirectWorkerLowering}).
 *
 * <p>Covers the general shapes behind {@code ack} (nested non-tail
 * multi-argument recursion), {@code gcd}-style unsigned-guarded loops,
 * {@code collatz}/{@code digits} (nested variable-headed case dispatch
 * with total constant division), {@code Word64} accumulator loops,
 * {@code Double} accumulator loops, 4-argument arithmetic rotation
 * loops, sequential-guard nested joins, and {@code ByteArray}/
 * {@code Addr} primop worker loops — without naming any workload in the
 * compiler: only syntactic operand positions, primop table names, and
 * lane agreement shape the emission, and no new flags exist. Every leg
 * verifies ({@link Loader#check} plus resolver-mapped {@code
 * ClassFile.verify}; launched with {@code -Xverify:all}) and runs to
 * DONE with byte-identical results to independent plain-Java oracles.
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: representative recursive and loop JSTG workers stay
 *   compact (instruction/local/branch counts within the C2 inline
 *   budget and below their pre-change sizes), verify clean, and execute
 *   with live parity against the oracles.</li>
 *   <li>Positive (+): multi-arg scalar loops ({@code Int64}/{@code
 *   Word64}/{@code Double}), self/mutually-recursive direct calls,
 *   nested join cases, {@code ByteArray}/{@code Addr} primop workers,
 *   and the neighboring checks ({@code PerfTakRfibB2Check}, {@code
 *   GcdMediumJoinCheck}, {@code JvmDirectLoopBranchFoldCheck}, {@code
 *   Wave34AVCountedArithDirectCheck}) all stay green.</li>
 *   <li>Negative (-): malformed JSTG worker shapes, arity mismatches,
 *   invalid rep kinds, and fuel/bounds violations refuse fail-closed
 *   (loud refusal or decline-to-eager with exact results, never a
 *   miscompile, never a {@code StackOverflowError}).</li>
 * </ul>
 */
public final class PerfDirectWorkerB3Check {
  private PerfDirectWorkerB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      ackRegression();
    } catch (Throwable t) {
      check("p0: ack regression runs", false, String.valueOf(t));
    }
    try {
      wsumRegression();
    } catch (Throwable t) {
      check("p0: wsum regression runs", false, String.valueOf(t));
    }
    try {
      collatzPositive();
    } catch (Throwable t) {
      check("p0: collatz positive runs", false, String.valueOf(t));
    }
    try {
      digitsPositive();
    } catch (Throwable t) {
      check("p0: digits positive runs", false, String.valueOf(t));
    }
    try {
      w64Positive();
    } catch (Throwable t) {
      check("p0: w64 positive runs", false, String.valueOf(t));
    }
    try {
      gcdPositive();
    } catch (Throwable t) {
      check("p0: gcd positive runs", false, String.valueOf(t));
    }
    try {
      ploopPositive();
    } catch (Throwable t) {
      check("p0: ploop positive runs", false, String.valueOf(t));
    }
    try {
      pwsumPositive();
    } catch (Throwable t) {
      check("p0: pwsum positive runs", false, String.valueOf(t));
    }
    try {
      pcolPositive();
    } catch (Throwable t) {
      check("p0: pcol positive runs", false, String.valueOf(t));
    }
    try {
      pdsumPositive();
    } catch (Throwable t) {
      check("p0: pdsum positive runs", false, String.valueOf(t));
    }
    try {
      quadPositive();
    } catch (Throwable t) {
      check("p0: quad positive runs", false, String.valueOf(t));
    }
    try {
      byteArrayPositive();
    } catch (Throwable t) {
      check("p0: bytearray positive runs", false, String.valueOf(t));
    }
    try {
      addrPositive();
    } catch (Throwable t) {
      check("p0: addr positive runs", false, String.valueOf(t));
    }
    try {
      nestedJoinPositive();
    } catch (Throwable t) {
      check("p0: nested join positive runs", false, String.valueOf(t));
    }
    try {
      declineArity();
    } catch (Throwable t) {
      check("p0: arity decline runs", false, String.valueOf(t));
    }
    try {
      declineOversized();
    } catch (Throwable t) {
      check("p0: oversized decline runs", false, String.valueOf(t));
    }
    try {
      declineLane();
    } catch (Throwable t) {
      check("p0: lane decline runs", false, String.valueOf(t));
    }
    try {
      declineMalformed();
    } catch (Throwable t) {
      check("p0: malformed decline runs", false, String.valueOf(t));
    }
    try {
      deepBounce();
    } catch (Throwable t) {
      check("p0: deep bounce runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("perf-direct-worker-b3-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- builders

  private static final String MODULE = "P0B3";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", MODULE, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> WORD64 = List.of(Rep.WORD64);
  private static final List<Rep> DOUBLE = List.of(Rep.DOUBLE);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);
  private static final List<Rep> ADDR = List.of(Rep.ADDR);

  private static Doc docOf(BindGroup group) {
    return new Doc("u", MODULE, List.of(), List.of(group), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType primRep(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static Expr primDec(Ident n, Ident m, Expr cont) {
    return new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(m, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  private static Lit wordLit(String value) {
    return new Lit("number", "word", value, null, null, null, null, null);
  }

  private static Lit word64Lit(String value) {
    return new Lit("number", "word64", value, null, null, null, null, null);
  }

  private static Expr wordLe(Ident a, Ident b, Ident t, Expr isLe, Expr isGt) {
    return new CaseE(
        new OpE(primop("leWord#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT),
            null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), isLe),
            new Alt("default", null, null, List.of(), isGt)));
  }

  /** ack(m,n): two-argument nested non-tail recursion (B2 tak-shaped exits). */
  private static Doc ackDoc() {
    Ident ack = gid("ack");
    Ident m = lid("m");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident m1 = lid("m1");
    Ident n1 = lid("n1");
    Ident r = lid("r");
    // Inner nested call: ack(m-1, ack(m, n-1)) in value position.
    Expr innerCall = new CaseE(new App(ack, List.of(new VarArg(m), new VarArg(n1))),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(ack, List.of(new VarArg(m1), new VarArg(r))))));
    Expr decN = primDec(n, n1, innerCall);
    Expr recM1 = new App(ack, List.of(new VarArg(m1), new LitArg(intLit("1"))));
    Expr exitN = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), recM1),
            new Alt("default", null, null, List.of(), decN)));
    Expr decM = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(m1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), exitN)));
    Expr incN = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(t, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(m), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), incN),
            new Alt("default", null, null, List.of(), decM)));
    Bind bind = new Bind(topBinder(ack, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(m, INT), localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** wsum(i,n,acc): WORD loop with an unsigned comparison guard. */
  private static Doc wsumDoc() {
    Ident f = gid("wsum");
    Ident i = lid("i");
    Ident n = lid("n");
    Ident acc = lid("acc");
    Ident t = lid("t");
    Ident i1 = lid("i1");
    Ident a1 = lid("a1");
    Expr tailCall = new App(f, List.of(new VarArg(i1), new VarArg(n), new VarArg(a1)));
    Expr addAcc = new CaseE(
        new OpE(primop("plusWord#"), List.of(new VarArg(acc), new VarArg(i)),
            List.of(Rep.WORD), null),
        localBinder(a1, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr incI = new CaseE(
        new OpE(primop("plusWord#"), List.of(new VarArg(i), new LitArg(wordLit("1"))),
            List.of(Rep.WORD), null),
        localBinder(i1, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr body = new CaseE(
        new OpE(primop("leWord#"), List.of(new VarArg(i), new VarArg(n)), List.of(Rep.INT),
            null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), incI),
            new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    Bind bind = new Bind(topBinder(f, WORD),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(i, WORD), localBinder(n, WORD), localBinder(acc, WORD)), body,
            WORD, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** col(n,steps): collatz loop with a nested variable-headed case. */
  private static Doc collatzDoc() {
    Ident f = gid("col");
    Ident n = lid("n");
    Ident steps = lid("steps");
    Ident t = lid("t");
    Ident s1 = lid("s1");
    Ident r = lid("r");
    Ident h = lid("h");
    Ident t3 = lid("t3");
    Ident o = lid("o");
    Expr halve = new CaseE(
        new OpE(primop("quotInt#"), List.of(new VarArg(n), new LitArg(intLit("2"))),
            List.of(Rep.INT), null),
        localBinder(h, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(f, List.of(new VarArg(h), new VarArg(s1))))));
    Expr triple = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(n), new LitArg(intLit("3"))), List.of(Rep.INT),
            null),
        localBinder(t3, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(t3), new LitArg(intLit("1"))),
                    List.of(Rep.INT), null),
                localBinder(o, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(f, List.of(new VarArg(o), new VarArg(s1)))))))));
    Expr dispatchR = new CaseE(new App(r, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), halve),
            new Alt("default", null, null, List.of(), triple)));
    Expr remN = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(n), new LitArg(intLit("2"))),
            List.of(Rep.INT), null),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), dispatchR)));
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(steps), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(s1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), remN)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(steps, List.of())),
            new Alt("default", null, null, List.of(), bump)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(n, INT), localBinder(steps, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** digits(n,acc): decimal-digit sum with total constant division. */
  private static Doc digitsDoc() {
    Ident f = gid("digits");
    Ident n = lid("n");
    Ident acc = lid("acc");
    Ident t = lid("t");
    Ident r = lid("r");
    Ident q = lid("q");
    Ident a = lid("a");
    Expr tailCall = new App(f, List.of(new VarArg(q), new VarArg(a)));
    Expr addAcc = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(r)), List.of(Rep.INT), null),
        localBinder(a, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr quotN = new CaseE(
        new OpE(primop("quotInt#"), List.of(new VarArg(n), new LitArg(intLit("10"))),
            List.of(Rep.INT), null),
        localBinder(q, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr remN = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(n), new LitArg(intLit("10"))),
            List.of(Rep.INT), null),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), quotN)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), remN)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(n, INT), localBinder(acc, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** w64(i,limit,acc): WORD64 accumulator loop with an unsigned guard. */
  private static Doc w64Doc() {
    Ident f = gid("w64");
    Ident i = lid("i");
    Ident limit = lid("limit");
    Ident acc = lid("acc");
    Ident t = lid("t");
    Ident i1 = lid("i1");
    Ident a1 = lid("a1");
    Expr tailCall = new App(f, List.of(new VarArg(i1), new VarArg(limit), new VarArg(a1)));
    Expr addAcc = new CaseE(
        new OpE(primop("plusWord64#"), List.of(new VarArg(acc), new VarArg(i)),
            List.of(Rep.WORD64), null),
        localBinder(a1, WORD64), primRep(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr incI = new CaseE(
        new OpE(primop("plusWord64#"),
            List.of(new VarArg(i), new LitArg(word64Lit("1"))),
            List.of(Rep.WORD64), null),
        localBinder(i1, WORD64), primRep(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr body = new CaseE(
        new OpE(primop("leWord64#"), List.of(new VarArg(i), new VarArg(limit)),
            List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), incI),
            new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    Bind bind = new Bind(topBinder(f, WORD64),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(i, WORD64), localBinder(limit, WORD64),
                localBinder(acc, WORD64)),
            body, WORD64, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** q4(a,b,c,n): four-argument arithmetic rotation loop. */
  private static Doc quadDoc() {
    Ident f = gid("q4");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident s = lid("s");
    Ident n1 = lid("n1");
    Expr tailCall = new App(f,
        List.of(new VarArg(b), new VarArg(c), new VarArg(s), new VarArg(n1)));
    Expr decN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr addAB = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        localBinder(s, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), decN)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), addAB)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, INT), localBinder(b, INT), localBinder(c, INT),
                localBinder(n, INT)),
            body, INT, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /**
   * Top-level forwarder plus a self-tail loop: the loop SCC gains a
   * caller outside itself, which is exactly when {@code $pureRec}
   * workers engage (a self-only SCC keeps the eager path). The loop
   * bodies mirror the proven direct shapes above.
   */
  private static Doc ploopDoc() {
    Ident top = gid("ptop");
    Ident loop = gid("ploop");
    Ident n = lid("n");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident t = lid("t");
    Ident ab = lid("ab");
    Ident n1 = lid("n1");
    Expr tailCall = new App(loop, List.of(new VarArg(b), new VarArg(ab), new VarArg(n1)));
    Expr decN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr addAB = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        localBinder(ab, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), decN)));
    Expr loopBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), addAB)));
    Bind loopBind = new Bind(topBinder(loop, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, INT), localBinder(b, INT), localBinder(n, INT)), loopBody,
            INT, false));
    Expr topBody = new App(loop,
        List.of(new LitArg(intLit("0")), new LitArg(intLit("1")), new VarArg(n)));
    Bind topBind = new Bind(topBinder(top, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), topBody, INT,
            false));
    return docOf(new BindGroup(true, List.of(topBind, loopBind)));
  }

  /** Top-level forwarder plus the WORD unsigned-guard loop. */
  private static Doc pwsumDoc() {
    Ident top = gid("pwtop");
    Ident f = gid("pwsum");
    Ident n = lid("n");
    Ident i = lid("i");
    Ident acc = lid("acc");
    Ident t = lid("t");
    Ident i1 = lid("i1");
    Ident a1 = lid("a1");
    Expr tailCall = new App(f, List.of(new VarArg(i1), new VarArg(n), new VarArg(a1)));
    Expr addAcc = new CaseE(
        new OpE(primop("plusWord#"), List.of(new VarArg(acc), new VarArg(i)),
            List.of(Rep.WORD), null),
        localBinder(a1, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr incI = new CaseE(
        new OpE(primop("plusWord#"), List.of(new VarArg(i), new LitArg(wordLit("1"))),
            List.of(Rep.WORD), null),
        localBinder(i1, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr loopBody = new CaseE(
        new OpE(primop("leWord#"), List.of(new VarArg(i), new VarArg(n)), List.of(Rep.INT),
            null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), incI),
            new Alt("default", null, null, List.of(), new App(acc, List.of()))));
    Bind loopBind = new Bind(topBinder(f, WORD),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(i, WORD), localBinder(n, WORD), localBinder(acc, WORD)),
            loopBody, WORD, false));
    Expr topBody = new App(f,
        List.of(new LitArg(wordLit("1")), new VarArg(n), new LitArg(wordLit("0"))));
    Bind topBind = new Bind(topBinder(top, WORD),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, WORD)), topBody,
            WORD, false));
    return docOf(new BindGroup(true, List.of(topBind, loopBind)));
  }

  /** Top-level forwarder plus the collatz loop (keeps the inner var case). */
  private static Doc pcolDoc() {
    Ident top = gid("pcoltop");
    Ident f = gid("pcol");
    Ident nn = lid("nn");
    Ident n = lid("n");
    Ident steps = lid("steps");
    Ident t = lid("t");
    Ident s1 = lid("s1");
    Ident r = lid("r");
    Ident h = lid("h");
    Ident t3 = lid("t3");
    Ident o = lid("o");
    Expr halve = new CaseE(
        new OpE(primop("quotInt#"), List.of(new VarArg(n), new LitArg(intLit("2"))),
            List.of(Rep.INT), null),
        localBinder(h, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(f, List.of(new VarArg(h), new VarArg(s1))))));
    Expr triple = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(n), new LitArg(intLit("3"))), List.of(Rep.INT),
            null),
        localBinder(t3, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(t3), new LitArg(intLit("1"))),
                    List.of(Rep.INT), null),
                localBinder(o, INT), primInt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(f, List.of(new VarArg(o), new VarArg(s1)))))))));
    Expr dispatchR = new CaseE(new App(r, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), halve),
            new Alt("default", null, null, List.of(), triple)));
    Expr remN = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(n), new LitArg(intLit("2"))),
            List.of(Rep.INT), null),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), dispatchR)));
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(steps), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(s1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), remN)));
    Expr loopBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(steps, List.of())),
            new Alt("default", null, null, List.of(), bump)));
    Bind loopBind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(n, INT), localBinder(steps, INT)), loopBody, INT, false));
    Expr topBody = new App(f, List.of(new VarArg(nn), new LitArg(intLit("0"))));
    Bind topBind = new Bind(topBinder(top, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(nn, INT)), topBody,
            INT, false));
    return docOf(new BindGroup(true, List.of(topBind, loopBind)));
  }

  /** Top-level forwarder plus the DOUBLE accumulator loop. */
  private static Doc pdsumDoc() {
    Ident top = gid("pdtop");
    Ident f = gid("pdsum");
    Ident xx = lid("xx");
    Ident dxdx = lid("dxdx");
    Ident nn = lid("nn");
    Ident x = lid("x");
    Ident dx = lid("dx");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident nx = lid("nx");
    Ident n1 = lid("n1");
    Expr tailCall = new App(f, List.of(new VarArg(nx), new VarArg(dx), new VarArg(n1)));
    Expr decN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(n1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr addX = new CaseE(
        new OpE(primop("+##"), List.of(new VarArg(x), new VarArg(dx)), List.of(Rep.DOUBLE),
            null),
        localBinder(nx, DOUBLE), primRep(Rep.DOUBLE),
        List.of(new Alt("default", null, null, List.of(), decN)));
    Expr loopBody = new CaseE(new App(n, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(x, List.of())),
            new Alt("default", null, null, List.of(), addX)));
    Bind loopBind = new Bind(topBinder(f, DOUBLE),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, DOUBLE), localBinder(dx, DOUBLE), localBinder(n, INT)),
            loopBody, DOUBLE, false));
    Expr topBody = new App(f, List.of(new VarArg(xx), new VarArg(dxdx), new VarArg(nn)));
    Bind topBind = new Bind(topBinder(top, DOUBLE),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(xx, DOUBLE), localBinder(dxdx, DOUBLE), localBinder(nn, INT)),
            topBody, DOUBLE, false));
    return docOf(new BindGroup(true, List.of(topBind, loopBind)));
  }

  /** gcd(a,b): WORD loop with a guarded unsigned remainder. */
  private static Doc gcdDoc() {
    Ident f = gid("gcd");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident t = lid("t");
    Ident r = lid("r");
    Expr step = new App(f, List.of(new VarArg(b), new VarArg(r)));
    // Euclid: a non-zero divisor with a zero remainder divides evenly,
    // so the answer is the divisor b (returning a here is the classic
    // off-by-one-call slip this oracle pins against).
    Expr dispatchR = new CaseE(new App(r, List.of()),
        localBinder(t, WORD), primRep(Rep.WORD),
        List.of(
            new Alt("lit", null, wordLit("0"), List.of(), new App(b, List.of())),
            new Alt("default", null, null, List.of(), step)));
    Expr remAB = new CaseE(
        new OpE(primop("remWord#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.WORD),
            null),
        localBinder(r, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), dispatchR)));
    Expr body = new CaseE(new App(b, List.of()),
        localBinder(t, WORD), primRep(Rep.WORD),
        List.of(
            new Alt("lit", null, wordLit("0"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), remAB)));
    Bind bind = new Bind(topBinder(f, WORD),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, WORD), localBinder(b, WORD)), body, WORD,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** s8(arr,i,n,acc): ByteArray machine-int sum loop. */
  private static Doc byteArrayDoc() {
    Ident f = gid("s8");
    Ident arr = lid("arr");
    Ident i = lid("i");
    Ident n = lid("n");
    Ident acc = lid("acc");
    Ident t = lid("t");
    Ident d = lid("d");
    Ident v = lid("v");
    Ident a = lid("a");
    Ident i1 = lid("i1");
    Expr tailCall = new App(f,
        List.of(new VarArg(arr), new VarArg(i1), new VarArg(n), new VarArg(a)));
    Expr incI = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(i1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr addAcc = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), List.of(Rep.INT), null),
        localBinder(a, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), incI)));
    Expr readI = new CaseE(
        new OpE(primop("indexIntArray#"), List.of(new VarArg(arr), new VarArg(i)),
            List.of(Rep.INT), null),
        localBinder(v, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr dispatchD = new CaseE(new App(d, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), readI)));
    Expr countDown = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new VarArg(i)), List.of(Rep.INT), null),
        localBinder(d, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), dispatchD)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(arr, UNLIFTED), localBinder(i, INT), localBinder(n, INT),
                localBinder(acc, INT)),
            countDown, INT, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** sa(addr,i,n,acc): Addr byte-sum loop over a static byte payload. */
  private static Doc addrDoc() {
    Ident f = gid("sa");
    Ident addr = lid("addr");
    Ident i = lid("i");
    Ident n = lid("n");
    Ident acc = lid("acc");
    Ident t = lid("t");
    Ident d = lid("d");
    Ident w = lid("w");
    Ident a = lid("a");
    Ident i1 = lid("i1");
    Expr tailCall = new App(f,
        List.of(new VarArg(addr), new VarArg(i1), new VarArg(n), new VarArg(a)));
    Expr incI = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(i1, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr addAcc = new CaseE(
        new OpE(primop("plusWord#"), List.of(new VarArg(acc), new VarArg(w)),
            List.of(Rep.WORD), null),
        localBinder(a, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), incI)));
    Expr readI = new CaseE(
        new OpE(primop("indexWord8OffAddrAsChar#"), List.of(new VarArg(addr), new VarArg(i)),
            List.of(Rep.WORD), null),
        localBinder(w, WORD), primRep(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(), addAcc)));
    Expr dispatchD = new CaseE(new App(d, List.of()),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), readI)));
    Expr countDown = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new VarArg(i)), List.of(Rep.INT), null),
        localBinder(d, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), dispatchD)));
    Bind bind = new Bind(topBinder(f, WORD),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(addr, ADDR), localBinder(i, INT), localBinder(n, INT),
                localBinder(acc, WORD)),
            countDown, WORD, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /**
   * Nested sequential-guard join (W24 sibling shape): a self-recursive
   * {@code wgo} loop with its exit arm jumping to the {@code j} sibling
   * join, both lifted in one {@code let-no-escape} group. A single top
   * entry keeps the module minimal; the loop sums {@code 1..n} and the
   * join adds the constant.
   */
  private static Doc joinDoc() {
    Ident f = gid("fjoin");
    Ident wgo = lid("$wgo");
    Ident j = lid("$j");
    Ident n = lid("n");
    Ident acc = lid("acc");
    Ident i = lid("i");
    Ident c = lid("c");
    Ident acc1 = lid("acc1");
    Ident i1 = lid("i1");
    Ident a = lid("a");
    Ident tmp = lid("tmp");
    Expr joinBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(intLit("100"))),
            List.of(Rep.INT), null),
        localBinder(tmp, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(tmp, List.of()))));
    Closure jCl = new Closure("jumped-to", "none", List.of(),
        List.of(localBinder(a, INT)), joinBody, INT, false);
    Expr loop = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(i), new VarArg(n)), List.of(Rep.INT), null),
        localBinder(c, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(j, List.of(new VarArg(acc)))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(i)),
                        List.of(Rep.INT), null),
                    localBinder(acc1, INT), primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))),
                                List.of(Rep.INT), null),
                            localBinder(i1, INT), primInt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(wgo, List.of(new VarArg(acc1),
                                    new VarArg(i1))))))))))));
    Closure wgoCl = new Closure("reentrant", "none", List.of(n),
        List.of(localBinder(acc, INT), localBinder(i, INT)), loop, INT, false);
    Expr body = new LetE(true, true,
        List.of(new Bind(localBinder(j, INT), jCl),
            new Bind(localBinder(wgo, INT), wgoCl)),
        new App(wgo, List.of(new LitArg(intLit("0")), new LitArg(intLit("1")))));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** big7: 7-argument INT recursion (over every worker arity cap). */
  private static Doc bigDoc() {
    Ident big = gid("big");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Ident d = lid("d");
    Ident e = lid("e");
    Ident g = lid("g");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Expr rec = new App(big, List.of(new VarArg(a), new VarArg(b), new VarArg(c), new VarArg(d),
        new VarArg(e), new VarArg(g), new VarArg(n1)));
    Expr decN = primDec(n, n1, rec);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(big, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, INT), localBinder(b, INT), localBinder(c, INT),
                localBinder(d, INT), localBinder(e, INT), localBinder(g, INT),
                localBinder(n, INT)),
            body, INT, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /**
   * badArity: a mutual pair whose cross edge carries more actuals than
   * the callee declares. An admitted worker pair must refuse this
   * loudly at emission (wrong worker linkage can never execute); a
   * declined pair must still fail closed downstream.
   */
  private static Doc arityDoc() {
    Ident even = gid("badEven");
    Ident odd = gid("badOdd");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Expr evenBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                    List.of(Rep.INT), null),
                    localBinder(n1, INT), primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(odd, List.of(new VarArg(n1)))))))));
    Expr oddBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                    List.of(Rep.INT), null),
                    localBinder(n1, INT), primInt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(even,
                            List.of(new VarArg(n1), new VarArg(n1)))))))));
    Bind be = new Bind(topBinder(even, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), evenBody, INT,
            false));
    Bind bo = new Bind(topBinder(odd, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), oddBody, INT,
            false));
    return docOf(new BindGroup(true, List.of(be, bo)));
  }

  /** spin(): zero-argument infinite self-tail loop (bounded by total steps). */
  private static Doc spinDoc() {
    Ident spin = gid("spin");
    Bind bind = new Bind(topBinder(spin, INT),
        new Closure("reentrant", "none", List.of(), List.of(),
            new App(spin, List.of()), INT, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** deep(n): non-tail countdown feeding an add (forces depth use). */
  private static Doc deepDoc() {
    Ident deep = gid("deep");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Ident r = lid("r");
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(n)), List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Expr rec = new CaseE(new App(deep, List.of(new VarArg(n1))),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr decN = primDec(n, n1, rec);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(n, List.of())),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(deep, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** dpass(n,dd): DOUBLE formal threaded through INT recursion (bad lane). */
  private static Doc dpassDoc() {
    Ident f = gid("dpass");
    Ident dd = lid("dd");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Expr rec = new App(f, List.of(new VarArg(n1), new VarArg(dd)));
    Expr decN = primDec(n, n1, rec);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("7"))),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(n, INT), localBinder(dd, List.of(Rep.DOUBLE))), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  // ------------------------------------------------------- compile + verify

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  /** Compile without failing on admission refusals (decline legs). */
  private static Compiled compileLenient(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static List<MethodModel> workerMethods(byte[] bytes, String marker) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains(marker)) {
        out.add(m);
      }
    }
    return out;
  }

  /** Out-of-line join workers ({@code jd<N>$jvmDirect}). */
  private static List<MethodModel> joinOutOfLineMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().matches("jd\\d+\\$jvmDirect")) {
        out.add(m);
      }
    }
    return out;
  }

  private static int codeElements(MethodModel m) {
    if (m.code().isEmpty()) {
      return -1;
    }
    return m.code().get().elementList().size();
  }

  private static int maxLocals(MethodModel m) {
    if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
      return -1;
    }
    return attr.maxLocals();
  }

  /** Branch instructions (conditional branches plus goto) in a worker. */
  private static int branchCount(MethodModel m) {
    if (m.code().isEmpty()) {
      return -1;
    }
    int n = 0;
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof Instruction ins) {
        String on = ins.opcode().name();
        if (on.startsWith("IF") || on.equals("GOTO") || on.equals("GOTO_W")) {
          n++;
        }
      }
    }
    return n;
  }

  private static void checkVerified(Compiled c, String what) {
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check("p0: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("p0: " + what + " passes Loader.check", false, String.valueOf(rej));
    } catch (Throwable t) {
      check("p0: " + what + " passes Loader.check", false, String.valueOf(t));
    }
    // HotSpot verification with the same self-resolving hierarchy the
    // Loader uses (the class under check is not loadable yet, so the
    // default resolver reports spurious errors; see Loader.verify).
    try {
      ClassModel model = ClassFile.of().parse(c.bytes());
      java.lang.constant.ClassDesc self = model.thisClass().asSymbol();
      java.lang.constant.ClassDesc sup = model.superclass().orElseThrow().asSymbol();
      var resolver = java.lang.classfile.ClassHierarchyResolver.of(List.of(), Map.of(self, sup))
          .orElse(java.lang.classfile.ClassHierarchyResolver.defaultResolver());
      var errors = java.lang.classfile.ClassFile
          .of(java.lang.classfile.ClassFile.ClassHierarchyResolverOption.of(resolver))
          .verify(model);
      check("p0: " + what + " passes ClassFile.verify", errors.isEmpty(),
          errors.isEmpty() ? "" : errors.get(0).getMessage());
    } catch (Throwable t) {
      check("p0: " + what + " passes ClassFile.verify", false, String.valueOf(t));
    }
  }

  private static boolean methodReadsField(MethodModel m, String field) {
    if (m.code().isEmpty()) {
      return false;
    }
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && fi.field().name().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  /** Print the compactness line for one worker set (regression pin). */
  private static void reportSize(String name, List<MethodModel> workers) {
    int elements = workers.stream().mapToInt(PerfDirectWorkerB3Check::codeElements).max()
        .orElse(-1);
    int locals = workers.stream().mapToInt(PerfDirectWorkerB3Check::maxLocals).max().orElse(-1);
    int branches = workers.stream().mapToInt(PerfDirectWorkerB3Check::branchCount).max()
        .orElse(-1);
    System.out.println("p0: " + name + " worker codeElements=" + elements + " maxLocals="
        + locals + " branches=" + branches);
  }

  // ------------------------------------------------------------- link + run

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(MODULE, entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields) {}

  private static RunOutcome runEntry(Info entry, long[] words, Object[] refs, long fuel) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    System.arraycopy(words, 0, f.w, 0, words.length);
    System.arraycopy(refs, 0, f.r, 0, refs.length);
    f.fuel = fuel;
    f.next = entry;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields);
  }

  private static RunOutcome runWords(Compiled c, String entry, int arity, long[] words, long fuel)
      throws Exception {
    List<String> reps = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      reps.add("int");
    }
    return runEntry(linkEntry(c, entry, arity, reps, List.of("int")), words, new Object[0],
        fuel);
  }

  // ---------------------------------------------------------------- oracles

  /** Plain-Java oracle for ack. */
  private static long ackRef(long m, long n) {
    if (m == 0) {
      return n + 1;
    }
    if (n == 0) {
      return ackRef(m - 1, 1);
    }
    return ackRef(m - 1, ackRef(m, n - 1));
  }

  /** Plain-Java oracle for the WORD sum loop (64-bit modular). */
  private static long wsumRef(long i, long n, long acc) {
    while (Long.compareUnsigned(i, n) <= 0) {
      acc = acc + i;
      i = i + 1;
    }
    return acc;
  }

  /** Plain-Java oracle for collatz step counts. */
  private static long collatzRef(long n, long steps) {
    while (n != 1) {
      if (n % 2 == 0) {
        n = n / 2;
      } else {
        n = 3 * n + 1;
      }
      steps = steps + 1;
    }
    return steps;
  }

  /** Plain-Java oracle for the decimal-digit sum. */
  private static long digitsRef(long n, long acc) {
    while (n != 0) {
      acc = acc + (n % 10);
      n = n / 10;
    }
    return acc;
  }

  /** Plain-Java oracle for the WORD64 accumulator loop. */
  private static long w64Ref(long i, long limit, long acc) {
    while (Long.compareUnsigned(i, limit) <= 0) {
      acc = acc + i;
      i = i + 1;
    }
    return acc;
  }

  /** Plain-Java oracle for the DOUBLE accumulator loop (same order). */
  private static double dsumRef(double x, double dx, long n) {
    while (n != 0) {
      x = x + dx;
      n = n - 1;
    }
    return x;
  }

  /** Plain-Java oracle for the entry-rotated accumulator loop. */
  private static long ploopRef(long a, long b, long n) {
    while (n != 0) {
      long ab = a + b;
      a = b;
      b = ab;
      n = n - 1;
    }
    return a;
  }

  /** Plain-Java oracle for the 4-argument rotation loop. */
  private static long quadRef(long a, long b, long c, long n) {
    while (n != 0) {
      long s = a + b;
      a = b;
      b = c;
      c = s;
      n = n - 1;
    }
    return a;
  }

  /** Plain-Java oracle for the ByteArray machine-int sum. */
  private static long s8Ref(ByteArray ba, long i, long n, long acc) {
    while (n - i != 0) {
      acc = acc + ByteArrayOps.indexInt(ba, i);
      i = i + 1;
    }
    return acc;
  }

  /** Plain-Java oracle for the Addr byte sum (unsigned bytes). */
  private static long saRef(Addr addr, long i, long n, long acc) {
    while (n - i != 0) {
      acc = acc + (addr.readInt8Off(i) & 0xFFL);
      i = i + 1;
    }
    return acc;
  }

  private static long deepRef(long n) {
    long acc = 0;
    for (long k = n; k > 0; k--) {
      acc = acc + k;
    }
    return acc;
  }

  /** Plain-Java oracle for Euclid's algorithm (unsigned WORD lanes). */
  private static long gcdRef(long a, long b) {
    while (b != 0) {
      long r = Long.remainderUnsigned(a, b);
      a = b;
      b = r;
    }
    return a;
  }

  // ------------------------------------------------------------- test legs

  /** Report both scalar worker kinds; at least one must engage. */
  private static List<MethodModel> reportWorkers(String name, Compiled c) throws Exception {
    List<MethodModel> pureRec = workerMethods(c.bytes(), "$pureRec");
    List<MethodModel> direct = workerMethods(c.bytes(), "$jvmDirect");
    reportSize(name + "-purerec", pureRec);
    reportSize(name + "-jvmdirect", direct);
    check("p0: " + name + " engages a scalar worker",
        !pureRec.isEmpty() || !direct.isEmpty(), "no worker");
    List<MethodModel> all = new ArrayList<>(pureRec);
    all.addAll(direct);
    return all;
  }

  private static void checkCompact(String name, List<MethodModel> workers) {
    int elements = workers.stream().mapToInt(PerfDirectWorkerB3Check::codeElements).max()
        .orElse(-1);
    int locals = workers.stream().mapToInt(PerfDirectWorkerB3Check::maxLocals).max().orElse(-1);
    check("p0: " + name + " worker fits the C2 inline budget",
        elements >= 0 && elements <= 325, "elements=" + elements);
    check("p0: " + name + " worker stays in locals budget",
        locals >= 0 && locals <= 192, "maxLocals=" + locals);
  }

  private static void ackRegression() throws Exception {
    check("p0: oracle pins ack(2,4)", ackRef(2, 4) == 11, "oracle drift");
    check("p0: oracle pins ack(3,3)", ackRef(3, 3) == 61, "oracle drift");
    Compiled c = compileDoc(ackDoc());
    checkVerified(c, "ack");
    List<MethodModel> workers = reportWorkers("ack", c);
    checkCompact("ack", workers);
    RunOutcome small = runWords(c, "ack", 2, new long[] {2L, 4L}, 100_000_000L);
    check("p0: ack(2,4) runs to DONE", small.status() == Abi.DONE,
        "status=" + small.status() + " fault=" + small.fiber().faultMessage());
    check("p0: ack(2,4) is exact", small.fiber().w[0] == 11, "w0=" + small.fiber().w[0]);
    RunOutcome big = runWords(c, "ack", 2, new long[] {3L, 3L}, 4_000_000_000L);
    check("p0: ack(3,3) runs to DONE", big.status() == Abi.DONE,
        "status=" + big.status() + " fault=" + big.fiber().faultMessage());
    check("p0: ack(3,3) matches the oracle",
        big.fiber().w[0] == ackRef(3L, 3L), "w0=" + big.fiber().w[0]);
  }

  private static void wsumRegression() throws Exception {
    check("p0: oracle pins wsum(1,10)", wsumRef(1, 10, 0) == 55, "oracle drift");
    Compiled c = compileDoc(wsumDoc());
    checkVerified(c, "wsum");
    List<MethodModel> workers = reportWorkers("wsum", c);
    checkCompact("wsum", workers);
    Info entry = linkEntry(c, "wsum", 3, List.of("word", "word", "word"), List.of("word"));
    RunOutcome out = runEntry(entry, new long[] {1L, 100_000L, 0L}, new Object[0],
        100_000_000L);
    check("p0: wsum runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    long want = wsumRef(1L, 100_000L, 0L);
    check("p0: oracle pins wsum(1,100000)", want == 5000050000L, "oracle drift");
    check("p0: wsum is exact", out.fiber().w[0] == want,
        "w0=" + out.fiber().w[0] + " want=" + want);
  }

  private static void collatzPositive() throws Exception {
    check("p0: oracle pins col(6)", collatzRef(6, 0) == 8, "oracle drift");
    Compiled c = compileDoc(collatzDoc());
    checkVerified(c, "col");
    List<MethodModel> workers = reportWorkers("col", c);
    checkCompact("col", workers);
    RunOutcome small = runWords(c, "col", 2, new long[] {6L, 0L}, 100_000_000L);
    check("p0: col(6) runs to DONE", small.status() == Abi.DONE,
        "status=" + small.status() + " fault=" + small.fiber().faultMessage());
    check("p0: col(6) is exact", small.fiber().w[0] == 8, "w0=" + small.fiber().w[0]);
    RunOutcome big = runWords(c, "col", 2, new long[] {27L, 0L}, 100_000_000L);
    check("p0: col(27) runs to DONE", big.status() == Abi.DONE,
        "status=" + big.status() + " fault=" + big.fiber().faultMessage());
    check("p0: col(27) matches the oracle",
        big.fiber().w[0] == collatzRef(27L, 0L), "w0=" + big.fiber().w[0]);
  }

  private static void digitsPositive() throws Exception {
    check("p0: oracle pins digits(12345)", digitsRef(12345, 0) == 15, "oracle drift");
    Compiled c = compileDoc(digitsDoc());
    checkVerified(c, "digits");
    List<MethodModel> workers = reportWorkers("digits", c);
    checkCompact("digits", workers);
    RunOutcome out = runWords(c, "digits", 2, new long[] {123456789L, 0L}, 100_000_000L);
    check("p0: digits runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: digits is exact", out.fiber().w[0] == digitsRef(123456789L, 0L),
        "w0=" + out.fiber().w[0]);
  }

  private static void w64Positive() throws Exception {
    check("p0: oracle pins w64(0,10)", w64Ref(0, 10, 0) == 55, "oracle drift");
    Compiled c = compileDoc(w64Doc());
    checkVerified(c, "w64");
    List<MethodModel> workers = reportWorkers("w64", c);
    checkCompact("w64", workers);
    Info entry = linkEntry(c, "w64", 3, List.of("word64", "word64", "word64"),
        List.of("word64"));
    RunOutcome out = runEntry(entry, new long[] {0L, 100_000L, 0L}, new Object[0],
        100_000_000L);
    check("p0: w64 runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    long want = w64Ref(0L, 100_000L, 0L);
    check("p0: w64 is exact", out.fiber().w[0] == want,
        "w0=" + out.fiber().w[0] + " want=" + want);
  }

  private static void ploopPositive() throws Exception {
    Compiled c = compileDoc(ploopDoc());
    checkVerified(c, "ptop");
    List<MethodModel> workers = reportWorkers("ploop", c);
    checkCompact("ploop", workers);
    Info entry = linkEntry(c, "ptop", 1, List.of("int"), List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {100_000L}, new Object[0], 100_000_000L);
    check("p0: ploop runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: ploop is exact", out.fiber().w[0] == ploopRef(0L, 1L, 100_000L),
        "w0=" + out.fiber().w[0]);
  }

  private static void pwsumPositive() throws Exception {
    Compiled c = compileDoc(pwsumDoc());
    checkVerified(c, "pwtop");
    List<MethodModel> workers = reportWorkers("pwsum", c);
    checkCompact("pwsum", workers);
    Info entry = linkEntry(c, "pwtop", 1, List.of("word"), List.of("word"));
    RunOutcome out = runEntry(entry, new long[] {100_000L}, new Object[0], 100_000_000L);
    check("p0: pwsum runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    long want = wsumRef(1L, 100_000L, 0L);
    check("p0: pwsum is exact", out.fiber().w[0] == want,
        "w0=" + out.fiber().w[0] + " want=" + want);
  }

  private static void pcolPositive() throws Exception {
    Compiled c = compileDoc(pcolDoc());
    checkVerified(c, "pcoltop");
    List<MethodModel> workers = reportWorkers("pcol", c);
    checkCompact("pcol", workers);
    Info entry = linkEntry(c, "pcoltop", 1, List.of("int"), List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {27L}, new Object[0], 100_000_000L);
    check("p0: pcol runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: pcol is exact", out.fiber().w[0] == collatzRef(27L, 0L),
        "w0=" + out.fiber().w[0]);
  }

  private static void pdsumPositive() throws Exception {
    Compiled c = compileDoc(pdsumDoc());
    checkVerified(c, "pdtop");
    List<MethodModel> workers = reportWorkers("pdsum", c);
    checkCompact("pdsum", workers);
    Info entry = linkEntry(c, "pdtop", 3, List.of("double", "double", "int"),
        List.of("double"));
    RunOutcome out = runEntry(entry,
        new long[] {Double.doubleToLongBits(0.0), Double.doubleToLongBits(0.1), 100_000L},
        new Object[0], 100_000_000L);
    check("p0: pdsum runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    double want = dsumRef(0.0, 0.1, 100_000L);
    check("p0: pdsum is exact",
        Double.doubleToLongBits(Double.longBitsToDouble(out.fiber().w[0]))
            == Double.doubleToLongBits(want),
        "w0=" + out.fiber().w[0] + " want=" + Double.doubleToLongBits(want));
  }

  private static void quadPositive() throws Exception {
    check("p0: oracle pins q4(5,7,9,0)", quadRef(5, 7, 9, 0) == 5, "oracle drift");
    Compiled c = compileDoc(quadDoc());
    checkVerified(c, "q4");
    List<MethodModel> workers = reportWorkers("q4", c);
    checkCompact("q4", workers);
    RunOutcome out = runWords(c, "q4", 4, new long[] {0L, 1L, 1L, 100_000L}, 100_000_000L);
    check("p0: q4 runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: q4 is exact", out.fiber().w[0] == quadRef(0L, 1L, 1L, 100_000L),
        "w0=" + out.fiber().w[0]);
  }

  private static void gcdPositive() throws Exception {
    check("p0: oracle pins gcd(48,18)", gcdRef(48, 18) == 6, "oracle drift");
    Compiled c = compileDoc(gcdDoc());
    checkVerified(c, "gcd");
    List<MethodModel> workers = reportWorkers("gcd", c);
    checkCompact("gcd", workers);
    Info entry = linkEntry(c, "gcd", 2, List.of("word", "word"), List.of("word"));
    RunOutcome out = runEntry(entry, new long[] {1071L, 462L}, new Object[0], 100_000_000L);
    check("p0: gcd(1071,462) runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: gcd(1071,462) is exact",
        out.fiber().w[0] == gcdRef(1071L, 462L) && out.fiber().w[0] == 21L,
        "w0=" + out.fiber().w[0]);
    RunOutcome zero = runEntry(entry, new long[] {0L, 5L}, new Object[0], 100_000_000L);
    check("p0: gcd(0,5) is exact", zero.status() == Abi.DONE && zero.fiber().w[0] == 5L,
        "status=" + zero.status() + " w0=" + (zero == null ? -1 : zero.fiber().w[0]));
  }

  private static void byteArrayPositive() throws Exception {
    int n = 2000;
    ByteArray ba = ByteArrayOps.newByteArray((long) n * 8L);
    long want = 0;
    for (int k = 0; k < n; k++) {
      long v = (long) (k * 3 + 1);
      ByteArrayOps.writeInt(ba, k, v);
      want += v;
    }
    check("p0: oracle pins s8Ref", s8Ref(ba, 0, n, 0) == want, "oracle drift");
    Compiled c = compileDoc(byteArrayDoc());
    checkVerified(c, "s8");
    List<MethodModel> workers = reportWorkers("s8", c);
    checkCompact("s8", workers);
    Info entry = linkEntry(c, "s8", 4, List.of("unlifted", "int", "int", "int"),
        List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {0L, n, 0L}, new Object[] {ba },
        100_000_000L);
    check("p0: s8 runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: s8 is exact", out.fiber().w[0] == want,
        "w0=" + out.fiber().w[0] + " want=" + want);
  }

  private static void addrPositive() throws Exception {
    int n = 2000;
    byte[] payload = new byte[n];
    long want = 0;
    for (int k = 0; k < n; k++) {
      payload[k] = (byte) (k * 5 + 1);
      want += payload[k] & 0xFFL;
    }
    Addr addr = Addr.staticBytes(payload);
    check("p0: oracle pins saRef", saRef(addr, 0, n, 0) == want, "oracle drift");
    Compiled c = compileDoc(addrDoc());
    checkVerified(c, "sa");
    List<MethodModel> workers = reportWorkers("sa", c);
    checkCompact("sa", workers);
    Info entry = linkEntry(c, "sa", 4, List.of("addr", "int", "int", "word"),
        List.of("word"));
    RunOutcome out = runEntry(entry, new long[] {0L, n, 0L}, new Object[] {addr },
        100_000_000L);
    check("p0: sa runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: sa is exact", out.fiber().w[0] == want,
        "w0=" + out.fiber().w[0] + " want=" + want);
  }

  private static void nestedJoinPositive() throws Exception {
    Compiled c = compileDoc(joinDoc());
    checkVerified(c, "fjoin");
    List<MethodModel> workers = reportWorkers("fjoin", c);
    checkCompact("fjoin", workers);
    List<MethodModel> outlined;
    try {
      outlined = joinOutOfLineMethods(c.bytes());
    } catch (Exception e) {
      outlined = List.of();
    }
    System.out.println("p0: fjoin outlined-join workers=" + outlined.size());
    RunOutcome out = runWords(c, "fjoin", 1, new long[] {10L}, 100_000_000L);
    check("p0: fjoin runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: fjoin is exact (55+100)", out.fiber().w[0] == 155L, "w0=" + out.fiber().w[0]);
  }

  private static void declineArity() throws Exception {
    boolean threw = false;
    String note = "";
    try {
      compileDoc(arityDoc());
    } catch (Throwable t) {
      threw = true;
      note = String.valueOf(t);
    }
    System.out.println("p0: arity refusal: " + note);
    if (threw) {
      check("p0: arity mismatch refuses loudly", true, "");
      return;
    }
    // The mismatched cross edge declines every worker (no worker may
    // ever execute a wrong-arity linkage); the eager fallback then
    // faults deterministically instead of miscomputing.
    Compiled c = compileLenient(arityDoc());
    checkVerified(c, "badArity");
    check("p0: arity mismatch emits no worker",
        workerMethods(c.bytes(), "$pureRec").isEmpty()
            && workerMethods(c.bytes(), "$jvmDirect").isEmpty()
            && workerMethods(c.bytes(), "$pure").isEmpty(),
        "worker emitted?!");
    Info entry = linkEntry(c, "badEven", 1, List.of("int"), List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {5L}, new Object[0], 100_000_000L);
    System.out.println("p0: arity run status=" + out.status() + " fault="
        + out.fiber().faultMessage());
    check("p0: arity mismatch never completes", out.status() != Abi.DONE,
        "status=" + out.status());
    check("p0: arity mismatch faults cleanly",
        out.fiber().faultMessage() != null && !out.fiber().faultMessage().isEmpty(),
        "no fault message");
  }

  private static void declineOversized() throws Exception {
    Compiled c = compileLenient(bigDoc());
    checkVerified(c, "big");
    check("p0: 7-argument recursion declines $pureRec",
        workerMethods(c.bytes(), "$pureRec").isEmpty(), "worker emitted?!");
    check("p0: 7-argument recursion declines $jvmDirect",
        workerMethods(c.bytes(), "$jvmDirect").isEmpty(), "worker emitted?!");
    Info entry = linkEntry(c, "big", 7,
        List.of("int", "int", "int", "int", "int", "int", "int"), List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {42L, 0L, 0L, 0L, 0L, 0L, 0L}, new Object[0],
        100_000_000L);
    check("p0: declined 7-argument run is exact",
        out.status() == Abi.DONE && out.fiber().w[0] == 42L,
        "status=" + out.status() + " w0=" + out.fiber().w[0]);
  }

  private static void declineLane() throws Exception {
    Compiled c = compileLenient(dpassDoc());
    checkVerified(c, "dpass");
    check("p0: double-lane recursion declines $jvmDirect",
        workerMethods(c.bytes(), "$jvmDirect").isEmpty(), "worker emitted?!");
    Info entry = linkEntry(c, "dpass", 2, List.of("int", "double"), List.of("int"));
    RunOutcome out = runEntry(entry,
        new long[] {100L, Double.doubleToLongBits(0.5) }, new Object[0], 100_000_000L);
    check("p0: declined double-lane run is exact",
        out.status() == Abi.DONE && out.fiber().w[0] == 7L,
        "status=" + out.status() + " w0=" + out.fiber().w[0]);
  }

  private static void declineMalformed() throws Exception {
    // A zero-argument closure is not a callable worker shape: admission
    // refuses it loudly instead of miscompiling it. Either the refusal
    // surfaces from admission, or lenient lowering still emits no
    // worker for it. Both outcomes are fail-closed.
    boolean refused = false;
    String refusalNote = "";
    Compiled c = null;
    try {
      c = compileLenient(spinDoc());
    } catch (Exception e) {
      refusalNote = String.valueOf(e.getMessage());
      refused = refusalNote.contains("no arguments") || refusalNote.contains("refus");
      if (!refused) {
        throw e;
      }
    }
    if (refused || c == null) {
      check("p0: zero-arg spin is refused loudly", true, "");
      System.out.println("p0: spin refusal: " + refusalNote);
      return;
    }
    checkVerified(c, "spin");
    check("p0: zero-arg spin never gets a $jvmDirect worker",
        workerMethods(c.bytes(), "$jvmDirect").isEmpty(), "worker emitted?!");
    check("p0: zero-arg spin never gets a $pureRec worker",
        workerMethods(c.bytes(), "$pureRec").isEmpty(), "worker emitted?!");
  }

  private static void deepBounce() throws Exception {
    Compiled c = compileDoc(deepDoc());
    checkVerified(c, "deep");
    // Warm up and link on this thread (class/JIT init), then run deep on a
    // 1 MiB stack: unbounded JVM recursion to depth 20000 would need
    // several megabytes, so completing proves the depth bound bounced to
    // the explicit stack.
    RunOutcome warm = runWords(c, "deep", 1, new long[] {10L}, 100_000_000L);
    check("p0: deep warmup is exact", warm.fiber().w[0] == deepRef(10L),
        "w0=" + warm.fiber().w[0]);
    long want = deepRef(20_000L);
    Info entry = linkEntry(c, "deep", 1, List.of("int"), List.of("int"));
    final RunOutcome[] slot = new RunOutcome[1];
    final Throwable[] err = new Throwable[1];
    Thread t = new Thread(null, () -> {
      try {
        slot[0] = runEntry(entry, new long[] {20_000L}, new Object[0], 100_000_000L);
      } catch (Throwable th) {
        err[0] = th;
      }
    }, "p0-deep", 1_048_576L);
    t.start();
    t.join(120_000L);
    check("p0: deep thread finished", !t.isAlive(), "still running");
    check("p0: deep recursion never overflows", err[0] == null
        || !(err[0] instanceof StackOverflowError), String.valueOf(err[0]));
    if (err[0] != null) {
      check("p0: deep run is clean", false, String.valueOf(err[0]));
      return;
    }
    check("p0: deep run produced a result", slot[0] != null, "no result");
    if (slot[0] == null) {
      return;
    }
    check("p0: deep(20000) runs to DONE", slot[0].status() == Abi.DONE,
        "status=" + slot[0].status() + " fault=" + slot[0].fiber().faultMessage());
    check("p0: deep(20000) is exact", slot[0].fiber().w[0] == want,
        "w0=" + slot[0].fiber().w[0] + " want=" + want);
    check("p0: deep bounce leaves no direct depth", slot[0].fiber().directDepth == 0,
        "depth=" + slot[0].fiber().directDepth);
  }
}
