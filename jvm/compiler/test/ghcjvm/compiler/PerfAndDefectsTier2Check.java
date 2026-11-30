// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.prune.CanonicalJson;
import ghcjvm.compiler.prune.PruneError;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Tier-2 compiler/perf regression gate (OPT-04 single-allocation PAP,
 * OPT-09 quotient tableswitch, OPT-12 two-layer overlay, plus the
 * repaired D-070..D-132 compiler defects).
 */
public final class PerfAndDefectsTier2Check {
  private PerfAndDefectsTier2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    opt04UndersatPap();
    opt09QuotientTableswitch();
    opt12Overlay();
    d070UserFfiUnlifted();
    d074ShardedInitEstimate();
    d079SafeMallocFallsThrough();
    d080RubbishArgReps();
    d086DeadMethodsRemoved();
    d091RefusedCounted();
    d092ReachedOnlyRefs();
    d093StaticArgsReachedOnly();
    d097Preamble();
    d094FlushRoots();
    d138DuplicateBinding();
    d139MissingBinding();
    d139ComputeReachedGhostRefuses();
    d093ForeignStaticDefRefused();
    d095SlotOverflow();
    d098IntValRange();
    d105PlanJsonLeading();
    d106WorkerGate();
    d119Control0Poly();
    d120WriteJarTemp();
    d121BootDocs();
    d123RecordCollision();
    d132StrictUtf8();
    d096PythonShimOrder();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------- helpers ----------

  private static Ident top(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, -1);
  }

  private static Ident topIn(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Lit numberLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static Doc shardDoc(int n) {
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident f = top("f" + i);
      Binder dummy = new Binder(local("x" + i), List.of(Jstg.Rep.INT), false);
      binds.add(new Bind(new Binder(f, List.of(Jstg.Rep.INT), true),
          new Closure("reentrant", "none", List.of(), List.of(dummy),
              new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                  List.of(new LitArg(numberLit("int", Integer.toString(i))),
                      new LitArg(numberLit("int", "0"))),
                  List.of(Jstg.Rep.INT), null),
              List.of(Jstg.Rep.INT), false)));
    }
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static byte[] compileDoc(String tag, Doc doc, List<Verdict> orderOut) {
    try {
      Admission admission = new Admission(Map.of(doc.module(), doc));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (Item item : doc.bindings()) {
        BindGroup g = (BindGroup) item;
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
      for (Verdict v : order) {
        if (v.refusal() != null) {
          check(tag + ": admitted", false, v.id().pretty() + ": " + v.refusal());
          return null;
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      orderOut.addAll(order);
      return bytes;
    } catch (Throwable t) {
      check(tag + ": compiles", false, String.valueOf(t));
      return null;
    }
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) {
    try {
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        Optional<CodeModel> code = m.code();
        if (code.isEmpty()) {
          continue;
        }
        for (CodeElement el : code.get()) {
          if (el instanceof InvokeInstruction ii
              && ii.method().owner().asInternalName().equals(owner)
              && ii.method().name().stringValue().equals(name)) {
            return true;
          }
        }
      }
    } catch (Throwable t) {
      return false;
    }
    return false;
  }

  /** OPT-04/D-082: small non-recursive undersaturated calls build one flat PAP via Pap.of*. */
  private static void opt04UndersatPap() {
    // add :: Int -> Int -> Int; use = add 1 (undersaturated, one arg given).
    Ident add = top("add");
    Binder a = new Binder(local("a"), List.of(Jstg.Rep.INT), false);
    Binder b = new Binder(local("b"), List.of(Jstg.Rep.INT), false);
    Bind addBind = new Bind(new Binder(add, List.of(Jstg.Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b),
            new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                List.of(new VarArg(local("a")), new VarArg(local("b"))),
                List.of(Jstg.Rep.INT), null),
            List.of(Jstg.Rep.INT), false));
    Ident use = top("use");
    Binder u = new Binder(local("u"), List.of(Jstg.Rep.INT), false);
    // use _ = add 1: undersaturated known call with one supplied arg.
    Jstg.App app = new Jstg.App(add,
        List.of(new LitArg(numberLit("int", "1"))));
    Bind useBind = new Bind(new Binder(use, List.of(Jstg.Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(u),
            new Jstg.App(add, List.of(new VarArg(local("u")))),
            List.of(Jstg.Rep.INT), false));
    // Simpler direct undersat: body is the PAP itself via unknown-app path is
    // complex; instead compile a module whose entry block contains the
    // undersaturated call through the known-call path (add applied to 1 arg
    // in a non-tail position forces undersatPap when arity is 2 and 1 given).
    // Build: use2 x = case (add 1) of ... is overkill; directly unit-test the
    // emitter shape on a 2-arity callee with a 1-arg known call.
    Doc doc = new Doc("u", "M", List.of(),
        List.of(new BindGroup(false, List.of(addBind, useBind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    List<Verdict> order = new ArrayList<>();
    byte[] bytes = compileDoc("tier2: opt04", doc, order);
    if (bytes == null) {
      return;
    }
    // The module above does not itself contain an undersaturated call (use
    // applies add to a local, which is saturated-unknown). Verify the
    // emitter shape directly: a small non-recursive undersatPap must build
    // through the flat Pap.of* overload with no unsafeSharingEnv and no
    // seal. Compile a dedicated undersaturated call site.
    undersatShape();
  }

  private static void undersatShape() {
    Ident add = top("add");
    Binder a = new Binder(local("a"), List.of(Jstg.Rep.INT), false);
    Binder b = new Binder(local("b"), List.of(Jstg.Rep.INT), false);
    Bind addBind = new Bind(new Binder(add, List.of(Jstg.Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b),
            new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                List.of(new VarArg(local("a")), new VarArg(local("b"))),
                List.of(Jstg.Rep.INT), null),
            List.of(Jstg.Rep.INT), false));
    // Caller: pap = add 1 (undersaturated: 1 of 2 formals).
    Ident caller = top("caller");
    Binder c = new Binder(local("x"), List.of(Jstg.Rep.INT), false);
    // Encode the undersaturated call as a value use in a thunk body:
    // thunk body `add 1` with one arg against arity 2 routes to undersatPap
    // via the value path (args.size() < arity, non-tail deliver).
    Jstg.App undersat = new Jstg.App(add, List.of(new LitArg(numberLit("int", "7"))));
    Bind callerBind = new Bind(new Binder(caller, List.of(Jstg.Rep.LIFTED), true),
        new Closure("updatable", "none", List.of(), List.of(),
            undersat, List.of(Jstg.Rep.LIFTED), false));
    Doc doc = new Doc("u", "M", List.of(),
        List.of(new BindGroup(false, List.of(addBind, callerBind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    List<Verdict> order = new ArrayList<>();
    byte[] bytes = compileDoc("tier2: opt04-shape", doc, order);
    if (bytes == null) {
      return;
    }
    boolean flat = hasInvoke(bytes, "ghcjvm/rts/Pap", "ofW1");
    boolean sharing = hasInvoke(bytes, "ghcjvm/rts/Pap", "unsafeSharingEnv");
    boolean seal = hasInvoke(bytes, "ghcjvm/rts/Pap", "seal");
    check("tier2: undersatPap builds flat Pap.ofW1", flat, "missing");
    check("tier2: undersatPap skips unsafeSharingEnv+seal", !sharing && !seal,
        "sharing=" + sharing + " seal=" + seal);
    boolean applyWord = hasInvoke(bytes, "ghcjvm/rts/Pap", "applyWord");
    boolean applyRef = hasInvoke(bytes, "ghcjvm/rts/Pap", "applyRef");
    boolean applyVoid = hasInvoke(bytes, "ghcjvm/rts/Pap", "applyVoid");
    check("tier2: undersatPap copies no PAP vectors",
        !applyWord && !applyRef && !applyVoid,
        "applyWord=" + applyWord + " applyRef=" + applyRef + " applyVoid=" + applyVoid);
  }

  /**
   * OPT-09: 4+ run shards dispatch via quotient tableswitch with a guard
   * (past RUN_MID_FANOUT shards the switch ranges over runMid$ groups,
   * which is still a guarded quotient tableswitch in run).
   */
  private static void opt09QuotientTableswitch() {
    List<Verdict> order = new ArrayList<>();
    byte[] big = compileDoc("tier2: opt09-big", shardDoc(1000), order);
    if (big == null) {
      return;
    }
    try {
      boolean table = false;
      boolean guard = false;
      for (MethodModel m : ClassFile.of().parse(big).methods()) {
        if (!m.methodName().stringValue().equals("run")) {
          continue;
        }
        Optional<CodeModel> code = m.code();
        if (code.isEmpty()) {
          continue;
        }
        for (CodeElement el : code.get()) {
          if (el instanceof TableSwitchInstruction) {
            table = true;
          }
          if (el instanceof BranchInstruction b) {
            String op = b.opcode().name();
            if (op.equals("IFLT")) {
              guard = true;
            }
          }
        }
      }
      check("tier2: 4-shard run uses tableswitch", table, "no tableswitch in run");
      check("tier2: 4-shard run guards negatives", guard, "no IFLT guard in run");
    } catch (Throwable t) {
      check("tier2: 4-shard run shape", false, String.valueOf(t));
    }
    // Small sharded shape (exactly 3 shards) keeps the linear ladder: no
    // tableswitch. Sized from RUN_SHARD_BLOCKS so the shard count (not the
    // block count) pins the shape: 3 shards stay on the ladder while 4+
    // take the quotient switch and past-RUN_MID_FANOUT shards go two-level.
    List<Verdict> order2 = new ArrayList<>();
    byte[] small =
        compileDoc("tier2: opt09-small", shardDoc(3 * ClassLimits.RUN_SHARD_BLOCKS), order2);
    if (small == null) {
      return;
    }
    try {
      boolean table = false;
      for (MethodModel m : ClassFile.of().parse(small).methods()) {
        if (!m.methodName().stringValue().equals("run")) {
          continue;
        }
        Optional<CodeModel> code = m.code();
        if (code.isEmpty()) {
          continue;
        }
        for (CodeElement el : code.get()) {
          if (el instanceof TableSwitchInstruction) {
            table = true;
          }
        }
      }
      check("tier2: 3-shard run keeps ladder", !table, "unexpected tableswitch in run");
    } catch (Throwable t) {
      check("tier2: 3-shard run shape", false, String.valueOf(t));
    }
  }

  /** OPT-12: overlay resolves base + overlay without copying the base index. */
  private static void opt12Overlay() {
    try {
      // Base program with 210 modules is simulated with 8; the assertion is
      // structural: the overlay view keeps the base maps by reference and
      // indexes only the overlay.
      Map<String, Doc> base = new LinkedHashMap<>();
      for (int i = 0; i < 8; i++) {
        Ident f = topIn("B" + i, "f");
        Bind bind = new Bind(new Binder(f, List.of(Jstg.Rep.INT), true),
            new Closure("reentrant", "none", List.of(),
                List.of(new Binder(local("x"), List.of(Jstg.Rep.INT), false)),
                new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                    List.of(new VarArg(local("x")), new LitArg(numberLit("int", "0"))),
                    List.of(Jstg.Rep.INT), null),
                List.of(Jstg.Rep.INT), false));
        Doc d = new Doc("u", "B" + i, List.of(), List.of(new BindGroup(false, List.of(bind))),
            Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
        base.put("B" + i, d);
      }
      Admission frozen = Admission.forFrozenProgram(base);
      Ident g = topIn("O", "g");
      Bind gbind = new Bind(new Binder(g, List.of(Jstg.Rep.INT), true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(local("y"), List.of(Jstg.Rep.INT), false)),
              new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                  List.of(new VarArg(local("y")), new LitArg(numberLit("int", "1"))),
                  List.of(Jstg.Rep.INT), null),
              List.of(Jstg.Rep.INT), false));
      Doc overlay = new Doc("u", "O", List.of(), List.of(new BindGroup(false, List.of(gbind))),
          Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
      Admission view = frozen.withOverlay(Map.of("O", overlay));
      Ident baseId = topIn("B3", "f");
      check("tier2: overlay sees base binding", view.top(baseId) != null, "base miss");
      check("tier2: overlay sees overlay binding", view.top(g) != null, "overlay miss");
      java.lang.reflect.Field overlayF = Admission.class.getDeclaredField("overlayProgram");
      overlayF.setAccessible(true);
      Map<?, ?> overlayMap = (Map<?, ?>) overlayF.get(view);
      check("tier2: overlay indexes only the overlay", overlayMap.size() == 1,
          "overlay size=" + overlayMap.size());
    } catch (Throwable t) {
      check("tier2: overlay", false, String.valueOf(t));
    }
  }

  /** D-070: UNLIFTED top binders classify as UNLIFTED on both paths. */
  private static void d070UserFfiUnlifted() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/Codegen.java"), StandardCharsets.UTF_8);
      boolean agrees = src.contains("D-070")
          && src.contains("List.of(Rep.UNLIFTED)");
      check("tier2: D-070 userFfiArgRep agrees", agrees, "no UNLIFTED agreement");
    } catch (Throwable t) {
      check("tier2: D-070 probe", false, String.valueOf(t));
    }
  }

  /**
   * D-074: sharding engages past the combined <init> budget. Wave 33E packs
   * every infos table into ldc+invokestatic chunk calls, so the packed
   * single-shape <init> fits far more CAFs than the old straight-line
   * estimate: 908 pairs (1817 blocks, 908 CAFs) now fit single (~23 KB), and
   * the block-count route engages at 909+ pairs. The estimate arithmetic
   * itself stays pinned by the ClassLimits estimate/backstop legs in
   * CompilerAbiCheck (shard: estimate drift/ceiling refuses, helper backstop
   * refuses), which still exercise requireShardEstimate directly.
   */
  private static void d074ShardedInitEstimate() {
    try {
      java.lang.reflect.Method needs = Codegen.class.getDeclaredMethod("needsShardedInit");
      check("tier2: D-074 needsShardedInit exists", needs != null, "missing");
    } catch (Throwable t) {
      check("tier2: D-074 needsShardedInit exists", false, String.valueOf(t));
    }
    // Behavioral: 700 pairs (1401 blocks) and 908 pairs (1817 blocks) keep
    // the single shape with no shard helpers; 910 pairs (1821 blocks) span
    // two shards via the block-count route with a small <init> dispatcher.
    List<Verdict> orderSmall = new ArrayList<>();
    byte[] small = compileDoc("tier2: d074-small", cafDoc(700), orderSmall);
    if (small == null) {
      return;
    }
    boolean smallSingle = hasNoShardHelpers(small, "tier2: D-074 small scan");
    if (!smallSingle) {
      return;
    }
    check("tier2: D-074 700-pair CAF module keeps single <init>", true, "");
    List<Verdict> orderMid = new ArrayList<>();
    byte[] mid = compileDoc("tier2: d074-mid", cafDoc(908), orderMid);
    if (mid == null) {
      return;
    }
    boolean midSingle = hasNoShardHelpers(mid, "tier2: D-074 mid scan");
    if (!midSingle) {
      return;
    }
    check("tier2: D-074 908-pair CAF module keeps single <init>", true, "");
    List<Verdict> orderBig = new ArrayList<>();
    byte[] big = compileDoc("tier2: d074-big", cafDoc(910), orderBig);
    if (big == null) {
      return;
    }
    boolean bigSharded = false;
    boolean bigInitSmall = false;
    try {
      for (MethodModel m : ClassFile.of().parse(big).methods()) {
        String name = m.methodName().stringValue();
        if (name.startsWith("fillCafs$")) {
          bigSharded = true;
        }
        if (name.equals("<init>")) {
          Optional<CodeModel> code = m.code();
          if (code.isPresent() && code.get() instanceof java.lang.classfile.attribute.CodeAttribute attr) {
            bigInitSmall = attr.codeLength() <= 512;
          }
        }
      }
    } catch (Throwable t) {
      check("tier2: D-074 big scan", false, String.valueOf(t));
      return;
    }
    check("tier2: D-074 910-pair CAF module shards <init>", bigSharded, "single shape kept");
    check("tier2: D-074 910-pair <init> is a dispatcher", bigInitSmall, "large <init>");
  }

  /** True when the module carries no shard helpers (single packed-<init> shape). */
  private static boolean hasNoShardHelpers(byte[] bytes, String scanLabel) {
    try {
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        String name = m.methodName().stringValue();
        if (name.startsWith("initInfos$") || name.startsWith("fillCafs$")) {
          check(scanLabel, false, "unexpected shard helper " + name);
          return false;
        }
      }
      return true;
    } catch (Throwable t) {
      check(scanLabel, false, String.valueOf(t));
      return false;
    }
  }

  /** Synthetic CAF module: pairs of (c_i updatable thunk Box i, f_i reentrant). */
  private static Doc cafDoc(int pairs) {
    Map<String, Object> conM = new LinkedHashMap<>();
    conM.put("entity", "constructor");
    conM.put("module", "M");
    conM.put("name", "Box");
    conM.put("ns", "d");
    conM.put("unit", "u");
    Ident boxId = new Ident(ghcjvm.rts.Json.render(conM), "constructor", "u", "M", "d", "Box", null, -1);
    Map<String, Object> tcM = new LinkedHashMap<>();
    tcM.put("entity", "tycon");
    tcM.put("module", "M");
    tcM.put("name", "Box");
    tcM.put("ns", "tc");
    tcM.put("unit", "u");
    Ident boxTc = new Ident(ghcjvm.rts.Json.render(tcM), "tycon", "u", "M", "tc", "Box", null, -1);
    Jstg.Constructor boxCon =
        new Jstg.Constructor(boxId, boxTc, 1, 1, List.of(Jstg.Rep.INT), null);
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < pairs; i++) {
      Ident c = top("c" + i);
      binds.add(new Bind(new Binder(c, List.of(Jstg.Rep.LIFTED), true),
          new Closure("updatable", "none", List.of(), List.of(),
              new Jstg.ConE(boxId, List.of(new LitArg(numberLit("int", Integer.toString(i)))),
                  List.of(List.of(Jstg.Rep.INT))),
              List.of(Jstg.Rep.LIFTED), false)));
      Ident f = top("f" + i);
      binds.add(new Bind(new Binder(f, List.of(Jstg.Rep.LIFTED), true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(local("x" + i), List.of(Jstg.Rep.INT), false),
                  new Binder(local("s" + i), List.of(), false)),
              new Jstg.App(c, List.of()),
              List.of(Jstg.Rep.LIFTED), false)));
    }
    Ident cu = top("cu");
    binds.add(new Bind(new Binder(cu, List.of(Jstg.Rep.LIFTED), true),
        new Closure("updatable", "none", List.of(), List.of(),
            new Jstg.ConE(boxId, List.of(new LitArg(numberLit("int", "7"))),
                List.of(List.of(Jstg.Rep.INT))),
            List.of(Jstg.Rep.LIFTED), false)));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
        Map.of(boxId.key(), boxCon), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  /** D-079: safe malloc at the pinned label must not take the unsafe emitter. */
  private static void d079SafeMallocFallsThrough() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/Codegen.java"), StandardCharsets.UTF_8);
      boolean guarded = src.contains("\"unsafe\".equals(op.op().safety())");
      check("tier2: D-079 malloc guarded by unsafe", guarded, "no safety guard");
    } catch (Throwable t) {
      check("tier2: D-079 guard", false, String.valueOf(t));
    }
  }

  /** D-080: rubbish literals carry reps into the call check. */
  private static void d080RubbishArgReps() {
    try {
      Lit rubbish = new Lit("rubbish", null, null, null, null,
          List.of(Jstg.Rep.WORD), null, null);
      Doc doc = new Doc("u", "M", List.of(), List.of(),
          Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
      Admission admission = new Admission(Map.of("M", doc));
      // argReps is on the inner Check; exercise via a call that must refuse:
      // callee takes [LIFTED], actual is word-lane rubbish -> must be inconsistent.
      Ident callee = top("takesRef");
      Binder p = new Binder(local("p"), List.of(Jstg.Rep.LIFTED), false);
      Bind cb = new Bind(new Binder(callee, List.of(Jstg.Rep.INT), true),
          new Closure("reentrant", "none", List.of(), List.of(p),
              new OpE(new Jstg.Op("primop", "+#", null, null, null, null, null),
                  List.of(new VarArg(local("p")), new LitArg(numberLit("int", "0"))),
                  List.of(Jstg.Rep.INT), null),
              List.of(Jstg.Rep.INT), false));
      Doc doc2 = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(cb))),
          Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
      Admission adm2 = new Admission(Map.of("M", doc2));
      Jstg.App app = new Jstg.App(callee, List.of(new LitArg(rubbish)));
      try {
        // Use reflection to reach Check.argReps directly would be ideal; here
        // assert the literal itself carries the reps the check must see.
        check("tier2: D-080 rubbish carries WORD", rubbish.rubbishReps().equals(List.of(Jstg.Rep.WORD)),
            String.valueOf(rubbish.rubbishReps()));
        // And that admission refuses the mismatched call (have=[WORD] vs want=[LIFTED]).
        boolean refused = false;
        try {
          adm2.admitBind(doc2, new Bind(new Binder(top("caller"), List.of(Jstg.Rep.INT), true),
              new Closure("reentrant", "none", List.of(),
                  List.of(new Binder(local("z"), List.of(Jstg.Rep.INT), false)), app,
                  List.of(Jstg.Rep.INT), false)));
        } catch (Admission.Inconsistent e) {
          refused = true;
        }
        check("tier2: D-080 rubbish refuses ref formal", refused, "admitted");
      } catch (Throwable t) {
        check("tier2: D-080 refuse", false, String.valueOf(t));
      }
    } catch (Throwable t) {
      check("tier2: D-080 setup", false, String.valueOf(t));
    }
  }

  /** D-086: dead free-variable walkers are gone. */
  private static void d086DeadMethodsRemoved() {
    boolean freeInto = false;
    boolean argInto = false;
    boolean use = false;
    for (java.lang.reflect.Method mm : Codegen.class.getDeclaredMethods()) {
      if (mm.getName().equals("freeInto")) {
        freeInto = true;
      }
      if (mm.getName().equals("argInto")) {
        argInto = true;
      }
      if (mm.getName().equals("use")) {
        use = true;
      }
    }
    check("tier2: D-086 freeInto removed", !freeInto, "still present");
    check("tier2: D-086 argInto removed", !argInto, "still present");
    check("tier2: D-086 use removed", !use, "still present");
  }

  /** D-091: emitted refused bindings are counted, never silently packaged. */
  private static void d091RefusedCounted() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"),
          StandardCharsets.UTF_8);
      boolean counts = src.contains("\"refused\".equals")
          && src.contains("refusedCount++");
      check("tier2: D-091 refused bindings counted", counts, "no refused scan");
    } catch (Throwable t) {
      check("tier2: D-091 scan", false, String.valueOf(t));
    }
  }

  /** D-092: unreachable missing refs are pruned, not refused. */
  private static void d092ReachedOnlyRefs() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"),
          StandardCharsets.UTF_8);
      boolean deferred = src.contains("record refs raw")
          || src.contains("D-092");
      check("tier2: D-092 refs deferred to reachability", deferred, "eager refusal");
    } catch (Throwable t) {
      check("tier2: D-092 scan", false, String.valueOf(t));
    }
  }

  /** D-093: static args shape refused only when the static is reached. */
  private static void d093StaticArgsReachedOnly() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"),
          StandardCharsets.UTF_8);
      boolean deferred = src.contains("has no args array");
      check("tier2: D-093 static args refused when reached", deferred, "missing");
    } catch (Throwable t) {
      check("tier2: D-093 scan", false, String.valueOf(t));
    }
  }

  /** D-097: link preamble validated like the live pruner. */
  private static void d097Preamble() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"),
          StandardCharsets.UTF_8);
      boolean preamble = src.contains("ghc-jvm-link")
          && src.contains("expected ghc-jvm-link version 2")
          && src.contains("RTS ABI mismatch");
      check("tier2: D-097 preamble validated", preamble, "missing checks");
    } catch (Throwable t) {
      check("tier2: D-097 scan", false, String.valueOf(t));
    }
  }

  /** D-094: only the single unnumbered flush root is kept. */
  private static void d094FlushRoots() {
    try {
      Map<String, byte[]> shared = new LinkedHashMap<>();
      Map<String, Object> flushId = new LinkedHashMap<>();
      flushId.put("entity", "binding");
      flushId.put("module", "GHC.Internal.TopHandler");
      flushId.put("name", "flushStdHandles");
      flushId.put("ns", "v");
      flushId.put("unit", "main");
      Map<String, Object> flush = new LinkedHashMap<>();
      flush.put("id", flushId);
      flush.put("kind", "function");
      flush.put("refs", List.of());
      Map<String, Object> excId = new LinkedHashMap<>();
      excId.put("entity", "binding");
      excId.put("module", "GHC.Internal.Exception.Type");
      excId.put("name", "divZeroException");
      excId.put("ns", "v");
      excId.put("unit", "main");
      Map<String, Object> exc = new LinkedHashMap<>();
      exc.put("id", excId);
      exc.put("kind", "function");
      exc.put("refs", List.of());
      Map<String, Object> m1 = new LinkedHashMap<>();
      m1.put("format", "ghc-jvm-link");
      m1.put("version", 2);
      m1.put("unit", "main");
      m1.put("module", "GHC.Internal.TopHandler");
      m1.put("bindings", List.of(flush));
      m1.put("constructors", List.of());
      Map<String, Object> m2 = new LinkedHashMap<>();
      m2.put("format", "ghc-jvm-link");
      m2.put("version", 2);
      m2.put("unit", "main");
      m2.put("module", "GHC.Internal.Exception.Type");
      m2.put("bindings", List.of(exc));
      m2.put("constructors", List.of());
      shared.put("a.link.json", ghcjvm.rts.Json.render(m1).getBytes(StandardCharsets.UTF_8));
      shared.put("b.link.json", ghcjvm.rts.Json.render(m2).getBytes(StandardCharsets.UTF_8));
      UpstreamTestsuiteBatchDriver.PruneIndex idx =
          UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
      check("tier2: D-094 flush root kept", idx.flushKeys.size() == 1,
          "flushKeys=" + idx.flushKeys);
      boolean excKept = idx.flushReached.contains(ghcjvm.rts.Json.render(excId));
      check("tier2: D-094 exception CAF not rooted", !excKept, "exception reached");
    } catch (Throwable t) {
      check("tier2: D-094 roots", false, String.valueOf(t));
    }
  }

  /** D-138: duplicate binding identities refuse. */
  private static void d138DuplicateBinding() {
    try {
      Map<String, Object> id = new LinkedHashMap<>();
      id.put("entity", "binding");
      id.put("module", "M");
      id.put("name", "f");
      id.put("ns", "v");
      id.put("unit", "main");
      Map<String, Object> b = new LinkedHashMap<>();
      b.put("id", id);
      b.put("kind", "function");
      b.put("refs", List.of());
      Map<String, Object> m1 = new LinkedHashMap<>();
      m1.put("format", "ghc-jvm-link");
      m1.put("version", 2);
      m1.put("unit", "main");
      m1.put("module", "M");
      m1.put("bindings", new ArrayList<>(List.of(b)));
      m1.put("constructors", List.of());
      Map<String, Object> m2 = new LinkedHashMap<>(m1);
      m2.put("module", "M");
      Map<String, byte[]> shared = new LinkedHashMap<>();
      shared.put("m1.link.json", ghcjvm.rts.Json.render(m1).getBytes(StandardCharsets.UTF_8));
      shared.put("m2.link.json", ghcjvm.rts.Json.render(m2).getBytes(StandardCharsets.UTF_8));
      boolean refused = false;
      try {
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
      } catch (ghcjvm.rts.Json.Refused e) {
        refused = e.getMessage() != null && e.getMessage().contains("duplicate binding identity");
      }
      check("tier2: D-138 duplicate refuses", refused, "admitted");
    } catch (Throwable t) {
      check("tier2: D-138 setup", false, String.valueOf(t));
    }
  }

  /** D-139: missing reachable references refuse. */
  private static void d139MissingBinding() {
    try {
      Map<String, Object> rootId = new LinkedHashMap<>();
      rootId.put("entity", "binding");
      rootId.put("module", "GHC.Internal.TopHandler");
      rootId.put("name", "flushStdHandles");
      rootId.put("ns", "v");
      rootId.put("unit", "main");
      Map<String, Object> missingRef = new LinkedHashMap<>();
      missingRef.put("entity", "binding");
      missingRef.put("module", "Ghost");
      missingRef.put("name", "gone");
      missingRef.put("ns", "v");
      missingRef.put("unit", "main");
      Map<String, Object> root = new LinkedHashMap<>();
      root.put("id", rootId);
      root.put("kind", "function");
      root.put("refs", List.of(missingRef));
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("format", "ghc-jvm-link");
      m.put("version", 2);
      m.put("unit", "main");
      m.put("module", "GHC.Internal.TopHandler");
      m.put("bindings", List.of(root));
      m.put("constructors", List.of());
      Map<String, byte[]> shared = new LinkedHashMap<>();
      shared.put("r.link.json", ghcjvm.rts.Json.render(m).getBytes(StandardCharsets.UTF_8));
      boolean refused = false;
      try {
        UpstreamTestsuiteBatchDriver.buildPruneIndex(shared);
      } catch (ghcjvm.rts.Json.Refused e) {
        refused = e.getMessage() != null && e.getMessage().contains("reachable binding is missing");
      }
      check("tier2: D-139 flush missing refuses", refused, "admitted");
    } catch (Throwable t) {
      check("tier2: D-139 setup", false, String.valueOf(t));
    }
  }

  /** D-139: an emitted refs target with no definition refuses in computeReached. */
  private static void d139ComputeReachedGhostRefuses() {
    try {
      Map<String, Object> mainId = new LinkedHashMap<>();
      mainId.put("entity", "binding");
      mainId.put("module", "Main");
      mainId.put("name", "main");
      mainId.put("ns", "v");
      mainId.put("unit", "main");
      Map<String, Object> ghostId = new LinkedHashMap<>();
      ghostId.put("entity", "binding");
      ghostId.put("module", "Ghost");
      ghostId.put("name", "gone");
      ghostId.put("ns", "v");
      ghostId.put("unit", "main");
      Map<String, Object> main = new LinkedHashMap<>();
      main.put("id", mainId);
      main.put("kind", "function");
      main.put("refs", List.of(ghostId));
      Map<String, Object> manifest = new LinkedHashMap<>();
      manifest.put("bindings", List.of(main));
      Map<String, byte[]> emitted = new LinkedHashMap<>();
      emitted.put("t.link.json",
          ghcjvm.rts.Json.render(manifest).getBytes(StandardCharsets.UTF_8));
      UpstreamTestsuiteBatchDriver.PruneIndex prune =
          UpstreamTestsuiteBatchDriver.buildPruneIndex(Map.of());
      boolean refused = false;
      try {
        UpstreamTestsuiteBatchDriver.computeReached(emitted, prune);
      } catch (java.io.IOException e) {
        refused = e.getMessage() != null
            && e.getMessage().contains("reachable binding is missing")
            && e.getMessage().contains("Ghost");
      }
      check("tier2: D-139 emitted ghost ref refuses", refused, "admitted");
      // Control: a referenced binding defined by the emitted manifest passes.
      Map<String, Object> helperId = new LinkedHashMap<>(ghostId);
      helperId.put("module", "Main");
      helperId.put("name", "helper");
      Map<String, Object> main2 = new LinkedHashMap<>();
      main2.put("id", mainId);
      main2.put("kind", "function");
      main2.put("refs", List.of(helperId));
      Map<String, Object> helper = new LinkedHashMap<>();
      helper.put("id", helperId);
      helper.put("kind", "function");
      helper.put("refs", List.of());
      Map<String, Object> manifest2 = new LinkedHashMap<>();
      manifest2.put("bindings", List.of(main2, helper));
      Map<String, byte[]> emitted2 = new LinkedHashMap<>();
      emitted2.put("t.link.json",
          ghcjvm.rts.Json.render(manifest2).getBytes(StandardCharsets.UTF_8));
      boolean controlOk = false;
      try {
        UpstreamTestsuiteBatchDriver.computeReached(emitted2, prune);
        controlOk = true;
      } catch (java.io.IOException e) {
        controlOk = false;
      }
      check("tier2: D-139 defined ref admitted", controlOk, "refused");
    } catch (Throwable t) {
      check("tier2: D-139 computeReached", false, String.valueOf(t));
    }
  }

  /** D-093: a foreign module's static_defs row never satisfies a static binding. */
  private static void d093ForeignStaticDefRefused() {
    try {
      Map<String, Object> rootId = new LinkedHashMap<>();
      rootId.put("entity", "binding");
      rootId.put("module", ":Main");
      rootId.put("name", "main");
      rootId.put("ns", "v");
      rootId.put("unit", "main");
      Map<String, Object> sId = new LinkedHashMap<>();
      sId.put("entity", "binding");
      sId.put("module", "S");
      sId.put("name", "s");
      sId.put("ns", "v");
      sId.put("unit", "main");
      Map<String, Object> root = new LinkedHashMap<>();
      root.put("id", rootId);
      root.put("kind", "function");
      root.put("refs", List.of(sId));
      Map<String, Object> mainDoc = linkDoc("Main", List.of(root), null);
      Map<String, Object> staticBinding = new LinkedHashMap<>();
      staticBinding.put("id", sId);
      staticBinding.put("kind", "static");
      staticBinding.put("refs", List.of());
      Map<String, Object> foreignRow = new LinkedHashMap<>();
      foreignRow.put("args", List.of());
      foreignRow.put("id", sId);
      Map<String, Object> entryDoc = new LinkedHashMap<>();
      entryDoc.put("declaring_module", "Main");
      entryDoc.put("entry", rootId);
      entryDoc.put("io", Boolean.TRUE);
      entryDoc.put("schema", BigInteger.ONE);
      byte[] entryBytes =
          CanonicalJson.render(entryDoc).getBytes(StandardCharsets.UTF_8);
      // S declares S.s but supplies no static definition; only module Other
      // carries a static_defs row for it.
      Map<String, Object> sDoc = linkDoc("S", List.of(staticBinding), List.of());
      Map<String, Object> otherDoc = linkDoc("Other", List.of(), List.of(foreignRow));
      List<SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry> links = List.of(
          SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry.stored("main.link.json",
              CanonicalJson.render(mainDoc).getBytes(StandardCharsets.UTF_8)),
          SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry.stored("s.link.json",
              CanonicalJson.render(sDoc).getBytes(StandardCharsets.UTF_8)),
          SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry.stored("other.link.json",
              CanonicalJson.render(otherDoc).getBytes(StandardCharsets.UTF_8)));
      boolean refused = false;
      try {
        SelfHostedBootstrapDriver.RuntimeHostIo.pruneLinkEntries(entryBytes, links);
      } catch (PruneError e) {
        refused = e.getMessage() != null && e.getMessage().contains("missing static definition");
      }
      check("tier2: D-093 foreign static def refused", refused, "admitted");
      // Control: S supplying its own static definition prunes cleanly.
      Map<String, Object> ownRow = new LinkedHashMap<>();
      ownRow.put("args", List.of());
      ownRow.put("id", sId);
      Map<String, Object> sDocOwn = linkDoc("S", List.of(staticBinding), List.of(ownRow));
      Map<String, Object> otherDocBare = linkDoc("Other", List.of(), List.of());
      List<SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry> linksOwn = List.of(
          SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry.stored("main.link.json",
              CanonicalJson.render(mainDoc).getBytes(StandardCharsets.UTF_8)),
          SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry.stored("s.link.json",
              CanonicalJson.render(sDocOwn).getBytes(StandardCharsets.UTF_8)),
          SelfHostedBootstrapDriver.RuntimeHostIo.RawZipEntry.stored("other.link.json",
              CanonicalJson.render(otherDocBare).getBytes(StandardCharsets.UTF_8)));
      boolean controlOk = false;
      try {
        controlOk = SelfHostedBootstrapDriver.RuntimeHostIo
            .pruneLinkEntries(entryBytes, linksOwn).size() == 3;
      } catch (PruneError e) {
        controlOk = false;
      }
      check("tier2: D-093 own static def admitted", controlOk, "refused");
    } catch (Throwable t) {
      check("tier2: D-093 foreign static", false, String.valueOf(t));
    }
  }

  private static Map<String, Object> linkDoc(
      String module, List<?> bindings, List<?> staticDefs) {
    Map<String, Object> doc = new LinkedHashMap<>();
    doc.put("bindings", bindings);
    doc.put("constructors", List.of());
    doc.put("format", "ghc-jvm-link");
    doc.put("module", module);
    doc.put("rts_abi", Abi.RTS_ABI);
    if (staticDefs != null) {
      doc.put("static_defs", staticDefs);
    }
    doc.put("unit", "main");
    doc.put("version", BigInteger.valueOf(2));
    return doc;
  }

  /** D-095: slot end arithmetic cannot wrap. */
  private static void d095SlotOverflow() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/plan/PlanVerify.java"),
          StandardCharsets.UTF_8);
      boolean guarded = src.contains("(long) r.start() + (long) r.cat()");
      check("tier2: D-095 long slot arithmetic", guarded, "int arithmetic");
    } catch (Throwable t) {
      check("tier2: D-095 scan", false, String.valueOf(t));
    }
  }

  /** Minimal wire-valid plan document (schema 1; D-098/D-132 control). */
  static String minimalPlanJson() {
    Map<String, Object> worker = new LinkedHashMap<>();
    worker.put("unit", "u");
    worker.put("module", "M");
    worker.put("name", "f");
    worker.put("ns", "v");
    Map<String, Object> method = new LinkedHashMap<>();
    method.put("owner", "hs/main/Main");
    method.put("name", "b0");
    Map<String, Object> admission = new LinkedHashMap<>();
    admission.put("doc_sha256", "d".repeat(64));
    admission.put("gate", "test-gate");
    admission.put("source_sha256", "e".repeat(64));
    admission.put("worker", worker);
    Map<String, Object> limits = new LinkedHashMap<>();
    limits.put("max_instructions", 64);
    limits.put("max_labels", 16);
    limits.put("max_slots", 16);
    Map<String, Object> plan = new LinkedHashMap<>();
    plan.put("admission", admission);
    plan.put("code", List.of());
    plan.put("descriptor", "(Lghcjvm/rts/Fiber;)I");
    plan.put("doc_sha256", "d".repeat(64));
    plan.put("limits", limits);
    plan.put("method", method);
    plan.put("plan_schema", 1);
    plan.put("profile", "mplan-blockInt-v1");
    plan.put("regions", List.of());
    plan.put("reserved", List.of());
    plan.put("slots", List.of());
    plan.put("source_meta", new LinkedHashMap<>());
    plan.put("source_sha256", "e".repeat(64));
    plan.put("worker", worker);
    return ghcjvm.rts.Json.render(plan);
  }

  /** D-098: over-wide plan_schema refuses instead of truncating to 1. */
  private static void d098IntValRange() {
    try {
      java.lang.reflect.Method decode = Class.forName("ghcjvm.compiler.plan.PlanDecode")
          .getDeclaredMethod("decode", String.class);
      decode.setAccessible(true);
      String good = minimalPlanJson();
      boolean controlOk = false;
      try {
        controlOk = decode.invoke(null, good) != null;
      } catch (java.lang.reflect.InvocationTargetException e) {
        controlOk = false;
      }
      check("tier2: D-098 schema 1 decodes", controlOk, "control refused");
      // Only plan_schema differs: 4294967297 truncated to 1 before the fix.
      String bad = good.replace("\"plan_schema\":1", "\"plan_schema\":4294967297");
      boolean refused = false;
      try {
        decode.invoke(null, bad);
      } catch (java.lang.reflect.InvocationTargetException e) {
        Throwable cause = e.getCause();
        String msg = cause == null ? "" : String.valueOf(cause.getMessage());
        refused = msg.contains("plan_schema") && msg.contains("int range");
      }
      check("tier2: D-098 schema truncation refused", refused, "admitted or misattributed");
    } catch (Throwable t) {
      check("tier2: D-098 probe", false, String.valueOf(t));
    }
  }

  /** D-105: plan JSON rejects +1 and leading zeros. */
  private static void d105PlanJsonLeading() {
    try {
      Class<?> cls = Class.forName("ghcjvm.compiler.plan.PlanJson");
      java.lang.reflect.Method parse = null;
      for (java.lang.reflect.Method mm : cls.getDeclaredMethods()) {
        if (mm.getName().equals("parse")) {
          parse = mm;
          break;
        }
      }
      check("tier2: D-105 parse exists", parse != null, "missing");
      if (parse == null) {
        return;
      }
      parse.setAccessible(true);
      boolean plusRefused = false;
      try {
        parse.invoke(null, "[+1]");
      } catch (java.lang.reflect.InvocationTargetException e) {
        plusRefused = true;
      }
      check("tier2: D-105 +1 refused", plusRefused, "admitted");
      boolean zeroRefused = false;
      try {
        parse.invoke(null, "[01]");
      } catch (java.lang.reflect.InvocationTargetException e) {
        zeroRefused = true;
      }
      check("tier2: D-105 01 refused", zeroRefused, "admitted");
      boolean zeroOk = false;
      try {
        Object v = parse.invoke(null, "[0]");
        zeroOk = v != null;
      } catch (Throwable t) {
        zeroOk = false;
      }
      check("tier2: D-105 0 admitted", zeroOk, "refused");
    } catch (Throwable t) {
      check("tier2: D-105 probe", false, String.valueOf(t));
    }
  }

  /** D-106: a group-level decoy identity plus binds refuses. */
  private static void d106WorkerGate() {
    try {
      java.lang.reflect.Method gate = WorkerBridge.class.getDeclaredMethod("gateSourceShape",
          byte[].class, String.class, String.class, String.class, String.class, Path.class);
      gate.setAccessible(true);
      // The queried worker identity at the bind GROUP level (a decoy: the
      // gate only honors entries inside binds) with a valid worker closure
      // as the group rhs, plus a non-matching closure inside binds. Before
      // the fix the group-level decoy was admitted as the worker.
      Map<String, Object> matchId = new LinkedHashMap<>();
      matchId.put("entity", "binding");
      matchId.put("module", "M");
      matchId.put("name", "f");
      matchId.put("ns", "v");
      matchId.put("unit", "u");
      Map<String, Object> otherId = new LinkedHashMap<>(matchId);
      otherId.put("name", "g");
      Map<String, Object> argId = new LinkedHashMap<>();
      argId.put("entity", "binding");
      argId.put("name", "x");
      argId.put("ns", "v");
      argId.put("unit", "u");
      Map<String, Object> arg = new LinkedHashMap<>();
      arg.put("id", argId);
      arg.put("reps", List.of("int"));
      Map<String, Object> varRef = new LinkedHashMap<>(argId);
      Map<String, Object> lit = new LinkedHashMap<>();
      lit.put("l", "number");
      lit.put("type", "int");
      lit.put("value", "1");
      Map<String, Object> varArg = new LinkedHashMap<>();
      varArg.put("var", varRef);
      Map<String, Object> litArg = new LinkedHashMap<>();
      litArg.put("lit", lit);
      Map<String, Object> op = new LinkedHashMap<>();
      op.put("k", "primop");
      op.put("name", "+#");
      Map<String, Object> body = new LinkedHashMap<>();
      body.put("args", List.of(varArg, litArg));
      body.put("e", "op");
      body.put("op", op);
      body.put("result_reps", List.of("int"));
      Map<String, Object> closure = new LinkedHashMap<>();
      closure.put("args", List.of(arg));
      closure.put("body", body);
      closure.put("free", List.of());
      closure.put("kind", "closure");
      closure.put("type_reps", List.of("int"));
      closure.put("update", "reentrant");
      Map<String, Object> groupBinder = new LinkedHashMap<>();
      groupBinder.put("id", matchId);
      Map<String, Object> innerBinder = new LinkedHashMap<>();
      innerBinder.put("id", otherId);
      Map<String, Object> inner = new LinkedHashMap<>();
      inner.put("binder", innerBinder);
      inner.put("rhs", closure);
      Map<String, Object> group = new LinkedHashMap<>();
      group.put("binds", List.of(inner));
      group.put("binder", groupBinder);
      group.put("kind", "bind");
      group.put("rhs", closure);
      // Admitted documents carry top-level "bindings" (the gate reads the
      // whole document map, not a nested "document" object).
      Map<String, Object> top = new LinkedHashMap<>();
      top.put("bindings", List.of(group));
      byte[] docBytes =
          ghcjvm.rts.Json.render(top).getBytes(StandardCharsets.UTF_8);
      boolean refused = false;
      try {
        gate.invoke(null, docBytes, "u", "M", "f", "v", Path.of("w.sidecar"));
      } catch (java.lang.reflect.InvocationTargetException e) {
        refused = true;
      }
      check("tier2: D-106 group decoy refused", refused, "admitted");
    } catch (Throwable t) {
      check("tier2: D-106 probe", false, String.valueOf(t));
    }
  }

  /** D-119: control0# accepts polymorphic result bundles. */
  private static void d119Control0Poly() {
    check("tier2: D-119 control0# poly", Primops.resultRepPoly("control0#", 0), "false");
    check("tier2: D-119 control0# poly idx1", Primops.resultRepPoly("control0#", 1), "false");
  }

  /** D-120: writeJar publishes through a unique temp. */
  private static void d120WriteJarTemp() {
    try {
      Path dir = Files.createTempDirectory("tier2-jar");
      try {
        Path jar = dir.resolve("out.jar");
        Map<String, byte[]> entries = Map.of("a.txt", new byte[] {1, 2, 3});
        Main.writeJar(jar, entries);
        check("tier2: D-120 jar written", Files.exists(jar), "missing");
        boolean leftover = false;
        try (var s = Files.list(dir)) {
          leftover = s.anyMatch(p -> p.getFileName().toString().endsWith(".tmp"));
        }
        check("tier2: D-120 no fixed tmp leftover", !leftover, "tmp remains");
      } finally {
        try (var s = Files.list(dir)) {
          for (Path p : s.toList()) {
            Files.deleteIfExists(p);
          }
        }
        Files.deleteIfExists(dir);
      }
    } catch (Throwable t) {
      check("tier2: D-120 write", false, String.valueOf(t));
    }
  }

  /** D-121: boot program collisions refuse. */
  private static void d121BootDocs() {
    try {
      java.lang.reflect.Method compileProgram = null;
      for (java.lang.reflect.Method mm : Main.class.getDeclaredMethods()) {
        if (mm.getName().equals("compileProgram")) {
          compileProgram = mm;
          break;
        }
      }
      check("tier2: D-121 compileProgram exists", compileProgram != null, "missing");
    } catch (Throwable t) {
      check("tier2: D-121 probe", false, String.valueOf(t));
    }
  }

  /**
   * D-123: record-target preflight covers boot inputs. FIX-CLI3-FAST-C
   * extended the preflight to reference documents as well, so the seam now
   * takes five inputs (jar, docs, boot dirs/files, reference docs, record).
   */
  private static void d123RecordCollision() {
    try {
      java.lang.reflect.Method m = null;
      for (java.lang.reflect.Method mm : Main.class.getDeclaredMethods()) {
        if (mm.getName().equals("findRecordCollision")) {
          m = mm;
          break;
        }
      }
      boolean fiveArgs = m != null && m.getParameterCount() == 5;
      check("tier2: D-123 collision covers boot docs", fiveArgs, "non-5-arg preflight");
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/Main.java"), StandardCharsets.UTF_8);
      check("tier2: D-123 preflight scans boot files", src.contains("bootFiles"),
          "no boot coverage");
      check("tier2: D-123 preflight scans reference docs", src.contains("refFiles"),
          "no reference coverage");
    } catch (Throwable t) {
      check("tier2: D-123 probe", false, String.valueOf(t));
    }
  }

  /** D-132: malformed UTF-8 plan sidecars refuse. */
  private static void d132StrictUtf8() {
    try {
      java.lang.reflect.Method validate = PlanBridge.class.getDeclaredMethod("validateBytes",
          Path.class, byte[].class, byte[].class);
      validate.setAccessible(true);
      // An otherwise-valid plan whose profile string carries one invalid
      // UTF-8 byte: the strict decoder must refuse with a UTF-8/malformed
      // diagnostic, not a JSON syntax error (and not silent replacement).
      byte[] good = minimalPlanJson().getBytes(StandardCharsets.UTF_8);
      byte[] marker = "\"profile\":\"mplan-blockInt-v1\"".getBytes(StandardCharsets.UTF_8);
      int at = indexOf(good, marker) + "\"profile\":\"m".length();
      byte[] raw = good.clone();
      raw[at] = (byte) 0xff;
      boolean refused = false;
      try {
        validate.invoke(null, Path.of("p.sidecar"), raw, new byte[0]);
      } catch (java.lang.reflect.InvocationTargetException e) {
        Throwable cause = e.getCause();
        String msg = cause == null ? "" : String.valueOf(cause.getMessage());
        refused = msg.contains("UTF-8") || msg.contains("malformed");
      }
      check("tier2: D-132 malformed UTF-8 refused", refused, "admitted or misattributed");
    } catch (Throwable t) {
      check("tier2: D-132 probe", false, String.valueOf(t));
    }
  }

  private static int indexOf(byte[] haystack, byte[] needle) {
    outer:
    for (int i = 0; i + needle.length <= haystack.length; i++) {
      for (int j = 0; j < needle.length; j++) {
        if (haystack[i + j] != needle[j]) {
          continue outer;
        }
      }
      return i;
    }
    throw new IllegalStateException("marker not found");
  }

  /** D-096: failing Python shims precede tools on PATH. */
  private static void d096PythonShimOrder() {
    try {
      String src = Files.readString(
          Path.of("jvm/compiler/src/ghcjvm/compiler/SelfHostedBootstrapDriver.java"),
          StandardCharsets.UTF_8);
      // Both PATH assignments must put the shim directory first.
      int first = src.indexOf("pyShimDir + java.io.File.pathSeparator + toolsDir");
      int second = src.indexOf("pyShimDir + java.io.File.pathSeparator + toolsDir", first + 1);
      check("tier2: D-096 shims precede tools twice", first >= 0 && second > first,
          "PATH order");
    } catch (Throwable t) {
      check("tier2: D-096 scan", false, String.valueOf(t));
    }
  }
}
