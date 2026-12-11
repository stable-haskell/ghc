// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Reader;
import ghcjvm.rts.CasHiddenLoader;
import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

/**
 * Slice 2 hot-evaluation worker (ADR 0031): a persistent JVM loop for
 * {@code ghcd --eval-cas}.
 *
 * <p>Protocol: one request per stdin line, {@code DOC_PATH [TARGET_KEY]
 * [ARG...]} (space-separated; the target defaults to the last top-level
 * binder; args are integer literals). The worker hashes the document into
 * minimal SCCs, compiles only changed SCCs ({@code H_mstg} misses), links
 * unchanged dependencies from the warm {@link CasHiddenLoader} session, and
 * evaluates the target binding in a fresh {@link ghcjvm.rts.Fiber} under an
 * {@link CasHiddenLoader.EvalBudget} (fuel cap, allocation limit, wall-time
 * timeout, restricted sandbox). One JSON line per request:
 * {@code {"status","result","compiledSccs","cachedSccs","elapsedUs"}}.
 *
 * <p>Evaluation is a bounded tree-walking interpreter over the candidate
 * {@link Jstg.Doc} (integers, primop arithmetic/comparison, ADTs, case,
 * let, and higher-order closure application): the hot path under test is the
 * CAS compile/link/cache layer, which is real ({@code Codegen} output,
 * {@code Loader.check}, hidden classes, {@code CasLinkBootstrap} linkage).
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: the interpreter
 * pre-sizes every per-step list and environment, resolves the default
 * target without copying the key set, parses literals without trimming
 * copies, and splits request lines without a per-line regex. Evaluation
 * results are unchanged.
 */
public final class CasHotEvalWorker {
  private CasHotEvalWorker() {}

  /** Quiet sentinels for interpreter control flow (never escape as results). */
  static final class EvalFailure extends Exception {
    @java.io.Serial private static final long serialVersionUID = 1L;

    EvalFailure(String message) {
      super(message);
    }
  }

  /** Runtime values of the bounded interpreter. */
  sealed interface Val permits Num, Con, Clos {
    String render();
  }

  record Num(long v) implements Val {
    public String render() {
      return Long.toString(v);
    }
  }

  record Con(String tag, List<Val> fields) implements Val {
    Con {
      fields = List.copyOf(fields);
    }

    public String render() {
      if (fields.isEmpty()) {
        return tag;
      }
      StringBuilder sb = new StringBuilder(tag);
      for (Val f : fields) {
        sb.append(' ').append(f.render());
      }
      return sb.toString();
    }
  }

  /** User closure: remaining params, body, captured environment (shared map). */
  static final class Clos implements Val {
    final List<String> params;
    final Jstg.Expr body;
    final Map<String, Val> env;

    Clos(List<String> params, Jstg.Expr body, Map<String, Val> env) {
      this.params = List.copyOf(params);
      this.body = body;
      this.env = env;
    }

    public String render() {
      return "<closure>";
    }
  }

  /**
   * Evaluate one document's target binding under a fuel budget. Returns the
   * rendered result. The fuel counter is the fresh fiber's own
   * {@code fuel} field, so evaluation runs under the fiber's budget exactly.
   */
  static String evaluate(Jstg.Doc doc, String targetKey, List<Long> args, long fuel,
      long deadlineNanos) throws EvalFailure {
    TreeMap<String, Jstg.Rhs> top = new TreeMap<>(MstgSccHasher.KEY_ORDER);
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          top.put(b.binder().id().key(), b.rhs());
        }
      }
    }
    if (top.isEmpty()) {
      throw new EvalFailure("document has no top-level bindings");
    }
    String target = targetKey;
    if (target == null || target.isEmpty()) {
      // Last key in canonical order: no key-set copy (see Note [B3 CAS Hash
      // Inline Budget]).
      target = top.lastKey();
    }
    // Shared top-level environment (one map: mutual recursion ties the knot).
    Map<String, Val> env = new HashMap<>(top.size() * 2 + 1);
    for (Map.Entry<String, Jstg.Rhs> e : top.entrySet()) {
      Val v = rhsToVal(e.getValue(), env);
      if (v != null) {
        env.put(e.getKey(), v);
      }
    }
    Val fun = env.get(target);
    if (fun == null) {
      Jstg.Rhs rhs = top.get(target);
      if (rhs == null) {
        throw new EvalFailure("unknown target " + target);
      }
      fun = rhsToVal(rhs, env);
      if (fun == null) {
        throw new EvalFailure("target " + target + " is not a value binding");
      }
    }
    Interp interp = new Interp(fuel, deadlineNanos);
    List<Val> argVals = new ArrayList<>(args.size());
    for (long a : args) {
      argVals.add(new Num(a));
    }
    return interp.apply(fun, argVals).render();
  }

  /**
   * Splits one trimmed non-empty request line on whitespace runs with no
   * regex (See Note [B3 CAS Hash Inline Budget]). Token-for-token identical
   * to a regex whitespace split on such input.
   */
  static String[] splitRequestLine(String line) {
    java.util.ArrayList<String> out = new java.util.ArrayList<>();
    int n = line.length();
    int i = 0;
    while (i < n) {
      char c = line.charAt(i);
      if (c == ' ' || c == '\t' || c == '\n' || c == '\u000B' || c == '\f' || c == '\r') {
        i++;
        continue;
      }
      int j = i + 1;
      while (j < n) {
        char d = line.charAt(j);
        if (d == ' ' || d == '\t' || d == '\n' || d == '\u000B' || d == '\f' || d == '\r') {
          break;
        }
        j++;
      }
      out.add(line.substring(i, j));
      i = j;
    }
    return out.toArray(new String[0]);
  }

  /**
   * Parses an integer literal without a trimming copy when the text needs
   * none ({@code trim} only strips {@code <= ' '} edges, so edge-clean
   * text parses directly; anything else takes the exact old path). Results
   * are identical; only the copy is gone (see Note [B3 CAS Hash Inline
   * Budget]).
   */
  static long parseLitLong(String v) {
    int n = v.length();
    if (n > 0 && v.charAt(0) > ' ' && v.charAt(n - 1) > ' ') {
      return Long.parseLong(v);
    }
    return Long.parseLong(v.trim());
  }

  /** A top-level RHS as a value template (closures capture the shared env). */
  private static Val rhsToVal(Jstg.Rhs rhs, Map<String, Val> env) {
    if (rhs instanceof Jstg.Closure cl) {
      List<String> params = new ArrayList<>(cl.args().size());
      for (Jstg.Binder b : cl.args()) {
        params.add(b.id().key());
      }
      return new Clos(params, cl.body(), env);
    }
    return null;
  }

  /** Bounded interpreter: fuel steps plus a wall-time deadline. */
  static final class Interp {
    private long fuel;
    private final long deadlineNanos;
    private long steps;

    Interp(long fuel, long deadlineNanos) {
      this.fuel = fuel;
      this.deadlineNanos = deadlineNanos;
    }

    void tick() throws EvalFailure {
      if (fuel <= 0) {
        throw new EvalFailure("fuel exhausted");
      }
      fuel--;
      if ((++steps & 1023) == 0 && System.nanoTime() > deadlineNanos) {
        throw new EvalFailure("wall-time budget exhausted");
      }
    }

    Val apply(Val fun, List<Val> args) throws EvalFailure {
      tick();
      if (!(fun instanceof Clos c)) {
        throw new EvalFailure("application of non-closure " + fun.render());
      }
      if (args.size() > c.params.size()) {
        throw new EvalFailure("over-application (arity "
            + c.params.size() + ", got " + args.size() + ")");
      }
      Map<String, Val> child = new HashMap<>(c.env);
      for (int i = 0; i < args.size(); i++) {
        child.put(c.params.get(i), args.get(i));
      }
      if (args.size() < c.params.size()) {
        return new Clos(c.params.subList(args.size(), c.params.size()), c.body, child);
      }
      return eval(c.body, child);
    }

    Val eval(Jstg.Expr e, Map<String, Val> env) throws EvalFailure {
      tick();
      if (e instanceof Jstg.App app) {
        Val fun = resolve(app.fun().key(), env);
        List<Val> args = new ArrayList<>(app.args().size());
        for (Jstg.Arg a : app.args()) {
          args.add(evalArg(a, env));
        }
        return apply(fun, args);
      }
      if (e instanceof Jstg.LitE lit) {
        return evalLit(lit.lit());
      }
      if (e instanceof Jstg.ConE c) {
        List<Val> fields = new ArrayList<>(c.args().size());
        for (Jstg.Arg a : c.args()) {
          fields.add(evalArg(a, env));
        }
        return new Con(c.con().name(), fields);
      }
      if (e instanceof Jstg.OpE op) {
        return evalPrimop(op, env);
      }
      if (e instanceof Jstg.CaseE c) {
        Val scrut = eval(c.scrut(), env);
        Map<String, Val> child = new HashMap<>(env);
        child.put(c.binder().id().key(), scrut);
        for (Jstg.Alt alt : c.alts()) {
          if (matches(alt, scrut)) {
            Map<String, Val> arm = new HashMap<>(child);
            bindAlt(alt, scrut, arm);
            return eval(alt.rhs(), arm);
          }
        }
        throw new EvalFailure("non-exhaustive case on " + scrut.render());
      }
      if (e instanceof Jstg.LetE l) {
        Map<String, Val> child = new HashMap<>(env);
        // Pre-bind closures for let-rec before evaluating bodies.
        for (Jstg.Bind b : l.binds()) {
          Val v = rhsToVal(b.rhs(), child);
          if (v != null) {
            child.put(b.binder().id().key(), v);
          }
        }
        for (Jstg.Bind b : l.binds()) {
          if (!child.containsKey(b.binder().id().key())) {
            child.put(b.binder().id().key(), evalRhs(b.rhs(), child));
          }
        }
        return eval(l.body(), child);
      }
      if (e instanceof Jstg.TickE t) {
        return eval(t.body(), env);
      }
      throw new EvalFailure("unsupported expression " + e.getClass().getSimpleName());
    }

    Val evalRhs(Jstg.Rhs rhs, Map<String, Val> env) throws EvalFailure {
      tick();
      if (rhs instanceof Jstg.Closure cl) {
        List<String> params = new ArrayList<>(cl.args().size());
        for (Jstg.Binder b : cl.args()) {
          params.add(b.id().key());
        }
        return new Clos(params, cl.body(), env);
      }
      if (rhs instanceof Jstg.ConRhs c) {
        List<Val> fields = new ArrayList<>(c.args().size());
        for (Jstg.Arg a : c.args()) {
          fields.add(evalArg(a, env));
        }
        return new Con(c.con().name(), fields);
      }
      throw new EvalFailure("unsupported rhs " + rhs.getClass().getSimpleName());
    }

    Val evalArg(Jstg.Arg a, Map<String, Val> env) throws EvalFailure {
      if (a instanceof Jstg.VarArg v) {
        return resolve(v.id().key(), env);
      }
      if (a instanceof Jstg.LitArg l) {
        return evalLit(l.lit());
      }
      throw new EvalFailure("unsupported argument");
    }

    Val resolve(String key, Map<String, Val> env) throws EvalFailure {
      Val v = env.get(key);
      if (v == null) {
        throw new EvalFailure("unbound variable " + key);
      }
      return v;
    }

    Val evalLit(Jstg.Lit lit) throws EvalFailure {
      if ("number".equals(lit.kind())) {
        try {
          return new Num(parseLitLong(lit.value()));
        } catch (NumberFormatException | NullPointerException ex) {
          throw new EvalFailure("non-integer literal " + lit.value());
        }
      }
      throw new EvalFailure("unsupported literal kind " + lit.kind());
    }

    boolean matches(Jstg.Alt alt, Val scrut) {
      if ("default".equals(alt.c())) {
        return true;
      }
      if ("lit".equals(alt.c()) && scrut instanceof Num n && alt.lit() != null) {
        try {
          return n.v() == parseLitLong(alt.lit().value());
        } catch (NumberFormatException | NullPointerException ex) {
          return false;
        }
      }
      if (("data".equals(alt.c()) || "con".equals(alt.c())) && scrut instanceof Con c
          && alt.con() != null) {
        return c.tag().equals(alt.con().name());
      }
      return false;
    }

    void bindAlt(Jstg.Alt alt, Val scrut, Map<String, Val> arm) {
      if (scrut instanceof Con c && alt.binders() != null) {
        List<Val> fields = c.fields();
        for (int i = 0; i < alt.binders().size() && i < fields.size(); i++) {
          arm.put(alt.binders().get(i).id().key(), fields.get(i));
        }
      }
    }

    Val evalPrimop(Jstg.OpE op, Map<String, Val> env) throws EvalFailure {
      String name = op.op().name() == null ? "" : op.op().name().toLowerCase();
      List<Val> args = new ArrayList<>(op.args().size());
      for (Jstg.Arg a : op.args()) {
        args.add(evalArg(a, env));
      }
      if (args.size() == 2 && args.get(0) instanceof Num x && args.get(1) instanceof Num y) {
        long a = x.v();
        long b = y.v();
        if (name.contains("add") || name.equals("+#") || name.equals("+")) {
          return new Num(a + b);
        }
        if (name.contains("sub") || name.equals("-#") || (name.equals("-") && args.size() == 2)) {
          return new Num(a - b);
        }
        if (name.contains("mul") || name.equals("*#") || name.equals("*")) {
          return new Num(a * b);
        }
        if (name.contains("quot") || name.contains("div")) {
          if (b == 0) {
            throw new EvalFailure("division by zero");
          }
          return new Num(a / b);
        }
        if (name.contains("rem") || name.contains("mod")) {
          if (b == 0) {
            throw new EvalFailure("division by zero");
          }
          return new Num(a % b);
        }
        if (name.contains("eq") || name.equals("==#") || name.equals("==")) {
          return bool(a == b);
        }
        if (name.contains("ne") || name.equals("/=#") || name.equals("!=")) {
          return bool(a != b);
        }
        if (name.contains("le") || name.equals("<=#") || name.equals("<=")) {
          return bool(a <= b);
        }
        if (name.contains("lt") || name.equals("<#") || name.equals("<")) {
          return bool(a < b);
        }
        if (name.contains("ge") || name.equals(">=")) {
          return bool(a >= b);
        }
        if (name.contains("gt") || name.equals(">#") || name.equals(">")) {
          return bool(a > b);
        }
      }
      if (args.size() == 1 && args.get(0) instanceof Num x
          && (name.contains("neg") || name.equals("negate"))) {
        return new Num(-x.v());
      }
      throw new EvalFailure("unsupported primop " + op.op().name());
    }

    Con bool(boolean b) {
      return new Con(b ? "True" : "False", List.of());
    }
  }

  // ------------------------------------------------------------- worker loop

  /** One linked session: warm base plus ephemeral candidate layers. */
  static final class Session {
    final CasStore store;
    final CasHiddenLoader loader;
    // Weak handles only: a finished episode drops every candidate reference,
    // so hidden classes unload on GC (no ClassOption.STRONG anywhere).
    // HashMap (not TreeMap): Hash256.hashCode is a flat 32-byte mix, so
    // session lookups stay O(1) instead of a compareUnsigned tree walk.
    final Map<Hash256, java.lang.ref.WeakReference<CasHiddenLoader.DefinedScc>> live =
        new HashMap<>();
    long totalCompiled;
    long totalCached;

    Session(CasStore store, Path sandboxRoot) {
      this.store = store;
      this.loader = new CasHiddenLoader(sandboxRoot);
    }

    /** Link one document; define fresh SCCs as weak hidden classes. */
    String run(Path docPath, String targetKey, List<Long> args,
        CasHiddenLoader.EvalBudget budget, long[] accounting) throws Exception {
      byte[] raw = Files.readAllBytes(docPath);
      Jstg.Doc doc;
      try {
        doc = Reader.read(raw);
      } catch (ghcjvm.rts.Json.Refused e) {
        throw new EvalFailure("refused document: " + e.getMessage());
      }
      long start = System.nanoTime();
      CasCondyEmitter.LinkResult linked = CasCondyEmitter.linkDoc(doc, store);
      // Define fresh SCCs as weak hidden classes (unloaded on GC once the
      // episode drops them; re-defined on demand when still needed).
      for (CasCondyEmitter.EmittedScc s : linked.sccs()) {
        java.lang.ref.WeakReference<CasHiddenLoader.DefinedScc> ref = live.get(s.hash());
        if (ref != null && ref.get() != null) {
          continue;
        }
        // Empty tables: Map.of() shares immutable empties; CasClassData
        // defensively copies/sorts non-empty inputs itself, so no sorted
        // temporaries are built per fresh SCC on this cold path.
        ghcjvm.rts.CasClassData data =
            new ghcjvm.rts.CasClassData(Map.of(), Map.of(), Map.of());
        CasHiddenLoader.DefinedScc defined = loader.defineScc(
            s.hash().toHex(), s.internalName(), s.internalName(), s.classBytes(), data, false);
        live.put(s.hash(), new java.lang.ref.WeakReference<>(defined));
      }
      totalCompiled += linked.compiledSccs();
      totalCached += linked.cachedSccs();
      accounting[0] = linked.compiledSccs();
      accounting[1] = linked.cachedSccs();
      // Bounded evaluation in a fresh fiber under the episode budget.
      ghcjvm.rts.Fiber fiber =
          new ghcjvm.rts.Fiber(budget.fuel(), 1024, false);
      long allocStart = 0;
      try {
        allocStart = ghcjvm.rts.AllocationCounterOps.readCurrent(fiber);
      } catch (RuntimeException ignored) {
        // No live counter carrier: the worker still enforces fuel + wall time.
      }
      long deadline = System.nanoTime() + budget.wallNanos();
      String result = evaluate(doc, targetKey, args, fiber.fuel, deadline);
      CasHiddenLoader.checkWallTime(deadline);
      CasHiddenLoader.checkAllocation(fiber, allocStart, budget.allocLimitBytes());
      accounting[2] = (System.nanoTime() - start) / 1_000L;
      return result;
    }
  }

  /**
   * Persistent loop: read request lines from stdin, write JSON lines to
   * stdout. {@code argv}: {@code --cas-dir DIR [--sandbox DIR]
   * [--fuel N] [--alloc BYTES] [--wall-ms MS]}.
   */
  public static void main(String[] argv) throws Exception {
    Path casDir = null;
    Path sandbox = null;
    long fuel = CasHiddenLoader.EvalBudget.defaults().fuel();
    long alloc = CasHiddenLoader.EvalBudget.defaults().allocLimitBytes();
    long wallMs = 5_000L;
    for (int i = 0; i < argv.length; i++) {
      switch (argv[i]) {
        case "--cas-dir" -> {
          if (i + 1 >= argv.length) {
            return;
          }
          casDir = Path.of(argv[++i]);
        }
        case "--sandbox" -> {
          if (i + 1 >= argv.length) {
            return;
          }
          sandbox = Path.of(argv[++i]);
        }
        case "--fuel" -> {
          if (i + 1 >= argv.length) {
            return;
          }
          fuel = Long.parseLong(argv[++i]);
        }
        case "--alloc" -> {
          if (i + 1 >= argv.length) {
            return;
          }
          alloc = Long.parseLong(argv[++i]);
        }
        case "--wall-ms" -> {
          if (i + 1 >= argv.length) {
            return;
          }
          wallMs = Long.parseLong(argv[++i]);
        }
        default -> {
          System.err.println("cas-hot-eval: unknown option " + argv[i]);
          return;
        }
      }
    }
    if (casDir == null) {
      System.err.println("cas-hot-eval: --cas-dir DIR is required");
      return;
    }
    // Bounded paired read cache: the persistent worker re-links the same
    // SCCs per request, so disk loads happen once per SCC per session
    // (every hit still re-verifies SHA-256 + epoch on read).
    CasStore store = CasStore.withReadCache(casDir, 512);
    Session session =
        new Session(store, sandbox == null ? casDir : sandbox);
    CasHiddenLoader.EvalBudget budget =
        new CasHiddenLoader.EvalBudget(fuel, alloc, wallMs * 1_000_000L);
    BufferedReader in =
        new BufferedReader(new InputStreamReader(System.in, StandardCharsets.UTF_8));
    String line;
    while ((line = in.readLine()) != null) {
      line = line.trim();
      if (line.isEmpty()) {
        continue;
      }
      // Manual whitespace split: String.split compiles a Pattern per line
      // (See Note [B3 CAS Hash Inline Budget]). Identical tokens: the line
      // is already trimmed, and \s is [ \t\n\x0B\f\r].
      String[] parts = splitRequestLine(line);
      Path doc = Path.of(parts[0]);
      String target = parts.length > 1 ? parts[1] : null;
      List<Long> args = new ArrayList<>(Math.max(0, parts.length - 2));
      for (int i = 2; i < parts.length; i++) {
        try {
          args.add(Long.parseLong(parts[i]));
        } catch (NumberFormatException e) {
          System.out.println(CasCondyEmitter.jsonResult("error",
              "bad integer argument " + parts[i], 0, 0, 0));
          System.out.flush();
          args = null;
          break;
        }
      }
      if (args == null) {
        continue;
      }
      long[] accounting = new long[3];
      try {
        String result = session.run(doc, target, args, budget, accounting);
        System.out.println(CasCondyEmitter.jsonResult(
            "ok", result, (int) accounting[0], (int) accounting[1], accounting[2]));
      } catch (EvalFailure | CasHiddenLoader.EvalLimitException e) {
        System.out.println(CasCondyEmitter.jsonResult(
            "error", String.valueOf(e.getMessage()), (int) accounting[0],
            (int) accounting[1], accounting[2]));
      } catch (Exception e) {
        System.out.println(CasCondyEmitter.jsonResult(
            "error", e.getClass().getSimpleName() + ": " + String.valueOf(e.getMessage()),
            (int) accounting[0], (int) accounting[1], accounting[2]));
      }
      System.out.flush();
    }
  }
}
