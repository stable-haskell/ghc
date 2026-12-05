// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.ir.IrTransport;
import ghcjvm.compiler.ir.IrV0;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;

/**
 * Native-worker bridge selection: per-binding Haskell-lowered body
 * substitution.
 *
 * <p>A worker binding is substituted only when a valid sidecar selects
 * it. The sidecar is a sibling of the input document: the document
 * file name with a trailing {@code .jstg.json} replaced by {@code
 * .worker.json}, otherwise the document name plus {@code
 * .worker.json}. Absent sidecar: the reference route lowers the
 * binding (no behavior change). Present-but-invalid sidecar: fail
 * closed (the binding refuses; never silent reference fallback).
 *
 * <p>Sidecar JSON object, exact keys, no extras, all strings:
 * {@code worker} (object with exact keys {@code unit}, {@code
 * module}, {@code name}, {@code ns}), {@code doc_sha256} (64 hex of
 * the input document bytes), {@code source_sha256} (64 hex,
 * producer-attested over the compiled Haskell source bytes and
 * transcribed verbatim into the receipt: the compiler never observes
 * the source), {@code t1} (exact T1 transport text).
 *
 * <p>Guards (all before emission): the worker full identity equals
 * the sidecar worker on all four fields; {@code doc_sha256} equals
 * the actual input bytes (stale sidecars refuse); the T1 parses and
 * is exactly three nodes {@code Param(0)}, {@code ConstI64(1)},
 * {@code PrimAddInt(0,1)} with root 2; the T1 name equals the worker
 * short name; AND the admitted document bytes independently carry
 * exactly one top-level binding with that identity whose body is
 * the gated raw-{@code Int#} worker (mirror of {@code
 * Jstg.Gate.requirePlusOneWorker}). A matching document hash plus
 * an x+1 sidecar never authorizes substituting a different worker
 * body. This class never invents a worker from a name or a hash.
 */
public final class WorkerBridge {
  /** Assembly resource carrying the lowering receipt. */
  public static final String RECEIPT_PATH = "META-INF/ghcjvm/lowering-receipt.json";
  /** Assembly resource carrying the input document bytes. */
  public static final String JSTG_PATH = "META-INF/ghcjvm/jstg.json";

  /** A validated substitution for one worker binding. */
  public record Sub(String unit, String module, String name, String ns,
      String t1, IrV0.IrFunc func, String docSha256, String sourceSha256,
      byte[] docBytes) {}

  private WorkerBridge() {}

  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The exact-keys allowlists are static sets shared by every selection;
   * the source-shape proof counts matching bindings in one linear pass
   * (capped at two: only 0/1/many matters) instead of materializing a
   * candidate list plus a hit list; and SHA-256 digests come from a
   * thread-local instance instead of a fresh MessageDigest per call.
   * Refusal identities and precedence are unchanged.
   */
  private static final java.util.Set<String> TOP_KEYS =
      java.util.Set.of("doc_sha256", "source_sha256", "t1", "worker");
  private static final java.util.Set<String> WORKER_KEYS =
      java.util.Set.of("module", "name", "ns", "unit");

  private static final ThreadLocal<MessageDigest> SHA256 = ThreadLocal.withInitial(() -> {
    try {
      return MessageDigest.getInstance("SHA-256");
    } catch (java.security.NoSuchAlgorithmException e) {
      throw new IllegalStateException("worker sidecar refused: SHA-256 unavailable");
    }
  });

  /**
   * See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
   * the hex formatter, the single-element reps list, and the sidecar
   * filename affixes below are class-load constants. {@code HexFormat.of()}
   * and {@code List.of("int")} each allocate per call, and they ran on
   * every selected worker; the validated shapes are identical.
   */
  private static final HexFormat HEX = HexFormat.of();
  private static final List<String> INT_REPS = List.of("int");
  private static final String JSTG_SUFFIX = ".jstg.json";
  private static final String WORKER_SUFFIX = ".worker.json";

  /** Sidecar path for an input document path. */
  public static Path sidecarFor(Path doc) {
    String file = String.valueOf(doc.getFileName());
    String side;
    if (file.endsWith(JSTG_SUFFIX)) {
      side = file.substring(0, file.length() - JSTG_SUFFIX.length()) + WORKER_SUFFIX;
    } else {
      side = file + WORKER_SUFFIX;
    }
    Path parent = doc.toAbsolutePath().getParent();
    return parent == null ? Path.of(side) : parent.resolve(side);
  }

  /**
   * Loads and validates the sidecar for an input document. Returns
   * {@code null} when no sidecar file exists. Throws {@link
   * Codegen.Failure} when a sidecar exists but is invalid.
   */
  public static Sub select(Path docPath, byte[] docBytes) throws Codegen.Failure {
    Path side = sidecarFor(docPath);
    // Presence is explicit: only a confirmed ENOENT takes the
    // ordinary reference route. A present directory, a symlink
    // (never followed here), or an indeterminate/read-error state
    // never counts as absence; each fails the module loudly.
    try {
      java.nio.file.attribute.BasicFileAttributes attrs = Files.readAttributes(
          side, java.nio.file.attribute.BasicFileAttributes.class,
          java.nio.file.LinkOption.NOFOLLOW_LINKS);
      if (!attrs.isRegularFile()) {
        throw new Codegen.Failure("worker sidecar " + side + " refused: not a regular file");
      }
    } catch (java.nio.file.NoSuchFileException e) {
      return null;
    } catch (java.io.IOException e) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: unreadable (" + e.getMessage() + ")");
    }
    // Bounded read BEFORE any decode: at most MAX_BYTES + 1 so an
    // oversized sidecar refuses without allocating it whole. The
    // handle opens with NOFOLLOW_LINKS and closes via
    // try-with-resources; the pre-check above stays fail-closed for
    // directories/symlinks. Same discipline as FrameBridge.
    byte[] raw;
    try (java.io.InputStream in = Files.newInputStream(
        side, java.nio.file.LinkOption.NOFOLLOW_LINKS)) {
      raw = FrameBridge.readBounded(
          "worker sidecar", side, in, ghcjvm.compiler.plan.PlanDecode.MAX_BYTES);
    } catch (java.nio.file.NoSuchFileException e) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: unreadable (vanished)");
    } catch (java.io.IOException e) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: unreadable (" + e.getMessage() + ")");
    }
    Object parsed;
    try {
      parsed = Json.parse(raw);
    } catch (Json.Refused e) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: " + e.getMessage());
    }
    if (!(parsed instanceof Map<?, ?> top)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: not an object");
    }
    Map<String, Object> m = checkedMap(top, side);
    if (!m.keySet().equals(TOP_KEYS)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: exact keys worker/doc_sha256/source_sha256/t1");
    }
    Object worker = m.get("worker");
    if (!(worker instanceof Map<?, ?> wtop)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: worker not an object");
    }
    Map<String, Object> w = checkedMap(wtop, side);
    if (!w.keySet().equals(WORKER_KEYS)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: worker keys unit/module/name/ns");
    }
    String unit = str(w.get("unit"), side);
    String module = str(w.get("module"), side);
    String name = str(w.get("name"), side);
    String ns = str(w.get("ns"), side);
    String docSha = str(m.get("doc_sha256"), side);
    String sourceSha = str(m.get("source_sha256"), side);
    String t1 = str(m.get("t1"), side);
    if (!isHex64(docSha) || !isHex64(sourceSha)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: sha256 bindings must be 64 hex");
    }
    String actual = sha256Hex(docBytes);
    if (!actual.equals(docSha)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: doc hash mismatch (stale sidecar)");
    }
    IrV0.IrFunc func;
    try {
      func = IrTransport.parse(t1);
    } catch (IrV0.Refused e) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: " + e.getMessage());
    }
    gate(func, name, side);
    gateSourceShape(docBytes, unit, module, name, ns, side);
    return new Sub(unit, module, name, ns, t1, func, docSha, sourceSha, docBytes);
  }

  /** True when the sidecar selects this binding identity (all four fields). */
  public static boolean matches(Sub sub, Jstg.Ident id) {
    return sub != null
        && sub.unit().equals(id.unit())
        && sub.module().equals(id.module())
        && sub.name().equals(id.name())
        && sub.ns().equals(id.ns());
  }

  /**
   * IR-side gate: exactly three nodes {@code Param(0)}, {@code
   * ConstI64(1)}, {@code PrimAddInt(0,1)}, root 2, and the T1 name
   * equals the selected worker short name. Anything else refuses:
   * the emitter is never an x+1 proof by itself.
   */
  static void gate(IrV0.IrFunc func, String workerName, Path side) throws Codegen.Failure {
    String at = "worker sidecar " + side + " refused: not the gated x+1 worker";
    List<IrV0.Node> nodes = func.nodes();
    if (nodes.size() != 3 || func.root() != 2 || !func.name().equals(workerName)) {
      throw new Codegen.Failure(at);
    }
    IrV0.Node p = nodes.get(0);
    IrV0.Node c = nodes.get(1);
    IrV0.Node a = nodes.get(2);
    if (p.opcode() != IrV0.OP_PARAM || p.imm() != 0
        || c.opcode() != IrV0.OP_CONST_I64 || c.imm() != 1
        || a.opcode() != IrV0.OP_PRIM_ADD_INT) {
      throw new Codegen.Failure(at);
    }
    int[] ops = a.operands();
    if (ops.length != 2 || ops[0] != 0 || ops[1] != 1) {
      throw new Codegen.Failure(at);
    }
  }

  /**
   * Source-shape proof over the admitted document bytes: exactly
   * one top-level binding entry carries the sidecar worker identity
   * and its body is the gated raw-{@code Int#} {@code +#} worker.
   * This mirrors {@code Jstg.Gate.requirePlusOneWorker} field for
   * field (closure kind, reentrant update, one {@code [int]}
   * formal, {@code [int]} result, empty capture list, bare
   * primop-op body applying {@code +#} to the formal variable
   * itself under full six-field ident equality plus the {@code
   * int} literal {@code 1}, with {@code [int]} op result). Any
   * departure refuses with no fallback and no receipt.
   */
  static void gateSourceShape(byte[] docBytes, String unit, String module, String name, String ns, Path side)
      throws Codegen.Failure {
    String at = "worker sidecar " + side + " refused: source is not the gated x+1 worker";
    Object parsed;
    try {
      parsed = Json.parse(docBytes);
    } catch (Json.Refused e) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: document does not parse");
    }
    Map<String, Object> doc = objAt(parsed, "document", at);
    List<Object> bindings = arrAt(doc.get("bindings"), "document.bindings", at);
    // B3: single fused pass — count identity hits inline (capped at two)
    // and retain the single hit, instead of a candidate list plus a hit
    // list. 0 hits refuses "no binding", 2+ refuses "ambiguous binding".
    Map<String, Object> entry = null;
    int hits = 0;
    for (Object group : bindings) {
      if (group instanceof Map<?, ?> gm) {
        Map<String, Object> g = castMap(gm, at);
        // D-106: match Reader.item: only kind "bind" carries binds; a
        // group-level binds mixed with binder/rhs is malformed and refused.
        if (!"bind".equals(strOrNull(g.get("kind")))) {
          continue;
        }
        boolean hasBinds = g.containsKey("binds");
        boolean hasBinderRhs =
            g.get("binder") instanceof Map<?, ?> || g.containsKey("rhs");
        if (hasBinds && hasBinderRhs) {
          throw new Codegen.Failure(at);
        }
        if (!(g.get("binds") instanceof List<?> binds)) {
          throw new Codegen.Failure(at);
        }
        for (Object e : binds) {
          if (e instanceof Map<?, ?> em) {
            Map<String, Object> cand = castMap(em, at);
            if (cand.get("binder") instanceof Map<?, ?> bm && cand.containsKey("rhs")
                && bm.get("id") instanceof Map<?, ?> rawId) {
              Map<String, Object> id = castMap(rawId, at);
              if (unit.equals(strOrNull(id.get("unit")))
                  && module.equals(strOrNull(id.get("module")))
                  && name.equals(strOrNull(id.get("name")))
                  && ns.equals(strOrNull(id.get("ns")))) {
                hits++;
                if (hits == 1) {
                  entry = cand;
                }
                // No early exit: a later malformed group still refuses
                // with the shape diagnostic first, exactly as before.
              }
            }
          }
        }
      }
    }
    if (hits != 1) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: "
          + (hits == 0 ? "no binding " : "ambiguous binding ")
          + unit + ":" + module + ":" + name + ":" + ns);
    }
    Map<String, Object> binder = objAt(entry.get("binder"), "binder", at);
    Map<String, Object> ident = objAt(binder.get("id"), "binder.id", at);
    reqStr(ident.get("name"), "binder.id.name", at);
    Map<String, Object> rhs = objAt(entry.get("rhs"), "rhs", at);
    if (!"closure".equals(strOrNull(rhs.get("kind")))) {
      throw new Codegen.Failure(at);
    }
    if (!"reentrant".equals(strOrNull(rhs.get("update")))) {
      throw new Codegen.Failure(at);
    }
    List<Object> args = arrAt(rhs.get("args"), "rhs.args", at);
    if (args.size() != 1 || !(args.get(0) instanceof Map<?, ?>)) {
      throw new Codegen.Failure(at);
    }
    Map<String, Object> arg = castMap((Map<?, ?>) args.get(0), at);
    if (!isStrList(arrAt(arg.get("reps"), "rhs.args[0].reps", at), INT_REPS)) {
      throw new Codegen.Failure(at);
    }
    Object aid = arg.get("id");
    if (!(aid instanceof Map<?, ?>)) {
      throw new Codegen.Failure(at);
    }
    String[] argIdent = ident6(castMap((Map<?, ?>) aid, at), "rhs.args[0].id", at);
    if (!isStrList(arrAt(rhs.get("type_reps"), "rhs.type_reps", at), INT_REPS)) {
      throw new Codegen.Failure(at);
    }
    if (!arrAt(rhs.get("free"), "rhs.free", at).isEmpty()) {
      throw new Codegen.Failure(at);
    }
    Map<String, Object> body = objAt(rhs.get("body"), "rhs.body", at);
    if (!"op".equals(strOrNull(body.get("e")))) {
      throw new Codegen.Failure(at);
    }
    Map<String, Object> op = objAt(body.get("op"), "rhs.body.op", at);
    if (!"primop".equals(strOrNull(op.get("k"))) || !"+#".equals(strOrNull(op.get("name")))) {
      throw new Codegen.Failure(at);
    }
    List<Object> bargs = arrAt(body.get("args"), "rhs.body.args", at);
    if (bargs.size() != 2 || !(bargs.get(0) instanceof Map<?, ?>) || !(bargs.get(1) instanceof Map<?, ?>)) {
      throw new Codegen.Failure(at);
    }
    Map<String, Object> vArg = castMap((Map<?, ?>) bargs.get(0), at);
    Object varVal = vArg.get("var");
    if (!(varVal instanceof Map<?, ?>)) {
      throw new Codegen.Failure(at);
    }
    String[] varIdent = ident6(castMap((Map<?, ?>) varVal, at), "rhs.body.args[0].var", at);
    if (!java.util.Arrays.equals(varIdent, argIdent)) {
      throw new Codegen.Failure(at);
    }
    Map<String, Object> lArg = castMap((Map<?, ?>) bargs.get(1), at);
    Object litVal = lArg.get("lit");
    if (!(litVal instanceof Map<?, ?>)) {
      throw new Codegen.Failure(at);
    }
    Map<String, Object> lit = castMap((Map<?, ?>) litVal, at);
    if (!"number".equals(strOrNull(lit.get("l")))
        || !"int".equals(strOrNull(lit.get("type")))
        || !"1".equals(strOrNull(lit.get("value")))) {
      throw new Codegen.Failure(at);
    }
    if (!isStrList(arrAt(body.get("result_reps"), "rhs.body.result_reps", at), INT_REPS)) {
      throw new Codegen.Failure(at);
    }
  }

  /**
   * Full six-field variable identity (entity, module, name, ns,
   * unit, ord): a missing field is {@code null} and equality
   * requires all six to agree. A present non-string field (a
   * numeric {@code ord} renders in decimal) or any other shape
   * refuses: decoys that add, drop, or change a field never
   * match.
   */
  static List<String> intReps() {
    return INT_REPS;
  }

  static String[] ident6(Map<String, Object> id, String where, String at) throws Codegen.Failure {
    return new String[] {
        optText(id.get("entity"), where + ".entity", at),
        optText(id.get("module"), where + ".module", at),
        optText(id.get("name"), where + ".name", at),
        optText(id.get("ns"), where + ".ns", at),
        optText(id.get("unit"), where + ".unit", at),
        optOrd(id.get("ord"), where + ".ord", at),
    };
  }

  static String optText(Object v, String where, String at) throws Codegen.Failure {
    if (v == null) {
      return null;
    }
    if (v instanceof String s) {
      return s;
    }
    throw new Codegen.Failure(at + " at " + where);
  }

  static String optOrd(Object v, String where, String at) throws Codegen.Failure {
    if (v == null) {
      return null;
    }
    if (v instanceof String s) {
      return s;
    }
    if (v instanceof Number n) {
      // Integral numbers render in decimal (the only shape the
      // captured documents carry); anything else refuses.
      if (n.doubleValue() == Math.rint(n.doubleValue())
          && !Double.isInfinite(n.doubleValue())) {
        return Long.toString(n.longValue());
      }
      throw new Codegen.Failure(at + " at " + where);
    }
    throw new Codegen.Failure(at + " at " + where);
  }

  static String strOrNull(Object v) {
    return v instanceof String s ? s : null;
  }

  static void reqStr(Object v, String where, String at) throws Codegen.Failure {
    if (!(v instanceof String) || ((String) v).isEmpty()) {
      throw new Codegen.Failure(at + " at " + where);
    }
  }

  static Map<String, Object> objAt(Object v, String where, String at) throws Codegen.Failure {
    if (v instanceof Map<?, ?> m) {
      return castMap(m, at);
    }
    throw new Codegen.Failure(at + " at " + where);
  }

  static List<Object> arrAt(Object v, String where, String at) throws Codegen.Failure {
    if (v instanceof List<?> l) {
      // See Note [B3 Compiler Lowering Perf] in {@link ColdArmOutlining}:
      // presized to the proven element count with an indexed copy (no
      // regrow and no iterator on the sidecar-decode path).
      List<Object> out = new ArrayList<>(l.size());
      for (int i = 0; i < l.size(); i++) {
        out.add(l.get(i));
      }
      return out;
    }
    throw new Codegen.Failure(at + " at " + where);
  }

  static boolean isStrList(List<Object> got, List<String> want) {
    if (got.size() != want.size()) {
      return false;
    }
    for (int i = 0; i < got.size(); i++) {
      if (!want.get(i).equals(strOrNull(got.get(i)))) {
        return false;
      }
    }
    return true;
  }

  @SuppressWarnings("unchecked")
  static Map<String, Object> castMap(Map<?, ?> m, String at) throws Codegen.Failure {
    for (Object k : m.keySet()) {
      if (!(k instanceof String)) {
        throw new Codegen.Failure(at + ": non-string key");
      }
    }
    return (Map<String, Object>) m;
  }

  @SuppressWarnings("unchecked")
  private static Map<String, Object> checkedMap(Map<?, ?> m, Path side) throws Codegen.Failure {
    for (Object k : m.keySet()) {
      if (!(k instanceof String)) {
        throw new Codegen.Failure("worker sidecar " + side + " refused: non-string key");
      }
    }
    return (Map<String, Object>) m;
  }

  private static String str(Object v, Path side) throws Codegen.Failure {
    if (!(v instanceof String s) || s.isEmpty()) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: string binding expected");
    }
    return s;
  }

  private static boolean isHex64(String s) {
    if (s.length() != 64) {
      return false;
    }
    for (int i = 0; i < 64; i++) {
      char c = s.charAt(i);
      boolean hex = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
      if (!hex) {
        return false;
      }
    }
    return true;
  }

  static String sha256Hex(byte[] bytes) throws Codegen.Failure {
    try {
      MessageDigest md = SHA256.get();
      md.reset();
      return HEX.formatHex(md.digest(bytes));
    } catch (IllegalStateException e) {
      throw new Codegen.Failure("worker sidecar refused: SHA-256 unavailable");
    }
  }

  /** Unchecked SHA-256 for receipt emission (the algorithm exists). */
  static String sha256HexUnchecked(byte[] bytes) {
    try {
      return sha256Hex(bytes);
    } catch (Codegen.Failure f) {
      throw new IllegalStateException(f.getMessage());
    }
  }
}
