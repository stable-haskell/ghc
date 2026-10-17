// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.ir.IrTransport;
import ghcjvm.compiler.ir.IrV0;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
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
 * short name. JSTG source-shape guarding stays Haskell-owned (Gate);
 * this class never invents a worker from a name or a hash.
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

  /** Sidecar path for an input document path. */
  public static Path sidecarFor(Path doc) {
    String file = String.valueOf(doc.getFileName());
    String side;
    if (file.endsWith(".jstg.json")) {
      side = file.substring(0, file.length() - ".jstg.json".length()) + ".worker.json";
    } else {
      side = file + ".worker.json";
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
    byte[] raw;
    try {
      raw = Files.readAllBytes(side);
    } catch (java.io.IOException e) {
      return null;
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
    if (!m.keySet().equals(java.util.Set.of("doc_sha256", "source_sha256", "t1", "worker"))) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: exact keys worker/doc_sha256/source_sha256/t1");
    }
    Object worker = m.get("worker");
    if (!(worker instanceof Map<?, ?> wtop)) {
      throw new Codegen.Failure("worker sidecar " + side + " refused: worker not an object");
    }
    Map<String, Object> w = checkedMap(wtop, side);
    if (!w.keySet().equals(java.util.Set.of("module", "name", "ns", "unit"))) {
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
      return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
    } catch (java.security.NoSuchAlgorithmException e) {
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
