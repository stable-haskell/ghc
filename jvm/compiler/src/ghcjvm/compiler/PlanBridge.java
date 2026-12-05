// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import ghcjvm.compiler.plan.PlanDecode;
import ghcjvm.compiler.plan.PlanRefused;
import ghcjvm.compiler.plan.PlanVerify;
import ghcjvm.rts.Json;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Whole-method plan bridge selection: per-module Haskell-lowered method
 * substitution (ADR 0026).
 *
 * <p>A module takes the plan lane only when a valid plan sidecar
 * selects it. The sidecar is a sibling of the input document: the
 * document file name with a trailing {@code .jstg.json} replaced by
 * {@code .plan.json}, otherwise the document name plus {@code
 * .plan.json}. Its bytes ARE the exact method-plan document the
 * assembler embeds under {@link #PLAN_PATH}. Absent sidecar: the
 * reference route lowers every binding (no behavior change).
 * Present-but-invalid sidecar: fail closed (the module fails loudly;
 * never silent reference fallback).
 *
 * <p>Guards (all before emission): the plan decodes (exact wire
 * shape) and verifies (every ADR 0026 contract rule, including the
 * admission gate literal, the {@code hs/UNIT/MODULE} method owner,
 * and the {@code b<label>} method name shape); {@code doc_sha256}
 * equals the actual input bytes (stale sidecars refuse); {@code
 * source_sha256} is 64 hex, producer-attested over the compiled
 * Haskell source bytes and transcribed verbatim into the receipt
 * (the compiler never observes the source, same discipline as the
 * worker sidecar); AND the admitted document bytes independently
 * carry exactly one top-level binding entry with the plan worker
 * full identity. The exact entry-label resolution ({@code b<label>}
 * against the admitted binding's block) happens in {@link Codegen},
 * which owns the label allocation. This class never interprets
 * JSTG, never chooses opcodes or slots, and never invents a worker
 * from a name or a hash.
 */
public final class PlanBridge {
  /** Assembly resource carrying the admitted method-plan bytes. */
  public static final String PLAN_PATH = "META-INF/ghcjvm/method-plan.json";
  /** Assembly resource carrying the plan lowering receipt (ADR 0026 § receipt). */
  public static final String PLAN_RECEIPT_PATH = "META-INF/ghcjvm/method-plan-receipt.json";

  /** A validated plan selection for one module. */
  public record Selected(Plan.PlanData plan, byte[] planBytes,
      String docSha256, String sourceSha256, byte[] docBytes) {}

  private PlanBridge() {}

  /*
   * Note [B3 bridge admission allocation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The sidecar suffixes are static constants shared by every selection,
   * and every sidecar refusal is built in the cold helper below so the hot
   * absent/valid paths stay small (C2 FreqInlineSize 325 B budget). Refusal
   * identities and precedence are unchanged: only message construction
   * moved out of line.
   */

  /*
   * Note [B3 Compiler Support Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot-path allocation discipline for the compiler support lane
   * (FrameBridge / PlanBridge / PlanCollectionBridge / Primops /
   * LocalFunctions / Wave9Region / Main driver helpers /
   * SourceDriver / SelfHostedBootstrapDriver / RefusalHistogram):
   * the presence proof below walks the admitted bindings once with
   * indexed loops, and every refusal string is built in a cold
   * helper so the valid path allocates no diagnostic text.
   * Refusal identities, messages, and verdicts are unchanged.
   */
  private static final String JSTG_SUFFIX = ".jstg.json";
  private static final String PLAN_SUFFIX = ".plan.json";

  /** Cold refusal builder: keeps message concat off the hot select path. */
  private static Codegen.Failure refuse(Path side, String reason) {
    return new Codegen.Failure("method plan sidecar " + side + " refused: " + reason);
  }

  /** Sidecar path for an input document path. */
  public static Path sidecarFor(Path doc) {
    String file = String.valueOf(doc.getFileName());
    String side;
    if (file.endsWith(JSTG_SUFFIX)) {
      side = file.substring(0, file.length() - JSTG_SUFFIX.length()) + PLAN_SUFFIX;
    } else {
      side = file + PLAN_SUFFIX;
    }
    Path parent = doc.toAbsolutePath().getParent();
    return parent == null ? Path.of(side) : parent.resolve(side);
  }

  /**
   * Loads and validates the plan sidecar for an input document.
   * Returns {@code null} when no sidecar file exists. Throws {@link
   * Codegen.Failure} when a sidecar exists but is invalid.
   */
  public static Selected select(Path docPath, byte[] docBytes) throws Codegen.Failure {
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
        throw refuse(side, "not a regular file");
      }
    } catch (java.nio.file.NoSuchFileException e) {
      return null;
    } catch (java.io.IOException e) {
      throw refuse(side, "unreadable (" + e.getMessage() + ")");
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
          "method plan sidecar", side, in, PlanDecode.MAX_BYTES);
    } catch (java.nio.file.NoSuchFileException e) {
      throw refuse(side, "unreadable (vanished)");
    } catch (java.io.IOException e) {
      throw refuse(side, "unreadable (" + e.getMessage() + ")");
    }
    return validateBytes(side, raw, docBytes);
  }

  /** The same single-member validation, also used by the collection boundary. */
  static Selected validateBytes(Path side, byte[] raw, byte[] docBytes) throws Codegen.Failure {
    Plan.PlanData plan;
    // D-132: strict UTF-8 (FrameBridge.decodeStrict precedent); malformed
    // bytes refuse instead of replacing with U+FFFD.
    String text;
    try {
      text =
          StandardCharsets.UTF_8
              .newDecoder()
              .onMalformedInput(CodingErrorAction.REPORT)
              .onUnmappableCharacter(CodingErrorAction.REPORT)
              .decode(ByteBuffer.wrap(raw))
              .toString();
    } catch (CharacterCodingException e) {
      throw refuse(side, "malformed UTF-8");
    }
    try {
      plan = PlanDecode.decode(text);
    } catch (PlanRefused e) {
      throw refuse(side, e.getMessage());
    }
    try {
      PlanVerify.verify(plan);
    } catch (PlanRefused e) {
      throw refuse(side, e.getMessage());
    }
    if (!Plan.ALL_GATE_SET.contains(plan.admission().gate())) {
      throw refuse(side, Plan.gateRefusal());
    }
    String docSha = plan.docSha256();
    String sourceSha = plan.sourceSha256();
    if (!plan.admission().docSha256().equals(docSha)
        || !plan.admission().sourceSha256().equals(sourceSha)) {
      throw refuse(side, "admission bindings differ");
    }
    String actual;
    try {
      actual = WorkerBridge.sha256Hex(docBytes);
    } catch (Codegen.Failure e) {
      throw refuse(side, e.getMessage());
    }
    if (!actual.equals(docSha)) {
      throw refuse(side, "doc hash mismatch (stale sidecar)");
    }
    requireOneBinding(docBytes, plan.worker(), side);
    String methodName = plan.method().name();
    if (!PlanVerify.isCanonicalBlockLabel(methodName)) {
      throw refuse(side, "method name must be `b<label>`");
    }
    return new Selected(plan, raw, docSha, sourceSha, docBytes);
  }

  /** True when the plan selects this binding identity (all four fields). */
  public static boolean matches(Selected sel, Jstg.Ident id) {
    return sel != null
        && sel.plan().worker().unit().equals(id.unit())
        && sel.plan().worker().module().equals(id.module())
        && sel.plan().worker().name().equals(id.name())
        && sel.plan().worker().ns().equals(id.ns());
  }

  /** Cold bare no-binding failure: the top/bindings shape proof (see Note [B3 Compiler Support Perf]). */
  private static Codegen.Failure noBindingFailure(Path side) {
    return new Codegen.Failure(
        "method plan sidecar " + side + " refused: no admitted binding for the plan worker");
  }

  /** Cold attributed no-binding failure naming the plan worker, plus an optional shape detail. */
  private static Codegen.Failure noWorkerFailure(Path side, Plan.Worker worker, String detail) {
    String base = "method plan sidecar " + side + " refused: no admitted binding for worker "
        + worker.unit() + ":" + worker.module() + ":" + worker.name() + ":" + worker.ns();
    return new Codegen.Failure(detail == null ? base : base + detail);
  }

  /** Cold hit-count failure: zero or ambiguous projection (see Note [B3 Compiler Support Perf]). */
  private static Codegen.Failure hitCountFailure(Path side, Plan.Worker worker, int hits) {
    return new Codegen.Failure("method plan sidecar " + side + " refused: "
        + (hits == 0 ? "no binding " : "ambiguous binding ")
        + worker.unit() + ":" + worker.module() + ":" + worker.name() + ":" + worker.ns());
  }

  /**
   * Structural presence proof over the admitted document bytes:
   * exactly one top-level binding entry carries the plan worker
   * identity. No body inspection here: whether that body is the
   * admitted worker shape is the Haskell admission's job (its
   * hashes bind the exact bytes); Java only proves the plan points
   * at a real admitted binding instead of a name without one.
   */
  static void requireOneBinding(byte[] docBytes, Plan.Worker worker, Path side)
      throws Codegen.Failure {
    Object parsed;
    try {
      parsed = Json.parse(docBytes);
    } catch (Json.Refused e) {
      throw refuse(side, "document does not parse");
    }
    if (!(parsed instanceof Map<?, ?> top)) {
      throw noBindingFailure(side);
    }
    Map<String, Object> doc = checkedMap(top, side);
    Object bindings = doc.get("bindings");
    if (!(bindings instanceof List<?> list)) {
      throw noBindingFailure(side);
    }
    int hits = 0;
    for (int gi = 0, gn = list.size(); gi < gn; gi++) {
      Object group = list.get(gi);
      if (group instanceof Map<?, ?> gm) {
        Map<String, Object> g = checkedMap(gm, side);
        // D-162: match WorkerBridge.gateSourceShape and Reader.item: only
        // kind "bind" carries binds (kind "string" stays ignored); a group
        // with a missing/wrong kind counts no bindings. Group-level
        // binder/rhs does not exist in JSTG v2, so any group carrying
        // binding payload outside kind "bind" is malformed and refuses,
        // and a "bind" group carrying group-level binder/rhs refuses too:
        // a decoy group can never shelter or shadow the worker binding.
        // Every malformed-shape refusal carries "no admitted binding" so
        // the wave check can distinguish it from a plain zero-hit proof.
        if (!"bind".equals(strOrNull(g.get("kind")))) {
          if (!"string".equals(strOrNull(g.get("kind")))
              && (g.containsKey("binds") || g.containsKey("binder") || g.containsKey("rhs"))) {
            throw noWorkerFailure(side, worker,
                " (malformed group with binding payload but without kind \"bind\")");
          }
          continue;
        }
        if (g.get("binder") instanceof Map<?, ?> || g.containsKey("binder") || g.containsKey("rhs")) {
          throw noWorkerFailure(side, worker, " (malformed bind group with group-level binder/rhs)");
        }
        if (!(g.get("binds") instanceof List<?> binds)) {
          throw noWorkerFailure(side, worker, " (malformed bind group without binds list)");
        }
        for (int ei = 0, en = binds.size(); ei < en; ei++) {
          Object e = binds.get(ei);
          if (e instanceof Map<?, ?> em) {
            Map<String, Object> entry = checkedMap(em, side);
            if (entry.get("binder") instanceof Map<?, ?> && entry.containsKey("rhs")) {
              if (identMatches(entry, worker, side)) {
                hits++;
              }
            }
          }
        }
      }
    }
    if (hits != 1) {
      throw hitCountFailure(side, worker, hits);
    }
  }

  private static boolean identMatches(Map<String, Object> entry, Plan.Worker worker, Path side)
      throws Codegen.Failure {
    Object binder = entry.get("binder");
    if (!(binder instanceof Map<?, ?> bm)) {
      return false;
    }
    Map<String, Object> b = checkedMap(bm, side);
    Object id = b.get("id");
    if (!(id instanceof Map<?, ?> im)) {
      return false;
    }
    Map<String, Object> m = checkedMap(im, side);
    return worker.unit().equals(strOrNull(m.get("unit")))
        && worker.module().equals(strOrNull(m.get("module")))
        && worker.name().equals(strOrNull(m.get("name")))
        && worker.ns().equals(strOrNull(m.get("ns")));
  }

  private static String strOrNull(Object v) {
    return v instanceof String s ? s : null;
  }

  private static Map<String, Object> checkedMap(Map<?, ?> m, Path side) throws Codegen.Failure {
    for (Object k : m.keySet()) {
      if (!(k instanceof String)) {
        throw refuse(side, "non-string key");
      }
    }
    @SuppressWarnings("unchecked")
    Map<String, Object> out = (Map<String, Object>) m;
    return out;
  }
}
