// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.plan;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Goal29 v1.11 non-tail-call frame adapter (single-word seam).
 *
 * <p>One worker payload owns TWO Haskell-planned bodies (entry plus the
 * symbolic {@code return_point} resume), carried as one {@code
 * non-tail-call-frame-v1} wrapper holding two canonical plan objects
 * plus the two Haskell-owned Info descriptors ({@code entry}, {@code
 * entry_info}, {@code kind}, {@code resume}, {@code resume_info}, keys
 * sorted). This class decodes the wrapper (wire shape only), verifies
 * every frozen contract rule, and replays both checked bodies to
 * Class-File API calls.
 *
 * <p>Shape note: the pair bodies are NOT {@link Plan.PlanData}. The
 * parent-owned {@link Plan}, {@link PlanDecode}, {@link PlanVerify},
 * and {@link PlanReplay} files are frozen without the v1.11 gate or
 * any of the eight frame ops, so {@code PlanDecode} refuses frame
 * bodies as unknown ops by design (old readers fail closed). This
 * adapter therefore owns its own body carrier ({@link Body}) reusing
 * the parent {@code Plan} header records, plus its own closed frame
 * vocabulary. The shared-bank op carriers below mirror the parent
 * {@code Plan} shapes field-for-field (a record cannot extend two
 * sealed hierarchies, so the parent carriers cannot join this one);
 * only the eight frame ops are new vocabulary.
 *
 * <p>Mechanical replay only: the Haskell side owns both bodies, the
 * capture layout, physical locals, and control. This class only binds
 * fresh block labels to the symbolic names, loads the caller-supplied
 * infos-table entries (callee via {@link Plan.ResolvedTarget}, resume
 * via the caller-supplied table index), and replays the checked ops in
 * array order. It never calls {@code Codegen.returnBlock} lowering for
 * the resume, never guesses binder or method names, and never
 * interprets JSTG, chooses opcodes, or allocates slots.
 *
 * <p>The resume block's infos-table index is allocated by the
 * caller-owned Codegen block machinery (the same rationale as the
 * v1.5 {@code infoLabel} in {@link Plan.ResolvedTarget}), so replay
 * takes it as an explicit input. Deriving it here would be guessing,
 * which this contract forbids.
 *
 * <p>Fail-closed: any deviation throws {@link PlanRefused}; null, raw
 * cast, format, or index exceptions never escape.
 */
public final class PlanFrame111 {
  private PlanFrame111() {}

  /** Required v1.11 wire-dialect gate on both pair bodies. */
  public static final String GATE_V111 = "native-plan-v1.11";

  /** Required wrapper {@code kind} literal. */
  public static final String KIND = "non-tail-call-frame-v1";

  /** Frozen symbolic entry body label bound to the method entry block. */
  public static final String FRAME_ENTRY_LABEL = "entry";

  /** Frozen symbolic resume label shared by the entry {@code resume_info}. */
  public static final String FRAME_RESUME_LABEL = "return_point";

  /** Frozen inner entry labels of the reserve-failure diamond. */
  public static final String FAILED_LABEL = "reserve_failed";

  /** Frozen inner entry labels of the reserve-failure diamond. */
  public static final String ENTRY_OK_LABEL = "entry_ok";

  /** Frozen {@code reserve} word half: one word slot (saved x). */
  public static final int RESERVE_WORDS = 1;

  /** Frozen {@code reserve} reference half: one slot (the resume Info). */
  public static final int RESERVE_REFS = 1;

  /** Frozen entry transfer status ({@code Abi.CONTINUE}, never Java-chosen). */
  public static final int CONTINUE_STATUS = 0;

  /** Maximum frame document size in bytes (frame payloads are tiny). */
  public static final int MAX_BYTES = 1 << 20;

  /** One checked v1.11 body: plan headers plus the closed frame code. */
  public record Body(
      int planSchema,
      Plan.Worker worker,
      Plan.MethodBind method,
      String sourceSha256,
      String docSha256,
      String profile,
      String descriptor,
      List<Plan.ReservedSlot> reserved,
      List<Plan.SlotRange> slots,
      List<FrameOp> code,
      Plan.Admission admission,
      Plan.Limits limits) {
    /** Compact constructor canonicalizing null rejection and copies. */
    public Body {
      Objects.requireNonNull(worker, "worker");
      Objects.requireNonNull(method, "method");
      Objects.requireNonNull(sourceSha256, "source_sha256");
      Objects.requireNonNull(docSha256, "doc_sha256");
      Objects.requireNonNull(profile, "profile");
      Objects.requireNonNull(descriptor, "descriptor");
      Objects.requireNonNull(admission, "admission");
      Objects.requireNonNull(limits, "limits");
      reserved = List.copyOf(reserved);
      slots = List.copyOf(slots);
      code = List.copyOf(code);
    }
  }

  /** The two checked halves of one non-tail-call frame payload. */
  public record FramePair(
      Body entry, InfoDescriptor entryInfo, Body resume, InfoDescriptor resumeInfo) {
    /** Compact constructor canonicalizing null rejection. */
    public FramePair {
      Objects.requireNonNull(entry, "frame.entry");
      Objects.requireNonNull(entryInfo, "frame.entry_info");
      Objects.requireNonNull(resume, "frame.resume");
      Objects.requireNonNull(resumeInfo, "frame.resume_info");
    }
  }

  /**
   * Haskell-owned Info descriptor (Goal29 v1.11 amendment-1): the exact
   * RTS {@code Info} the replay consumer must build for each planned
   * body, attested by the producer and bound here -- never inferred
   * from roles, op shapes, or the {@code (Fiber)I} block-method
   * descriptor (that text is the block method signature, not Info
   * metadata). {@code words}/{@code refs} are the incoming lane counts,
   * {@code savedWords}/{@code savedRefs} the frame slots the return
   * point preserves, excluding the Info itself. The extra return-Info
   * reference stays accounted by the frozen {@code reserve} request.
   */
  public record InfoDescriptor(
      String kind, int arity, int words, int refs, int savedWords, int savedRefs) {
    /** Compact constructor canonicalizing null rejection. */
    public InfoDescriptor {
      Objects.requireNonNull(kind, "info.kind");
    }
  }

  /** Frozen entry descriptor: FUNCTION, arity 2, incoming W2/R0. */
  public static final InfoDescriptor ENTRY_INFO =
      new InfoDescriptor("FUNCTION", 2, 2, 0, 0, 0);

  /** Frozen resume descriptor: RETURN_POINT, arity 1, incoming W1/R0, saved W1/R0. */
  public static final InfoDescriptor RESUME_INFO =
      new InfoDescriptor("RETURN_POINT", 1, 1, 0, 1, 0);

  /** Closed v1.11 code grammar: the frozen shared ops plus 8 frame ops. */
  public sealed interface FrameOp
      permits FrameLoadOp, FrameStoreOp, FrameLdcIntOp, FrameGetFieldOp,
          FrameSimpleOp, FrameBranchOp, FrameLabelOp, FrameIreturnOp,
          FramePutNextOp, ReserveOp, ReserveFailedOp, PushWOp, PushInfoOp,
          PopInfoOp, PopWOp, GetCalleeInfoOp, ResumeInfoOp {}

  /** {@code aload}/{@code lload} with a slot operand. */
  public record FrameLoadOp(String op, int slot) implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public FrameLoadOp {
      Objects.requireNonNull(op, "load.op");
    }
  }

  /** {@code lstore} with a slot operand. */
  public record FrameStoreOp(String op, int slot) implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public FrameStoreOp {
      Objects.requireNonNull(op, "store.op");
    }
  }

  /** {@code ldc_int} with an in-range int value. */
  public record FrameLdcIntOp(int value) implements FrameOp {}

  /** {@code getfield} with owner/name/descriptor strings. */
  public record FrameGetFieldOp(String owner, String name, String descriptor)
      implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public FrameGetFieldOp {
      Objects.requireNonNull(owner, "getfield.owner");
      Objects.requireNonNull(name, "getfield.name");
      Objects.requireNonNull(descriptor, "getfield.descriptor");
    }
  }

  /** Operand-free bank op: {@code laload}/{@code lastore}/{@code ladd}. */
  public record FrameSimpleOp(String op) implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public FrameSimpleOp {
      Objects.requireNonNull(op, "simple.op");
    }
  }

  /** {@code ifeq}/{@code goto} with a label target. */
  public record FrameBranchOp(String op, String target) implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public FrameBranchOp {
      Objects.requireNonNull(op, "branch.op");
      Objects.requireNonNull(target, "branch.target");
    }
  }

  /** Symbolic label with its declared definite-init merge state. */
  public record FrameLabelOp(String name, List<Integer> initialized)
      implements FrameOp {
    /** Compact constructor canonicalizing null rejection and copies. */
    public FrameLabelOp {
      Objects.requireNonNull(name, "label.name");
      initialized = List.copyOf(initialized);
    }
  }

  /** Terminal {@code ireturn}: exactly one per body, last. */
  public record FrameIreturnOp() implements FrameOp {}

  /** {@code put_next} with no operands. */
  public record FramePutNextOp() implements FrameOp {}

  /** {@code reserve} with its word/reference request operands. */
  public record ReserveOp(int words, int refs) implements FrameOp {}

  /** {@code reserve_failed}: leaves {@code Fiber.reserveFailed()} on stack. */
  public record ReserveFailedOp() implements FrameOp {}

  /** {@code push_w}: pushes one word slot as a frame slot. */
  public record PushWOp() implements FrameOp {}

  /** {@code push_info}: pushes one return Info on top of its slots. */
  public record PushInfoOp() implements FrameOp {}

  /** {@code pop_info}: pops the return Info (existing {@code popR}). */
  public record PopInfoOp() implements FrameOp {}

  /** {@code pop_w}: pops one saved word slot (existing {@code popW}). */
  public record PopWOp() implements FrameOp {}

  /** {@code get_callee_info} with its exact resolved target operand. */
  public record GetCalleeInfoOp(Plan.TailTarget target) implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public GetCalleeInfoOp {
      Objects.requireNonNull(target, "get_callee_info.target");
    }
  }

  /** {@code resume_info} naming the symbolic resume label. */
  public record ResumeInfoOp(String label) implements FrameOp {
    /** Compact constructor canonicalizing null rejection. */
    public ResumeInfoOp {
      Objects.requireNonNull(label, "resume_info.label");
    }
  }

  // ---- decode (wire shape only; every contract rule lives in verify) ----

  private static final Set<String> WRAPPER_KEYS =
      Set.of("entry", "entry_info", "kind", "resume", "resume_info");
  private static final Set<String> INFO_KEYS = Set.of(
      "arity", "kind", "refs", "saved_refs", "saved_words", "words");
  private static final Set<String> BODY_KEYS = Set.of(
      "admission", "code", "descriptor", "doc_sha256", "limits", "method",
      "plan_schema", "profile", "regions", "reserved", "slots",
      "source_meta", "source_sha256", "worker");
  private static final Set<String> WORKER_KEYS =
      Set.of("module", "name", "ns", "unit");
  private static final Set<String> METHOD_KEYS = Set.of("name", "owner");
  private static final Set<String> RESERVED_KEYS =
      Set.of("cat", "role", "slot", "type");
  private static final Set<String> SLOT_KEYS = Set.of("cat", "start", "type");
  private static final Set<String> ADMISSION_KEYS =
      Set.of("doc_sha256", "gate", "source_sha256", "worker");
  private static final Set<String> LIMITS_KEYS =
      Set.of("max_instructions", "max_labels", "max_slots");
  private static final Set<String> SLOT_OP_KEYS = Set.of("op", "slot");
  private static final Set<String> LDC_INT_KEYS = Set.of("op", "value");
  private static final Set<String> GETFIELD_KEYS =
      Set.of("descriptor", "name", "op", "owner");
  private static final Set<String> BARE_KEYS = Set.of("op");
  private static final Set<String> BRANCH_KEYS = Set.of("op", "target");
  private static final Set<String> RESERVE_KEYS = Set.of("op", "refs", "words");
  private static final Set<String> CALLEE_KEYS = Set.of("op", "target");
  private static final Set<String> RESUME_INFO_KEYS = Set.of("label", "op");
  private static final Set<String> LABEL_KEYS =
      Set.of("initialized", "name", "op");
  private static final Set<String> TAIL_KEYS =
      Set.of("class_entry", "identity", "method");
  private static final Set<String> TAIL_IDENT_KEYS =
      Set.of("entity", "module", "name", "ns", "unit");
  private static final Set<String> TAIL_IDENT_ORD_KEYS =
      Set.of("entity", "module", "name", "ns", "ord", "unit");
  private static final Set<String> TAIL_METHOD_KEYS = Set.of("name", "owner");

  private static final Set<String> KNOWN_OPS = Set.of(
      "aload", "lload", "lstore", "getfield", "ldc_int", "laload", "lastore",
      "ladd", "ifeq", "goto", "label", "ireturn", "put_next", "reserve",
      "reserve_failed", "push_w", "push_info", "pop_info", "pop_w",
      "get_callee_info", "resume_info");

  /**
   * Decodes one frame wrapper document; refuses every wire-shape deviation.
   * Checks exact wrapper keys ({@code entry}, {@code entry_info},
   * {@code kind}, {@code resume}, {@code resume_info}), kind equality,
   * both halves as canonical plan objects, and both Haskell-owned Info
   * descriptors as well-formed records.
   * Contract rules (gates, headers, templates, linkage) are verified by
   * {@link #verify}, not here, except the vocabulary gate: a body
   * carrying frame ops under any other gate refuses at decode, mirroring
   * the Haskell {@code checkGateOp} frame branch.
   *
   * @param json the exact {@code non-tail-call-frame-v1} document text
   * @return the typed pair (unchecked against contract rules)
   */
  public static FramePair decode(String json) {
    if (json == null) {
      throw new PlanRefused("null frame document");
    }
    if (json.getBytes(java.nio.charset.StandardCharsets.UTF_8).length
        > MAX_BYTES) {
      throw new PlanRefused("frame document exceeds " + MAX_BYTES + " bytes");
    }
    Object root;
    try {
      root = PlanJson.parse(json);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("frame JSON unreadable: " + e);
    }
    try {
      return decodeWrapper(obj(root, "frame"));
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("frame decode internal refusal: " + e);
    }
  }

  private static FramePair decodeWrapper(Map<String, Object> root) {
    exactKeys(root, WRAPPER_KEYS, "frame");
    Object kind = root.get("kind");
    if (!(kind instanceof String found)) {
      throw new PlanRefused("frame kind is not a string");
    }
    if (!KIND.equals(found)) {
      throw new PlanRefused("frame kind mismatch");
    }
    Body entry = decodeBody(obj(root.get("entry"), "frame.entry"), "frame.entry");
    InfoDescriptor entryInfo =
        infoDescriptor(root.get("entry_info"), "frame.entry_info");
    Body resume = decodeBody(obj(root.get("resume"), "frame.resume"), "frame.resume");
    InfoDescriptor resumeInfo =
        infoDescriptor(root.get("resume_info"), "frame.resume_info");
    gateVocabulary(entry, "frame.entry");
    gateVocabulary(resume, "frame.resume");
    return new FramePair(entry, entryInfo, resume, resumeInfo);
  }

  /**
   * Decodes one Haskell-owned Info descriptor: exact keys, exact kind
   * text, and every count range-checked (0..64) BEFORE narrowing to
   * {@code int}, so negative and oversized wire values refuse here
   * rather than wrapping. The frozen field values are pinned by {@link
   * #verify}, not here: decode admits any well-formed descriptor and
   * verification refuses mutation.
   */
  private static InfoDescriptor infoDescriptor(Object v, String what) {
    Map<String, Object> m = obj(v, what);
    exactKeys(m, INFO_KEYS, what);
    String kind = str(m.get("kind"), what + ".kind");
    if (!"FUNCTION".equals(kind) && !"RETURN_POINT".equals(kind)) {
      throw new PlanRefused(what + ".kind must be `FUNCTION` or `RETURN_POINT`");
    }
    return new InfoDescriptor(kind,
        infoCount(m.get("arity"), what + ".arity"),
        infoCount(m.get("words"), what + ".words"),
        infoCount(m.get("refs"), what + ".refs"),
        infoCount(m.get("saved_words"), what + ".saved_words"),
        infoCount(m.get("saved_refs"), what + ".saved_refs"));
  }

  /** One bounded descriptor count: 0..64, range-checked BEFORE narrowing. */
  private static int infoCount(Object v, String what) {
    long n = longVal(v, what);
    if (n < 0 || n > 64) {
      throw new PlanRefused(what + " out of info descriptor range");
    }
    return (int) n;
  }

  /**
   * Vocabulary gate (Haskell {@code checkGateOp} frame branch): frame ops
   * are refused on every gate except the exact v1.11 gate, in the
   * historical unknown-op class, before any broader family branch could
   * admit them.
   */
  private static void gateVocabulary(Body body, String where) {
    if (GATE_V111.equals(body.admission().gate())) {
      return;
    }
    for (int i = 0; i < body.code().size(); i++) {
      String name = frameName(body.code().get(i));
      if (name != null) {
        throw new PlanRefused(
            where + ".code[" + i + "] unknown op `" + name + "`");
      }
    }
  }

  private static String frameName(FrameOp op) {
    if (op instanceof ReserveOp) {
      return "reserve";
    }
    if (op instanceof ReserveFailedOp) {
      return "reserve_failed";
    }
    if (op instanceof PushWOp) {
      return "push_w";
    }
    if (op instanceof PushInfoOp) {
      return "push_info";
    }
    if (op instanceof PopInfoOp) {
      return "pop_info";
    }
    if (op instanceof PopWOp) {
      return "pop_w";
    }
    if (op instanceof GetCalleeInfoOp) {
      return "get_callee_info";
    }
    if (op instanceof ResumeInfoOp) {
      return "resume_info";
    }
    return null;
  }

  private static Body decodeBody(Map<String, Object> m, String where) {
    exactKeys(m, BODY_KEYS, where);
    int schema = schemaInt(m.get("plan_schema"), where + ".plan_schema");
    Plan.Worker worker =
        worker(obj(m.get("worker"), where + ".worker"), where + ".worker");
    Plan.MethodBind method = method(obj(m.get("method"), where + ".method"));
    String sourceSha = sha(m.get("source_sha256"), where + ".source_sha256");
    String docSha = sha(m.get("doc_sha256"), where + ".doc_sha256");
    String profile = str(m.get("profile"), where + ".profile");
    String descriptor = str(m.get("descriptor"), where + ".descriptor");
    List<Plan.ReservedSlot> reserved =
        reserved(arr(m.get("reserved"), where + ".reserved"), where);
    List<Plan.SlotRange> slots =
        slots(arr(m.get("slots"), where + ".slots"), where);
    List<FrameOp> code = code(arr(m.get("code"), where + ".code"), where);
    Plan.Admission admission =
        admission(obj(m.get("admission"), where + ".admission"));
    List<Object> regions = arr(m.get("regions"), where + ".regions");
    if (!regions.isEmpty()) {
      throw new PlanRefused(where + ".regions must be [] in v1.11");
    }
    Map<String, Object> meta =
        obj(m.get("source_meta"), where + ".source_meta");
    exactKeys(meta, Set.of(), where + ".source_meta");
    Plan.Limits limits = limits(obj(m.get("limits"), where + ".limits"));
    return new Body(schema, worker, method, sourceSha, docSha, profile,
        descriptor, reserved, slots, code, admission, limits);
  }

  private static Plan.Worker worker(Map<String, Object> m, String what) {
    exactKeys(m, WORKER_KEYS, what);
    return new Plan.Worker(
        nonEmpty(str(m.get("unit"), what + ".unit"), what + ".unit"),
        nonEmpty(str(m.get("module"), what + ".module"), what + ".module"),
        nonEmpty(str(m.get("name"), what + ".name"), what + ".name"),
        nonEmpty(str(m.get("ns"), what + ".ns"), what + ".ns"));
  }

  private static Plan.MethodBind method(Map<String, Object> m) {
    exactKeys(m, METHOD_KEYS, "method");
    return new Plan.MethodBind(
        nonEmpty(str(m.get("owner"), "method.owner"), "method.owner"),
        nonEmpty(str(m.get("name"), "method.name"), "method.name"));
  }

  private static Plan.TailTarget calleeTarget(
      Map<String, Object> m, String where) {
    String what = where + ".target";
    exactKeys(m, TAIL_KEYS, what);
    return new Plan.TailTarget(
        targetIdent(obj(m.get("identity"), what + ".identity"), what),
        targetMethod(obj(m.get("method"), what + ".method"), what),
        nonEmpty(str(m.get("class_entry"), what + ".class_entry"),
            what + ".class_entry"));
  }

  private static Plan.TargetIdent targetIdent(
      Map<String, Object> m, String what) {
    String at = what + ".identity";
    if (m.containsKey("parent")) {
      throw new PlanRefused(at + " parent must be absent for ns=v");
    }
    if (m.containsKey("ord")) {
      exactKeys(m, TAIL_IDENT_ORD_KEYS, at);
    } else {
      exactKeys(m, TAIL_IDENT_KEYS, at);
    }
    String entity =
        nonEmpty(str(m.get("entity"), at + ".entity"), at + ".entity");
    String unit = nonEmpty(str(m.get("unit"), at + ".unit"), at + ".unit");
    String module =
        nonEmpty(str(m.get("module"), at + ".module"), at + ".module");
    String name = nonEmpty(str(m.get("name"), at + ".name"), at + ".name");
    String ns = nonEmpty(str(m.get("ns"), at + ".ns"), at + ".ns");
    if (!"binding".equals(entity)) {
      throw new PlanRefused(at + ".entity must be `binding`");
    }
    if (!"v".equals(ns)) {
      throw new PlanRefused(at + ".ns must be `v`");
    }
    Integer ord = null;
    if (m.containsKey("ord")) {
      long n = longVal(m.get("ord"), at + ".ord");
      if (n < 0 || n > Integer.MAX_VALUE) {
        throw new PlanRefused(at + ".ord out of int range");
      }
      ord = (int) n;
    }
    return new Plan.TargetIdent(entity, unit, module, name, ns, ord);
  }

  private static Plan.MethodBind targetMethod(
      Map<String, Object> m, String what) {
    String at = what + ".method";
    exactKeys(m, TAIL_METHOD_KEYS, at);
    return new Plan.MethodBind(
        nonEmpty(str(m.get("owner"), at + ".owner"), at + ".owner"),
        nonEmpty(str(m.get("name"), at + ".name"), at + ".name"));
  }

  private static List<Plan.ReservedSlot> reserved(
      List<Object> list, String where) {
    List<Plan.ReservedSlot> out = new ArrayList<>();
    for (int i = 0; i < list.size(); i++) {
      String at = where + ".reserved[" + i + "]";
      Map<String, Object> m = obj(list.get(i), at);
      exactKeys(m, RESERVED_KEYS, at);
      out.add(new Plan.ReservedSlot(
          slotInt(m.get("slot"), at + ".slot"),
          slotInt(m.get("cat"), at + ".cat"),
          str(m.get("type"), at + ".type"),
          str(m.get("role"), at + ".role")));
    }
    return out;
  }

  private static List<Plan.SlotRange> slots(
      List<Object> list, String where) {
    List<Plan.SlotRange> out = new ArrayList<>();
    for (int i = 0; i < list.size(); i++) {
      String at = where + ".slots[" + i + "]";
      Map<String, Object> m = obj(list.get(i), at);
      exactKeys(m, SLOT_KEYS, at);
      out.add(new Plan.SlotRange(
          slotInt(m.get("start"), at + ".start"),
          slotInt(m.get("cat"), at + ".cat"),
          str(m.get("type"), at + ".type")));
    }
    return out;
  }

  private static List<FrameOp> code(List<Object> list, String where) {
    List<FrameOp> out = new ArrayList<>();
    for (int i = 0; i < list.size(); i++) {
      Map<String, Object> m = obj(list.get(i), where + ".code[" + i + "]");
      out.add(op(m, where + ".code[" + i + "]"));
    }
    return out;
  }

  private static FrameOp op(Map<String, Object> m, String where) {
    Object rawOp = m.get("op");
    if (!(rawOp instanceof String name)) {
      throw new PlanRefused(where + ".op must be a string");
    }
    if (!KNOWN_OPS.contains(name)) {
      throw new PlanRefused(where + " unknown op `" + name + "`");
    }
    return switch (name) {
      case "aload", "lload" -> {
        exactKeys(m, SLOT_OP_KEYS, where);
        yield new FrameLoadOp(name,
            slotInt(m.get("slot"), where + ".slot"));
      }
      case "lstore" -> {
        exactKeys(m, SLOT_OP_KEYS, where);
        yield new FrameStoreOp(name,
            slotInt(m.get("slot"), where + ".slot"));
      }
      case "ldc_int" -> {
        exactKeys(m, LDC_INT_KEYS, where);
        long v = longVal(m.get("value"), where + ".value");
        if (v < Integer.MIN_VALUE || v > Integer.MAX_VALUE) {
          throw new PlanRefused(where + ".value out of int32 range");
        }
        yield new FrameLdcIntOp((int) v);
      }
      case "getfield" -> {
        exactKeys(m, GETFIELD_KEYS, where);
        yield new FrameGetFieldOp(
            str(m.get("owner"), where + ".owner"),
            str(m.get("name"), where + ".name"),
            str(m.get("descriptor"), where + ".descriptor"));
      }
      case "laload", "lastore", "ladd" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new FrameSimpleOp(name);
      }
      case "ifeq", "goto" -> {
        exactKeys(m, BRANCH_KEYS, where);
        yield new FrameBranchOp(name, nonEmpty(
            str(m.get("target"), where + ".target"), where + ".target"));
      }
      case "label" -> {
        exactKeys(m, LABEL_KEYS, where);
        yield new FrameLabelOp(
            nonEmpty(str(m.get("name"), where + ".name"), where + ".name"),
            initSet(arr(m.get("initialized"), where + ".initialized"), where));
      }
      case "ireturn" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new FrameIreturnOp();
      }
      case "put_next" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new FramePutNextOp();
      }
      case "reserve" -> {
        exactKeys(m, RESERVE_KEYS, where);
        long refs = longVal(m.get("refs"), where + ".refs");
        long words = longVal(m.get("words"), where + ".words");
        if (refs < 0 || refs > Integer.MAX_VALUE
            || words < 0 || words > Integer.MAX_VALUE) {
          throw new PlanRefused(where + " reserve request out of range");
        }
        yield new ReserveOp((int) words, (int) refs);
      }
      case "reserve_failed" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new ReserveFailedOp();
      }
      case "push_w" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new PushWOp();
      }
      case "push_info" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new PushInfoOp();
      }
      case "pop_info" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new PopInfoOp();
      }
      case "pop_w" -> {
        exactKeys(m, BARE_KEYS, where);
        yield new PopWOp();
      }
      case "get_callee_info" -> {
        exactKeys(m, CALLEE_KEYS, where);
        yield new GetCalleeInfoOp(
            calleeTarget(obj(m.get("target"), where + ".target"), where));
      }
      case "resume_info" -> {
        exactKeys(m, RESUME_INFO_KEYS, where);
        String label = str(m.get("label"), where + ".label");
        if (label.isEmpty()) {
          throw new PlanRefused("resume_info has an empty label");
        }
        yield new ResumeInfoOp(label);
      }
      default -> throw new PlanRefused(where + " unknown op `" + name + "`");
    };
  }

  private static List<Integer> initSet(List<Object> list, String where) {
    List<Integer> out = new ArrayList<>();
    long prev = Long.MIN_VALUE;
    boolean first = true;
    for (int i = 0; i < list.size(); i++) {
      long v = longVal(list.get(i), where + "[" + i + "]");
      if (v < 0 || v > Integer.MAX_VALUE) {
        throw new PlanRefused(where + "[" + i + "] out of range");
      }
      if (!first && v <= prev) {
        throw new PlanRefused(
            where + " must be sorted unique slot starts");
      }
      first = false;
      prev = v;
      out.add((int) v);
    }
    return out;
  }

  private static Plan.Admission admission(Map<String, Object> m) {
    exactKeys(m, ADMISSION_KEYS, "admission");
    return new Plan.Admission(
        worker(obj(m.get("worker"), "admission.worker"),
            "admission.worker"),
        sha(m.get("doc_sha256"), "admission.doc_sha256"),
        sha(m.get("source_sha256"), "admission.source_sha256"),
        str(m.get("gate"), "admission.gate"));
  }

  private static Plan.Limits limits(Map<String, Object> m) {
    exactKeys(m, LIMITS_KEYS, "limits");
    long slots = longVal(m.get("max_slots"), "limits.max_slots");
    long insns = longVal(m.get("max_instructions"), "limits.max_instructions");
    long labels = longVal(m.get("max_labels"), "limits.max_labels");
    if (slots < 0 || insns < 0 || labels < 0
        || slots > Integer.MAX_VALUE || insns > Integer.MAX_VALUE
        || labels > Integer.MAX_VALUE) {
      throw new PlanRefused("limits values out of range");
    }
    return new Plan.Limits((int) slots, (int) insns, (int) labels);
  }

  // ---- verify (every frozen contract rule; fail-closed) ----

  /**
   * Verifies a decoded pair; refuses the payload whole on any violation.
   * Checks the v1.11 gate on both bodies, the shared worker/method/hash/
   * admission headers, the exact scalar bindings, the frozen slot decls,
   * the supplied Info descriptors against their frozen values, the
   * declared limits against the expanded emission count, both frozen
   * body templates op-for-op, the reserve-(1,1) first-mutation rule,
   * and the pair linkage (exactly one entry callee binding, zero in
   * resume, the resume reference equal to the resume lead label, and
   * the full frame-callee binding rules). Any non-v1.11 gate refuses
   * here, and the frozen {@code PlanVerify} still refuses v1.11 ops
   * carried anywhere else.
   *
   * @param pair the decoded pair to verify
   */
  public static void verify(FramePair pair) {
    if (pair == null) {
      throw new PlanRefused("null frame pair");
    }
    try {
      verifyBody(pair.entry(), true);
      verifyBody(pair.resume(), false);
      descriptors(pair);
      sharedHeaders(pair);
      linkage(pair);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("frame verify internal refusal: " + e);
    }
  }

  /**
   * Pins the supplied Haskell-owned descriptors to their frozen
   * values: any mutation refuses. The consumer builds the RTS {@code
   * Info} objects from these supplied values, never by inference.
   */
  private static void descriptors(FramePair pair) {
    if (!ENTRY_INFO.equals(pair.entryInfo())) {
      throw new PlanRefused(
          "frame entry info differs from frozen FUNCTION arity2/W2/R0");
    }
    if (!RESUME_INFO.equals(pair.resumeInfo())) {
      throw new PlanRefused("frame resume info differs from frozen "
          + "RETURN_POINT incomingW1/R0 savedW1/R0");
    }
  }

  private static void verifyBody(Body body, boolean entry) {
    scalars(body);
    admission(body);
    slots(body, entry);
    limits(body);
    if (entry) {
      checkFrameEntry(body.code());
    } else {
      checkFrameResume(body.code());
    }
  }

  private static void scalars(Body body) {
    if (body.planSchema() != Plan.PLAN_SCHEMA) {
      throw new PlanRefused("plan_schema must be 1");
    }
    if (!Plan.PROFILE.equals(body.profile())) {
      throw new PlanRefused("profile must be `" + Plan.PROFILE + "`");
    }
    if (!Plan.DESCRIPTOR.equals(body.descriptor())) {
      throw new PlanRefused("descriptor must be `" + Plan.DESCRIPTOR + "`");
    }
    List<Plan.ReservedSlot> reserved = body.reserved();
    if (reserved.size() != 2
        || reserved.get(0).slot() != 0 || reserved.get(0).cat() != 1
        || !"ref".equals(reserved.get(0).type())
        || !"receiver".equals(reserved.get(0).role())
        || reserved.get(1).slot() != 1 || reserved.get(1).cat() != 1
        || !"ref".equals(reserved.get(1).type())
        || !"fiber".equals(reserved.get(1).role())) {
      throw new PlanRefused(
          "reserved must equal the (Fiber)I receiver/fiber pair");
    }
    String expectedOwner = ghcjvm.rts.UnitPaths.modulePrefix(
        body.worker().unit(), body.worker().module());
    if (!expectedOwner.equals(body.method().owner())) {
      throw new PlanRefused("method.owner must be `" + expectedOwner + "`");
    }
    if (!canonicalBank(body.method().name())) {
      throw new PlanRefused("method.name must be canonical b<label>");
    }
  }

  private static void admission(Body body) {
    Plan.Admission admission = body.admission();
    if (!GATE_V111.equals(admission.gate())) {
      throw new PlanRefused(
          "frame admission gate is not " + GATE_V111);
    }
    if (!admission.worker().equals(body.worker())) {
      throw new PlanRefused("frame admission worker differs");
    }
    if (!admission.docSha256().equals(body.docSha256())
        || !admission.sourceSha256().equals(body.sourceSha256())) {
      throw new PlanRefused("frame admission hashes differ");
    }
  }

  private static void slots(Body body, boolean entry) {
    List<Plan.SlotRange> slots = body.slots();
    boolean shape;
    if (entry) {
      shape = slots.size() == 2
          && slots.get(0).start() == 2 && slots.get(0).cat() == 2
          && "long".equals(slots.get(0).type())
          && slots.get(1).start() == 4 && slots.get(1).cat() == 2
          && "long".equals(slots.get(1).type());
      if (!shape) {
        throw new PlanRefused(
            "frame entry slots must be exactly [2/2/long, 4/2/long]");
      }
    } else {
      shape = slots.size() == 2
          && slots.get(0).start() == 2 && slots.get(0).cat() == 2
          && "long".equals(slots.get(0).type())
          && slots.get(1).start() == 6 && slots.get(1).cat() == 2
          && "long".equals(slots.get(1).type());
      if (!shape) {
        throw new PlanRefused(
            "frame resume slots must be exactly [2/2/long, 6/2/long]");
      }
    }
  }

  /**
   * Emitted-instruction expansion of one body (charged identically to
   * the Haskell {@code expandedEmissions}): every op emits exactly
   * one instruction, except {@code get_callee_info} and {@code
   * resume_info} (three each: {@code getfield}, {@code ldc}, {@code
   * aaload}) and {@code pop_info} (two: {@code popR}, {@code pop}).
   * {@code reserve} emits only the consuming {@code invokevirtual}.
   * The frozen entry (40 ops) expands to 44, the frozen resume (20
   * ops) to 21.
   */
  static int emissionCount(List<FrameOp> code) {
    int extra = 0;
    for (FrameOp op : code) {
      if (op instanceof GetCalleeInfoOp || op instanceof ResumeInfoOp) {
        extra += 2;
      } else if (op instanceof PopInfoOp) {
        extra += 1;
      }
    }
    return code.size() + extra;
  }

  private static void limits(Body body) {
    Plan.Limits declared = body.limits();
    if (declared.maxSlots() > Plan.LIMIT_MAX_SLOTS
        || declared.maxInstructions() > Plan.LIMIT_MAX_INSTRUCTIONS
        || declared.maxLabels() > Plan.LIMIT_MAX_LABELS) {
      throw new PlanRefused("limits exceed the v1 envelope {16, 64, 16}");
    }
    int occupancy = 2;
    for (Plan.SlotRange r : body.slots()) {
      occupancy = Math.max(occupancy, r.start() + r.cat());
    }
    if (occupancy > declared.maxSlots()) {
      throw new PlanRefused("slot occupancy exceeds limits.max_slots");
    }
    int expanded = emissionCount(body.code());
    if (expanded > declared.maxInstructions()) {
      throw new PlanRefused(
          "expanded emission count exceeds limits.max_instructions");
    }
    if (expanded > Plan.LIMIT_MAX_INSTRUCTIONS) {
      throw new PlanRefused(
          "expanded emission count exceeds the v1 envelope {16, 64, 16}");
    }
    int labels = 0;
    for (FrameOp op : body.code()) {
      if (op instanceof FrameLabelOp) {
        labels++;
      }
    }
    if (labels > declared.maxLabels()) {
      throw new PlanRefused("label count exceeds limits.max_labels");
    }
  }

  private static void sharedHeaders(FramePair pair) {
    Body entry = pair.entry();
    Body resume = pair.resume();
    if (!resume.worker().equals(entry.worker())) {
      throw new PlanRefused("frame body worker differs");
    }
    if (!resume.method().equals(entry.method())) {
      throw new PlanRefused("frame body method differs");
    }
    if (!resume.docSha256().equals(entry.docSha256())
        || !resume.sourceSha256().equals(entry.sourceSha256())) {
      throw new PlanRefused("frame body hashes differ");
    }
    if (!resume.admission().equals(entry.admission())) {
      throw new PlanRefused("frame body admission differs");
    }
  }

  private static void linkage(FramePair pair) {
    List<FrameOp> entryCode = pair.entry().code();
    List<FrameOp> resumeCode = pair.resume().code();
    List<Plan.TailTarget> callees = new ArrayList<>();
    for (FrameOp op : entryCode) {
      if (op instanceof GetCalleeInfoOp get) {
        callees.add(get.target());
      }
    }
    if (callees.size() != 1) {
      throw new PlanRefused("frame entry has not exactly one callee binding");
    }
    for (FrameOp op : resumeCode) {
      if (op instanceof GetCalleeInfoOp) {
        throw new PlanRefused("frame resume carries a callee binding");
      }
    }
    checkFrameCallee(pair.entry(), callees.get(0));
    if (resumeCode.isEmpty()
        || !(resumeCode.get(0) instanceof FrameLabelOp resumeLead)) {
      throw new PlanRefused("frame resume does not lead with a label");
    }
    List<String> references = new ArrayList<>();
    for (FrameOp op : entryCode) {
      if (op instanceof ResumeInfoOp ref) {
        references.add(ref.label());
      }
    }
    if (references.size() != 1) {
      throw new PlanRefused("frame entry has not exactly one resume reference");
    }
    if (!references.get(0).equals(resumeLead.name())) {
      throw new PlanRefused(
          "frame entry resume reference differs from resume lead label");
    }
  }

  /**
   * Canonical bank label {@code b<label>}: a {@code b} prefix plus at
   * most 10 digits, no leading zero, at most {@link Integer#MAX_VALUE}.
   * Mirrors the frozen tail-target rule; this adapter owns its copy
   * because the parent helper is not visible outside its checker.
   */
  private static boolean canonicalBank(String name) {
    if (name == null || name.length() < 2 || name.charAt(0) != 'b') {
      return false;
    }
    String digits = name.substring(1);
    if (digits.length() > 10) {
      return false;
    }
    for (int i = 0; i < digits.length(); i++) {
      char c = digits.charAt(i);
      if (c < '0' || c > '9') {
        return false;
      }
    }
    if (digits.length() > 1 && digits.charAt(0) == '0') {
      return false;
    }
    try {
      return Long.parseLong(digits) <= Integer.MAX_VALUE;
    } catch (NumberFormatException e) {
      return false;
    }
  }

  /**
   * Frame-callee binding rules (the v1.5 tail-target rules adjusted to the
   * frame lane): required strings, entity binding, ns v, no parent,
   * bounded ord, exact canonical bank method under the caller owner,
   * {@code owner.class} entry, caller unit/module agreement, a non-self
   * target method, and a non-self worker.
   */
  private static void checkFrameCallee(Body caller, Plan.TailTarget target) {
    Plan.TargetIdent id = target.identity();
    if (id.entity().isEmpty()
        || id.unit().isEmpty()
        || id.module().isEmpty()
        || id.name().isEmpty()
        || id.ns().isEmpty()) {
      throw new PlanRefused("frame callee has an empty string");
    }
    if (target.method().owner().isEmpty()
        || target.method().name().isEmpty()
        || target.classEntry().isEmpty()) {
      throw new PlanRefused("frame callee method or class entry is empty");
    }
    if (!"binding".equals(id.entity())) {
      throw new PlanRefused("frame callee entity is not binding");
    }
    if (!"v".equals(id.ns())) {
      throw new PlanRefused("frame callee ns is not v");
    }
    if (id.ord() != null && id.ord() < 0) {
      throw new PlanRefused("frame callee ord out of int range");
    }
    if (!canonicalBank(target.method().name())) {
      throw new PlanRefused("frame callee method is not a canonical b<label>");
    }
    if (!target.method().owner().equals(caller.method().owner())) {
      throw new PlanRefused("frame callee owner differs from caller method owner");
    }
    if (!target.classEntry().equals(target.method().owner() + ".class")) {
      throw new PlanRefused("frame callee class_entry is not owner.class");
    }
    if (!id.unit().equals(caller.worker().unit())
        || !id.module().equals(caller.worker().module())) {
      throw new PlanRefused("frame callee unit/module differs from caller worker");
    }
    if (target.method().name().equals(caller.method().name())) {
      throw new PlanRefused("frame callee method is the caller method");
    }
    Plan.Worker callerWorker = caller.worker();
    if (id.unit().equals(callerWorker.unit())
        && id.module().equals(callerWorker.module())
        && id.name().equals(callerWorker.name())) {
      throw new PlanRefused("frame callee is the caller worker");
    }
  }

  // ---- frozen body templates (op-for-op; anything else refuses) ----

  private static void checkGetField(FrameOp op) {
    if (!(op instanceof FrameGetFieldOp field)
        || !Plan.FIBER_OWNER.equals(field.owner())
        || !Plan.FIBER_BANK.equals(field.name())
        || !Plan.FIBER_BANK_DESC.equals(field.descriptor())) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen bank access template");
    }
  }

  private static void checkLoad(FrameOp op, String wantOp, int wantSlot) {
    if (!(op instanceof FrameLoadOp load)
        || !wantOp.equals(load.op())
        || load.slot() != wantSlot) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen load template");
    }
  }

  private static void checkLdc(FrameOp op, int wantValue) {
    if (!(op instanceof FrameLdcIntOp c) || c.value() != wantValue) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen constant template");
    }
  }

  private static void checkSimple(FrameOp op, String wantOp) {
    if (!(op instanceof FrameSimpleOp simple)
        || !wantOp.equals(simple.op())) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen operation template");
    }
  }

  private static void checkStore(FrameOp op, String wantOp, int wantSlot) {
    if (!(op instanceof FrameStoreOp store)
        || !wantOp.equals(store.op())
        || store.slot() != wantSlot) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen store template");
    }
  }

  private static void checkBranch(FrameOp op, String wantOp, String wantTarget) {
    if (!(op instanceof FrameBranchOp branch)
        || !wantOp.equals(branch.op())
        || !wantTarget.equals(branch.target())) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen branch template");
    }
  }

  private static void checkLabel(
      FrameOp op, String wantName, List<Integer> wantInit) {
    if (!(op instanceof FrameLabelOp label)
        || !wantName.equals(label.name())
        || !wantInit.equals(label.initialized())) {
      throw new PlanRefused(
          "v1.11 body differs from the frozen label template");
    }
  }

  /**
   * Exact frozen entry sequence: read x/y from the word bank, reserve
   * (1,1) before any push/bank/next mutation with immediate
   * reserve-failed return, then pushW(saved x), pushInfo(bound resume),
   * bank w0 = y, next = exact callee, CONTINUE 0.
   */
  private static void checkFrameEntry(List<FrameOp> code) {
    int reserves = 0;
    for (FrameOp op : code) {
      if (op instanceof ReserveOp reserve) {
        reserves++;
        if (reserve.words() != RESERVE_WORDS
            || reserve.refs() != RESERVE_REFS) {
          throw new PlanRefused("frame reserve must be exactly (1,1)");
        }
      }
    }
    if (reserves != 1) {
      throw new PlanRefused("frame entry has not exactly one reserve");
    }
    try {
      int i = 0;
      checkLabel(code.get(i++), FRAME_ENTRY_LABEL, List.of(0, 1));
      // Read x from the word bank into slot 2.
      checkLoad(code.get(i++), "aload", 1);
      checkGetField(code.get(i++));
      checkLdc(code.get(i++), 0);
      checkSimple(code.get(i++), "laload");
      checkStore(code.get(i++), "lstore", 2);
      // Read y from the word bank into slot 4.
      checkLoad(code.get(i++), "aload", 1);
      checkGetField(code.get(i++));
      checkLdc(code.get(i++), 1);
      checkSimple(code.get(i++), "laload");
      checkStore(code.get(i++), "lstore", 4);
      // Reserve (1,1) before any push/bank/next mutation.
      checkLoad(code.get(i++), "aload", 1);
      checkLdc(code.get(i++), 1);
      checkLdc(code.get(i++), 1);
      if (!(code.get(i) instanceof ReserveOp reserve)
          || reserve.words() != RESERVE_WORDS
          || reserve.refs() != RESERVE_REFS) {
        throw new PlanRefused("frame reserve must be exactly (1,1)");
      }
      i++;
      checkBranch(code.get(i++), "ifeq", FAILED_LABEL);
      checkBranch(code.get(i++), "goto", ENTRY_OK_LABEL);
      checkLabel(code.get(i++), FAILED_LABEL, List.of(0, 1, 2, 4));
      // Failure returns reserveFailed() immediately: no frame mutation.
      checkLoad(code.get(i++), "aload", 1);
      if (!(code.get(i++) instanceof ReserveFailedOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      if (!(code.get(i++) instanceof FrameIreturnOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      checkLabel(code.get(i++), ENTRY_OK_LABEL, List.of(0, 1, 2, 4));
      // Success: pushW(saved x).
      checkLoad(code.get(i++), "aload", 1);
      checkLoad(code.get(i++), "lload", 2);
      if (!(code.get(i++) instanceof PushWOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      // PushInfo(bound resume).
      checkLoad(code.get(i++), "aload", 1);
      checkLoad(code.get(i++), "aload", 0);
      if (!(code.get(i) instanceof ResumeInfoOp ref)
          || !FRAME_RESUME_LABEL.equals(ref.label())) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      i++;
      if (!(code.get(i++) instanceof PushInfoOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      // Bank w0 = y.
      checkLoad(code.get(i++), "aload", 1);
      checkGetField(code.get(i++));
      checkLdc(code.get(i++), 0);
      checkLoad(code.get(i++), "lload", 4);
      checkSimple(code.get(i++), "lastore");
      // Next = exact callee.
      checkLoad(code.get(i++), "aload", 1);
      checkLoad(code.get(i++), "aload", 0);
      if (!(code.get(i++) instanceof GetCalleeInfoOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      if (!(code.get(i++) instanceof FramePutNextOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      // CONTINUE 0.
      checkLdc(code.get(i++), CONTINUE_STATUS);
      if (!(code.get(i++) instanceof FrameIreturnOp)) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
      if (i != code.size()) {
        throw new PlanRefused(
            "v1.11 entry body differs from the frozen reserve/push/transfer template");
      }
    } catch (IndexOutOfBoundsException e) {
      throw new PlanRefused(
          "v1.11 entry body differs from the frozen reserve/push/transfer template");
    }
  }

  /**
   * Exact frozen resume sequence: pop the return Info, pop saved x, read
   * bank w0 (the call result), add, write bank w0, RETURN 2.
   */
  private static void checkFrameResume(List<FrameOp> code) {
    try {
      int i = 0;
      checkLabel(code.get(i++), FRAME_RESUME_LABEL, List.of(0, 1));
      // Pop the return Info.
      checkLoad(code.get(i++), "aload", 1);
      if (!(code.get(i++) instanceof PopInfoOp)) {
        throw new PlanRefused(
            "v1.11 resume body differs from the frozen pop/compute/return template");
      }
      // Pop saved x into slot 2.
      checkLoad(code.get(i++), "aload", 1);
      if (!(code.get(i++) instanceof PopWOp)) {
        throw new PlanRefused(
            "v1.11 resume body differs from the frozen pop/compute/return template");
      }
      checkStore(code.get(i++), "lstore", 2);
      // Read bank w0 (the call result), add x.
      checkLoad(code.get(i++), "aload", 1);
      checkGetField(code.get(i++));
      checkLdc(code.get(i++), 0);
      checkSimple(code.get(i++), "laload");
      checkLoad(code.get(i++), "lload", 2);
      checkSimple(code.get(i++), "ladd");
      // Write bank w0.
      checkStore(code.get(i++), "lstore", 6);
      checkLoad(code.get(i++), "aload", 1);
      checkGetField(code.get(i++));
      checkLdc(code.get(i++), 0);
      checkLoad(code.get(i++), "lload", 6);
      checkSimple(code.get(i++), "lastore");
      // RETURN 2.
      checkLdc(code.get(i++), Plan.RETURN_STATUS);
      if (!(code.get(i++) instanceof FrameIreturnOp)) {
        throw new PlanRefused(
            "v1.11 resume body differs from the frozen pop/compute/return template");
      }
      if (i != code.size()) {
        throw new PlanRefused(
            "v1.11 resume body differs from the frozen pop/compute/return template");
      }
    } catch (IndexOutOfBoundsException e) {
      throw new PlanRefused(
          "v1.11 resume body differs from the frozen pop/compute/return template");
    }
  }

  // ---- replay (mechanical; the checked pair selects every byte) ----

  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc CD_INFO_ARR = CD_INFO.arrayType();
  private static final MethodTypeDesc MT_RESERVE = MethodTypeDesc.of(
      ConstantDescs.CD_boolean, ConstantDescs.CD_int, ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_INT =
      MethodTypeDesc.of(ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_VOID_LONG = MethodTypeDesc.of(
      ConstantDescs.CD_void, ConstantDescs.CD_long);
  private static final MethodTypeDesc MT_VOID_INFO =
      MethodTypeDesc.of(ConstantDescs.CD_void, CD_INFO);
  private static final MethodTypeDesc MT_OBJECT =
      MethodTypeDesc.of(ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_LONG =
      MethodTypeDesc.of(ConstantDescs.CD_long);

  /**
   * Verifies {@code pair} and replays both checked bodies in array order:
   * the entry into {@code cbEntry}, the resume into {@code cbResume}.
   * Every symbolic label binds a fresh builder label; the resume lead
   * label and the entry {@code resume_info} reference both bind the same
   * fresh label, never a {@code Codegen.returnBlock} lowering.
   *
   * <p>The callee context must match the entry-carried target exactly
   * (identity, method, class entry) and name the pair's own method
   * owner; {@code infoLabel} arrives built from the final Codegen
   * block/entry-map checks, exactly like the v1.5 resolved replay. The
   * resume infos-table index likewise arrives from the caller-owned
   * Codegen block allocation; this adapter never derives it.
   *
   * @param cbEntry the entry method body builder owned by the caller
   * @param cbResume the resume method body builder owned by the caller
   * @param pair the decoded pair to replay
   * @param callee the Codegen-resolved callee target context
   * @param resumeLabel the required symbolic resume label
   *     (must equal {@code return_point} and the resume lead label)
   * @param resumeInfoLabel the caller-allocated infos-table index holding
   *     the resume block's Info
   */
  public static void replay(
      CodeBuilder cbEntry, CodeBuilder cbResume, FramePair pair,
      Plan.ResolvedTarget callee, String resumeLabel, int resumeInfoLabel) {
    if (cbEntry == null || cbResume == null || pair == null
        || callee == null || resumeLabel == null) {
      throw new PlanRefused(
          "frame replay needs entry/resume builders, a pair, a callee,"
              + " and a resume label");
    }
    checkContext(pair, callee, resumeLabel, resumeInfoLabel);
    try {
      replayBody(cbEntry, pair.entry(), callee, resumeLabel, resumeInfoLabel);
      replayBody(cbResume, pair.resume(), callee, resumeLabel, resumeInfoLabel);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("frame replay internal refusal: " + e);
    }
  }

  /**
   * Returns the entry-carried callee target after full pair verification.
   * The compile route resolves this hashed target against the final
   * Codegen entry map; a stale target-record label alone never suffices.
   *
   * @param pair the decoded pair to read
   * @return the exactly-one entry {@code get_callee_info} target
   */
  public static Plan.TailTarget entryTarget(FramePair pair) {
    if (pair == null) {
      throw new PlanRefused("null frame pair");
    }
    verify(pair);
    return entryCallee(pair.entry());
  }

  /**
   * Verifies {@code pair} and replays only the entry half into {@code
   * cb}. The caller-owned Codegen block emission drives this for the
   * entry method while the resume half goes to its own fresh {@code
   * RETURN_POINT} block method via {@link #replayResume}; both halves
   * verify the whole pair, so a single-half call never weakens the
   * reserve-once, hard-64, linkage, or descriptor checks. Never a
   * {@code Codegen.returnBlock} lowering.
   *
   * @param cb the entry method body builder owned by the caller
   * @param pair the decoded pair whose entry half replays here
   * @param callee the Codegen-resolved callee target context
   * @param resumeInfoLabel the caller-allocated infos-table index holding
   *     the resume block's Info
   */
  public static void replayEntry(
      CodeBuilder cb, FramePair pair, Plan.ResolvedTarget callee, int resumeInfoLabel) {
    if (cb == null || pair == null || callee == null) {
      throw new PlanRefused(
          "frame entry replay needs a builder, a pair, and a callee");
    }
    checkContext(pair, callee, FRAME_RESUME_LABEL, resumeInfoLabel);
    try {
      replayBody(cb, pair.entry(), callee, FRAME_RESUME_LABEL, resumeInfoLabel);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("frame entry replay internal refusal: " + e);
    }
  }

  /**
   * Verifies {@code pair} and replays only the resume half into {@code
   * cb}. See {@link #replayEntry} for the two-block contract.
   *
   * @param cb the resume method body builder owned by the caller
   * @param pair the decoded pair whose resume half replays here
   * @param callee the Codegen-resolved callee target context
   * @param resumeInfoLabel the caller-allocated infos-table index holding
   *     the resume block's Info
   */
  public static void replayResume(
      CodeBuilder cb, FramePair pair, Plan.ResolvedTarget callee, int resumeInfoLabel) {
    if (cb == null || pair == null || callee == null) {
      throw new PlanRefused(
          "frame resume replay needs a builder, a pair, and a callee");
    }
    checkContext(pair, callee, FRAME_RESUME_LABEL, resumeInfoLabel);
    try {
      replayBody(cb, pair.resume(), callee, FRAME_RESUME_LABEL, resumeInfoLabel);
    } catch (PlanRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new PlanRefused("frame resume replay internal refusal: " + e);
    }
  }

  /**
   * Shared resolved-context guard for every replay entry point: whole-pair
   * verification, the frozen symbolic resume label, the non-negative
   * caller-allocated resume infos-table index, and the exact callee
   * context (identity, method, class entry, owner, and {@code bN}
   * agreement with the final info label).
   */
  private static void checkContext(
      FramePair pair, Plan.ResolvedTarget callee, String resumeLabel, int resumeInfoLabel) {
    verify(pair);
    if (!FRAME_RESUME_LABEL.equals(resumeLabel)) {
      throw new PlanRefused(
          "frame resume label differs from the frozen `return_point`");
    }
    if (resumeInfoLabel < 0) {
      throw new PlanRefused("frame resume info label out of range");
    }
    Plan.TailTarget hashed = entryCallee(pair.entry());
    if (!callee.target().equals(hashed)) {
      throw new PlanRefused(
          "resolved target differs from the plan-hashed target");
    }
    if (!callee.actualOwner().equals(pair.entry().method().owner())) {
      throw new PlanRefused(
          "resolved owner differs from the plan method owner");
    }
    if (callee.infoLabel() < 0
        || !("b" + callee.infoLabel()).equals(hashed.method().name())) {
      throw new PlanRefused(
          "resolved info label disagrees with the hashed method name");
    }
  }

  /** Extracts the entry-carried callee (exactly-one rule enforced). */
  private static Plan.TailTarget entryCallee(Body entry) {
    Plan.TailTarget found = null;
    int count = 0;
    for (FrameOp op : entry.code()) {
      if (op instanceof GetCalleeInfoOp get) {
        found = get.target();
        count++;
      }
    }
    if (found == null || count != 1) {
      throw new PlanRefused("frame entry has not exactly one callee binding");
    }
    return found;
  }

  private static void replayBody(
      CodeBuilder cb, Body body, Plan.ResolvedTarget callee,
      String resumeLabel, int resumeInfoLabel) {
    Map<String, java.lang.classfile.Label> labels = new HashMap<>();
    for (FrameOp op : body.code()) {
      if (op instanceof FrameLabelOp label) {
        labels.computeIfAbsent(label.name(), name -> cb.newLabel());
      }
    }
    for (FrameOp op : body.code()) {
      replayOne(cb, labels, body, op, callee, resumeLabel, resumeInfoLabel);
    }
  }

  private static void replayOne(
      CodeBuilder cb, Map<String, java.lang.classfile.Label> labels,
      Body body, FrameOp op, Plan.ResolvedTarget callee,
      String resumeLabel, int resumeInfoLabel) {
    if (op instanceof FrameLoadOp load) {
      switch (load.op()) {
        case "aload" -> cb.aload(load.slot());
        case "lload" -> cb.lload(load.slot());
        default -> throw new PlanRefused("frame replay unknown load " + load.op());
      }
    } else if (op instanceof FrameStoreOp store) {
      if (!"lstore".equals(store.op())) {
        throw new PlanRefused("frame replay unknown store " + store.op());
      }
      cb.lstore(store.slot());
    } else if (op instanceof FrameLdcIntOp c) {
      cb.ldc(Integer.valueOf(c.value()));
    } else if (op instanceof FrameGetFieldOp f) {
      if (!Plan.FIBER_OWNER.equals(f.owner())
          || !Plan.FIBER_BANK.equals(f.name())
          || !Plan.FIBER_BANK_DESC.equals(f.descriptor())) {
        throw new PlanRefused("frame replay unexpected bank access");
      }
      cb.getfield(CD_FIBER, f.name(), ConstantDescs.CD_long.arrayType());
    } else if (op instanceof FrameSimpleOp simple) {
      switch (simple.op()) {
        case "laload" -> cb.laload();
        case "lastore" -> cb.lastore();
        case "ladd" -> cb.ladd();
        default -> throw new PlanRefused("frame replay unknown op " + simple.op());
      }
    } else if (op instanceof FrameBranchOp branch) {
      java.lang.classfile.Label target = labels.get(branch.target());
      if (target == null) {
        throw new PlanRefused(
            "frame replay missing label `" + branch.target() + "`");
      }
      switch (branch.op()) {
        case "ifeq" -> cb.ifeq(target);
        case "goto" -> cb.goto_(target);
        default -> throw new PlanRefused(
            "frame replay unknown branch " + branch.op());
      }
    } else if (op instanceof FrameLabelOp label) {
      java.lang.classfile.Label target = labels.get(label.name());
      if (target == null) {
        throw new PlanRefused(
            "frame replay missing label `" + label.name() + "`");
      }
      cb.labelBinding(target);
    } else if (op instanceof FrameIreturnOp) {
      cb.ireturn();
    } else if (op instanceof FramePutNextOp) {
      cb.putfield(CD_FIBER, "next", CD_INFO);
    } else if (op instanceof ReserveOp) {
      // Reserve BEFORE any push/bank/next mutation, mirroring the
      // Codegen.call prologue; the checked template's ifeq/goto pair
      // steers the failure arm, which returns reserveFailed() with no
      // frame or transfer mutation. The Fiber receiver plus the word
      // and reference counts are the explicit plan ops before this
      // one (aload 1, ldc, ldc) and are already on the stack: emit
      // ONLY the consuming invoke. Pushing them again would leave
      // garbage under the boolean result and break the maxStack and
      // label contracts.
      cb.invokevirtual(CD_FIBER, "reserve", MT_RESERVE);
    } else if (op instanceof ReserveFailedOp) {
      cb.invokevirtual(CD_FIBER, "reserveFailed", MT_INT);
    } else if (op instanceof PushWOp) {
      cb.invokevirtual(CD_FIBER, "pushW", MT_VOID_LONG);
    } else if (op instanceof PushInfoOp) {
      cb.invokevirtual(CD_FIBER, "pushInfo", MT_VOID_INFO);
    } else if (op instanceof PopInfoOp) {
      // The existing Fiber pops the return Info as a reference.
      cb.invokevirtual(CD_FIBER, "popR", MT_OBJECT);
      cb.pop();
    } else if (op instanceof PopWOp) {
      cb.invokevirtual(CD_FIBER, "popW", MT_LONG);
    } else if (op instanceof GetCalleeInfoOp get) {
      if (!get.target().equals(callee.target())) {
        throw new PlanRefused(
            "frame replay target mismatch at get_callee_info");
      }
      // Own-module info-table load, mirroring infoLoad: the preceding
      // aload 0 (receiver) is already on the stack from the checked op.
      cb.getfield(
          ClassDesc.of(callee.actualOwner().replace('/', '.')),
          "infos",
          CD_INFO_ARR);
      cb.ldc(Integer.valueOf(callee.infoLabel()));
      cb.aaload();
    } else if (op instanceof ResumeInfoOp ref) {
      if (!ref.label().equals(resumeLabel)) {
        throw new PlanRefused(
            "frame resume reference differs from the bound resume label");
      }
      // Same own-module info-table load for the caller-allocated resume
      // block; the preceding aload 0 (receiver) is already on the stack.
      cb.getfield(
          ClassDesc.of(body.method().owner().replace('/', '.')),
          "infos",
          CD_INFO_ARR);
      cb.ldc(Integer.valueOf(resumeInfoLabel));
      cb.aaload();
    } else {
      throw new PlanRefused("frame replay unknown op shape");
    }
  }

  // ---- native-ownership receipt (exact schema v1) ----

  /**
   * Returns the canonical native-ownership receipt for a verified pair.
   * Keys are sorted at every level, integers are bare, strings are
   * quoted, and there are no extra keys. Refusal (not a receipt) on any
   * verify failure.
   *
   * @param pair the decoded pair to receipt
   * @return the canonical receipt text
   */
  public static String receipt(FramePair pair) {
    if (pair == null) {
      throw new PlanRefused("null frame pair");
    }
    verify(pair);
    Body entry = pair.entry();
    Plan.TailTarget callee = entryCallee(entry);
    String resumeLead = resumeLeadLabel(pair.resume());
    StringBuilder sb = new StringBuilder();
    sb.append("{\"callee\":{\"classEntry\":");
    quote(sb, callee.classEntry());
    sb.append(",\"method\":");
    quote(sb, callee.method().name());
    sb.append(",\"owner\":");
    quote(sb, callee.method().owner());
    sb.append("},\"docHash\":");
    quote(sb, entry.docSha256());
    sb.append(",\"gate\":\"");
    sb.append(GATE_V111);
    sb.append("\",\"kind\":\"non-tail-call-ownership-v1\",\"method\":{\"name\":");
    quote(sb, entry.method().name());
    sb.append(",\"owner\":");
    quote(sb, entry.method().owner());
    sb.append("},\"reserve\":{\"refs\":");
    sb.append(RESERVE_REFS);
    sb.append(",\"words\":");
    sb.append(RESERVE_WORDS);
    sb.append("},\"resume\":{\"label\":");
    quote(sb, resumeLead);
    sb.append(",\"result\":");
    sb.append(Plan.RETURN_STATUS);
    sb.append("},\"srcHash\":");
    quote(sb, entry.sourceSha256());
    sb.append(",\"worker\":{\"module\":");
    quote(sb, entry.worker().module());
    sb.append(",\"name\":");
    quote(sb, entry.worker().name());
    sb.append(",\"ns\":");
    quote(sb, entry.worker().ns());
    sb.append(",\"unit\":");
    quote(sb, entry.worker().unit());
    sb.append("}}");
    return sb.toString();
  }

  private static String resumeLeadLabel(Body resume) {
    if (resume.code().isEmpty()
        || !(resume.code().get(0) instanceof FrameLabelOp lead)) {
      throw new PlanRefused("frame resume does not lead with a label");
    }
    return lead.name();
  }

  private static void quote(StringBuilder sb, String text) {
    sb.append('"');
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      switch (c) {
        case '"' -> sb.append("\\\"");
        case '\\' -> sb.append("\\\\");
        case '\b' -> sb.append("\\b");
        case '\f' -> sb.append("\\f");
        case '\n' -> sb.append("\\n");
        case '\r' -> sb.append("\\r");
        case '\t' -> sb.append("\\t");
        default -> {
          if (c < 0x20) {
            sb.append(String.format("\\u%04x", (int) c));
          } else {
            sb.append(c);
          }
        }
      }
    }
    sb.append('"');
  }

  // ---- scalar helpers (wire-shape discipline mirrors PlanDecode) ----

  private static void exactKeys(
      Map<String, Object> m, Set<String> keys, String what) {
    for (String key : m.keySet()) {
      if (!keys.contains(key)) {
        throw new PlanRefused(what + " has extra key `" + key + "`");
      }
    }
    for (String key : keys) {
      if (!m.containsKey(key)) {
        throw new PlanRefused(what + " is missing key `" + key + "`");
      }
    }
    String prev = null;
    for (String key : m.keySet()) {
      if (prev != null && key.compareTo(prev) <= 0) {
        throw new PlanRefused(
            what + " keys are not in canonical sorted order");
      }
      prev = key;
    }
  }

  private static Map<String, Object> obj(Object v, String what) {
    if (v instanceof Map<?, ?> map) {
      @SuppressWarnings("unchecked")
      Map<String, Object> typed = (Map<String, Object>) map;
      return typed;
    }
    throw new PlanRefused(what + " must be a JSON object");
  }

  private static List<Object> arr(Object v, String what) {
    if (v instanceof List<?> list) {
      @SuppressWarnings("unchecked")
      List<Object> typed = (List<Object>) list;
      return typed;
    }
    throw new PlanRefused(what + " must be a JSON array");
  }

  private static String str(Object v, String what) {
    if (v instanceof String text) {
      return text;
    }
    throw new PlanRefused(what + " must be a JSON string");
  }

  private static String nonEmpty(String text, String what) {
    if (text.isEmpty()) {
      throw new PlanRefused(what + " must be a nonempty string");
    }
    return text;
  }

  private static long longVal(Object v, String what) {
    if (v instanceof Long n) {
      return n;
    }
    throw new PlanRefused(what + " must be a JSON integer");
  }

  /**
   * {@code plan_schema} range-checked BEFORE the narrowing cast, so a
   * 2^32-scale wire value (e.g. 4294967297, which truncates to 1)
   * refuses here instead of passing the {@code == 1} check in {@link
   * #verify}. The exact-value rule itself stays in {@code verify}.
   */
  private static int schemaInt(Object v, String what) {
    long n = longVal(v, what);
    if (n < 0 || n > Integer.MAX_VALUE) {
      throw new PlanRefused(what + " out of int range");
    }
    return (int) n;
  }

  private static int slotInt(Object v, String what) {
    long n = longVal(v, what);
    if (n < 0 || n > Integer.MAX_VALUE) {
      throw new PlanRefused(what + " out of slot range");
    }
    return (int) n;
  }

  private static String sha(Object v, String what) {
    String text = str(v, what);
    if (text.length() != 64) {
      throw new PlanRefused(what + " must be 64 hex chars");
    }
    for (int i = 0; i < 64; i++) {
      if (Character.digit(text.charAt(i), 16) < 0) {
        throw new PlanRefused(what + " must be 64 hex chars");
      }
    }
    return text;
  }
}
