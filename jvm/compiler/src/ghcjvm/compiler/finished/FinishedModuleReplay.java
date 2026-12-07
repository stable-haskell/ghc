// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Mechanical replay for the finished-method carrier (slice 1): the
 * executable physical JVM method contract owned by Haskell.
 *
 * <p>A {@code FinishedMethod} is a COMPLETE ORDERED physical JVM op
 * stream for exactly one emitted method. Haskell chooses every
 * operand, local, label, owner, name, descriptor, and transfer; this
 * class replays each op into exactly one {@link CodeBuilder} call and
 * owns no fixed Code ABI constructor/run/info scaffolding. It never
 * infers STG semantics, calls the reader/admission/codegen, or fills
 * gaps: an unknown op or an unlisted runtime reference refuses here
 * first.
 *
 * <p>Scope covers executable slices 1 through 3: straight-line code
 * plus labels, unconditional and {@code ifne}/{@code ifeq}/{@code iflt}
 * conditional branches for two-way alternative dispatch and ordered
 * comparisons, returns, loads/stores, int/long constants,
 * int-to-long conversion and long multiplication, long add/sub/compare
 * plus the bitwise/shift words, the typed FP stack (add/mul/div,
 * conversions, comparisons) with the eight fixed JDK calls (the four
 * FP bitcasts, {@code Long.reverse}, unsigned divide/remainder,
 * {@code Math.sqrt}), {@code pop}, reference array store, the bounded
 * guest-array allocations ({@code new_word_array} to zeroed
 * {@code long[]}, {@code new_ref_array} to null-filled {@code Object[]}
 * only, {@code new_byte_array} to zeroed {@code byte[]}, each
 * {@code 0..64}), the frozen
 * Fiber field triple, the generated {@code infos} array, object
 * creation with explicit {@code <init>}, allocation-charge and
 * {@code Pap.ofFunction}, closed generic-application and ApplyFrame
 * calls, plus admitted Fiber frame/register calls. The additive constructor-tag slice
 * admits only {@code checkcast Con}, {@code Con.info}, and
 * {@code Info.tag}, under a bounded typed window rooted in
 * {@code Fiber.r}; the sat-capture read of {@code Info.name} mirrors the
 * native read exactly (writes still refuse). The MVar/fork writer admission adds the exact
 * {@code MVar} allocation, {@code Con$R1.r0} read, blocking
 * put/take transfer, and {@code ForkOps.fork} windows; every sibling
 * triple stays refused. Each transfer installs its resume frame
 * ({@code ContinueResume} for take, {@code MVarPutResume} for put)
 * into {@code Fiber.next} before the call and converts an immediate
 * {@code CONTINUE} into {@code RETURN}; every tail publishes
 * {@code Abi.RETURN}. Reads of the
 * scaffold-owned {@code imports}/{@code statics} module tables join
 * with the exact triple the current Codegen emits. Scheduling-spine
 * resumes verify against a caller-supplied {@code SpineMethodScope}
 * through {@code verifyWithSpineScopes}; the Fiber mask admits reads
 * only, and each {@code CatchFrame.pushCompiled} install reads its
 * mask off the fiber. Anything outside
 * the whitelist refuses; later slices join with their own grounding.
 *
 * <p>Shape note: the binding join (the binding must be a provided
 * planned binding whose recorded label owns the method name) needs
 * the module envelope tables, so it belongs to the module assembler,
 * not to this standalone replay. {@link #verify} enforces every
 * method-local rule of {@code validateFinishedMethod}; the decoded
 * binding still travels in the record so the assembler can join it.
 *
 * <p>Fail-closed: every malformed shape and every contract deviation
 * surfaces as {@link FinishedRefused}; null, raw cast, format, or
 * index exceptions never escape.
 */
public final class FinishedModuleReplay {
  private FinishedModuleReplay() {}

  /** Required {@code method_schema} value: slice 1. */
  public static final int METHOD_SCHEMA = 1;

  /** Required wire profile tag, distinct from the scalar plan profiles. */
  public static final String PROFILE = "mplan-method-v1";

  /** Required method descriptor: instance {@code b<label>(Fiber)I}. */
  public static final String DESCRIPTOR = "(Lghcjvm/rts/Fiber;)I";

  /** Maximum finished-method document size in bytes (methods are tiny). */
  public static final int MAX_BYTES = 1 << 20;

  /** Current {@code Abi.REGISTER_CAPACITY}: the physical Fiber bank bound. */
  private static final int FIBER_REGISTER_CAPACITY = 64;

  /**
   * Fail-closed refusal for the finished-method carrier: every
   * malformed shape, whitelist miss, verification failure, and replay
   * misuse surfaces as this type. A local type (rather than the plan
   * package's refusal, which is accessible but carries a
   * {@code plan-v1} message prefix) keeps the carrier attribution
   * exact.
   */
  public static final class FinishedRefused extends IllegalArgumentException {
    private static final long serialVersionUID = 1L;

    /** Refuses with a reason; never a null, raw-format, or index exception. */
    public FinishedRefused(String reason) {
      super("finished-method refused: " + reason);
    }
  }

  /** Full seven-field binding identity from the manifest codec. */
  public record Binding(
      String entity, String unit, String module, String name, String ns,
      Integer ord, String parent) {
    /** Compact constructor canonicalizing null rejection. */
    public Binding {
      Objects.requireNonNull(entity, "binding.entity");
      Objects.requireNonNull(unit, "binding.unit");
      Objects.requireNonNull(module, "binding.module");
      Objects.requireNonNull(name, "binding.name");
      Objects.requireNonNull(ns, "binding.ns");
    }
  }

  /** Explicit info-table entry kinds for slices 1 and 2. */
  public enum InfoKind {
    /** A suspended closure body entry. */
    THUNK,
    /** One suspended continuation entry. */
    RETURN_POINT,
    /** One plain function body entry. */
    FUNCTION
  }

  /** One explicit RTS info record: index, kind, name, arities, and capture. */
  public record MethodInfo(
      int index, InfoKind kind, String name, int formalArity,
      int incomingW, int incomingR, int savedW, int savedR,
      boolean captureWordsFullWidth) {
    /** Compact constructor canonicalizing null rejection. */
    public MethodInfo {
      Objects.requireNonNull(kind, "info.kind");
      Objects.requireNonNull(name, "info.name");
    }
  }

  /**
   * One incoming result binding of a scheduling-spine resume, in source
   * order: {@code ref} stages the incoming {@code f.r[0]} value into a
   * reference local, {@code mvar} projects it through the existing
   * {@code Con$R1.r0} window into a reference local.
   */
  public record IncomingBinding(String kind, int slot) {
    /** Compact constructor canonicalizing kind rejection. */
    public IncomingBinding {
      Objects.requireNonNull(kind, "spine.incoming.kind");
      if (!kind.equals("ref") && !kind.equals("mvar")) {
        throw new FinishedRefused("spine incoming kind is not ref or mvar: " + kind);
      }
    }
  }

  /**
   * Caller-supplied source-bound scheduling-spine scope for one resume
   * method: the owner binding id, the entry info descriptor, the saved
   * reference payload count, the live local set, the ordered LIFO
   * payload pop locals, and the ordered incoming bindings. Payload
   * locals are explicit source slots (real resumes keep sparse banks
   * such as {@code [6]} or {@code [6, 8]}); the count must equal the
   * vector length. It describes the method's source-bound profile; the
   * verifier never infers it from method, generic, or family names,
   * and replay stays generic op-by-op.
   */
  public record SpineMethodScope(
      String owner, String entryInfo, int savedR, Set<Integer> liveLocals,
      List<Integer> savedRLocals, List<IncomingBinding> incomingBindings) {
    /** Compact constructor canonicalizing null rejection and copies. */
    public SpineMethodScope {
      Objects.requireNonNull(owner, "spine.owner");
      Objects.requireNonNull(entryInfo, "spine.entryInfo");
      Objects.requireNonNull(savedRLocals, "spine.savedRLocals");
      Objects.requireNonNull(incomingBindings, "spine.incomingBindings");
      if (savedR < 0) {
        throw new FinishedRefused("spine saved count is negative: " + savedR);
      }
      if (savedR != savedRLocals.size()) {
        throw new FinishedRefused(
            "spine saved count disagrees with its payload vector: " + savedR);
      }
      liveLocals = Set.copyOf(liveLocals);
      savedRLocals = List.copyOf(savedRLocals);
      incomingBindings = List.copyOf(incomingBindings);
    }

    /**
     * Builds a scope from decoded values by rendering the canonical
     * {@link #bindingId binding} and {@link #infoDescriptor info}
     * identities; the rendered strings stay opaque to verification,
     * which only compares them for equality. The legacy dense form
     * derives the payload prefix {@code [2 .. 1 + saved]} and stages
     * every remaining live local as a REF binding in ascending order.
     */
    public static SpineMethodScope of(Binding owner, MethodInfo entry,
        int savedR, Set<Integer> liveLocals) {
      List<Integer> payload = new ArrayList<>();
      for (int i = 0; i < savedR; i++) {
        payload.add(2 + i);
      }
      List<IncomingBinding> incoming = new ArrayList<>();
      for (int local : liveLocals.stream().sorted().toList()) {
        if (!payload.contains(local)) {
          incoming.add(new IncomingBinding("ref", local));
        }
      }
      return new SpineMethodScope(
          bindingId(owner), infoDescriptor(entry), savedR, liveLocals,
          payload, incoming);
    }

    /**
     * Builds a scope with explicit payload and incoming vectors, as
     * declared by the source-owned {@code spine_scopes} envelope seam.
     */
    public static SpineMethodScope of(Binding owner, MethodInfo entry,
        List<Integer> savedRLocals, Set<Integer> liveLocals,
        List<IncomingBinding> incomingBindings) {
      return new SpineMethodScope(bindingId(owner), infoDescriptor(entry),
          savedRLocals.size(), liveLocals, savedRLocals, incomingBindings);
    }
  }

  /**
   * Parses the optional top-level {@code spine_scopes} array: one
   * source-bound scheduling-spine scope per record, each carrying the
   * full canonical owner, the exact canonical entry info, the ordered
   * LIFO payload locals and the ordered incoming bindings under the
   * {@code mplan-spine-scope-v1} profile. A null value decodes to no
   * scopes (old and non-spine modules); a present array must be
   * nonempty. Every record is verified against its method by
   * {@link #verifyWithSpineScopes} before replay, so no profile selects
   * arbitrary unvalidated code.
   */
  public static List<SpineMethodScope> parseSpineScopes(Object json) {
    if (json == null) {
      return List.of();
    }
    List<Object> rows = arr(json, "envelope.spine_scopes");
    if (rows.isEmpty()) {
      throw new FinishedRefused("envelope.spine_scopes must be nonempty when present");
    }
    List<SpineMethodScope> scopes = new ArrayList<>(rows.size());
    Set<String> seen = new java.util.HashSet<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "envelope.spine_scopes[" + i + "]";
      Map<String, Object> row = obj(rows.get(i), where);
      exactKeys(row,
          Set.of("binding", "incoming_bindings", "info", "profile", "saved_r_locals"),
          Set.of("binding", "incoming_bindings", "info", "profile", "saved_r_locals"),
          where);
      if (!str(row.get("profile"), where + ".profile").equals("mplan-spine-scope-v1")) {
        throw new FinishedRefused("unexpected spine scope profile at " + where);
      }
      Binding owner = binding(obj(row.get("binding"), where + ".binding"), where + ".binding");
      MethodInfo entry = infoAt(obj(row.get("info"), where + ".info"), where + ".info");
      List<Integer> saved = new ArrayList<>();
      for (Object slot : arr(row.get("saved_r_locals"), where + ".saved_r_locals")) {
        saved.add(slot(slot, where + ".saved_r_locals"));
      }
      List<IncomingBinding> incoming = new ArrayList<>();
      List<Object> bindings = arr(row.get("incoming_bindings"), where + ".incoming_bindings");
      for (int j = 0; j < bindings.size(); j++) {
        String at = where + ".incoming_bindings[" + j + "]";
        Map<String, Object> record = obj(bindings.get(j), at);
        exactKeys(record, Set.of("kind", "slot"), Set.of("kind", "slot"), at);
        incoming.add(new IncomingBinding(
            str(record.get("kind"), at + ".kind"), slot(record.get("slot"), at + ".slot")));
      }
      Set<Integer> live = new java.util.HashSet<>(saved);
      for (IncomingBinding binding : incoming) {
        live.add(binding.slot());
      }
      SpineMethodScope scope = SpineMethodScope.of(owner, entry, saved, live, incoming);
      if (!seen.add(scope.owner() + ";" + scope.entryInfo())) {
        throw new FinishedRefused("duplicate scheduling spine scope at " + where);
      }
      scopes.add(scope);
    }
    return List.copyOf(scopes);
  }

  /**
   * Canonical identity string of an owner binding: unit, module, name,
   * entity, namespace, order, and parent. Every field is length-prefixed
   * (a null field renders as its own marker, distinct from the four
   * characters {@code "null"}), so no separator or field value can shift
   * across a boundary and collide with a different binding. Scope
   * matching compares these opaquely; the format carries no semantics
   * beyond equality.
   */
  public static String bindingId(Binding binding) {
    Objects.requireNonNull(binding, "binding");
    return "binding(" + bindingPart(binding.unit()) + "/"
        + bindingPart(binding.module()) + "/" + bindingPart(binding.name())
        + ";" + bindingPart(binding.entity()) + ";" + bindingPart(binding.ns())
        + ";" + bindingPart(binding.ord()) + ";" + bindingPart(binding.parent())
        + ")";
  }

  /**
   * Length-prefixed rendering of one binding field: {@code null} renders
   * as the bare {@code null#} marker while any string (including the
   * four characters {@code "null"}) renders as its length, a hash, and
   * its exact characters.
   */
  private static String bindingPart(Object field) {
    if (field == null) {
      return "null#";
    }
    String text = String.valueOf(field);
    return text.length() + "#" + text;
  }

  /**
   * Canonical descriptor string of an entry info record: index, kind,
   * name, arities, saved counts, and capture flag. Scope matching
   * compares these opaquely; the format carries no semantics beyond
   * equality.
   */
  public static String infoDescriptor(MethodInfo info) {
    Objects.requireNonNull(info, "info");
    return "info(" + info.index() + ";" + info.kind() + ";" + info.name()
        + ";" + info.formalArity() + ";" + info.incomingW() + ";"
        + info.incomingR() + ";" + info.savedW() + ";" + info.savedR()
        + ";" + info.captureWordsFullWidth() + ")";
  }

  /**
   * One physical JVM op with every operand explicit; the closed
   * slices 1-3 grammar plus the bounded constructor-tag inspection op.
   */
  public sealed interface Op
      permits LabelOp, GotoOp, IfNeOp, IfEqOp, IfLtOp, LoadOp, StoreOp,
          LdcIntOp, LdcLongOp, FieldOp, CheckCastOp, ArrayOp, NewOp,
          NewWordArrayOp, NewRefArrayOp, NewByteArrayOp, DupOp, PopOp,
          Pop2Op, InvokeOp, IAddOp, I2LOp, LMulOp, LAddOp, LSubOp,
          LCmpOp, LAndOp, LOrOp, LXorOp, LShlOp, LShrOp, LUshrOp, L2IOp,
          FAddOp, DAddOp, FMulOp, DMulOp, FDivOp, DDivOp, F2DOp, D2FOp,
          FCmpGOp, FCmpLOp, DCmpGOp, DCmpLOp, IReturnOp, AReturnOp,
          ReturnOp {}

  /** Symbolic method-local label. */
  public record LabelOp(String name) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public LabelOp {
      Objects.requireNonNull(name, "label.name");
    }
  }

  /** Unconditional branch to a method-local label. */
  public record GotoOp(String target) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public GotoOp {
      Objects.requireNonNull(target, "goto.target");
    }
  }

  /** Conditional branch to a method-local label for two-way dispatch. */
  public record IfNeOp(String target) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public IfNeOp {
      Objects.requireNonNull(target, "ifne.target");
    }
  }

  /** Conditional branch to a method-local label for zero comparison. */
  public record IfEqOp(String target) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public IfEqOp {
      Objects.requireNonNull(target, "ifeq.target");
    }
  }

  /** Conditional branch to a method-local label for ordered comparison. */
  public record IfLtOp(String target) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public IfLtOp {
      Objects.requireNonNull(target, "iflt.target");
    }
  }

  /** {@code lload}/{@code aload}/{@code iload} with a slot operand. */
  public record LoadOp(String op, int slot) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public LoadOp {
      Objects.requireNonNull(op, "load.op");
    }
  }

  /** {@code lstore}/{@code astore}/{@code istore} with a slot operand. */
  public record StoreOp(String op, int slot) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public StoreOp {
      Objects.requireNonNull(op, "store.op");
    }
  }

  /** {@code ldc} of an int32 constant. */
  public record LdcIntOp(int value) implements Op {}

  /** {@code ldc} of an int64 constant. */
  public record LdcLongOp(long value) implements Op {}

  /** {@code getfield}/{@code putfield} with owner/name/descriptor strings. */
  public record FieldOp(String op, String owner, String name, String descriptor)
      implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public FieldOp {
      Objects.requireNonNull(op, "field.op");
      Objects.requireNonNull(owner, "field.owner");
      Objects.requireNonNull(name, "field.name");
      Objects.requireNonNull(descriptor, "field.descriptor");
    }
  }

  /** {@code checkcast} to the sole admitted class {@code ghcjvm.rts.Con}. */
  public record CheckCastOp(String cls) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public CheckCastOp {
      Objects.requireNonNull(cls, "checkcast.class");
    }
  }

  /**
   * Operand-free array op: {@code aaload}/{@code laload} loads plus
   * {@code aastore}/{@code lastore} stores.
   */
  public record ArrayOp(String op) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public ArrayOp {
      Objects.requireNonNull(op, "array.op");
    }
  }

  /** {@code new} of a runtime class name. */
  public record NewOp(String cls) implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public NewOp {
      Objects.requireNonNull(cls, "new.class");
    }
  }

  /**
   * {@code new_word_array}: allocate a zeroed {@code long[count]} with a
   * source-bound immediate length in {@code 0..64}.
   */
  public record NewWordArrayOp(int count) implements Op {}

  /**
   * {@code new_ref_array}: allocate a null-filled {@code Object[count]}
   * with a source-bound immediate length in {@code 0..64}. The reference
   * kind is {@code Object} only: the wire carries no element class, so no
   * other class, dynamic length, or multidimensional shape is expressible.
   */
  public record NewRefArrayOp(int count) implements Op {}

  /**
   * {@code new_byte_array}: allocate a zeroed {@code byte[count]} with a
   * source-bound immediate length in {@code 0..64}.
   */
  public record NewByteArrayOp(int count) implements Op {}

  /** Operand-free {@code dup}. */
  public record DupOp() implements Op {}

  /** Operand-free {@code pop}. */
  public record PopOp() implements Op {}

  /** Operand-free {@code pop2} for category-2 stack values. */
  public record Pop2Op() implements Op {}

  /** {@code invokespecial}/{@code invokestatic}/{@code invokevirtual}, verbatim. */
  public record InvokeOp(String op, String owner, String name, String descriptor)
      implements Op {
    /** Compact constructor canonicalizing null rejection. */
    public InvokeOp {
      Objects.requireNonNull(op, "invoke.op");
      Objects.requireNonNull(owner, "invoke.owner");
      Objects.requireNonNull(name, "invoke.name");
      Objects.requireNonNull(descriptor, "invoke.descriptor");
    }
  }

  /** Operand-free {@code iadd}. */
  public record IAddOp() implements Op {}

  /** Operand-free {@code i2l}. */
  public record I2LOp() implements Op {}

  /** Operand-free {@code lmul}. */
  public record LMulOp() implements Op {}

  /** Operand-free {@code ladd}. */
  public record LAddOp() implements Op {}

  /** Operand-free {@code lsub}. */
  public record LSubOp() implements Op {}

  /** Operand-free {@code lcmp}. */
  public record LCmpOp() implements Op {}

  /** Operand-free {@code land}. */
  public record LAndOp() implements Op {}

  /** Operand-free {@code lor}. */
  public record LOrOp() implements Op {}

  /** Operand-free {@code lxor}. */
  public record LXorOp() implements Op {}

  /** Operand-free {@code lshl}. */
  public record LShlOp() implements Op {}

  /** Operand-free {@code lshr}. */
  public record LShrOp() implements Op {}

  /** Operand-free {@code lushr}. */
  public record LUshrOp() implements Op {}

  /** Operand-free {@code l2i}. */
  public record L2IOp() implements Op {}

  /** Operand-free {@code fadd}. */
  public record FAddOp() implements Op {}

  /** Operand-free {@code dadd}. */
  public record DAddOp() implements Op {}

  /** Operand-free {@code fmul}. */
  public record FMulOp() implements Op {}

  /** Operand-free {@code dmul}. */
  public record DMulOp() implements Op {}

  /** Operand-free {@code fdiv}. */
  public record FDivOp() implements Op {}

  /** Operand-free {@code ddiv}. */
  public record DDivOp() implements Op {}

  /** Operand-free {@code f2d}. */
  public record F2DOp() implements Op {}

  /** Operand-free {@code d2f}. */
  public record D2FOp() implements Op {}

  /** Operand-free {@code fcmpg}. */
  public record FCmpGOp() implements Op {}

  /** Operand-free {@code fcmpl}. */
  public record FCmpLOp() implements Op {}

  /** Operand-free {@code dcmpg}. */
  public record DCmpGOp() implements Op {}

  /** Operand-free {@code dcmpl}. */
  public record DCmpLOp() implements Op {}

  /** Terminal {@code ireturn}. */
  public record IReturnOp() implements Op {}

  /** Terminal {@code areturn}. */
  public record AReturnOp() implements Op {}

  /** Terminal {@code return}. */
  public record ReturnOp() implements Op {}

  /**
   * One finished method: binding, identity, whole-collection
   * provenance hashes, locals, infos, and the op stream.
   */
  public record FinishedMethod(
      Binding binding, String owner, String name, String descriptor,
      String docHash, String srcHash, int maxLocals,
      List<MethodInfo> infos, List<Op> code) {
    /** Compact constructor canonicalizing null rejection and copies. */
    public FinishedMethod {
      Objects.requireNonNull(binding, "binding");
      Objects.requireNonNull(owner, "owner");
      Objects.requireNonNull(name, "name");
      Objects.requireNonNull(descriptor, "descriptor");
      Objects.requireNonNull(docHash, "docHash");
      Objects.requireNonNull(srcHash, "srcHash");
      infos = List.copyOf(infos);
      code = List.copyOf(code);
    }
  }

  /**
   * Verifies {@code method} against the validated module context and
   * replays it into {@code cb} in array order.
   *
   * @param cb the method body builder owned by the caller (parent-owned
   *     Code ABI glue selects the method, not this class)
   * @param method the decoded finished method to replay
   * @param moduleMethods the full supplied native methods whose info
   *     declarations the Pap operand resolves against
   */
  public static void replay(
      CodeBuilder cb, FinishedMethod method, List<FinishedMethod> moduleMethods) {
    replay(cb, method, moduleMethods, List.of());
  }

  public static void replay(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos) {
    replay(cb, method, moduleMethods, privateInfos, List.of(), List.of(), List.of());
  }

  /** Lexical replay overload without constructor layouts; ConN remains refused in this scope. */
  public static void replay(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals) {
    replay(cb, method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals, List.of());
  }

  /** Replays a module method after validating source-owned lexical contexts and literal pool uses. */
  public static void replay(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts) {
    replay(cb, method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, List.of());
  }

  /** Replays methods after their source-owned algebraic context and exact operations validate. */
  public static void replay(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos) {
    replay(cb, method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, algebraicInfos, List.of());
  }

  /**
   * Replays methods with the declared local-function rows carried from the module
   * join. The compiler-recorded entry stays normative: this lane never reinfers STG
   * entry, it only excludes the exact typed local rows from public-entry discovery.
   * An empty local list behaves exactly like the eight-argument replay.
   */
  public static void replay(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos) {
    if (cb == null || method == null || moduleMethods == null || privateInfos == null) {
      throw new FinishedRefused("replay needs a builder, a method, and module methods");
    }
    verify(method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, algebraicInfos, localFunctionInfos);
    try {
      replayChecked(cb, method);
    } catch (FinishedRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new FinishedRefused("replay internal refusal: " + e);
    }
  }

  /**
   * Replays a method with caller-supplied scheduling-spine scopes: the
   * same scoped lane as {@link #verifyWithSpineScopes} verifies first,
   * carrying the matched scope through replay verification, then the
   * method replays op-by-op. A scoped resume method replays only here;
   * the generic {@link #replay} lane keeps refusing it, and this lane
   * never bypasses validation.
   */
  public static void replayWithSpineScopes(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<SpineMethodScope> spineScopes) {
    replayWithSpineScopes(cb, method, moduleMethods, List.of(), List.of(), List.of(),
        List.of(), List.of(), List.of(), spineScopes);
  }

  /** Full-context scoped replay: the declared module contexts plus the spine scopes. */
  public static void replayWithSpineScopes(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<SpineMethodScope> spineScopes) {
    replayWithSpineScopes(cb, method, moduleMethods, privateInfos, lexicalInfos,
        bodyLiterals, constructorLayouts, algebraicInfos, localFunctionInfos,
        spineScopes, List.of());
  }

  /**
   * Full-context scoped replay carrying the source-proven captured rows:
   * captured members validate through the same capture-geometry gates as
   * legacy private rows. An empty captured list behaves exactly like the
   * ten-argument replay.
   */
  public static void replayWithSpineScopes(CodeBuilder cb, FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    if (cb == null || method == null || moduleMethods == null || privateInfos == null) {
      throw new FinishedRefused("replay needs a builder, a method, and module methods");
    }
    if (lexicalInfos == null || bodyLiterals == null || constructorLayouts == null
        || algebraicInfos == null || localFunctionInfos == null || spineScopes == null
        || capturedThunkInfos == null) {
      throw new FinishedRefused("replay needs nonnull lexical module contexts and scopes");
    }
    verifyWithSpineInternal(method, moduleMethods, privateInfos, lexicalInfos,
        bodyLiterals, constructorLayouts, algebraicInfos, localFunctionInfos,
        spineScopes, capturedThunkInfos);
    try {
      replayChecked(cb, method);
    } catch (FinishedRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new FinishedRefused("replay internal refusal: " + e);
    }
  }

  private static void replayChecked(CodeBuilder cb, FinishedMethod method) {
    Map<String, java.lang.classfile.Label> labels = new java.util.HashMap<>();
    for (Op op : method.code()) {
      if (op instanceof LabelOp label) {
        labels.computeIfAbsent(label.name(), name -> cb.newLabel());
      }
    }
    for (Op op : method.code()) {
      replayOne(cb, labels, op);
    }
  }

  private static void replayOne(
      CodeBuilder cb, Map<String, java.lang.classfile.Label> labels, Op op) {
    if (op instanceof LabelOp label) {
      java.lang.classfile.Label at = labels.get(label.name());
      if (at == null) {
        throw new FinishedRefused(
            "replay missing label `" + label.name() + "`");
      }
      cb.labelBinding(at);
    } else if (op instanceof GotoOp go) {
      java.lang.classfile.Label target = labels.get(go.target());
      if (target == null) {
        throw new FinishedRefused(
            "replay missing label `" + go.target() + "`");
      }
      cb.goto_(target);
    } else if (op instanceof IfNeOp branch) {
      java.lang.classfile.Label target = labels.get(branch.target());
      if (target == null) {
        throw new FinishedRefused(
            "replay missing label `" + branch.target() + "`");
      }
      cb.ifne(target);
    } else if (op instanceof IfEqOp branch) {
      java.lang.classfile.Label target = labels.get(branch.target());
      if (target == null) {
        throw new FinishedRefused(
            "replay missing label `" + branch.target() + "`");
      }
      cb.ifeq(target);
    } else if (op instanceof IfLtOp branch) {
      java.lang.classfile.Label target = labels.get(branch.target());
      if (target == null) {
        throw new FinishedRefused(
            "replay missing label `" + branch.target() + "`");
      }
      cb.iflt(target);
    } else if (op instanceof LoadOp load) {
      switch (load.op()) {
        case "lload" -> cb.lload(load.slot());
        case "aload" -> cb.aload(load.slot());
        case "iload" -> cb.iload(load.slot());
        default -> throw new FinishedRefused("replay unknown load " + load.op());
      }
    } else if (op instanceof StoreOp store) {
      switch (store.op()) {
        case "lstore" -> cb.lstore(store.slot());
        case "astore" -> cb.astore(store.slot());
        case "istore" -> cb.istore(store.slot());
        default -> throw new FinishedRefused("replay unknown store " + store.op());
      }
    } else if (op instanceof LdcIntOp c) {
      cb.ldc(Integer.valueOf(c.value()));
    } else if (op instanceof LdcLongOp c) {
      cb.ldc(Long.valueOf(c.value()));
    } else if (op instanceof FieldOp f) {
      ClassDesc owner = binaryName(f.owner(), "field.owner");
      ClassDesc type = fieldType(f.descriptor());
      switch (f.op()) {
        case "getfield" -> cb.getfield(owner, f.name(), type);
        case "putfield" -> cb.putfield(owner, f.name(), type);
        default -> throw new FinishedRefused("replay unknown field " + f.op());
      }
    } else if (op instanceof CheckCastOp cast) {
      // The exact int-array restore is a descriptor, not a binary name:
      // binaryName rejects array descriptors, so only this target replays
      // through the mechanical fieldType. No broader parser weakening.
      if (cast.cls().equals("[I")) {
        cb.checkcast(fieldType(cast.cls()));
      } else {
        cb.checkcast(binaryName(cast.cls(), "checkcast.class"));
      }
    } else if (op instanceof ArrayOp array) {
      switch (array.op()) {
        case "aaload" -> cb.aaload();
        case "laload" -> cb.laload();
        case "iaload" -> cb.iaload();
        case "aastore" -> cb.aastore();
        case "lastore" -> cb.lastore();
        case "bastore" -> cb.bastore();
        default -> throw new FinishedRefused("replay unknown array " + array.op());
      }
    } else if (op instanceof NewOp n) {
      cb.new_(binaryName(n.cls(), "new.class"));
    } else if (op instanceof NewWordArrayOp array) {
      cb.ldc(Integer.valueOf(array.count()));
      cb.newarray(java.lang.classfile.TypeKind.LONG);
    } else if (op instanceof NewRefArrayOp array) {
      cb.ldc(Integer.valueOf(array.count()));
      cb.anewarray(java.lang.constant.ConstantDescs.CD_Object);
    } else if (op instanceof NewByteArrayOp array) {
      cb.ldc(Integer.valueOf(array.count()));
      cb.newarray(java.lang.classfile.TypeKind.BYTE);
    } else if (op instanceof DupOp) {
      cb.dup();
    } else if (op instanceof PopOp) {
      cb.pop();
    } else if (op instanceof Pop2Op) {
      cb.pop2();
    } else if (op instanceof InvokeOp call) {
      // Owner, name, and descriptor travel verbatim from the op: the
      // whitelist in verify() already admitted the exact triple, so
      // this only converts the wire text to API symbols, choosing no
      // semantics.
      ClassDesc owner = binaryName(call.owner(), "invoke.owner");
      MethodTypeDesc type;
      try {
        type = MethodTypeDesc.ofDescriptor(call.descriptor());
      } catch (RuntimeException e) {
        throw new FinishedRefused(
            "replay bad method descriptor `" + call.descriptor() + "`");
      }
      switch (call.op()) {
        case "invokespecial" -> cb.invokespecial(owner, call.name(), type);
        case "invokestatic" -> cb.invokestatic(owner, call.name(), type);
        case "invokevirtual" -> cb.invokevirtual(owner, call.name(), type);
        default -> throw new FinishedRefused("replay unknown call " + call.op());
      }
    } else if (op instanceof IAddOp) {
      cb.iadd();
    } else if (op instanceof I2LOp) {
      cb.i2l();
    } else if (op instanceof LMulOp) {
      cb.lmul();
    } else if (op instanceof LAddOp) {
      cb.ladd();
    } else if (op instanceof LSubOp) {
      cb.lsub();
    } else if (op instanceof LCmpOp) {
      cb.lcmp();
    } else if (op instanceof LAndOp) {
      cb.land();
    } else if (op instanceof LOrOp) {
      cb.lor();
    } else if (op instanceof LXorOp) {
      cb.lxor();
    } else if (op instanceof LShlOp) {
      cb.lshl();
    } else if (op instanceof LShrOp) {
      cb.lshr();
    } else if (op instanceof LUshrOp) {
      cb.lushr();
    } else if (op instanceof L2IOp) {
      cb.l2i();
    } else if (op instanceof FAddOp) {
      cb.fadd();
    } else if (op instanceof DAddOp) {
      cb.dadd();
    } else if (op instanceof FMulOp) {
      cb.fmul();
    } else if (op instanceof DMulOp) {
      cb.dmul();
    } else if (op instanceof FDivOp) {
      cb.fdiv();
    } else if (op instanceof DDivOp) {
      cb.ddiv();
    } else if (op instanceof F2DOp) {
      cb.f2d();
    } else if (op instanceof D2FOp) {
      cb.d2f();
    } else if (op instanceof FCmpGOp) {
      cb.fcmpg();
    } else if (op instanceof FCmpLOp) {
      cb.fcmpl();
    } else if (op instanceof DCmpGOp) {
      cb.dcmpg();
    } else if (op instanceof DCmpLOp) {
      cb.dcmpl();
    } else if (op instanceof IReturnOp) {
      cb.ireturn();
    } else if (op instanceof AReturnOp) {
      cb.areturn();
    } else if (op instanceof ReturnOp) {
      cb.return_();
    } else {
      throw new FinishedRefused("replay unknown op shape");
    }
  }

  /**
   * Converts a wire class name to an API symbol. RTS names arrive in
   * binary (dotted) form while method owners arrive in internal
   * (slash) form; the single mechanical slash-to-dot mapping covers
   * both, exactly as the scalar plan replay does.
   */
  private static ClassDesc binaryName(String text, String what) {
    try {
      return ClassDesc.of(text.replace('/', '.'));
    } catch (RuntimeException e) {
      throw new FinishedRefused("replay bad class name at " + what);
    }
  }

  /** Parses a wire field descriptor verbatim; malformed text refuses. */
  private static ClassDesc fieldType(String descriptor) {
    try {
      return ClassDesc.ofDescriptor(descriptor);
    } catch (RuntimeException e) {
      throw new FinishedRefused(
          "replay bad field descriptor `" + descriptor + "`");
    }
  }

  // ---- verification: the method-local rules of validateFinishedMethod ----

  /**
   * The frozen Fiber fields the writer may touch: the word bank, the
   * reference bank, the dispatch target, and the mask for READ ONLY.
   * The mask admits {@code getfield} exactly; {@code putfield} to the
   * mask refuses explicitly in {@link #checkField}.
   */
  private static final List<String[]> FIBER_FIELDS = List.of(
      new String[] {"ghcjvm.rts.Fiber", "w", "[J"},
      new String[] {"ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"},
      new String[] {"ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;"},
      new String[] {"ghcjvm.rts.Fiber", "mask", "I"});

  /**
   * Note [Pap.ofN for sat capture]: {@code ghcjvm.rts.Pap} is
   * {@code public abstract sealed} (Wave 26A), so {@code new Pap} /
   * {@code Pap.<init>} verify but throw {@code InstantiationError} at
   * run time. The cloning capture is the static factory {@code
   * Pap.ofN(Info desc, Info fun, long[] words, Object[] refs, byte[]
   * argReps, int arityLeft)}, the exact successor of the retired public
   * constructor. The empty capture stays on {@code Pap.ofFunction}.
   * Replay admits {@code ofN} and refuses any raw {@code new Pap}.
   */
  private static final String[] PAP_OF_N = {"ghcjvm.rts.Pap", "ofN",
      "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;"};
  /**
   * The admitted static calls: constructor allocation charge, PAP
   * construction, generic Apply status transfers, ApplyFrame
   * constructors, each with the exact runtime triple, plus the pure-body slice: the
   * fixed JDK calls the pure adapter may emit ({@code Long.reverse},
   * unsigned {@code divideUnsigned}/{@code remainderUnsigned}, the four
   * FP bitcasts, {@code Math.sqrt}), each verified against the JDK
   * signature it names, plus the ByteArray lifecycle family triples
   * the native lifecycle lowering emits. No other static target admits.
   */
  private static final List<String[]> ADMITTED_STATICS = List.of(
      new String[] {"ghcjvm.rts.AllocationCharge", "chargeAfterSuccess",
          "(Lghcjvm/rts/Fiber;J)V"},
      new String[] {"ghcjvm.rts.HeapClosureOps", "constructorSizeWords",
          "(Lghcjvm/rts/Info;)I"},
      // Additive case-unpack slice: the exact shape-agnostic field
      // readers the case lowering emits to unpack data constructors
      // without naming a shape class, verified against
      // HeapClosureOps.refField ((Object,int)->Object) and
      // HeapClosureOps.wordField ((Object,int)->long). Both are pure
      // reads: no fiber, no allocation, no Haskell-visible effect;
      // out-of-shape indexes fault in the RTS with a named REFUSED
      // diagnostic. Note [Heap closure field unpacking]: no other
      // HeapClosureOps entry admits here, and wrong descriptors
      // refuse at the exact-triple gate below.
      new String[] {"ghcjvm.rts.HeapClosureOps", "refField",
          "(Ljava/lang/Object;I)Ljava/lang/Object;"},
      new String[] {"ghcjvm.rts.HeapClosureOps", "wordField",
          "(Ljava/lang/Object;I)J"},
      new String[] {"ghcjvm.rts.Pap", "ofFunction",
          "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"},
      // Sat-capture scheduling slice: the heap Pap descriptor factory
      // the sat capture calls on the owned action FUNCTION row name to
      // form the PAP-kind descriptor Info. The descriptor Info is a heap
      // object only, never an executable row; no other Pap static admits
      // and wrong descriptors refuse at the exact-triple gate below.
      new String[] {"ghcjvm.rts.Pap", "descriptor",
          "(Ljava/lang/String;)Lghcjvm/rts/Info;"},
      // Note [Pap.ofN for sat capture]: Pap is abstract sealed; the
      // cloning capture is this static factory, never `new Pap`.
      PAP_OF_N,
      new String[] {"ghcjvm.rts.Apply", "applyRef",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"},
      new String[] {"ghcjvm.rts.Apply", "applyWord",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"},
      new String[] {"ghcjvm.rts.Apply", "applyVoid",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"},
      new String[] {"ghcjvm.rts.RaiseOps", "raise",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"},
      new String[] {"ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"},
      new String[] {"ghcjvm.rts.ApplyFrame", "word", "()Lghcjvm/rts/Info;"},
      new String[] {"ghcjvm.rts.ApplyFrame", "voidFrame", "()Lghcjvm/rts/Info;"},
      new String[] {"java.lang.Long", "reverse", "(J)J"},
      new String[] {"java.lang.Long", "divideUnsigned", "(JJ)J"},
      new String[] {"java.lang.Long", "remainderUnsigned", "(JJ)J"},
      new String[] {"java.lang.Float", "intBitsToFloat", "(I)F"},
      new String[] {"java.lang.Float", "floatToRawIntBits", "(F)I"},
      new String[] {"java.lang.Double", "longBitsToDouble", "(J)D"},
      new String[] {"java.lang.Double", "doubleToRawLongBits", "(D)J"},
      new String[] {"java.lang.Math", "sqrt", "(D)D"},
      new String[] {"java.lang.Math", "fma", "(FFF)F"},
      new String[] {"java.lang.Math", "fma", "(DDD)D"},
      // ByteArray lifecycle family: the exact runtime triples the
      // native lifecycle lowering emits, each verified against the
      // runtime signature it names. Allocation debits once after a
      // successful allocation; touch is a reachability fence.
      new String[] {"ghcjvm.rts.AllocationCharge", "newAlignedPinnedByteArrayCharged",
          "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/ByteArray;"},
      new String[] {"ghcjvm.rts.ByteArrayOps", "writeWord8", "(Ljava/lang/Object;JJ)V"},
      new String[] {"ghcjvm.rts.ByteArrayOps", "copy",
          "(Ljava/lang/Object;JLjava/lang/Object;JJ)V"},
      new String[] {"ghcjvm.rts.ByteArrayOps", "freeze", "(Ljava/lang/Object;)Lghcjvm/rts/ByteArray;"},
      new String[] {"ghcjvm.rts.ByteArrayOps", "indexWord8", "(Ljava/lang/Object;J)J"},
      new String[] {"ghcjvm.rts.ByteArrayOps", "resize", "(Ljava/lang/Object;J)Lghcjvm/rts/ByteArray;"},
      new String[] {"ghcjvm.rts.ByteArrayOps", "sizeof", "(Ljava/lang/Object;)J"},
      new String[] {"ghcjvm.rts.Thunk", "touch", "(Ljava/lang/Object;)V"},
      // Additive small-capture thunk factories: the exact dynamic-thunk
      // factories the lexical lowering emits for zero/one-capture thunks.
      // Each shares the empty lane through constructor canonicalization;
      // no other Thunk entry admits here.
      new String[] {"ghcjvm.rts.Thunk", "ofRef1",
          "(Lghcjvm/rts/Info;Ljava/lang/Object;)Lghcjvm/rts/Thunk;"},
      new String[] {"ghcjvm.rts.Thunk", "ofWord1",
          "(Lghcjvm/rts/Info;J)Lghcjvm/rts/Thunk;"},
      new String[] {"ghcjvm.rts.Thunk", "ofWord1Ref1",
          "(Lghcjvm/rts/Info;JLjava/lang/Object;)Lghcjvm/rts/Thunk;"},
      // MVar/fork writer admission: the exact ForkOps.fork static
      // triple the fork emitter targets. Nothing else on ForkOps
      // admits (forkOn stays refused).
      new String[] {"ghcjvm.rts.ForkOps", "fork",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;"},
      // Scheduling-resume installs: the exact frame triples the MVar
      // emitter installs into Fiber.next before parking. Take/read use
      // ContinueResume, put uses MVarPutResume; each is admitted only
      // inside its own transfer window below. Nothing else new.
      new String[] {"ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;"},
      new String[] {"ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;"},
      // Additive catch# scheduling slice: the exact compiled-handler
      // install, verified against CatchFrame.pushCompiled (CURRENT
      // mask, handler closure, trampoline; atomic 1W3R reserve
      // inside). Provenance of the mask operand is pinned separately
      // by checkCatchInstallWindows; no other CatchFrame entry admits.
      new String[] {"ghcjvm.rts.CatchFrame", "pushCompiled",
          "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"},
      // Additive STM worker slice: the exact transaction effect and retry
      // signal the STM terminal lowerings emit, verified against
      // Stm.writeTVar (deferred write into Fiber.currentTxn, faults
      // outside atomically#) and Stm.retry (marks the txn and raises
      // HsException.STM_RETRY). No other Stm entry admits here; the
      // remaining dispatch frames (AtomicallyFrame/CatchStmFrame
      // pushes, Stm.newTVar/Stm.readTVarIO) ride the owed application
      // lanes, not this list.
      new String[] {"ghcjvm.rts.Stm", "writeTVar",
          "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"},
      new String[] {"ghcjvm.rts.Stm", "retry", "(Lghcjvm/rts/Fiber;)I"},
      // Additive STM application slice: the exact dispatch-frame
      // install and action entry the direct catchRetry# and catchSTM#
      // application lowerings emit, verified against
      // CatchRetryFrame.push (atomic 2W4R reserve, begins the left
      // child), CatchStmFrame.push (atomic 1W4R reserve, same
      // two-object window) and Stm.enterNullaryAction (void-step
      // entry of the action Pap through Apply.applyVoid). The closed
      // bool-push role in checkFrameDiscipline pins the exact window;
      // no other frame or nesting entry admits here.
      new String[] {"ghcjvm.rts.CatchRetryFrame", "push",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"},
      new String[] {"ghcjvm.rts.CatchStmFrame", "push",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"},
      new String[] {"ghcjvm.rts.Stm", "enterNullaryAction",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"},
      // Additive STM effects slice: the exact dispatch-frame install
      // and building-block calls the implemented atomically#/
      // newTVar#/readTVarIO# lowerings emit. The closed bool-push role
      // pins the exact atomically window; no other frame or nesting
      // entry admits here.
      new String[] {"ghcjvm.rts.AtomicallyFrame", "push",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z"},
      new String[] {"ghcjvm.rts.Stm", "newTVar",
          "(Ljava/lang/Object;)Lghcjvm/rts/TVar;"},
      new String[] {"ghcjvm.rts.Stm", "readTVarIO",
          "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"},
      // Additive Main print slice: the exact captured-array prefix copies
      // the lazy print-finale lowering emits at every captured-closure
      // allocation site, verified against HeapClosureOps.captureWords
      // (([JI)[J) and HeapClosureOps.captureRefs
      // (([Ljava/lang/Object;I)[Ljava/lang/Object;). Only the exact
      // captured-thunk window below may carry these calls; no other
      // static target admits here.
      new String[] {"ghcjvm.rts.HeapClosureOps", "captureWords",
          "([JI)[J"},
      new String[] {"ghcjvm.rts.HeapClosureOps", "captureRefs",
          "([Ljava/lang/Object;I)[Ljava/lang/Object;"},
      // Parked-input scheduling slice: the ThreadOps.status atomic
      // snapshot plus the FdWaitOps/FdWrite/ErrorBelchOps synchronous
      // legs. No other ThreadOps entry admits.
      new String[] {"ghcjvm.rts.ThreadOps", "status",
          "(Lghcjvm/rts/ThreadId;)[I"},
      new String[] {"ghcjvm.rts.FdWaitOps", "waitRead",
          "(Lghcjvm/rts/Fiber;J)I"},
      new String[] {"ghcjvm.rts.FdWrite", "write",
          "(JLjava/lang/Object;J)J"},
      new String[] {"ghcjvm.rts.ErrorBelchOps", "errorBelch2",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"},
      // Additive debug-trace slice: the exact trace-message leg the
      // debugBelch2 lowering emits (same descriptor as errorBelch2).
      // No other ErrorBelchOps entry admits.
      new String[] {"ghcjvm.rts.ErrorBelchOps", "debugBelch2",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"});

  /**
   * Scaffold-owned module tables, read exactly as the current Codegen
   * emits: imported Infos, static values and constructor Infos in manifest
   * order. The collection writer independently bounds each constructor read
   * against its validated constructor-identity context. Reads
   * of any other module field refuse; writes to generated tables
   * refuse.
   */
  private static final List<String[]> ADMITTED_MODULE_FIELDS = List.of(
      new String[] {"imports", "[Lghcjvm/rts/Info;"},
      new String[] {"cons", "[Lghcjvm/rts/Info;"},
      new String[] {"statics", "[Ljava/lang/Object;"});

  /**
   * The admitted Java frame/register calls on {@code ghcjvm.rts.Fiber},
   * each with the exact triple. Operands arrive via preceding stack ops; replay emits
   * only the consuming invoke, verbatim per the PlanFrame111 precedent.
   * The current-segment reserve shares the reserve window but cannot spill
   * the saved resume frame. The result-bank clear joins with its exact
   * triple for the stale-bank live-extent between saved pushes and the
   * admitted transfer window. No other virtual target admits.
   */
  private static final List<String[]> ADMITTED_VIRTUAL = List.of(
      new String[] {"ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"},
      new String[] {"ghcjvm.rts.Fiber", "reserve", "(II)Z"},
      new String[] {"ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"},
      new String[] {"ghcjvm.rts.Fiber", "reserveFailed", "()I"},
      new String[] {"ghcjvm.rts.Fiber", "pushW", "(J)V"},
      new String[] {"ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"},
      new String[] {"ghcjvm.rts.Fiber", "takeR", "(I)Ljava/lang/Object;"},
      new String[] {"ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"},
      new String[] {"ghcjvm.rts.Fiber", "popW", "()J"},
      // MVar/fork writer admission: the exact blocking put/take
      // triples the MVar emitter targets. Nothing else on MVar
      // admits (read/tryPut/tryTake/tryRead stay refused).
      new String[] {"ghcjvm.rts.MVar", "put", "(Lghcjvm/rts/Fiber;)I"},
      new String[] {"ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)I"},
      // Scheduling-spine bank live-extent: the pure stale-bank clear
      // between the saved pushes and the admitted transfer window
      // (never inside it). The generic invoke row carries it; no new
      // op shape joins the vocabulary.
      new String[] {"ghcjvm.rts.Fiber", "clearResultBank", "()V"});

  /**
   * Verifies every method-local contract rule: gate shapes, label
   * discipline, slot bounds, info agreement, and the
   * runtime-reference whitelist. The binding-against-tables join
   * (provided binding plus recorded-label agreement) needs the module
   * envelope tables and is enforced by the module assembler, which
   * owns those tables. The Pap operand check needs the validated
   * module context: the full supplied native methods whose info
   * declarations the call's actual loaded index resolves against.
   *
   * @param method the decoded method to verify
   * @param moduleMethods the full supplied native methods carrying the
   *     module info declarations
   */
  public static void verify(FinishedMethod method, List<FinishedMethod> moduleMethods) {
    verify(method, moduleMethods, List.of());
  }

  public static void verify(FinishedMethod method, List<FinishedMethod> moduleMethods,
      List<PrivateInfoContext> privateInfos) {
    verify(method, moduleMethods, privateInfos, List.of(), List.of(), List.of());
  }

  /** Lexical verification overload without constructor layouts; ConN remains refused here. */
  public static void verify(FinishedMethod method, List<FinishedMethod> moduleMethods,
      List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals) {
    verify(method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals, List.of());
  }

  /** Verifies one method in an explicitly typed lexical-info and body-literal module context. */
  public static void verify(FinishedMethod method, List<FinishedMethod> moduleMethods,
      List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts) {
    verify(method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, List.of());
  }

  /** Verifies methods in a source-owned algebraic Info context. */
  public static void verify(FinishedMethod method, List<FinishedMethod> moduleMethods,
      List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos) {
    verify(method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, algebraicInfos, List.of());
  }

  /**
   * Verifies methods with the declared local-function rows carried from the module
   * join. Local rows coexist with lexical rows only, never with private or algebraic
   * rows; the recorded module entry stays normative throughout. An empty local list
   * behaves exactly like the seven-argument verification.
   */
  public static void verify(FinishedMethod method, List<FinishedMethod> moduleMethods,
      List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
      List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos) {
    verifyInternal(method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, algebraicInfos, localFunctionInfos, null, List.of());
  }

  /**
   * Shared verification body: the terminal {@link #verify} lane passes no
   * scope, so the saved-pop branch keeps the legacy one-REF refusal; the
   * spine-scoped lanes pass their resolved match, which exempts exactly
   * that method from the generic lane because the scoped prologue check
   * owns the multi-pop validation. The scope travels as an explicit
   * parameter only: never a global, never inferred from names.
   */
  private static void verifyInternal(FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      SpineMethodScope matchedScope,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    if (method == null || moduleMethods == null || privateInfos == null) {
      throw new FinishedRefused("verify needs a method and module methods");
    }
    if (lexicalInfos == null || bodyLiterals == null || constructorLayouts == null
        || algebraicInfos == null || localFunctionInfos == null
        || capturedThunkInfos == null) {
      throw new FinishedRefused("verify needs nonnull lexical module contexts");
    }
    boolean lexical = !lexicalInfos.isEmpty();
    boolean algebraic = !algebraicInfos.isEmpty();
    boolean algebraicOwnerMethod = algebraic && algebraicInfos.stream()
        .anyMatch(info -> info.owner().equals(method.binding()));
    if (!lexical && !bodyLiterals.isEmpty()) {
      throw new FinishedRefused("body literal pool requires lexical-info contexts");
    }
    if ((lexical || algebraic) && !privateInfos.isEmpty()
        || lexical && algebraic) {
      throw new FinishedRefused("private, lexical, and algebraic info contexts are mutually exclusive");
    }
    if (!localFunctionInfos.isEmpty()
        && (!privateInfos.isEmpty() || !algebraicInfos.isEmpty())) {
      throw new FinishedRefused(
          "local-function rows coexist with lexical rows only, not private or algebraic rows");
    }
    if (lexical) LexicalFinishedChecks.verifyModule(
        moduleMethods, lexicalInfos, bodyLiterals, constructorLayouts, localFunctionInfos);
    if (algebraic) AlgebraicFinishedChecks.verifyModule(moduleMethods, algebraicInfos, constructorLayouts);
    String ctx = "method(" + method.owner() + "." + method.name() + ")";
    if (!isMethodOwner(method.owner())) {
      throw new FinishedRefused(
          "method.owner is not hs/<unit>/<module slash> at " + ctx);
    }
    if (!isMethodName(method.name())) {
      throw new FinishedRefused("method.name is not b<label> at " + ctx);
    }
    if (!DESCRIPTOR.equals(method.descriptor())) {
      throw new FinishedRefused(
          "method.descriptor is not (Lghcjvm/rts/Fiber;)I at " + ctx);
    }
    checkHexHash(ctx, "method.doc_sha256", method.docHash());
    checkHexHash(ctx, "method.source_sha256", method.srcHash());
    if (method.maxLocals() < 2) {
      throw new FinishedRefused("method.max_locals below receiver+fiber at " + ctx);
    }
    List<String> labels = new ArrayList<>();
    for (Op op : method.code()) {
      if (op instanceof LabelOp label) {
        labels.add(label.name());
      }
    }
    if (labels.stream().distinct().count() != labels.size()) {
      throw new FinishedRefused("duplicate label at " + ctx);
    }
    for (Op op : method.code()) {
      if (op instanceof GotoOp go && !labels.contains(go.target())) {
        throw new FinishedRefused(
            "branch to undefined label at " + ctx + ": " + go.target());
      }
      if (op instanceof IfNeOp branch && !labels.contains(branch.target())) {
        throw new FinishedRefused(
            "branch to undefined label at " + ctx + ": " + branch.target());
      }
      if (op instanceof IfEqOp branch && !labels.contains(branch.target())) {
        throw new FinishedRefused(
            "branch to undefined label at " + ctx + ": " + branch.target());
      }
      if (op instanceof IfLtOp branch && !labels.contains(branch.target())) {
        throw new FinishedRefused(
            "branch to undefined label at " + ctx + ": " + branch.target());
      }
    }
    if (method.code().isEmpty()) {
      throw new FinishedRefused("method without code at " + ctx);
    }
    List<Integer> indices = new ArrayList<>();
    for (MethodInfo info : method.infos()) {
      indices.add(info.index());
    }
    if (indices.stream().distinct().count() != indices.size()) {
      throw new FinishedRefused("duplicate info index at " + ctx);
    }
    for (MethodInfo info : method.infos()) {
      checkInfo(ctx, info);
    }
    for (Op op : method.code()) {
      boolean contextual = lexical && LexicalFinishedChecks.isContextualOp(method, op)
          || algebraic && AlgebraicFinishedChecks.isContextualOp(method, algebraicInfos, op);
      if (!contextual) {
        checkOp(ctx, method.owner(), method.maxLocals(), op);
      }
    }
    checkTableWindows(ctx, method.owner(), method.code());
    checkConstructorTagWindows(ctx, method.code());
    checkTVarCastWindows(ctx, method.owner(), method.maxLocals(), method.code());
    checkThreadIdCastWindows(ctx, method.code());
    checkIntArrayCastWindows(ctx, method.code());
    checkR2ReadWindows(ctx, method.maxLocals(), method.code());
    checkW1ReadWindows(ctx, method.maxLocals(), method.code());
    if (lexical || algebraicOwnerMethod) {
      // The lexical validator checks source-sized mixed saved REF/word pop prefixes.
    } else if (matchedScope != null) {
      // The matching source-owned scope owns this method's multi-pop resume
      // prologue: the scoped check below validates it, so the generic
      // one-REF lane stays out for exactly this method.
    } else {
      checkSavedRefPopWindows(ctx, method.owner(), method.maxLocals(), method.infos(), method.code());
    }
    checkApplyStatusWindows(ctx, method.owner(), method.maxLocals(), moduleMethods, method.code());
    checkRaiseStatusWindows(ctx, method.code());
    checkApplyFrameWindows(ctx, method.code());
    checkTakeRWindows(ctx, method.maxLocals(), method.code());
    checkR1ReadWindows(ctx, method.maxLocals(), method.code());
    if (matchedScope != null) {
      // The scope-declared incoming projection already passed the exact
      // scoped prologue; exempt exactly its Con$R1 casts from the generic
      // enter window so scoped resumes pass while stray projections still
      // refuse there.
      checkMVarEnterWindows(ctx, method.maxLocals(), method.code(),
          scopedMVarCastPositions(matchedScope, method.code()));
    } else {
      // See Note [MVar enter attempts keep their exact window]: validated
      // single-reference field reads skip the generic enter window exactly
      // like scope-declared incoming projections do, but a read carrying
      // the enter stage prefix is an enter attempt, never a standalone
      // projection, so only non-attempt reads are exempt and everything
      // else keeps the exact generic refusal.
      Set<Integer> reads = r1ReadCastPositions(method.maxLocals(), method.code());
      Set<Integer> exempt = new java.util.HashSet<>(reads);
      exempt.removeIf(pos -> hasMVarEnterStagePrefix(method.code(), pos));
      checkMVarEnterWindows(ctx, method.maxLocals(), method.code(),
          Set.copyOf(exempt));
    }
    checkMVarAllocWindows(ctx, method.maxLocals(), method.code());
    checkMVarTransferWindows(ctx, method.maxLocals(), method.code());
    checkForkWindows(ctx, method.maxLocals(), method.code());
    checkCatchInstallWindows(ctx, method.code());
    checkModuleUnique(ctx, moduleMethods);
    checkPapOperand(ctx, method.owner(), moduleMethods, method.code());
    checkFrameDiscipline(ctx, method.owner(), method.maxLocals(), method.code());
    // Frame-map sibling of the wide-slot bound, ordered after the
    // specific window gates so their pinned messages keep firing first:
    // individually in-bounds accesses that overlap on the frame fail
    // closed here, before the Class-File API or the HotSpot verifier
    // ever sees them. See Note [Wide locals occupy two slots].
    checkLocalFrameOverlap(ctx, method.code());
    if (lexical || algebraicOwnerMethod) {
      // Allocation, capture-copy and pool-read windows are source-bound as one strict profile.
    } else if (isCapturedThunkMethod(method)) {
      checkCaptureThunkWindows(ctx, method, moduleMethods, privateInfos, capturedThunkInfos);
    } else {
      checkPrivateThunkWindows(ctx, method, moduleMethods, privateInfos);
    }
  }

  /**
   * Verifies a method with caller-supplied scheduling-spine scopes: the
   * scope resolves first, then the generic rules run with the match
   * threaded into the saved-pop branch, then the exact straight-line
   * resume prologue checks against the one matching scope. Zero matches
   * keep the legacy one-REF saved-pop refusal; more than one match
   * refuses as ambiguous. Scopes are never inferred: only an explicit
   * source-owned match selects the multi-pop protocol.
   */
  public static void verifyWithSpineScopes(FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<SpineMethodScope> spineScopes) {
    verifyWithSpineInternal(method, moduleMethods, List.of(), List.of(), List.of(),
        List.of(), List.of(), List.of(), spineScopes, List.of());
  }

  /**
   * Full-context spine verification: the declared module contexts plus
   * the caller-supplied spine scopes. An empty scope list behaves
   * exactly like {@link #verify}, including the legacy one-REF
   * saved-pop refusal.
   */
  public static void verifyWithSpineScopes(FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<SpineMethodScope> spineScopes) {
    verifyWithSpineInternal(method, moduleMethods, privateInfos, lexicalInfos,
        bodyLiterals, constructorLayouts, algebraicInfos, localFunctionInfos,
        spineScopes, List.of());
  }

  /**
   * Full-context spine verification carrying the source-proven captured
   * rows: captured members validate through the same capture-geometry
   * gates as legacy private rows. An empty captured list behaves exactly
   * like {@link #verify}, including the legacy one-REF saved-pop refusal.
   */
  public static void verifyWithSpineScopes(FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    verifyWithSpineInternal(method, moduleMethods, privateInfos, lexicalInfos,
        bodyLiterals, constructorLayouts, algebraicInfos, localFunctionInfos,
        spineScopes, capturedThunkInfos);
  }

  /**
   * Shared scoped-verification body: resolves the one matching scope,
   * threads it through verification so the saved-pop branch exempts
   * exactly the matched method from the generic one-REF lane, then runs
   * the scoped prologue check. Replay lanes share this body so scoped
   * replay verifies through the same context instead of falling back
   * through the generic lane or bypassing validation.
   */
  private static SpineMethodScope verifyWithSpineInternal(FinishedMethod method,
      List<FinishedMethod> moduleMethods, List<PrivateInfoContext> privateInfos,
      List<LexicalInfoContext> lexicalInfos, List<BodyLiteralContext> bodyLiterals,
      List<ConstructorLayoutContext> constructorLayouts,
      List<AlgebraicInfoContext> algebraicInfos,
      List<LocalFunctionInfoContext> localFunctionInfos,
      List<SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    SpineMethodScope matched = resolveSpineScope(method, spineScopes);
    verifyInternal(method, moduleMethods, privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts, algebraicInfos, localFunctionInfos, matched, capturedThunkInfos);
    if (matched != null) {
      checkSpineScope(
          "method(" + method.owner() + "." + method.name() + ")", method, matched);
    }
    return matched;
  }

  /**
   * Positions of scheduling-spine private methods: methods whose owner
   * carries scopes but whose info matches no scope, excluding the
   * unique smallest-index method of that owner (the entry, which keeps
   * the smallest label by the single-allocator placement). Resume
   * methods match their scope and stay on the public return-point path;
   * sat-action and trampoline FUNCTION rows would otherwise collide
   * with the entry under the manifest's one-entry-per-key rule.
   */
  public static Set<Integer> spinePrivatePositions(
      List<SpineMethodScope> scopes, List<FinishedMethod> methods) {
    if (scopes.isEmpty()) {
      return Set.of();
    }
    Set<String> scopedOwners = new java.util.HashSet<>();
    for (SpineMethodScope scope : scopes) {
      scopedOwners.add(scope.owner());
    }
    Map<String, Integer> minIndex = new java.util.HashMap<>();
    for (FinishedMethod method : methods) {
      String owner = bindingId(method.binding());
      if (!scopedOwners.contains(owner)) {
        continue;
      }
      for (MethodInfo info : method.infos()) {
        minIndex.merge(owner, info.index(), Math::min);
      }
    }
    Set<Integer> out = new java.util.HashSet<>();
    for (int i = 0; i < methods.size(); i++) {
      FinishedMethod method = methods.get(i);
      String owner = bindingId(method.binding());
      if (!scopedOwners.contains(owner)) {
        continue;
      }
      if (resolveSpineScope(method, scopes) != null) {
        continue;
      }
      boolean isEntry = false;
      for (MethodInfo info : method.infos()) {
        if (minIndex.containsKey(owner) && info.index() == minIndex.get(owner)) {
          isEntry = true;
          break;
        }
      }
      if (!isEntry) {
        out.add(i);
      }
    }
    return Set.copyOf(out);
  }

  /**
   * Scheduling collection seam: resolves the one source scope for a
   * scheduling resume method, reusing the exact opaque owner/entry match
   * (duplicate keys refuse, ambiguity refuses, zero matches return null).
   * The writer calls this only for methods of a scope-selected scheduling
   * group; per-method scope verification still runs independently.
   */
  public static SpineMethodScope resolveSchedulingScope(FinishedMethod method,
      List<SpineMethodScope> spineScopes) {
    return resolveSpineScope(method, spineScopes);
  }

  /**
   * Module-collection gate: every declared scheduling scope joins exactly
   * one existing physical method by opaque owner/entry match, before any
   * group classification. An unused scope (declared owner or entry with no
   * physical method, e.g. an invented owner) refuses here, so it can
   * neither select a group nor hide methods as private; ambiguous joins
   * refuse as well. Exact per-method scope coverage is still enforced by
   * the group check and the per-method verifier downstream.
   */
  public static void checkSchedulingScopesJoined(
      List<FinishedMethod> methods, List<SpineMethodScope> spineScopes) {
    for (SpineMethodScope scope : spineScopes) {
      List<FinishedMethod> joined = new ArrayList<>();
      for (FinishedMethod method : methods) {
        if (method.infos().size() != 1) {
          continue;
        }
        if (bindingId(method.binding()).equals(scope.owner())
            && infoDescriptor(method.infos().get(0)).equals(scope.entryInfo())) {
          joined.add(method);
        }
      }
      if (joined.isEmpty()) {
        throw new FinishedRefused(
            "scheduling scope has no physical method for " + scope.owner());
      }
      if (joined.size() > 1) {
        throw new FinishedRefused(
            "scheduling scope is ambiguous for " + scope.owner());
      }
    }
  }

  /**
   * Resolves the one scope owned by the method's binding and entry info:
   * the owner string and the entry descriptor must both match by opaque
   * equality. Duplicate (owner, entry) keys refuse before matching;
   * zero matches return null; more than one match refuses as ambiguous.
   * Nothing is inferred from method, generic, or family names.
   */
  private static SpineMethodScope resolveSpineScope(
      FinishedMethod method, List<SpineMethodScope> spineScopes) {
    if (method == null || spineScopes == null) {
      throw new FinishedRefused("spine verification needs a method and scopes");
    }
    String ctx = "method(" + method.owner() + "." + method.name() + ")";
    String id = bindingId(method.binding());
    Set<String> keys = new java.util.HashSet<>();
    for (SpineMethodScope scope : spineScopes) {
      if (scope == null) {
        throw new FinishedRefused("null spine scope at " + ctx);
      }
      if (!keys.add(scope.owner() + ";" + scope.entryInfo())) {
        throw new FinishedRefused("duplicate scheduling spine scope at " + ctx);
      }
    }
    List<SpineMethodScope> matches = new ArrayList<>();
    for (SpineMethodScope scope : spineScopes) {
      if (!scope.owner().equals(id)) {
        continue;
      }
      for (MethodInfo info : method.infos()) {
        if (scope.entryInfo().equals(infoDescriptor(info))) {
          matches.add(scope);
          break;
        }
      }
    }
    if (matches.isEmpty()) {
      return null;
    }
    if (matches.size() != 1) {
      throw new FinishedRefused("ambiguous spine scope at " + ctx);
    }
    return matches.get(0);
  }



  /**
   * Spine resume prologue against its caller-supplied scope: the method
   * opens on the Fiber bank bind or the stable reserve, then carries
   * exactly one incoming bind sextuple abutting the info pop, exactly
   * the scope-declared payload pop triples, and one restore per payload
   * back to its bank slot. Positions are exact, so no allocation, call,
   * or safe point can sit inside by construction.
   */
  private static void checkSpineScope(
      String ctx, FinishedMethod method, SpineMethodScope scope) {
    int maxLocals = method.maxLocals();
    List<Op> code = method.code();
    int saved = scope.savedR();
    List<Integer> payload = scope.savedRLocals();
    if (payload.size() != saved) {
      throw new FinishedRefused(
          "scheduling spine saved count disagrees with its payload vector at " + ctx);
    }
    List<Integer> incomingSlots = new ArrayList<>();
    for (IncomingBinding binding : scope.incomingBindings()) {
      incomingSlots.add(binding.slot());
    }
    List<Integer> declared = new ArrayList<>(payload);
    declared.addAll(incomingSlots);
    if (new java.util.HashSet<>(declared).size() != declared.size()) {
      throw new FinishedRefused(
          "scheduling spine live locals do not cover the payload bank at " + ctx);
    }
    for (int local : declared) {
      if (!(2 <= local && local < maxLocals)
          || !scope.liveLocals().contains(local)) {
        throw new FinishedRefused(
            "scheduling spine live locals do not cover the payload bank at " + ctx);
      }
    }
    int off = !code.isEmpty() && code.get(0) instanceof LabelOp ? 1 : 0;
    boolean bankOpen = code.size() > off + 1
        && code.get(off).equals(new LoadOp("aload", 1))
        && code.get(off + 1).equals(new FieldOp("getfield",
            "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"));
    boolean reserveOpen = code.size() > off + 3
        && code.get(off).equals(new LoadOp("aload", 1))
        && code.get(off + 3).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"));
    InvokeOp popTriple = new InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
    boolean popOpen = scope.incomingBindings().isEmpty()
        && code.size() > off + 2
        && code.get(off).equals(new LoadOp("aload", 1))
        && code.get(off + 1).equals(popTriple)
        && code.get(off + 2) instanceof PopOp;
    if (!bankOpen && !reserveOpen && !popOpen) {
      throw new FinishedRefused(
          "scheduling spine resume does not open on the bank bind or stable reserve at " + ctx);
    }
    if (method.infos().size() != 1
        || !infoDescriptor(method.infos().get(0)).equals(scope.entryInfo())) {
      throw new FinishedRefused(
          "scheduling spine resume does not carry its scope info at " + ctx);
    }
    MethodInfo info = method.infos().get(0);
    if (info.kind() != InfoKind.RETURN_POINT
        || (info.incomingR() != 0 && info.incomingR() != 1)) {
      throw new FinishedRefused(
          "scheduling spine info is not the single-incoming resume at " + ctx);
    }
    if (info.savedR() != saved) {
      throw new FinishedRefused(
          "scheduling spine scope saved lanes disagree with its info at " + ctx);
    }
    if (info.savedW() != 0) {
      throw new FinishedRefused(
          "scheduling spine scope saved lanes disagree with its info at " + ctx);
    }
    if (info.incomingR() == 0 ? !scope.incomingBindings().isEmpty()
        : scope.incomingBindings().size() > 2) {
      throw new FinishedRefused(
          "scheduling spine incoming bindings disagree with its info at " + ctx);
    }
    List<Integer> popAt = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i).equals(popTriple)) {
        popAt.add(i);
      }
    }
    if (popAt.size() != saved + 1) {
      throw new FinishedRefused(
          "scheduling spine resume does not pop the info plus saved payloads at " + ctx);
    }
    int infoPop = popAt.get(0);
    if (!(infoPop > 0 && infoPop + 1 < code.size()
        && code.get(infoPop - 1).equals(new LoadOp("aload", 1))
        && code.get(infoPop + 1) instanceof PopOp)) {
      throw new FinishedRefused(
          "scheduling spine resume does not begin with its exact Info pop at " + ctx);
    }
    if (off > infoPop - 1) {
      throw new FinishedRefused(
          "scheduling spine resume does not bind the incoming result once at " + ctx);
    }
    int[] endAtOff = matchIncoming(code, scope.incomingBindings(), off);
    int[] endAtPrefix = matchIncoming(code, scope.incomingBindings(), off + 9);
    List<String> parsedKinds;
    List<Integer> parsedSlots;
    if (endAtOff != null && endAtOff[0] == infoPop - 1) {
      parsedKinds = kindsOf(code, scope.incomingBindings(), off);
      parsedSlots = slotsOf(code, scope.incomingBindings(), off);
    } else if (endAtPrefix != null && endAtPrefix[0] == infoPop - 1) {
      checkSpinePrefix(ctx, code, off);
      parsedKinds = kindsOf(code, scope.incomingBindings(), off + 9);
      parsedSlots = slotsOf(code, scope.incomingBindings(), off + 9);
    } else if (endAtOff != null || endAtPrefix != null) {
      throw new FinishedRefused(
          "scheduling spine incoming bind is not adjacent to the info pop at " + ctx);
    } else {
      throw new FinishedRefused(
          "scheduling spine resume does not bind the incoming result once at " + ctx);
    }
    List<String> declaredKinds = new ArrayList<>();
    for (IncomingBinding binding : scope.incomingBindings()) {
      declaredKinds.add(binding.kind());
    }
    if (!parsedKinds.equals(declaredKinds) || !parsedSlots.equals(incomingSlots)) {
      throw new FinishedRefused(
          "scheduling spine incoming result is not in a safe live local at " + ctx);
    }
    for (int slot : incomingSlots) {
      if (!(2 <= slot && slot < maxLocals) || payload.contains(slot)
          || !scope.liveLocals().contains(slot)) {
        throw new FinishedRefused(
            "scheduling spine incoming result is not in a safe live local at " + ctx);
      }
    }
    for (int i = 0; i < saved; i++) {
      int p = infoPop + 3 + 3 * i;
      boolean exact = p + 1 < code.size()
          && code.get(p - 1).equals(new LoadOp("aload", 1))
          && code.get(p).equals(popTriple)
          && code.get(p + 1) instanceof StoreOp stored
              && stored.op().equals("astore") && stored.slot() == payload.get(i);
      if (!exact) {
        throw new FinishedRefused(
            "scheduling spine payload pop is outside its dense window at " + ctx);
      }
    }
  }

  /**
   * Matches the declared incoming bindings at {@code pos}: a REF
   * sextuple or an MVar projection septuple per binding, in order.
   * Returns the end position plus parsed slots, or null on mismatch.
   */
  private static int[] matchIncoming(
      List<Op> code, List<IncomingBinding> bindings, int pos) {
    List<Integer> slots = slotsOf(code, bindings, pos);
    if (slots == null) {
      return null;
    }
    int end = pos;
    for (IncomingBinding binding : bindings) {
      end += binding.kind().equals("mvar") ? 7 : 5;
    }
    return new int[] {end};
  }

  /** Parses the bound slots of the declared bindings at {@code pos}. */
  private static List<Integer> slotsOf(
      List<Op> code, List<IncomingBinding> bindings, int pos) {
    List<Integer> slots = new ArrayList<>();
    int at = pos;
    FieldOp rBank = new FieldOp("getfield",
        "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;");
    for (IncomingBinding binding : bindings) {
      if (binding.kind().equals("mvar")) {
        if (!(at + 6 < code.size()
            && code.get(at).equals(new LoadOp("aload", 1))
            && code.get(at + 1).equals(rBank)
            && code.get(at + 2) instanceof LdcIntOp zero && zero.value() == 0
            && code.get(at + 3).equals(new ArrayOp("aaload"))
            && code.get(at + 4).equals(new CheckCastOp("ghcjvm.rts.Con$R1"))
            && code.get(at + 5).equals(new FieldOp("getfield",
                "ghcjvm.rts.Con$R1", "r0", "Ljava/lang/Object;"))
            && code.get(at + 6) instanceof StoreOp stored
                && stored.op().equals("astore"))) {
          return null;
        }
        slots.add(((StoreOp) code.get(at + 6)).slot());
        at += 7;
      } else {
        if (!(at + 4 < code.size()
            && code.get(at).equals(new LoadOp("aload", 1))
            && code.get(at + 1).equals(rBank)
            && code.get(at + 2) instanceof LdcIntOp zero && zero.value() == 0
            && code.get(at + 3).equals(new ArrayOp("aaload"))
            && code.get(at + 4) instanceof StoreOp stored
                && stored.op().equals("astore"))) {
          return null;
        }
        slots.add(((StoreOp) code.get(at + 4)).slot());
        at += 5;
      }
    }
    return slots;
  }

  /** Parses the bound kinds of the declared bindings at {@code pos}. */
  private static List<String> kindsOf(
      List<Op> code, List<IncomingBinding> bindings, int pos) {
    if (slotsOf(code, bindings, pos) == null) {
      return null;
    }
    List<String> kinds = new ArrayList<>();
    for (IncomingBinding binding : bindings) {
      kinds.add(binding.kind());
    }
    return kinds;
  }

  /**
   * Cast positions of the scope-declared MVar incoming projections at the
   * validated prologue site (after the optional leading label and the
   * optional exact stable reserve prefix). Only casts at the exact bind
   * site the scoped prologue validated are reported: a stray projection
   * elsewhere yields no exemption and still refuses in the generic enter
   * window.
   */
  private static Set<Integer> scopedMVarCastPositions(
      SpineMethodScope scope, List<Op> code) {
    InvokeOp popTriple = new InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
    int infoPop = -1;
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i).equals(popTriple)) {
        infoPop = i;
        break;
      }
    }
    if (infoPop < 0) {
      return Set.of();
    }
    int off = !code.isEmpty() && code.get(0) instanceof LabelOp ? 1 : 0;
    int total = 0;
    for (IncomingBinding binding : scope.incomingBindings()) {
      total += binding.kind().equals("mvar") ? 7 : 5;
    }
    int start;
    if (off + total == infoPop - 1) {
      start = off;
    } else if (off + 9 + total == infoPop - 1) {
      start = off + 9;
    } else {
      return Set.of();
    }
    Set<Integer> out = new java.util.HashSet<>();
    int at = start;
    for (IncomingBinding binding : scope.incomingBindings()) {
      if (binding.kind().equals("mvar")) {
        if (at + 4 >= code.size()
            || !code.get(at + 4).equals(new CheckCastOp("ghcjvm.rts.Con$R1"))) {
          return Set.of();
        }
        out.add(at + 4);
        at += 7;
      } else {
        at += 5;
      }
    }
    return Set.copyOf(out);
  }

  /**
   * Cast positions of the validated single-reference field read window
   * (see {@code checkR1ReadWindows}): a bounded {@code Fiber.r} array load
   * feeding the cast with the exact {@code r0} reference-local store after
   * it. The source-driven resume projection emits exactly this window, so
   * the generic enter window exempts it while stray projections still
   * refuse there.
   */
  private static Set<Integer> r1ReadCastPositions(int maxLocals, List<Op> code) {
    String r1 = "ghcjvm.rts.Con$R1";
    Set<Integer> out = new java.util.HashSet<>();
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof CheckCastOp cast) || !cast.cls().equals(r1)) {
        continue;
      }
      boolean bankElement = i >= 4
          && code.get(i - 4).equals(new LoadOp("aload", 1))
          && code.get(i - 3).equals(new FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          && code.get(i - 2) instanceof LdcIntOp index
          && index.value() >= 0 && index.value() < FIBER_REGISTER_CAPACITY
          && code.get(i - 1).equals(new ArrayOp("aaload"));
      boolean fieldRead = i + 2 < code.size()
          && code.get(i + 1)
              .equals(new FieldOp("getfield", r1, "r0", "Ljava/lang/Object;"))
          && code.get(i + 2) instanceof StoreOp store
          && store.op().equals("astore")
          && store.slot() >= 2 && store.slot() < maxLocals;
      if (bankElement && fieldRead) {
        out.add(i);
      }
    }
    return Set.copyOf(out);
  }

  /**
   * Note [MVar enter attempts keep their exact window]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A validated single-reference {@code Con$R1} read (see
   * {@code checkR1ReadWindows}) is only a standalone source-driven
   * resume projection when it carries no enter staging: the MVar enter
   * window opens with a five-op staged payload publish
   * ({@code aload Fiber}, {@code getfield Fiber.r}, {@code ldc},
   * {@code aload}, {@code aastore}) immediately before the bounded
   * reload the loose read window already validated. Any cast with that
   * skeleton in the nine ops before it is an enter attempt, even when
   * its slots, indices, or terminal status are mutated, so the generic
   * enter gate must validate it exactly instead of exempting it: the
   * loose read window only pins the middle seven ops (reload, cast,
   * unwrap), leaving the stage equality, the publish root, and the
   * {@code RETURN} status unchecked. Matching stays at the opcode and
   * owner skeleton so register and index mutations still count as
   * attempts and refuse in the exact gate; only values the exact gate
   * itself pins are left to it. A bare projection with no stage prefix
   * keeps its exemption and still passes.
   */
  private static boolean hasMVarEnterStagePrefix(List<Op> code, int castAt) {
    if (castAt < 9) {
      return false;
    }
    FieldOp fiberR = new FieldOp("getfield",
        "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;");
    return code.get(castAt - 9).equals(new LoadOp("aload", 1))
        && code.get(castAt - 8).equals(fiberR)
        && code.get(castAt - 7) instanceof LdcIntOp
        && code.get(castAt - 6) instanceof LoadOp stage
        && stage.op().equals("aload")
        && code.get(castAt - 5).equals(new ArrayOp("aastore"))
        && code.get(castAt - 4).equals(new LoadOp("aload", 1))
        && code.get(castAt - 3).equals(fiberR)
        && code.get(castAt - 2) instanceof LdcIntOp
        && code.get(castAt - 1).equals(new ArrayOp("aaload"));
  }

  /**
   * The optional exact reserve prefix abutting the incoming bind: the
   * stable current-segment call with its immediate untouched failure
   * return. No call, allocation, or status op may sit between the
   * reserve and the bind or between the bind and the info pop, so the
   * prefix is a straight-line no-safe-point region by construction.
   */
  private static void checkSpinePrefix(String ctx, List<Op> code, int off) {
    boolean exact = code.size() >= off + 9
        && code.get(off).equals(new LoadOp("aload", 1))
        && code.get(off + 1) instanceof LdcIntOp
        && code.get(off + 2) instanceof LdcIntOp
        && code.get(off + 3).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"))
        && code.get(off + 4) instanceof IfNeOp branch
        && code.get(off + 5).equals(new LoadOp("aload", 1))
        && code.get(off + 6).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        && code.get(off + 7) instanceof IReturnOp
        && code.get(off + 8) instanceof LabelOp ready
        && branch.target().equals(ready.name());
    if (!exact) {
      throw new FinishedRefused(
          "scheduling spine reserve prefix is not exact at " + ctx);
    }
  }

  /**
   * Catch-handler install provenance: the mask operand of every
   * {@code CatchFrame.pushCompiled} call must be the CURRENT mask read
   * off the fiber receiver, never a constant or another source, and the
   * returned boolean must feed the untouched failure edge (the same
   * {@code ifne} / {@code reserveFailed} / {@code ireturn} shape the
   * spine prefix requires) rather than being popped. The triple itself
   * stays admitted in {@link #ADMITTED_STATICS}; only the top-of-stack
   * operand and the failure edge are pinned, so info and handler
   * operands keep their generic admission.
   */
  private static void checkCatchInstallWindows(String ctx, List<Op> code) {
    InvokeOp install = new InvokeOp("invokestatic",
        "ghcjvm.rts.CatchFrame", "pushCompiled",
        "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z");
    for (int i = 0; i < code.size(); i++) {
      if (!code.get(i).equals(install)) {
        continue;
      }
      boolean exact = i >= 2
          && code.get(i - 2).equals(new LoadOp("aload", 1))
          && code.get(i - 1).equals(new FieldOp("getfield",
              "ghcjvm.rts.Fiber", "mask", "I"));
      if (!exact) {
        throw new FinishedRefused(
            "catch install mask is not the current Fiber mask at " + ctx);
      }
      if (i + 1 < code.size() && code.get(i + 1) instanceof PopOp) {
        throw new FinishedRefused(
            "catch install boolean is popped instead of failure-checked at " + ctx);
      }
      boolean edge = i + 5 < code.size()
          && code.get(i + 1) instanceof IfNeOp branch
          && code.get(i + 2).equals(new LoadOp("aload", 1))
          && code.get(i + 3).equals(new InvokeOp("invokevirtual",
              "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
          && code.get(i + 4) instanceof IReturnOp
          && code.get(i + 5) instanceof LabelOp ready
          && branch.target().equals(ready.name());
      if (!edge) {
        throw new FinishedRefused(
            "catch install lacks the untouched reserve failure edge at " + ctx);
      }
    }
  }

  /** One (owner, label) scope identity for the private-thunk index below. */
  private record ScopeThunkKey(Binding owner, int label) {}

  /** Ordinary closed cells require an explicit source-owned private context. */
  private static void checkPrivateThunkWindows(String ctx, FinishedMethod method,
      List<FinishedMethod> scope, List<PrivateInfoContext> privateInfos) {
    // Note [Single-pass scope index]: the old per-row work rendered an
    // `owner#label` string for a linear duplicate scan, rescanned the
    // whole scope for targets, and rescanned it again for the owner
    // minimum. The typed key set, the (owner, label) target index, and
    // the per-owner primary indices are each built once; rows below
    // resolve O(1) in the same refusal order as before.
    Set<ScopeThunkKey> declarations = new LinkedHashSet<>(privateInfos.size() * 2 + 1);
    Map<ScopeThunkKey, List<FinishedMethod>> targetsByKey =
        new LinkedHashMap<>(scope.size() * 2 + 1);
    Map<Binding, Integer> primaryByOwner = new LinkedHashMap<>(scope.size() * 2 + 1);
    for (FinishedMethod candidate : scope) {
      if (candidate.infos().size() == 1) {
        ScopeThunkKey key =
            new ScopeThunkKey(candidate.binding(), candidate.infos().get(0).index());
        targetsByKey.computeIfAbsent(key, ignored -> new ArrayList<>(2)).add(candidate);
      }
      for (MethodInfo info : candidate.infos()) {
        primaryByOwner.merge(candidate.binding(), info.index(), Math::min);
      }
    }
    for (PrivateInfoContext p : privateInfos) {
      if (p == null) throw new FinishedRefused("null private Info at " + ctx);
      ScopeThunkKey key = new ScopeThunkKey(p.owner(), p.label());
      if (!declarations.add(key)) throw new FinishedRefused("duplicate private Info at " + ctx);
      List<FinishedMethod> targets =
          targetsByKey.getOrDefault(key, List.of());
      // Family split: closed THUNK0 rows keep the closed rule, while
      // captured W1 rows validate through the captured-thunk gate below.
      // The module carrier passes every private row to every non-spine
      // method, so an ordinary sibling shares a module with captured
      // rows; anything neither closed nor captured still refuses.
      if (targets.size() != 1
          || !targets.get(0).owner().equals(method.owner())
          || !targets.get(0).name().equals("b" + p.label())
          || !targets.get(0).infos().get(0).name().equals(targets.get(0).name())
          || !(closedThunkInfo(targets.get(0).infos().get(0))
              || isCaptureGeometry(targets.get(0).infos().get(0)))) {
        throw new FinishedRefused("private Info is not one declared closed THUNK0 method at " + ctx);
      }
      int primary = primaryByOwner.getOrDefault(p.owner(), p.label());
      if (p.label() <= primary) throw new FinishedRefused("private Info aliases its public primary at " + ctx);
    }
    List<Op> code = method.code();
    List<Integer> news = new ArrayList<>();
    List<Integer> inits = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i).equals(new NewOp("ghcjvm.rts.Thunk"))) news.add(i);
      if (code.get(i) instanceof InvokeOp call && call.op().equals("invokespecial")
          && call.owner().equals("ghcjvm.rts.Thunk")) inits.add(i);
    }
    // Element-wise window check without the intermediate mapped
    // list the old stream built; sizes plus all offsets equal is
    // exactly `List.equals` on the mapped list.
    boolean window = inits.size() == news.size();
    for (int k = 0; window && k < news.size(); k++) {
      if (inits.get(k) != news.get(k) + 6) window = false;
    }
    if (!window) {
      throw new FinishedRefused("ordinary Thunk constructor lacks its exact allocation window at " + ctx);
    }
    // Constructor-only leaf thunks still own pending application frames.
    int current = method.infos().size() == 1 ? method.infos().get(0).index() : -1;
    boolean declaredPrivate = method.infos().size() == 1 && privateInfos.stream()
        .anyMatch(p -> p.owner().equals(method.binding()) && p.label() == current);
    if (news.isEmpty() && !declaredPrivate) return;
    if (method.infos().size() != 1 || !closedThunkInfo(method.infos().get(0))) {
      throw new FinishedRefused("ordinary Thunk allocation requires a closed THUNK0 method at " + ctx);
    }
    // Note [Single-pass thunk census]: the old gates streamed the
    // method code once per counted op (ten passes below). One loop
    // tallies every counter together; every comparison is unchanged.
    long allocations = 0;
    boolean foreignNew = false;
    for (Op op : code) {
      if (op instanceof NewOp fresh) {
        if (fresh.cls().equals("ghcjvm.rts.Thunk") || fresh.cls().equals("ghcjvm.rts.Con$W1")) {
          allocations++;
        } else {
          foreignNew = true;
        }
      }
    }
    if ((allocations != 1 && allocations != 2) || foreignNew) {
      throw new FinishedRefused("ordinary Thunk allocation exceeds its straight-line two-REF-frame reservation maximum at " + ctx);
    }
    boolean reserve = code.size() >= 10 && code.get(0) instanceof LabelOp
        && code.get(1).equals(new LoadOp("aload", 1)) && code.get(2).equals(new LdcIntOp(0))
        && code.get(3).equals(new LdcIntOp((int) (2 * allocations)))
        && code.get(4).equals(new InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "reserve", "(II)Z"))
        && code.get(5) instanceof IfNeOp branch
        && code.get(6).equals(new LoadOp("aload", 1))
        && code.get(7).equals(new InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        && code.get(8) instanceof IReturnOp && code.get(9) instanceof LabelOp ready
        && branch.target().equals(ready.name());
    if (!reserve) throw new FinishedRefused("ordinary Thunk allocation lacks its untouched exact REF reservation at " + ctx);
    // See Note [Single-pass thunk census]. The frame equality below
    // is the old `frame` predicate inlined into the shared pass.
    boolean straight = true;
    long pushR = 0;
    long pushInfo = 0;
    long frameRefs = 0;
    long pushW = 0;
    long popR = 0;
    long popW = 0;
    long reserveCalls = 0;
    long reserveCurrentSegment = 0;
    long ireturns = 0;
    InvokeOp frameRef = new InvokeOp("invokestatic",
        "ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;");
    for (int at = 0; at < code.size(); at++) {
      Op op = code.get(at);
      if (op instanceof InvokeOp call && call.op().equals("invokevirtual")
          && call.owner().equals("ghcjvm.rts.Fiber")) {
        switch (call.name()) {
          case "pushR" -> pushR++;
          case "pushInfo" -> pushInfo++;
          case "pushW" -> pushW++;
          case "popR" -> popR++;
          case "popW" -> popW++;
          case "reserve" -> reserveCalls++;
          case "reserveCurrentSegment" -> reserveCurrentSegment++;
          default -> { }
        }
      }
      if (op.equals(frameRef)) frameRefs++;
      if (op instanceof IReturnOp) ireturns++;
      if (at >= 10 && (op instanceof LabelOp || op instanceof GotoOp || op instanceof IfNeOp
          || op instanceof IfEqOp || op instanceof IfLtOp)) {
        straight = false;
      }
    }
    if (pushR != allocations || pushInfo != allocations
        || frameRefs != allocations || pushW != 0
        || popR != 0 || popW != 0
        || reserveCalls != 1 || reserveCurrentSegment != 0
        || ireturns != 2 || !straight) {
      throw new FinishedRefused("ordinary Thunk allocation exceeds its straight-line two-REF-frame reservation maximum or exact allocation budget at " + ctx);
    }
    for (int i : news) {
      if (i + 13 >= code.size() || !code.get(i + 1).equals(new DupOp())
          || !code.get(i + 2).equals(new LoadOp("aload", 0))
          || !code.get(i + 3).equals(new FieldOp("getfield", method.owner(), "infos", "[Lghcjvm/rts/Info;"))
          || !(code.get(i + 4) instanceof LdcIntOp target)
          || !code.get(i + 5).equals(new ArrayOp("aaload"))
          || !code.get(i + 6).equals(new InvokeOp("invokespecial", "ghcjvm.rts.Thunk", "<init>", "(Lghcjvm/rts/Info;)V"))
          || !(code.get(i + 7) instanceof StoreOp stored) || !stored.op().equals("astore")
          || stored.slot() < 2 || stored.slot() >= method.maxLocals()
          || !code.get(i + 8).equals(new LoadOp("aload", 1))
          || !code.get(i + 9).equals(new LoadOp("aload", stored.slot()))
          || !code.get(i + 10).equals(new InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"))
          || !code.get(i + 11).equals(new LoadOp("aload", 1))
          || !code.get(i + 12).equals(new InvokeOp("invokestatic", "ghcjvm.rts.ApplyFrame", "ref", "()Lghcjvm/rts/Info;"))
          || !code.get(i + 13).equals(new InvokeOp("invokevirtual", "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))
          || target.value() <= current || privateInfos.stream().noneMatch(p ->
              p.owner().equals(method.binding()) && p.label() == target.value())
          // A strict Thunk(Info) allocation target must resolve to a
          // closed-geometry row: captured W1 rows are declared private
          // for their own family but a strict site stages no capture
          // arrays, so targeting one would misdescribe the built cell.
          || scope.stream().filter(m -> m.binding().equals(method.binding())
              && m.infos().size() == 1 && m.infos().get(0).index() == target.value())
            .filter(m -> closedThunkInfo(m.infos().get(0))).count() != 1) {
        throw new FinishedRefused("ordinary Thunk allocation is not a declared private constructor with immediate REF-frame rooting at " + ctx);
      }
    }
  }

  private static boolean closedThunkInfo(MethodInfo info) {
    return info.kind() == InfoKind.THUNK && info.formalArity() == 0
        && info.incomingW() == 0 && info.incomingR() == 0 && info.savedW() == 0
        && info.savedR() == 0 && !info.captureWordsFullWidth();
  }

  /**
   * The exact captured-array Thunk initializer the lazy print-finale
   * lowering emits: {@code Thunk(Info, words, refs)}. Ordinary
   * closed-THUNK0 methods use the {@code (Info)} initializer and never
   * this one, so the two families stay apart by construction.
   */
  private static final String CAPTURE_THUNK_INIT_DESC =
      "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V";

  /** The exact capture geometry one entered print-closure Thunk row keeps. */
  private static boolean isCaptureGeometry(MethodInfo info) {
    return info.kind() == InfoKind.THUNK && info.formalArity() == 1
        && info.incomingW() == 1 && info.incomingR() == 0
        && info.savedW() == 1 && info.savedR() == 0
        && info.captureWordsFullWidth();
  }

  /**
   * A method belongs to the captured-word print-closure family when at
   * least one of its Thunk constructions uses the captured-array
   * initializer, or when its sole info row is a captured-geometry
   * Thunk (the entered inner body allocates nothing: the caller stages
   * its cell).
   */
  private static boolean isCapturedThunkMethod(FinishedMethod method) {
    for (Op op : method.code()) {
      if (op.equals(new InvokeOp("invokespecial", "ghcjvm.rts.Thunk", "<init>",
          CAPTURE_THUNK_INIT_DESC))) {
        return true;
      }
    }
    return method.infos().size() == 1 && isCaptureGeometry(method.infos().get(0));
  }

  /**
   * The captured-word print-closure family may construct a
   * {@code Thunk(Info, words, refs)} only through the exact
   * captured-array window the lazy print-finale lowering emits: an 8-op
   * bank scratch stage, the 5-op {@code HeapClosureOps.captureWords}
   * prefix copy, the 5-op {@code HeapClosureOps.captureRefs} prefix
   * copy (18 ops before {@code new}), then {@code new}/{@code dup},
   * the owned infos window at the declared private target index, and
   * the capture initializer into local 2. Every Thunk initializer in an
   * allocating method must be this capture initializer (never the
   * strict {@code (Info)} initializer the ordinary private-thunk lane
   * pins); every allocation target must resolve to a unique declared
   * same-owner private Thunk row with the exact capture geometry
   * (never a public, undeclared or wrong-kind row); single-info private
   * closure bodies keep the straight-line transfer discipline (no
   * reserve, push or pop, no allocation in the entered inner body, at
   * most the allocation-site locals).
   */
  private static void checkCaptureThunkWindows(String ctx, FinishedMethod method,
      List<FinishedMethod> scope, List<PrivateInfoContext> privateInfos,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    List<Op> code = method.code();
    String owner = method.owner();
    Binding entry = method.binding();
    List<Integer> news = new ArrayList<>();
    List<String> inits = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i).equals(new NewOp("ghcjvm.rts.Thunk"))) {
        news.add(i);
      }
      if (code.get(i) instanceof InvokeOp call && call.op().equals("invokespecial")
          && call.owner().equals("ghcjvm.rts.Thunk") && call.name().equals("<init>")) {
        inits.add(call.descriptor());
      }
    }
    if (!inits.stream().allMatch(CAPTURE_THUNK_INIT_DESC::equals)) {
      throw new FinishedRefused("captured-thunk method mixes thunk initializers at " + ctx);
    }
    for (int i : news) {
      checkCaptureAllocationWindow(ctx, entry, owner, code, i, scope, privateInfos,
          capturedThunkInfos);
    }
    for (MethodInfo info : method.infos()) {
      if (info.kind() == InfoKind.THUNK && !isCaptureGeometry(info)) {
        throw new FinishedRefused(
            "captured-thunk info row disagrees with the capture geometry at " + ctx);
      }
    }
    if (method.infos().size() == 1 && method.infos().get(0).kind() == InfoKind.THUNK) {
      MethodInfo info = method.infos().get(0);
      if (!isCaptureGeometry(info)) {
        throw new FinishedRefused(
            "captured-thunk info row disagrees with the capture geometry at " + ctx);
      }
      checkCapturedPrivateRow(ctx, entry, info, method, scope, privateInfos,
          capturedThunkInfos);
      boolean frame = code.stream().anyMatch(op -> op instanceof InvokeOp call
          && call.op().equals("invokevirtual") && call.owner().equals("ghcjvm.rts.Fiber")
          && (call.name().equals("reserve") || call.name().equals("reserveCurrentSegment")
              || call.name().equals("pushW") || call.name().equals("pushR")
              || call.name().equals("pushInfo") || call.name().equals("popW")
              || call.name().equals("popR")));
      if (frame || (method.maxLocals() != 2 && method.maxLocals() != 5)) {
        throw new FinishedRefused(
            "captured-thunk private body leaves its straight-line transfer discipline at " + ctx);
      }
      if (!info.name().equals(method.name())) {
        throw new FinishedRefused(
            "captured-thunk private body disagrees with its method label at " + ctx);
      }
    }
  }

  /**
   * The declared provenance of one captured private row: an owned
   * recorded label after the public primary, carried by exactly one
   * same-owner method whose sole info row is that capture-geometry
   * Thunk under the row label. The module assembler owns the
   * provided/label tables, so the primary here is the least same-owner
   * info index in the supplied module scope, exactly as the ordinary
   * private-thunk declaration computes it.
   */
  private static void checkCapturedPrivateRow(String ctx, Binding entry, MethodInfo info,
      FinishedMethod method, List<FinishedMethod> scope, List<PrivateInfoContext> privateInfos,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    int target = info.index();
    boolean declared = privateInfos.stream().anyMatch(p -> p.owner().equals(entry) && p.label() == target)
        || capturedThunkInfos.stream().anyMatch(c -> c.owner().equals(entry) && c.label() == target);
    if (!declared) {
      throw new FinishedRefused("captured-thunk row lacks an owned recorded private label at " + ctx);
    }
    // See Note [Single-pass scope index]: one pass below replaces the
    // per-row scope minimum scan and the target scan that used to
    // follow it.
    int primary = target;
    List<FinishedMethod> targets = new ArrayList<>(2);
    for (FinishedMethod candidate : scope) {
      if (!candidate.binding().equals(entry)) continue;
      for (MethodInfo candidateInfo : candidate.infos()) {
        if (candidateInfo.index() < primary) primary = candidateInfo.index();
      }
      if (candidate.infos().size() == 1 && candidate.infos().get(0).index() == target) {
        targets.add(candidate);
      }
    }
    if (target <= primary) {
      throw new FinishedRefused("captured-thunk row aliases its public primary at " + ctx);
    }
    if (targets.size() != 1) {
      throw new FinishedRefused("captured-thunk row lacks a unique declared target method at " + ctx);
    }
    FinishedMethod targetMethod = targets.get(0);
    if (!targetMethod.infos().get(0).equals(info) || !isCaptureGeometry(info)
        || !info.name().equals(targetMethod.name())
        || !targetMethod.name().equals("b" + target)
        || !targetMethod.owner().equals(method.owner())) {
      throw new FinishedRefused(
          "captured-thunk row is not one declared capture-geometry THUNK method at " + ctx);
    }
  }

  /** The exact 18-op captured-array prefix plus constructor against the owned infos window. */
  private static void checkCaptureAllocationWindow(String ctx, Binding entry, String owner,
      List<Op> code, int i, List<FinishedMethod> scope, List<PrivateInfoContext> privateInfos,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    if (i < 18 || code.size() < i + 10
        || !code.get(i - 18).equals(new LoadOp("aload", 1))
        || !code.get(i - 17).equals(new FieldOp("getfield", "ghcjvm.rts.Fiber", "w", "[J"))
        || !code.get(i - 16).equals(new LdcIntOp(0))
        || !code.get(i - 15).equals(new LoadOp("aload", 1))
        || !code.get(i - 14).equals(new FieldOp("getfield", "ghcjvm.rts.Fiber", "w", "[J"))
        || !(code.get(i - 13) instanceof LdcIntOp)
        || !code.get(i - 12).equals(new ArrayOp("laload"))
        || !code.get(i - 11).equals(new ArrayOp("lastore"))
        || !code.get(i - 10).equals(new LoadOp("aload", 1))
        || !code.get(i - 9).equals(new FieldOp("getfield", "ghcjvm.rts.Fiber", "w", "[J"))
        || !code.get(i - 8).equals(new LdcIntOp(1))
        || !code.get(i - 7).equals(new InvokeOp("invokestatic", "ghcjvm.rts.HeapClosureOps",
            "captureWords", "([JI)[J"))
        || !code.get(i - 6).equals(new StoreOp("astore", 3))
        || !code.get(i - 5).equals(new LoadOp("aload", 1))
        || !code.get(i - 4).equals(new FieldOp("getfield", "ghcjvm.rts.Fiber", "r",
            "[Ljava/lang/Object;"))
        || !code.get(i - 3).equals(new LdcIntOp(0))
        || !code.get(i - 2).equals(new InvokeOp("invokestatic", "ghcjvm.rts.HeapClosureOps",
            "captureRefs", "([Ljava/lang/Object;I)[Ljava/lang/Object;"))
        || !code.get(i - 1).equals(new StoreOp("astore", 4))
        || !code.get(i).equals(new NewOp("ghcjvm.rts.Thunk"))
        || !code.get(i + 1).equals(new DupOp())
        || !code.get(i + 2).equals(new LoadOp("aload", 0))
        || !code.get(i + 3).equals(new FieldOp("getfield", owner, "infos", "[Lghcjvm/rts/Info;"))
        || !(code.get(i + 4) instanceof LdcIntOp target)
        || !code.get(i + 5).equals(new ArrayOp("aaload"))
        || !code.get(i + 6).equals(new LoadOp("aload", 3))
        || !code.get(i + 7).equals(new LoadOp("aload", 4))
        || !code.get(i + 8).equals(new InvokeOp("invokespecial", "ghcjvm.rts.Thunk", "<init>",
            CAPTURE_THUNK_INIT_DESC))
        || !code.get(i + 9).equals(new StoreOp("astore", 2))) {
      throw new FinishedRefused(
          "captured-thunk allocation leaves its exact captured-array window at " + ctx);
    }
    checkCaptureTarget(ctx, entry, target.value(), owner, scope, privateInfos,
        capturedThunkInfos);
  }

  /**
   * The allocation target provenance: the constructor target index must
   * be the declared private capture-geometry Thunk row of this same
   * entry (never a public, undeclared or wrong-kind row).
   */
  private static void checkCaptureTarget(String ctx, Binding entry, int target, String owner,
      List<FinishedMethod> scope, List<PrivateInfoContext> privateInfos,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    boolean declared = privateInfos.stream().anyMatch(p -> p.owner().equals(entry) && p.label() == target)
        || capturedThunkInfos.stream().anyMatch(c -> c.owner().equals(entry) && c.label() == target);
    if (!declared) {
      throw new FinishedRefused("captured-thunk allocation targets an undeclared row at " + ctx);
    }
    List<FinishedMethod> targets = scope.stream().filter(m -> m.binding().equals(entry)
        && m.infos().stream().anyMatch(info -> info.index() == target)).toList();
    if (targets.size() != 1) {
      throw new FinishedRefused(
          "captured-thunk allocation lacks a unique declared target method at " + ctx);
    }
    FinishedMethod targetMethod = targets.get(0);
    List<MethodInfo> rows = targetMethod.infos().stream()
        .filter(info -> info.index() == target).toList();
    if (rows.size() != 1) {
      throw new FinishedRefused("captured-thunk allocation targets an ambiguous row at " + ctx);
    }
    MethodInfo row = rows.get(0);
    if (!isCaptureGeometry(row) || !row.name().equals(targetMethod.name())
        || !targetMethod.owner().equals(owner)) {
      throw new FinishedRefused("captured-thunk allocation targets a non-captured row at " + ctx);
    }
  }

  /**
   * Module info uniqueness: every declared info belongs to exactly one
   * module-owner-plus-index declaration across the supplied native
   * methods. Duplicates refuse even when identical.
   */
  private static void checkModuleUnique(String ctx, List<FinishedMethod> moduleMethods) {
    List<String> decls = new ArrayList<>();
    for (FinishedMethod moduleMethod : moduleMethods) {
      for (MethodInfo info : moduleMethod.infos()) {
        decls.add(moduleMethod.owner() + "#" + info.index());
      }
    }
    if (decls.stream().distinct().count() != decls.size()) {
      throw new FinishedRefused(
          "duplicate module info declaration at " + ctx);
    }
  }

  /**
   * Pap operand binding: every {@code Pap.ofFunction} call must be
   * immediately preceded by the owned {@code infos} read window whose
   * loaded index is the call's actual argument, and that index must
   * resolve to a declared positive-arity {@code FUNCTION} info in the
   * validated module context collected from the actual supplied native
   * methods. An unrelated declared function never admits the call.
   * Mirrors the carrier-side operand check; no dataflow framework.
   */
  private static void checkPapOperand(
      String ctx, String owner, List<FinishedMethod> moduleMethods, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof InvokeOp call) || !isPapCall(call)) {
        continue;
      }
      if (i < 3
          || !(code.get(i - 3) instanceof FieldOp field)
          || !(code.get(i - 2) instanceof LdcIntOp ldc)
          || !(code.get(i - 1) instanceof ArrayOp array)
          || !array.op().equals("aaload")) {
        throw new FinishedRefused(
            "ofFunction without a preceding owned info load at " + ctx);
      }
      if (!field.owner().equals(owner) || !field.name().equals("infos")
          || !field.descriptor().equals("[Lghcjvm/rts/Info;")) {
        throw new FinishedRefused(
            "ofFunction argument is not an owned info at " + ctx);
      }
      int target = ldc.value();
      int matches = 0;
      boolean formalFunction = false;
      for (FinishedMethod moduleMethod : moduleMethods) {
        for (MethodInfo info : moduleMethod.infos()) {
          if (moduleMethod.owner().equals(owner) && info.index() == target) {
            matches++;
            if (info.kind() == InfoKind.FUNCTION && info.formalArity() >= 1) {
              formalFunction = true;
            }
          }
        }
      }
      if (matches == 0) {
        throw new FinishedRefused(
            "ofFunction target is not a declared info at " + ctx);
      }
      if (matches > 1) {
        throw new FinishedRefused(
            "ofFunction target is declared more than once at " + ctx);
      }
      if (!formalFunction) {
        throw new FinishedRefused(
            "ofFunction target is not a declared formal function at " + ctx);
      }
    }
  }

  /** The single admitted Pap construction triple. */
  private static boolean isPapCall(InvokeOp call) {
    return call.owner().equals("ghcjvm.rts.Pap")
        && call.name().equals("ofFunction")
        && call.descriptor().equals("(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;");
  }

  /**
   * Table-read windows: a module-table array load (the owned
   * {@code infos} array, {@code imports} or {@code statics}) must be
   * immediately consumed by {@code ldc}+{@code aaload}, exactly as the
   * current Codegen emits. A generated-table array reference can
   * therefore never survive to a later store.
   */
  private static void checkTableWindows(String ctx, String owner, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof FieldOp field)) {
        continue;
      }
      if (!isTableField(owner, field)) {
        continue;
      }
      boolean window = i + 2 < code.size()
          && code.get(i + 1) instanceof LdcIntOp
          && code.get(i + 2) instanceof ArrayOp array
          && array.op().equals("aaload");
      if (!window) {
        throw new FinishedRefused(
            "table array escapes its read window at " + ctx + ": "
                + field.owner() + "." + field.name());
      }
    }
  }

  /**
   * Bounded stack typing for constructor-tag inspection. The Fiber
   * reference bank yields Object; only the immediately loaded element
   * may be cast to Con, followed by the exact Con.info and Info.tag
   * reads. The resulting int must be consumed by {@code ireturn} or
   * {@code istore} in this physical window. The literal bank index must
   * fit the current 64-entry Fiber.r ABI bank. The carrier has no unique
   * code-label-to-info binding, so the verifier does not infer a
   * narrower bound from {@code incomingR}. This admits no general cast
   * or field dataflow.
   */
  private static void checkConstructorTagWindows(String ctx, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast) {
        if (cast.cls().equals("ghcjvm.rts.Con$R2")
            || cast.cls().equals("ghcjvm.rts.Con$W1")
            || cast.cls().equals("ghcjvm.rts.Con$R1")
            || cast.cls().equals("ghcjvm.rts.MVar")
            || cast.cls().equals("ghcjvm.rts.TVar")
            || cast.cls().equals("[I")) {
          // R1/R2/W1/MVar/TVar casts admit their own bounded reference/word
          // windows below; R1, MVar and TVar never enter the Con.info/Info.tag
          // branch that follows. The exact int-array restore admits its own
          // bank-fed indexed-iaload window in checkIntArrayCastWindows.
          continue;
        }
        if (cast.cls().equals("ghcjvm.rts.ThreadId")) {
          // ThreadId casts feed exactly one window: an aload
          // reference-slot load feeding the cast, and the exact
          // ThreadOps.status call consuming it. The reference arrives
          // boxed on the Java stack (never a fiber bank), so the
          // Fiber.r window below does not apply. Word (lload) and int
          // (iload) feeds refuse, matching the native FLoadRef-only
          // feed.
          boolean slotFed =
              i >= 1 && code.get(i - 1) instanceof LoadOp load
                  && load.op().equals("aload");
          boolean statusCall =
              i + 1 < code.size()
                  && code.get(i + 1) instanceof InvokeOp call
                  && call.op().equals("invokestatic")
                  && call.owner().equals("ghcjvm.rts.ThreadOps")
                  && call.name().equals("status")
                  && call.descriptor().equals("(Lghcjvm/rts/ThreadId;)[I");
          if (!slotFed || !statusCall) {
            throw new FinishedRefused(
                "ThreadId cast is not the exact slot-fed ThreadOps.status window at "
                    + ctx);
          }
          continue;
        }
        if (!cast.cls().equals("ghcjvm.rts.Con")) {
          throw new FinishedRefused(
              "checkcast target is not ghcjvm.rts.Con at " + ctx);
        }
        boolean bankObject = i >= 4
            && code.get(i - 4) instanceof LoadOp load
            && load.op().equals("aload") && load.slot() == 1
            && code.get(i - 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;")
            && code.get(i - 2) instanceof LdcIntOp bankIndex
            && bankIndex.value() >= 0
            && bankIndex.value() < FIBER_REGISTER_CAPACITY
            && code.get(i - 1) instanceof ArrayOp array
            && array.op().equals("aaload");
        if (!bankObject) {
          throw new FinishedRefused(
              "constructor cast is not fed by Fiber.r array load at " + ctx);
        }
        boolean tagWindow = i + 3 < code.size()
            && code.get(i + 1) instanceof FieldOp info
            && isField(info, "getfield", "ghcjvm.rts.Con", "info",
                "Lghcjvm/rts/Info;")
            && code.get(i + 2) instanceof FieldOp tag
            && isField(tag, "getfield", "ghcjvm.rts.Info", "tag", "I")
            && (code.get(i + 3) instanceof IReturnOp
                || code.get(i + 3) instanceof StoreOp store
                    && store.op().equals("istore"));
        if (!tagWindow) {
          throw new FinishedRefused(
              "constructor cast lacks typed Con.info/Info.tag read window at " + ctx);
        }
      } else if (op instanceof FieldOp field
          && field.op().equals("getfield")
          && field.owner().equals("ghcjvm.rts.Con")
          && field.name().equals("info")
          && field.descriptor().equals("Lghcjvm/rts/Info;")) {
        if (i == 0 || !(code.get(i - 1) instanceof CheckCastOp cast)
            || !cast.cls().equals("ghcjvm.rts.Con")) {
          throw new FinishedRefused(
              "Con.info read is not immediately preceded by checkcast Con at " + ctx);
        }
      } else if (op instanceof FieldOp field
          && field.op().equals("getfield")
          && field.owner().equals("ghcjvm.rts.Info")
          && field.name().equals("tag") && field.descriptor().equals("I")) {
        if (i == 0 || !(code.get(i - 1) instanceof FieldOp info)
            || !isField(info, "getfield", "ghcjvm.rts.Con", "info",
                "Lghcjvm/rts/Info;")) {
          throw new FinishedRefused(
              "Info.tag read is not immediately preceded by Con.info at " + ctx);
        }
      }
    }
  }

  /**
   * Bounded TVar cast window for the STM worker slice. Mirrors the native
   * {@code checkTVarCastWindows}: the Fiber reference bank yields Object;
   * only its immediately loaded element may be cast to TVar, and the cast
   * must feed the exact {@code Stm.writeTVar} static through the OWN
   * module's statics table. The force-read observe lane instead admits
   * only the exact forced-atom unbox feed ({@code Con$W1}/{@code w0},
   * a bounded word store, a bounded reload) through the required
   * {@code checkcast TVar} into the exact {@code Stm.readTVarIO}
   * static with a bounded result store. A forged TVar
   * reference fails closed at the JVM checkcast before any transaction
   * state is touched; TVar is never tag-dispatched, so no
   * Con.info/Info.tag tail is required. S4 entry/dispatch lowerings
   * extend this window with their own reviewed shapes, never by
   * broadening it.
   */
  private static void checkTVarCastWindows(String ctx, String owner, int maxLocals, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast && cast.cls().equals("ghcjvm.rts.TVar")) {
        boolean bankObject = i >= 4
            && code.get(i - 4) instanceof LoadOp load
            && load.op().equals("aload") && load.slot() == 1
            && code.get(i - 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;")
            && code.get(i - 2) instanceof LdcIntOp bankIndex
            && bankIndex.value() >= 0
            && bankIndex.value() < FIBER_REGISTER_CAPACITY
            && code.get(i - 1) instanceof ArrayOp array
            && array.op().equals("aaload");
        if (bankObject) {
          boolean writeWindow = i + 5 < code.size()
              && code.get(i + 1) instanceof LoadOp selfLoad
              && selfLoad.op().equals("aload") && selfLoad.slot() == 0
              && code.get(i + 2) instanceof FieldOp statics
              && isField(statics, "getfield", owner, "statics",
                  "[Ljava/lang/Object;")
              && code.get(i + 3) instanceof LdcIntOp slot
              && slot.value() >= 0
              && code.get(i + 4) instanceof ArrayOp value
              && value.op().equals("aaload")
              && code.get(i + 5) instanceof InvokeOp call
              && call.op().equals("invokestatic")
              && call.owner().equals("ghcjvm.rts.Stm")
              && call.name().equals("writeTVar")
              && call.descriptor().equals(
                  "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V");
          if (!writeWindow) {
            throw new FinishedRefused(
                "TVar cast does not feed the exact Stm.writeTVar window at " + ctx);
          }
          continue;
        }
        boolean observeFeed = i >= 3
            && code.get(i - 3).equals(new FieldOp("getfield",
                "ghcjvm.rts.Con$W1", "w0", "J"))
            && code.get(i - 2) instanceof StoreOp unboxed
            && unboxed.op().equals("lstore")
            && unboxed.slot() >= 2 && unboxed.slot() < maxLocals - 1
            && code.get(i - 1) instanceof LoadOp payload
            && payload.op().equals("aload")
            && payload.slot() >= 2 && payload.slot() < maxLocals;
        boolean observeCall = i + 2 < code.size()
            && code.get(i + 1) instanceof InvokeOp call
            && call.op().equals("invokestatic")
            && call.owner().equals("ghcjvm.rts.Stm")
            && call.name().equals("readTVarIO")
            && call.descriptor().equals("(Lghcjvm/rts/TVar;)Ljava/lang/Object;")
            && code.get(i + 2) instanceof StoreOp result
            && result.op().equals("astore")
            && result.slot() >= 2 && result.slot() < maxLocals;
        if (observeFeed && observeCall) {
          continue;
        }
        if (!observeFeed) {
          throw new FinishedRefused(
              "TVar cast is not fed by Fiber.r array load at " + ctx);
        }
        throw new FinishedRefused(
            "TVar cast does not feed the exact Stm.readTVarIO window at " + ctx);
      }
    }
  }

  /**
   * Bounded ThreadId cast window for the parked awaitPark/readerChild
   * transfers. Mirrors the native {@code checkThreadIdCastWindows}: a
   * ThreadId checkcast must be fed by an {@code aload} reference-slot
   * load and must feed the exact {@code ThreadOps.status} static. A
   * forged ThreadId reference fails closed at the JVM checkcast
   * before any status snapshot is taken; ThreadId is never
   * tag-dispatched, so no Con.info/Info.tag tail is required.
   */
  private static void checkThreadIdCastWindows(String ctx, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast
          && cast.cls().equals("ghcjvm.rts.ThreadId")) {
        boolean slotFed = i >= 1 && code.get(i - 1) instanceof LoadOp load
            && load.op().equals("aload");
        if (!slotFed) {
          throw new FinishedRefused(
              "ThreadId cast is not fed by a slot load at " + ctx);
        }
        boolean statusCall =
            i + 1 < code.size()
                && code.get(i + 1) instanceof InvokeOp call
                && call.op().equals("invokestatic")
                && call.owner().equals("ghcjvm.rts.ThreadOps")
                && call.name().equals("status")
                && call.descriptor().equals("(Lghcjvm/rts/ThreadId;)[I");
        if (!statusCall) {
          throw new FinishedRefused(
              "ThreadId cast does not feed the exact ThreadOps.status call at " + ctx);
        }
      }
    }
  }

  /**
   * Bounded int-array restore across the Fiber reference-bank erasure.
   * Mirrors the native {@code checkIntArrayCastWindows}: the bank yields
   * {@code Object}, so the resumed snapshot must be restored to the exact
   * {@code int[]} ({@code [I}) before the first indexed load, or the JVM
   * verifier rejects {@code iaload} on {@code Object}. Only the
   * immediately loaded bank element may be cast, and the cast must feed
   * an indexed {@code iaload} lane ({@code dup} for every lane but the
   * last, then the lane index and {@code iaload}). Any other array target
   * fails closed in {@link #checkOp}; the bank feed and the indexed use
   * fail closed here.
   */
  private static void checkIntArrayCastWindows(String ctx, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast && cast.cls().equals("[I")) {
        boolean bankObject = i >= 4
            && code.get(i - 4) instanceof LoadOp load
            && load.op().equals("aload") && load.slot() == 1
            && code.get(i - 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;")
            && code.get(i - 2) instanceof LdcIntOp bankIndex
            && bankIndex.value() >= 0
            && bankIndex.value() < FIBER_REGISTER_CAPACITY
            && code.get(i - 1) instanceof ArrayOp array
            && array.op().equals("aaload");
        if (!bankObject) {
          throw new FinishedRefused(
              "int-array cast is not fed by Fiber.r array load at " + ctx);
        }
        boolean indexedLoad = false;
        if (i + 2 < code.size()
            && code.get(i + 1) instanceof LdcIntOp
            && code.get(i + 2) instanceof ArrayOp second
            && second.op().equals("iaload")) {
          indexedLoad = true;
        }
        if (i + 3 < code.size()
            && code.get(i + 1) instanceof DupOp
            && code.get(i + 2) instanceof LdcIntOp
            && code.get(i + 3) instanceof ArrayOp third
            && third.op().equals("iaload")) {
          indexedLoad = true;
        }
        if (!indexedLoad) {
          throw new FinishedRefused(
              "int-array cast does not feed indexed iaload at " + ctx);
        }
      }
    }
  }

  /** Fiber.r R2 elements may expose only one exact reference field to a local. */
  private static void checkR2ReadWindows(
      String ctx, int maxLocals, List<Op> code) {
    String r2Owner = "ghcjvm.rts.Con$R2";
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast && cast.cls().equals(r2Owner)) {
        boolean bankElement = i >= 4
            && code.get(i - 4) instanceof LoadOp load
            && load.op().equals("aload") && load.slot() == 1
            && code.get(i - 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;")
            && code.get(i - 2) instanceof LdcIntOp index
            && index.value() >= 0 && index.value() < FIBER_REGISTER_CAPACITY
            && code.get(i - 1) instanceof ArrayOp array
            && array.op().equals("aaload");
        boolean fieldRead = i + 2 < code.size()
            && code.get(i + 1) instanceof FieldOp field
            && field.op().equals("getfield")
            && field.owner().equals(r2Owner)
            && (field.name().equals("r0") || field.name().equals("r1"))
            && field.descriptor().equals("Ljava/lang/Object;")
            && code.get(i + 2) instanceof StoreOp store
            && store.op().equals("astore")
            && store.slot() >= 2 && store.slot() < maxLocals;
        if (!bankElement) {
          throw new FinishedRefused(
              "R2 cast is not fed by a bounded Fiber.r array load at " + ctx);
        }
        if (!fieldRead) {
          throw new FinishedRefused(
              "R2 cast lacks the exact r0/r1 reference-local window at " + ctx);
        }
      } else if (op instanceof FieldOp field
          && field.owner().equals(r2Owner)
          && (field.name().equals("r0") || field.name().equals("r1"))
          && field.descriptor().equals("Ljava/lang/Object;")) {
        boolean exact = i > 0 && code.get(i - 1) instanceof CheckCastOp cast
            && cast.cls().equals(r2Owner)
            && i + 1 < code.size() && code.get(i + 1) instanceof StoreOp store
            && store.op().equals("astore")
            && store.slot() >= 2 && store.slot() < maxLocals;
        if (!exact) {
          throw new FinishedRefused(
              "R2 field read is outside the exact reference-local window at " + ctx);
        }
      }
    }
  }

  /**
   * Structural counterpart of native FinishedMethod.checkW1ReadWindows.
   * Source replay separately proves the constructor and entire method;
   * this admits only a bounded REF-bank W1 read into a two-slot long local.
   */
  private static void checkW1ReadWindows(String ctx, int maxLocals, List<Op> code) {
    String owner = "ghcjvm.rts.Con$W1";
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast && cast.cls().equals(owner)) {
        boolean bankElement = i >= 4
            && code.get(i - 4).equals(new LoadOp("aload", 1))
            && code.get(i - 3).equals(new FieldOp(
                "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
            && code.get(i - 2) instanceof LdcIntOp index
            && index.value() >= 0 && index.value() < FIBER_REGISTER_CAPACITY
            && code.get(i - 1).equals(new ArrayOp("aaload"));
        boolean fieldRead = i + 2 < code.size()
            && code.get(i + 1).equals(new FieldOp("getfield", owner, "w0", "J"))
            && code.get(i + 2) instanceof StoreOp store
            && store.op().equals("lstore")
            && store.slot() >= 2 && store.slot() < maxLocals - 1;
        if (!bankElement) {
          throw new FinishedRefused("W1 cast is not fed by a bounded Fiber.r array load at " + ctx);
        }
        if (!fieldRead) {
          throw new FinishedRefused("W1 cast lacks the exact word-local read window at " + ctx);
        }
      } else if (op.equals(new FieldOp("getfield", owner, "w0", "J"))) {
        boolean exact = i > 0 && code.get(i - 1).equals(new CheckCastOp(owner))
            && i + 1 < code.size() && code.get(i + 1) instanceof StoreOp store
            && store.op().equals("lstore")
            && store.slot() >= 2 && store.slot() < maxLocals - 1;
        if (!exact) {
          throw new FinishedRefused("W1 field read is outside the exact word-local window at " + ctx);
        }
      }
    }
  }

  /**
   * A single saved REF resume pop is stored and immediately restored
   * to {@code Fiber.r[0]}, or — for the two-channel force-atom
   * resume — pushed back onto the fiber operand stack behind the
   * fiber receiver so the paired resume can pop it, or — for the
   * nested private-handler force resume — unboxed, captured into the
   * worker {@code Pap}, and staged through the guarded
   * reference-plus-word {@code Apply} chain. Every alternative pins
   * the exact pop/store shape with the same bounded local reloaded;
   * the observe window below pins the force-read shape separately
   * and the nested-force window below pins the handler shape
   * separately.
   */
  private static void checkSavedRefPopWindows(
      String ctx, String owner, int maxLocals, List<MethodInfo> infos, List<Op> code) {
    List<Integer> pops = new ArrayList<>();
    List<Integer> ordinaryReserves = new ArrayList<>();
    List<Integer> stableReserves = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof InvokeOp call) {
        if (isTriple(new String[] {"ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"},
            call.owner(), call.name(), call.descriptor())) pops.add(i);
        if (isTriple(new String[] {"ghcjvm.rts.Fiber", "reserve", "(II)Z"},
            call.owner(), call.name(), call.descriptor())) ordinaryReserves.add(i);
        if (isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"},
            call.owner(), call.name(), call.descriptor())) stableReserves.add(i);
      }
    }
    List<Integer> stored = pops.stream().filter(i -> i + 1 < code.size()
        && code.get(i + 1) instanceof StoreOp s && s.op().equals("astore")).toList();
    if (stored.isEmpty()) return; // the established discard-only popR lane
    if (!(stored.size() == 1 && pops.size() == 2 && infos.size() == 1
        && infos.get(0).savedR() == 1)) {
      // See Note [Multi-save nested case resumes] below: anything but the
      // exact single-save shape runs the multi-save gate, which admits
      // only the exact producer idiom and refuses everything else.
      checkMultiSavedRefPops(ctx, maxLocals, infos, code, pops, stored,
          ordinaryReserves, stableReserves);
      return;
    }
    MethodInfo info = infos.get(0);
    boolean voidIncoming = info.incomingR() == 0 && info.incomingW() == 0;
    if (info.kind() != InfoKind.RETURN_POINT || info.savedR() != 1
        || info.savedW() != 0 || (info.incomingR() != 1 && !voidIncoming)) {
      throw new FinishedRefused("saved REF pop is not the exact one-REF resume info at " + ctx);
    }
    int infoPop = pops.get(0);
    int payloadPop = stored.get(0);
    if (infoPop <= 0 || infoPop + 1 >= code.size()
        || !(code.get(infoPop - 1) instanceof LoadOp load && load.op().equals("aload")
            && load.slot() == 1)
        || !(code.get(infoPop + 1) instanceof PopOp)) {
      throw new FinishedRefused("saved REF resume does not begin with its Info pop at " + ctx);
    }
    int local = ((StoreOp) code.get(payloadPop + 1)).slot();
    boolean immediate = payloadPop == infoPop + 3 && payloadPop > 0
        && code.get(payloadPop - 1) instanceof LoadOp recv
        && recv.op().equals("aload") && recv.slot() == 1
        && payloadPop + 6 < code.size()
        && code.get(payloadPop + 2) instanceof LoadOp fiber
        && fiber.op().equals("aload") && fiber.slot() == 1
        && code.get(payloadPop + 3) instanceof FieldOp bank
        && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;")
        && code.get(payloadPop + 4) instanceof LdcIntOp zero && zero.value() == 0
        && code.get(payloadPop + 5) instanceof LoadOp root
        && root.op().equals("aload") && root.slot() == local
        && code.get(payloadPop + 6) instanceof ArrayOp store && store.op().equals("aastore");
    boolean observed =
        isObserveWindow(code, payloadPop, infoPop, maxLocals, local);
    boolean pushedBack =
        isPushBackWindow(code, payloadPop, infoPop, local);
    // VOID waits/yields have no incoming reference to observe or force.
    // Keep their saved payload in one of the immediate re-rooting windows.
    if (voidIncoming && !immediate && !pushedBack) {
      throw new FinishedRefused("VOID saved REF payload lacks its immediate local-root window at " + ctx);
    }
    boolean nestedForce =
        isNestedForceWindow(code, owner, payloadPop, infoPop, maxLocals, local);
    boolean sharedEmptyForce =
        isSharedEmptyForceWindow(code, owner, payloadPop, infoPop, maxLocals, local);
    if ((!immediate && !observed && !pushedBack && !nestedForce && !sharedEmptyForce)
        || local < 2 || local >= maxLocals) {
      throw new FinishedRefused("saved REF payload lacks its bounded immediate local-root window at " + ctx);
    }
    if (!ordinaryReserves.isEmpty() || !stableReserves.isEmpty()) {
      if (!ordinaryReserves.isEmpty() || stableReserves.size() != 1
          || stableReserves.get(0) >= infoPop - 1) {
        throw new FinishedRefused(
            "saved REF pop requires one stable current-segment reserve at " + ctx);
      }
      int reserve = stableReserves.get(0);
      if (reserve + 5 >= code.size()
          || !(code.get(reserve + 1) instanceof IfNeOp branch)
          || !(code.get(reserve + 2) instanceof LoadOp receiver
              && receiver.op().equals("aload") && receiver.slot() == 1)
          || !(code.get(reserve + 3) instanceof InvokeOp failed
              && isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveFailed", "()I"},
                  failed.owner(), failed.name(), failed.descriptor()))
          || !(code.get(reserve + 4) instanceof IReturnOp)
          || !(code.get(reserve + 5) instanceof LabelOp label)
          || !label.name().equals(branch.target())) {
        throw new FinishedRefused("saved REF stable reserve lacks its immediate failure return at " + ctx);
      }
    }
  }

  /**
   * Note [Multi-save nested case resumes]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A nested strict/join/worker ({@code $wgo}-style) case resume may keep
   * several saved references live across an inner case, so this gate
   * admits the exact multi-save producer idiom alongside the single-save
   * lane above: one info pop, then exactly one pop/store/republish
   * triple per saved slot, densely packed in order, each payload stored
   * to a distinct bounded local and immediately re-rooted to
   * {@code Fiber.r[0]}. Saved and incoming reference counts stay within
   * the {@code 0..63} resume-lane bounds with exact formal/incoming
   * agreement and no word banks. This mirrors the Haskell producer
   * contract (see Note [Nested data dispatch with multi-save resumes]
   * in {@code ModuleRefCaseLower} and the {@code 0..63} resume-lane
   * bounds in {@code ModuleRequest}): the single-save cap was a
   * validation convenience, never a soundness bound. The group-level
   * geometry gate owns the same bounds (see Note [Multi-save nested
   * case resumes] in {@code ModuleCodeWriter}); this gate additionally
   * pins exact saved-vs-emitted-pop agreement. Anything else (a payload
   * gap, a shared or out-of-range local, a missing republish, any word
   * bank, any count mismatch, any reserve outside the single stable
   * window) still refuses deterministically.
   */
  private static void checkMultiSavedRefPops(
      String ctx, int maxLocals, List<MethodInfo> infos, List<Op> code,
      List<Integer> pops, List<Integer> stored,
      List<Integer> ordinaryReserves, List<Integer> stableReserves) {
    if (infos.size() != 1) {
      throw new FinishedRefused("saved REF resume has the wrong pop/info count at " + ctx);
    }
    MethodInfo info = infos.get(0);
    if (info.kind() != InfoKind.RETURN_POINT || info.savedW() != 0) {
      throw new FinishedRefused("saved REF pop is not a multi-save REF resume info at " + ctx);
    }
    int saved = info.savedR();
    if (saved < 1 || saved > 63 || stored.size() != saved
        || pops.size() != stored.size() + 1) {
      throw new FinishedRefused("saved REF resume has the wrong pop/info count at " + ctx);
    }
    if (info.incomingR() < 0 || info.incomingR() > 63
        || info.formalArity() != info.incomingR()) {
      throw new FinishedRefused(
          "saved REF resume formal disagrees with its incoming count at " + ctx);
    }
    int infoPop = pops.get(0);
    if (infoPop <= 0 || infoPop + 1 >= code.size()
        || !(code.get(infoPop - 1) instanceof LoadOp load && load.op().equals("aload")
            && load.slot() == 1)
        || !(code.get(infoPop + 1) instanceof PopOp)) {
      throw new FinishedRefused("saved REF resume does not begin with its Info pop at " + ctx);
    }
    Set<Integer> locals = new LinkedHashSet<>();
    for (int k = 0; k < stored.size(); k++) {
      int payloadPop = stored.get(k);
      if (payloadPop != infoPop + 3 + 8 * k) {
        throw new FinishedRefused("saved REF multi-save payload is not densely packed at " + ctx);
      }
      int local = ((StoreOp) code.get(payloadPop + 1)).slot();
      if (local < 2 || local >= maxLocals || !locals.add(local)) {
        throw new FinishedRefused(
            "saved REF multi-save payload lacks its distinct bounded local at " + ctx);
      }
      if (payloadPop + 6 >= code.size()
          || !(code.get(payloadPop - 1) instanceof LoadOp recv
              && recv.op().equals("aload") && recv.slot() == 1)
          || !(code.get(payloadPop + 2) instanceof LoadOp fiber
              && fiber.op().equals("aload") && fiber.slot() == 1)
          || !(code.get(payloadPop + 3) instanceof FieldOp bank
              && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          || !(code.get(payloadPop + 4) instanceof LdcIntOp zero && zero.value() == 0)
          || !(code.get(payloadPop + 5) instanceof LoadOp root
              && root.op().equals("aload") && root.slot() == local)
          || !(code.get(payloadPop + 6) instanceof ArrayOp store
              && store.op().equals("aastore"))) {
        throw new FinishedRefused(
            "saved REF multi-save payload lacks its bounded republish window at " + ctx);
      }
    }
    if (!ordinaryReserves.isEmpty() || !stableReserves.isEmpty()) {
      if (!ordinaryReserves.isEmpty() || stableReserves.size() != 1
          || stableReserves.get(0) >= infoPop - 1) {
        throw new FinishedRefused(
            "saved REF pop requires one stable current-segment reserve at " + ctx);
      }
      int reserve = stableReserves.get(0);
      if (reserve + 5 >= code.size()
          || !(code.get(reserve + 1) instanceof IfNeOp branch)
          || !(code.get(reserve + 2) instanceof LoadOp receiver
              && receiver.op().equals("aload") && receiver.slot() == 1)
          || !(code.get(reserve + 3) instanceof InvokeOp failed
              && isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveFailed", "()I"},
                  failed.owner(), failed.name(), failed.descriptor()))
          || !(code.get(reserve + 4) instanceof IReturnOp)
          || !(code.get(reserve + 5) instanceof LabelOp label)
          || !label.name().equals(branch.target())) {
        throw new FinishedRefused("saved REF stable reserve lacks its immediate failure return at " + ctx);
      }
    }
  }

  /**
   * Force-read observe window for the saved TVar payload: the stored
   * TVar is left banked while the paired atom unboxes from
   * {@code Fiber.r[0]} through {@code Con$W1}/{@code w0} into a
   * bounded two-slot word local (no calls), then the SAME stored
   * local feeds the required {@code checkcast TVar} into exactly one
   * pinned {@code Stm.readTVarIO} static whose result stores to a
   * bounded reference local. No other call may appear between the
   * store and the observe call, and the observed TVar must be the
   * stored payload.
   */
  private static boolean isObserveWindow(
      List<Op> code, int payloadPop, int infoPop, int maxLocals, int local) {
    if (payloadPop != infoPop + 3 || payloadPop < 1
        || payloadPop + 12 >= code.size()) {
      return false;
    }
    if (!(code.get(payloadPop - 1) instanceof LoadOp recv
        && recv.op().equals("aload") && recv.slot() == 1)) {
      return false;
    }
    if (!(code.get(payloadPop + 1) instanceof StoreOp stored
        && stored.op().equals("astore") && stored.slot() == local)) {
      return false;
    }
    if (!code.get(payloadPop + 2).equals(new LoadOp("aload", 1))
        || !(code.get(payloadPop + 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;"))
        || !(code.get(payloadPop + 4) instanceof LdcIntOp zero
            && zero.value() == 0)
        || !code.get(payloadPop + 5).equals(new ArrayOp("aaload"))
        || !code.get(payloadPop + 6)
            .equals(new CheckCastOp("ghcjvm.rts.Con$W1"))
        || !(code.get(payloadPop + 7) instanceof FieldOp word
            && isField(word, "getfield", "ghcjvm.rts.Con$W1", "w0", "J"))
        || !(code.get(payloadPop + 8) instanceof StoreOp unboxed
            && unboxed.op().equals("lstore")
            && unboxed.slot() >= 2 && unboxed.slot() < maxLocals - 1)
        || !(code.get(payloadPop + 9) instanceof LoadOp payload
            && payload.op().equals("aload") && payload.slot() == local)
        || !code.get(payloadPop + 10)
            .equals(new CheckCastOp("ghcjvm.rts.TVar"))
        || !(code.get(payloadPop + 11) instanceof InvokeOp observe
            && observe.op().equals("invokestatic")
            && isTriple(new String[] {"ghcjvm.rts.Stm", "readTVarIO",
                "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"},
                observe.owner(), observe.name(), observe.descriptor()))
        || !(code.get(payloadPop + 12) instanceof StoreOp result
            && result.op().equals("astore")
            && result.slot() >= 2 && result.slot() < maxLocals)) {
      return false;
    }
    return true;
  }

  /**
   * Force-atom push-back alternative for the saved TVar payload: the
   * two-channel force resume re-roots the saved payload on the fiber
   * operand stack for the paired resume to pop, instead of restoring
   * it to {@code Fiber.r[0]}. The exact shape is the pop, the store
   * to the bounded payload local, and immediately the same bounded
   * local pushed back behind the fiber receiver, with no intervening
   * call. The reloaded local must be the stored payload local.
   */
  private static boolean isPushBackWindow(
      List<Op> code, int payloadPop, int infoPop, int local) {
    if (payloadPop != infoPop + 3 || payloadPop < 1
        || payloadPop + 4 >= code.size()) {
      return false;
    }
    if (!code.get(payloadPop - 1).equals(new LoadOp("aload", 1))) {
      return false;
    }
    if (!(code.get(payloadPop + 1) instanceof StoreOp stored
        && stored.op().equals("astore") && stored.slot() == local)) {
      return false;
    }
    if (!code.get(payloadPop + 2).equals(new LoadOp("aload", 1))) {
      return false;
    }
    if (!(code.get(payloadPop + 3) instanceof LoadOp back
        && back.op().equals("aload") && back.slot() == local)) {
      return false;
    }
    return code.get(payloadPop + 4).equals(new InvokeOp("invokevirtual",
        "ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"));
  }

  /**
   * Nested private-handler force window for the saved TVar payload:
   * the stored TVar waits only for the worker {@code Pap}
   * construction and the guarded reference-plus-word {@code Apply}
   * chain the handler force resume emits. The exact shape is the
   * pop, the store to the bounded payload local, the atom unbox
   * from {@code Fiber.r[0]} through {@code Con$W1}/{@code w0} into
   * a bounded two-slot word local (no calls), the exact empty-env
   * {@code Pap} capture in either admitted form (the cloning capture:
   * zeroed word, reference, and tag arrays, {@code new}/{@code dup},
   * the owned descriptor load plus the {@code Pap.descriptor} static,
   * the owned worker load, the scratch env loads, {@code arityLeft} 3,
   * the cloning {@code Pap.&lt;init&gt;}, and the action-slot store;
   * or the shared-empty capture: the worker {@code Info} through the
   * admitted {@code Pap.ofFunction} triple, stored to a tv-disjoint
   * bounded action slot with no scratch slots — see
   * {@link #isSharedEmptyForceWindow}), the pinned result
   * {@code pushInfo}, and the {@code Apply.applyRef} fed by
   * the fiber plus the built action slot plus the SAME stored TVar
   * local, opening the exact expected-{@code RETURN} guard. Every
   * capture scratch slot of the cloning form (words, references, tags,
   * action) stays off both live long locals, and the guarded
   * {@code Apply.applyWord} continuation reloads the SAME unboxed word
   * local. The only calls between the store and the staged
   * {@code applyRef} are the pinned {@code Pap.descriptor} static, the
   * pinned {@code Pap.&lt;init&gt;} (or the pinned
   * {@code Pap.ofFunction} in the shared-empty form), and the pinned
   * result {@code Fiber.pushInfo}: no blanket call admission, no unpinned
   * local read, and no {@code TVar} checkcast (the TVar feeds the
   * staged transfer directly as the reference argument, so forged
   * {@code Object}-to-{@code TVar} code stays refused). The staged
   * {@code Apply} gate independently proves the worker {@code Pap}
   * (declared source {@code FUNCTION} formal arity 3),
   * the action-slot feed, and the guarded chain tail.
   */
  private static boolean isNestedForceWindow(List<Op> code, String owner,
      int payloadPop, int infoPop, int maxLocals, int local) {
    if (payloadPop != infoPop + 3 || payloadPop < 1
        || payloadPop + 56 >= code.size()) {
      return false;
    }
    if (!code.get(payloadPop - 1).equals(new LoadOp("aload", 1))) {
      return false;
    }
    if (!(code.get(payloadPop + 1) instanceof StoreOp stored
        && stored.op().equals("astore") && stored.slot() == local)) {
      return false;
    }
    if (!code.get(payloadPop + 2).equals(new LoadOp("aload", 1))
        || !(code.get(payloadPop + 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;"))
        || !(code.get(payloadPop + 4) instanceof LdcIntOp zero
            && zero.value() == 0)
        || !code.get(payloadPop + 5).equals(new ArrayOp("aaload"))
        || !code.get(payloadPop + 6)
            .equals(new CheckCastOp("ghcjvm.rts.Con$W1"))
        || !(code.get(payloadPop + 7) instanceof FieldOp word
            && isField(word, "getfield", "ghcjvm.rts.Con$W1", "w0", "J"))
        || !(code.get(payloadPop + 8) instanceof StoreOp unboxed
            && unboxed.op().equals("lstore")
            && unboxed.slot() >= 2 && unboxed.slot() < maxLocals - 1)) {
      return false;
    }
    int wordSlot = ((StoreOp) code.get(payloadPop + 8)).slot();
    int s = payloadPop + 9;
    if (!(code.get(s) instanceof NewWordArrayOp wordArray && wordArray.count() == 0)
        || !(code.get(s + 1) instanceof StoreOp wordStore
            && wordStore.op().equals("astore") && wordStore.slot() >= 2
            && wordStore.slot() < maxLocals)
        || !(code.get(s + 2) instanceof NewRefArrayOp refArray && refArray.count() == 0)
        || !(code.get(s + 3) instanceof StoreOp refStore
            && refStore.op().equals("astore") && refStore.slot() >= 2
            && refStore.slot() < maxLocals)
        || !(code.get(s + 4) instanceof NewByteArrayOp tagArray && tagArray.count() == 0)
        || !(code.get(s + 5) instanceof StoreOp tagStore
            && tagStore.op().equals("astore") && tagStore.slot() >= 2
            && tagStore.slot() < maxLocals)) {
      return false;
    }
    int wordsSlot = ((StoreOp) code.get(s + 1)).slot();
    int refsSlot = ((StoreOp) code.get(s + 3)).slot();
    int tagsSlot = ((StoreOp) code.get(s + 5)).slot();
    if (!code.get(s + 6).equals(new LoadOp("aload", 0))
        || !(code.get(s + 7) instanceof FieldOp descOwner)
        || !isField(descOwner, "getfield", owner, "infos", "[Lghcjvm/rts/Info;")
        || !(code.get(s + 8) instanceof LdcIntOp workerLoad)
        || !code.get(s + 9).equals(new ArrayOp("aaload"))
        || !code.get(s + 10).equals(new FieldOp("getfield",
            "ghcjvm.rts.Info", "name", "Ljava/lang/String;"))
        || !code.get(s + 11).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Pap", "descriptor", "(Ljava/lang/String;)Lghcjvm/rts/Info;"))
        || !code.get(s + 12).equals(new LoadOp("aload", 0))
        || !(code.get(s + 13) instanceof FieldOp funOwner)
        || !isField(funOwner, "getfield", owner, "infos", "[Lghcjvm/rts/Info;")
        || !(code.get(s + 14) instanceof LdcIntOp workerReload)
        || workerReload.value() != workerLoad.value()
        || !code.get(s + 15).equals(new ArrayOp("aaload"))
        || !code.get(s + 16).equals(new LoadOp("aload", wordsSlot))
        || !code.get(s + 17).equals(new LoadOp("aload", refsSlot))
        || !code.get(s + 18).equals(new LoadOp("aload", tagsSlot))
        || !(code.get(s + 19) instanceof LdcIntOp arityLeft)
        || arityLeft.value() != 3
        || !(code.get(s + 20) instanceof InvokeOp init
            && init.op().equals("invokestatic")
            && isTriple(PAP_OF_N, init.owner(), init.name(), init.descriptor()))
        || !(code.get(s + 21) instanceof StoreOp action
            && action.op().equals("astore") && action.slot() >= 2
            && action.slot() < maxLocals)) {
      return false;
    }
    int actionSlot = ((StoreOp) code.get(s + 21)).slot();
    if (wordsSlot == refsSlot || wordsSlot == tagsSlot || wordsSlot == actionSlot
        || refsSlot == tagsSlot || refsSlot == actionSlot || tagsSlot == actionSlot
        || local == wordsSlot || local == refsSlot || local == tagsSlot
        || local == actionSlot || local == wordSlot || local == wordSlot + 1
        || wordsSlot == wordSlot || wordsSlot == wordSlot + 1
        || refsSlot == wordSlot || refsSlot == wordSlot + 1
        || tagsSlot == wordSlot || tagsSlot == wordSlot + 1
        || actionSlot == wordSlot || actionSlot == wordSlot + 1) {
      return false;
    }
    if (!code.get(s + 22).equals(new LoadOp("aload", 1))
        || !code.get(s + 23).equals(new LoadOp("aload", 0))
        || !(code.get(s + 24) instanceof FieldOp resume
            && isField(resume, "getfield", owner, "infos", "[Lghcjvm/rts/Info;"))
        || !(code.get(s + 25) instanceof LdcIntOp)
        || !code.get(s + 26).equals(new ArrayOp("aaload"))
        || !code.get(s + 27).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))
        || !code.get(s + 28).equals(new LoadOp("aload", 1))
        || !code.get(s + 29).equals(new LoadOp("aload", actionSlot))
        || !code.get(s + 30).equals(new LoadOp("aload", local))
        || !code.get(s + 31).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Apply", "applyRef",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"))
        || !isReturnGuard(code, s + 32)) {
      return false;
    }
    if (!code.get(s + 39).equals(new LoadOp("aload", 1))
        || !isBankRefZero(code, s + 40)
        || !(code.get(s + 44) instanceof LoadOp wordReload
            && wordReload.op().equals("lload") && wordReload.slot() == wordSlot)
        || !code.get(s + 45).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Apply", "applyWord",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"))) {
      return false;
    }
    return true;
  }

  /**
   * Shared-empty nested private-handler force window for the saved TVar
   * payload, mirroring the native {@code isForceTvCarryTail} shared-empty
   * variant plus its {@code checkForceTvCarryPins} cover: the stored TVar
   * waits only for the worker {@code Info} through the admitted
   * {@code Pap.ofFunction} triple (stored to a tv-disjoint bounded action
   * slot holding no live tv, with no scratch slots), the pinned result
   * {@code pushInfo}, and the {@code Apply.applyRef} fed by the fiber
   * plus the built action slot plus the SAME stored TVar local, opening
   * the exact expected-{@code RETURN} guard. The guarded
   * {@code Apply.applyWord} continuation reloads the SAME unboxed word
   * local, and the TVar stays off both word locals and the action slot.
   */
  private static boolean isSharedEmptyForceWindow(List<Op> code, String owner,
      int payloadPop, int infoPop, int maxLocals, int local) {
    if (payloadPop != infoPop + 3 || payloadPop < 1
        || payloadPop + 52 >= code.size()) {
      return false;
    }
    if (!code.get(payloadPop - 1).equals(new LoadOp("aload", 1))) {
      return false;
    }
    if (!(code.get(payloadPop + 1) instanceof StoreOp stored
        && stored.op().equals("astore") && stored.slot() == local)) {
      return false;
    }
    if (!code.get(payloadPop + 2).equals(new LoadOp("aload", 1))
        || !(code.get(payloadPop + 3) instanceof FieldOp bank
            && isField(bank, "getfield", "ghcjvm.rts.Fiber", "r",
                "[Ljava/lang/Object;"))
        || !(code.get(payloadPop + 4) instanceof LdcIntOp zero
            && zero.value() == 0)
        || !code.get(payloadPop + 5).equals(new ArrayOp("aaload"))
        || !code.get(payloadPop + 6)
            .equals(new CheckCastOp("ghcjvm.rts.Con$W1"))
        || !(code.get(payloadPop + 7) instanceof FieldOp word
            && isField(word, "getfield", "ghcjvm.rts.Con$W1", "w0", "J"))
        || !(code.get(payloadPop + 8) instanceof StoreOp unboxed
            && unboxed.op().equals("lstore")
            && unboxed.slot() >= 2 && unboxed.slot() < maxLocals - 1)) {
      return false;
    }
    int wordSlot = ((StoreOp) code.get(payloadPop + 8)).slot();
    int s = payloadPop + 9;
    if (!code.get(s).equals(new LoadOp("aload", 0))
        || !(code.get(s + 1) instanceof FieldOp descOwner
            && isField(descOwner, "getfield", owner, "infos", "[Lghcjvm/rts/Info;"))
        || !(code.get(s + 2) instanceof LdcIntOp)
        || !code.get(s + 3).equals(new ArrayOp("aaload"))
        || !code.get(s + 4).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"))
        || !(code.get(s + 5) instanceof StoreOp actionStore
            && actionStore.op().equals("astore") && actionStore.slot() >= 2
            && actionStore.slot() < maxLocals)) {
      return false;
    }
    int actionSlot = ((StoreOp) code.get(s + 5)).slot();
    if (local == actionSlot || local == wordSlot || local == wordSlot + 1
        || actionSlot == wordSlot || actionSlot == wordSlot + 1) {
      return false;
    }
    if (!code.get(s + 6).equals(new LoadOp("aload", 1))
        || !code.get(s + 7).equals(new LoadOp("aload", 0))
        || !(code.get(s + 8) instanceof FieldOp resume
            && isField(resume, "getfield", owner, "infos", "[Lghcjvm/rts/Info;"))
        || !(code.get(s + 9) instanceof LdcIntOp)
        || !code.get(s + 10).equals(new ArrayOp("aaload"))
        || !code.get(s + 11).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))
        || !code.get(s + 12).equals(new LoadOp("aload", 1))
        || !code.get(s + 13).equals(new LoadOp("aload", actionSlot))
        || !code.get(s + 14).equals(new LoadOp("aload", local))
        || !code.get(s + 15).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Apply", "applyRef",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"))
        || !isReturnGuard(code, s + 16)) {
      return false;
    }
    if (!code.get(s + 23).equals(new LoadOp("aload", 1))
        || !isBankRefZero(code, s + 24)
        || !(code.get(s + 28) instanceof LoadOp wordReload
            && wordReload.op().equals("lload") && wordReload.slot() == wordSlot)
        || !code.get(s + 29).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Apply", "applyWord",
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"))) {
      return false;
    }
    return true;
  }

  /**
   * Apply status codes transfer control and therefore return untouched:
   * every {@code Apply} call is either returned immediately or, for
   * the value-producing {@code applyRef}/{@code applyWord} stages, an
   * expected-{@code RETURN} guarded stage whose seven-op window
   * ({@code dup}, {@code ldc -2}, {@code iadd}, {@code ifeq}, the
   * immediate non-{@code RETURN} return, the joined label, and
   * {@code pop}) continues staging only on {@code Abi.RETURN}. A
   * method with a guarded stage must stage the exact worker chain —
   * one {@code applyWord} (the word-only worker) or
   * {@code applyRef} then {@code applyWord} (the reference-plus-word
   * worker) — prove its worker {@code Pap} in either admitted form:
   * the constructed worker {@code Pap} (empty environment,
   * {@code arityLeft} 2 or 3 matching the declared source
   * {@code FUNCTION} formal arity) or the shared-empty
   * {@code Pap.ofFunction} window (no env arrays, no {@code new Pap},
   * worker formal 2 or 3) feeding the first staged target off the
   * built action slot with every continuation fed off
   * {@code Fiber.r[0]}, and end the chain in a final
   * {@code applyVoid} returned immediately.
   */
  private static void checkApplyStatusWindows(String ctx, String owner, int maxLocals,
      List<FinishedMethod> moduleMethods, List<Op> code) {
    List<Integer> staged = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof InvokeOp call) || !call.op().equals("invokestatic")
          || !isApplyStatus(call)) {
        continue;
      }
      if (i + 1 < code.size() && code.get(i + 1) instanceof IReturnOp) {
        continue;
      }
      if ((call.name().equals("applyRef") || call.name().equals("applyWord"))
          && isReturnGuard(code, i + 1)) {
        staged.add(i);
        continue;
      }
      throw new FinishedRefused("Apply status is not returned immediately at " + ctx);
    }
    if (!staged.isEmpty()) {
      List<String> kinds = new ArrayList<>();
      for (int index : staged) {
        kinds.add(((InvokeOp) code.get(index)).name());
      }
      if (!kinds.equals(List.of("applyWord"))
          && !kinds.equals(List.of("applyRef", "applyWord"))) {
        throw new FinishedRefused(
            "Apply staged prefix is not the worker word or ref-word chain at " + ctx);
      }
      int last = -1;
      for (int i = code.size() - 1; i >= 0; i--) {
        if (code.get(i) instanceof InvokeOp call && call.op().equals("invokestatic")
            && isApplyStatus(call)) {
          last = i;
          break;
        }
      }
      if (last < 0 || !(code.get(last) instanceof InvokeOp lastCall)
          || !lastCall.name().equals("applyVoid") || last + 1 >= code.size()
          || !(code.get(last + 1) instanceof IReturnOp)) {
        throw new FinishedRefused(
            "staged Apply chain lacks its final immediate applyVoid at " + ctx);
      }
      if (!isLegacyPapStaging(owner, moduleMethods, code, staged, last)) {
        if (!isSharedEmptyPapStaging(owner, maxLocals, moduleMethods, code, staged, last)) {
          checkConstructedPapStaging(ctx, owner, maxLocals, moduleMethods, code, staged, last);
        }
      }
    }
  }

  /** A factory Pap must itself feed the first apply; later stages consume r[0]. */
  private static boolean isLegacyPapStaging(String owner,
      List<FinishedMethod> methods, List<Op> code, List<Integer> staged, int lastVoid) {
    int first = staged.get(0);
    if (first < 7 || lastVoid != staged.get(staged.size() - 1) + 13
        || lastVoid + 1 != code.size() - 1
        || !code.get(first - 7).equals(new LoadOp("aload", 1))
        || !code.get(first - 6).equals(new LoadOp("aload", 0))
        || !(code.get(first - 5) instanceof FieldOp field
            && isField(field, "getfield", owner, "infos", "[Lghcjvm/rts/Info;"))
        || !(code.get(first - 4) instanceof LdcIntOp target)
        || !code.get(first - 3).equals(new ArrayOp("aaload"))
        || !code.get(first - 2).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"))) {
      return false;
    }
    int need = staged.size() == 1 ? 2 : 3;
    int matches = 0;
    for (FinishedMethod method : methods) {
      for (MethodInfo info : method.infos()) {
        if (method.owner().equals(owner) && info.index() == target.value()) {
          if (info.kind() != InfoKind.FUNCTION || info.formalArity() != need) return false;
          matches++;
        }
      }
    }
    Op value = code.get(first - 1);
    if (matches != 1 || (need == 2 ? !isStageWord(value)
        : !(value instanceof LoadOp load && load.op().equals("aload")))) return false;
    if (staged.size() == 2) {
      int second = staged.get(1);
      if (second != first + 14
          || !code.get(second - 6).equals(new LoadOp("aload", 1))
          || !isBankRefZero(code, second - 5)
          || !isStageWord(code.get(second - 1))) return false;
    }
    return code.get(lastVoid - 5).equals(new LoadOp("aload", 1))
        && isBankRefZero(code, lastVoid - 4);
  }

  private static boolean isStageWord(Op op) {
    return op instanceof LdcLongOp
        || (op instanceof LoadOp load && load.op().equals("lload"));
  }

  /**
   * Shared-empty-env worker-{@code Pap} staging for a guarded
   * {@code Apply} chain, mirroring the native {@code sharedEmptyPaps}
   * cover: the 6-op {@code ofFunction} window the empty-sat lowering
   * emits (owned {@code infos} load, the admitted {@code Pap.ofFunction}
   * triple, and the action-slot store), with no env arrays, no
   * {@code new Pap}, and no clone. The worker row supplies the formal
   * arity (2 for the word-only chain, 3 for the reference-plus-word
   * chain) and the identical contiguous {@code Apply} tail below proves
   * the chain. An unrelated {@code ofFunction} call never proves a chain
   * on its own: the tail match ties the store to the actual first-apply
   * action slot, and the whole-method absence of any cloning
   * construction mirrors the cloning path's uniqueness guard.
   */
  private static boolean isSharedEmptyPapStaging(String owner, int maxLocals,
      List<FinishedMethod> moduleMethods, List<Op> code, List<Integer> staged,
      int lastVoid) {
    for (Op op : code) {
      if (op.equals(new NewOp("ghcjvm.rts.Pap"))) {
        return false;
      }
      if (op instanceof InvokeOp call
          && isTriple(PAP_OF_N, call.owner(), call.name(), call.descriptor())) {
        return false;
      }
    }
    int need = staged.size() == 1 ? 2 : 3;
    for (int i = 0; i + 5 < code.size(); i++) {
      if (!code.get(i).equals(new LoadOp("aload", 0))) {
        continue;
      }
      if (!(code.get(i + 1) instanceof FieldOp field)
          || !isField(field, "getfield", owner, "infos", "[Lghcjvm/rts/Info;")) {
        continue;
      }
      if (!(code.get(i + 2) instanceof LdcIntOp worker)) {
        continue;
      }
      if (!code.get(i + 3).equals(new ArrayOp("aaload"))) {
        continue;
      }
      if (!code.get(i + 4).equals(new InvokeOp("invokestatic",
          "ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"))) {
        continue;
      }
      if (!(code.get(i + 5) instanceof StoreOp action)
          || !action.op().equals("astore") || action.slot() < 2
          || action.slot() >= maxLocals) {
        continue;
      }
      int s = i + 5;
      int actionSlot = action.slot();
      int matches = 0;
      boolean formalFunction = false;
      for (FinishedMethod moduleMethod : moduleMethods) {
        for (MethodInfo info : moduleMethod.infos()) {
          if (moduleMethod.owner().equals(owner) && info.index() == worker.value()) {
            matches++;
            if (info.kind() == InfoKind.FUNCTION && info.formalArity() == need) {
              formalFunction = true;
            }
          }
        }
      }
      if (matches != 1 || !formalFunction) {
        continue;
      }
      int first = staged.get(0);
      if (first != s + 10) {
        continue;
      }
      if (staged.size() == 1) {
        if (s + 24 >= code.size()) {
          continue;
        }
      } else if (s + 38 >= code.size()) {
        continue;
      }
      if (!code.get(s + 1).equals(new LoadOp("aload", 1))
          || !code.get(s + 2).equals(new LoadOp("aload", 0))
          || !(code.get(s + 3) instanceof FieldOp resume)
          || !isField(resume, "getfield", owner, "infos", "[Lghcjvm/rts/Info;")
          || !(code.get(s + 4) instanceof LdcIntOp)
          || !code.get(s + 5).equals(new ArrayOp("aaload"))
          || !code.get(s + 6).equals(new InvokeOp("invokevirtual",
              "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))) {
        continue;
      }
      InvokeOp firstApply = (InvokeOp) code.get(first);
      Op firstValue = code.get(first - 1);
      boolean firstValueFed;
      if (firstApply.name().equals("applyWord")) {
        firstValueFed = firstValue instanceof LoadOp load
            && load.op().equals("lload") && load.slot() >= 2
            && load.slot() < maxLocals - 1;
      } else {
        firstValueFed = firstValue instanceof LoadOp load
            && load.op().equals("aload") && load.slot() >= 2
            && load.slot() < maxLocals;
      }
      if (!code.get(first - 3).equals(new LoadOp("aload", 1))
          || !code.get(first - 2).equals(new LoadOp("aload", actionSlot))
          || !firstValueFed) {
        continue;
      }
      if (staged.size() == 2) {
        int second = staged.get(1);
        Op secondValue = second - 1 >= 0 ? code.get(second - 1) : null;
        boolean secondWordFed = secondValue instanceof LoadOp load
            && load.op().equals("lload") && load.slot() >= 2
            && load.slot() < maxLocals - 1;
        if (second != first + 14 || !code.get(second - 6).equals(new LoadOp("aload", 1))
            || !isBankRefZero(code, second - 5) || !secondWordFed) {
          continue;
        }
      }
      if (lastVoid != staged.get(staged.size() - 1) + 13
          || lastVoid + 1 != code.size() - 1
          || !code.get(lastVoid - 5).equals(new LoadOp("aload", 1))
          || !isBankRefZero(code, lastVoid - 4)) {
        continue;
      }
      return true;
    }
    return false;
  }

  /**
   * Constructed worker-{@code Pap} staging for a guarded
   * {@code Apply} chain: exactly one worker {@code Pap} built through
   * the exact empty-environment construction window (zeroed word,
   * reference, and tag arrays, {@code new}/{@code dup}, the owned
   * descriptor load plus {@code Pap.descriptor}, the owned worker
   * {@code FUNCTION} load, the scratch env loads, the
   * {@code arityLeft} 2-or-3 operand, the cloning
   * {@code Pap.&lt;init&gt;}, and the action-slot store), where the
   * worker load resolves to one declared source {@code FUNCTION}
   * info whose formal arity equals the built {@code arityLeft} and
   * the chain need (2 for the word-only chain, 3 for the
   * reference-plus-word chain). The first staged target feeds the
   * built action slot; every continuation target — the second
   * staged target and the final {@code applyVoid} — feeds exactly
   * {@code Fiber.r[0]}.
   */
  private static void checkConstructedPapStaging(String ctx, String owner, int maxLocals,
      List<FinishedMethod> moduleMethods, List<Op> code, List<Integer> staged,
      int lastVoid) {
    List<Integer> news = new ArrayList<>();
    List<Integer> inits = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i).equals(new NewOp("ghcjvm.rts.Pap"))) {
        news.add(i);
      }
      if (code.get(i) instanceof InvokeOp call && call.op().equals("invokestatic")
          && isTriple(PAP_OF_N, call.owner(), call.name(), call.descriptor())) {
        inits.add(i);
      }
    }
    // Note [Pap.ofN for sat capture]: raw `new Pap` never appears.
    if (!news.isEmpty() || inits.size() != 1) {
      throw new FinishedRefused(
          "staged Apply Pap construction is not exactly one worker Pap at " + ctx);
    }
    int s = inits.get(0) - 20;
    if (s < 0 || s + 21 >= code.size()) {
      throw new FinishedRefused(
          "staged Apply Pap construction leaves its exact empty-env window at " + ctx);
    }
    if (!(code.get(s) instanceof NewWordArrayOp wordArray && wordArray.count() == 0)
        || !(code.get(s + 1) instanceof StoreOp wordStore
            && wordStore.op().equals("astore") && wordStore.slot() >= 2
            && wordStore.slot() < maxLocals)
        || !(code.get(s + 2) instanceof NewRefArrayOp refArray && refArray.count() == 0)
        || !(code.get(s + 3) instanceof StoreOp refStore
            && refStore.op().equals("astore") && refStore.slot() >= 2
            && refStore.slot() < maxLocals)
        || !(code.get(s + 4) instanceof NewByteArrayOp tagArray && tagArray.count() == 0)
        || !(code.get(s + 5) instanceof StoreOp tagStore
            && tagStore.op().equals("astore") && tagStore.slot() >= 2
            && tagStore.slot() < maxLocals)) {
      throw new FinishedRefused(
          "staged Apply Pap construction leaves its exact empty-env window at " + ctx);
    }
    int wordsSlot = ((StoreOp) code.get(s + 1)).slot();
    int refsSlot = ((StoreOp) code.get(s + 3)).slot();
    int tagsSlot = ((StoreOp) code.get(s + 5)).slot();
    if (!code.get(s + 6).equals(new LoadOp("aload", 0))
        || !(code.get(s + 7) instanceof FieldOp descOwner)
        || !isField(descOwner, "getfield", owner, "infos", "[Lghcjvm/rts/Info;")
        || !(code.get(s + 8) instanceof LdcIntOp workerLoad)
        || !code.get(s + 9).equals(new ArrayOp("aaload"))
        || !code.get(s + 10).equals(new FieldOp("getfield",
            "ghcjvm.rts.Info", "name", "Ljava/lang/String;"))
        || !code.get(s + 11).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Pap", "descriptor", "(Ljava/lang/String;)Lghcjvm/rts/Info;"))
        || !code.get(s + 12).equals(new LoadOp("aload", 0))
        || !(code.get(s + 13) instanceof FieldOp funOwner)
        || !isField(funOwner, "getfield", owner, "infos", "[Lghcjvm/rts/Info;")
        || !(code.get(s + 14) instanceof LdcIntOp workerReload)
        || workerReload.value() != workerLoad.value()
        || !code.get(s + 15).equals(new ArrayOp("aaload"))
        || !code.get(s + 16).equals(new LoadOp("aload", wordsSlot))
        || !code.get(s + 17).equals(new LoadOp("aload", refsSlot))
        || !code.get(s + 18).equals(new LoadOp("aload", tagsSlot))
        || !(code.get(s + 19) instanceof LdcIntOp arityLeft)
        || (arityLeft.value() != 2 && arityLeft.value() != 3)
        || !(code.get(s + 21) instanceof StoreOp action
            && action.op().equals("astore") && action.slot() >= 2
            && action.slot() < maxLocals)) {
      throw new FinishedRefused(
          "staged Apply Pap construction leaves its exact empty-env window at " + ctx);
    }
    int actionSlot = ((StoreOp) code.get(s + 21)).slot();
    if (wordsSlot == refsSlot || wordsSlot == tagsSlot || wordsSlot == actionSlot
        || refsSlot == tagsSlot || refsSlot == actionSlot || tagsSlot == actionSlot) {
      throw new FinishedRefused(
          "staged Apply Pap construction leaves its exact empty-env window at " + ctx);
    }
    int need = staged.size() == 1 ? 2 : 3;
    if (arityLeft.value() != need) {
      throw new FinishedRefused(
          "staged Apply Pap arityLeft disagrees with its worker chain at " + ctx);
    }
    int worker = workerLoad.value();
    int matches = 0;
    boolean formalFunction = false;
    for (FinishedMethod moduleMethod : moduleMethods) {
      for (MethodInfo info : moduleMethod.infos()) {
        if (moduleMethod.owner().equals(owner) && info.index() == worker) {
          matches++;
          if (info.kind() == InfoKind.FUNCTION && info.formalArity() == arityLeft.value()) {
            formalFunction = true;
          }
        }
      }
    }
    if (matches == 0) {
      throw new FinishedRefused(
          "staged Apply Pap worker is not a declared info at " + ctx);
    }
    if (matches > 1) {
      throw new FinishedRefused(
          "staged Apply Pap worker is declared more than once at " + ctx);
    }
    if (!formalFunction) {
      throw new FinishedRefused(
          "staged Apply Pap worker is not a declared formal function at " + ctx);
    }
    int first = staged.get(0);
    if (first != s + 31
        || !code.get(s + 22).equals(new LoadOp("aload", 1))
        || !code.get(s + 23).equals(new LoadOp("aload", 0))
        || !(code.get(s + 24) instanceof FieldOp resume
            && isField(resume, "getfield", owner, "infos", "[Lghcjvm/rts/Info;"))
        || !(code.get(s + 25) instanceof LdcIntOp)
        || !code.get(s + 26).equals(new ArrayOp("aaload"))
        || !code.get(s + 27).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))) {
      throw new FinishedRefused(
          "staged Apply first target is not the constructed worker Pap at " + ctx);
    }
    InvokeOp firstApply = (InvokeOp) code.get(first);
    Op firstValue = code.get(first - 1);
    boolean firstValueFed;
    if (firstApply.name().equals("applyWord")) {
      firstValueFed = firstValue instanceof LoadOp
          && ((LoadOp) firstValue).op().equals("lload")
          && ((LoadOp) firstValue).slot() >= 2
          && ((LoadOp) firstValue).slot() < maxLocals - 1;
    } else {
      firstValueFed = firstValue instanceof LoadOp
          && ((LoadOp) firstValue).op().equals("aload")
          && ((LoadOp) firstValue).slot() >= 2
          && ((LoadOp) firstValue).slot() < maxLocals;
    }
    if (!code.get(first - 3).equals(new LoadOp("aload", 1))
        || !code.get(first - 2).equals(new LoadOp("aload", actionSlot))
        || !firstValueFed) {
      throw new FinishedRefused(
          "staged Apply first target is not the constructed worker Pap at " + ctx);
    }
    if (staged.size() == 2) {
      int second = staged.get(1);
      Op secondValue = second - 1 >= 0 ? code.get(second - 1) : null;
      boolean secondWordFed = secondValue instanceof LoadOp
          && ((LoadOp) secondValue).op().equals("lload")
          && ((LoadOp) secondValue).slot() >= 2
          && ((LoadOp) secondValue).slot() < maxLocals - 1;
      if (second != first + 14 || !code.get(second - 6).equals(new LoadOp("aload", 1))
          || !isBankRefZero(code, second - 5) || !secondWordFed) {
        throw new FinishedRefused(
            "staged Apply continuation target is not Fiber.r[0] at " + ctx);
      }
    }
    if (lastVoid != staged.get(staged.size() - 1) + 13
        || lastVoid + 1 != code.size() - 1
        || !code.get(lastVoid - 5).equals(new LoadOp("aload", 1))
        || !isBankRefZero(code, lastVoid - 4)) {
      throw new FinishedRefused(
          "staged Apply continuation target is not Fiber.r[0] at " + ctx);
    }
  }

  /** The exact four-op {@code Fiber.r[0]} bank read feeding a continuation target. */
  private static boolean isBankRefZero(List<Op> code, int at) {
    return at + 3 < code.size()
        && code.get(at).equals(new LoadOp("aload", 1))
        && code.get(at + 1).equals(new FieldOp("getfield",
            "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
        && code.get(at + 2).equals(new LdcIntOp(0))
        && code.get(at + 3).equals(new ArrayOp("aaload"));
  }

  /**
   * The exact expected-{@code RETURN} stage guard rooted at {@code j}:
   * the duplicated status minus two is zero exactly for
   * {@code Abi.RETURN} (2), so the {@code ifeq} edge rejoins staging
   * at the following label (popping the spare copy) while any other
   * status returns immediately.
   */
  private static boolean isReturnGuard(List<Op> code, int j) {
    if (j + 6 >= code.size()) {
      return false;
    }
    if (!(code.get(j) instanceof DupOp)) {
      return false;
    }
    if (!(code.get(j + 1) instanceof LdcIntOp minus
        && minus.value() == -2)) {
      return false;
    }
    if (!(code.get(j + 2) instanceof IAddOp)) {
      return false;
    }
    if (!(code.get(j + 3) instanceof IfEqOp branch)) {
      return false;
    }
    if (!(code.get(j + 4) instanceof IReturnOp)) {
      return false;
    }
    if (!(code.get(j + 5) instanceof LabelOp label)
        || !label.name().equals(branch.target())) {
      return false;
    }
    return code.get(j + 6) instanceof PopOp;
  }

  private static boolean isApplyStatus(InvokeOp call) {
    return call.owner().equals("ghcjvm.rts.Apply")
        && (call.name().equals("applyRef")
            && call.descriptor().equals(
                "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
            || call.name().equals("applyWord")
            && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
            || call.name().equals("applyVoid")
            && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"));
  }

  /** The raise bridge transfers control; return its status untouched. */
  private static void checkRaiseStatusWindows(String ctx, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof InvokeOp call && call.op().equals("invokestatic")
          && call.owner().equals("ghcjvm.rts.RaiseOps") && call.name().equals("raise")
          && call.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
          && (i + 1 >= code.size() || !(code.get(i + 1) instanceof IReturnOp))) {
        throw new FinishedRefused("Raise status is not returned immediately at " + ctx);
      }
    }
  }

  /** ApplyFrame Info values only feed the exact Fiber.pushInfo window. */
  private static void checkApplyFrameWindows(String ctx, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof InvokeOp call) || !call.op().equals("invokestatic")
          || !isApplyFrame(call)) {
        continue;
      }
      boolean exact = i > 0 && code.get(i - 1) instanceof LoadOp load
          && load.op().equals("aload") && load.slot() == 1
          && i + 1 < code.size() && code.get(i + 1) instanceof InvokeOp push
          && push.op().equals("invokevirtual")
          && isTriple(new String[] {"ghcjvm.rts.Fiber", "pushInfo",
              "(Lghcjvm/rts/Info;)V"}, push.owner(), push.name(), push.descriptor());
      if (!exact) {
        throw new FinishedRefused(
            "ApplyFrame value is outside the exact Fiber.pushInfo window at " + ctx);
      }
    }
  }

  private static boolean isApplyFrame(InvokeOp call) {
    return call.owner().equals("ghcjvm.rts.ApplyFrame")
        && (call.name().equals("ref") && call.descriptor().equals("()Lghcjvm/rts/Info;")
            || call.name().equals("word") && call.descriptor().equals("()Lghcjvm/rts/Info;")
            || call.name().equals("voidFrame")
                && call.descriptor().equals("()Lghcjvm/rts/Info;"));
  }

  /** Fiber.takeR is only a bounded register read into a non-argument local. */
  private static void checkTakeRWindows(
      String ctx, int maxLocals, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof InvokeOp call) || !call.op().equals("invokevirtual")
          || !call.owner().equals("ghcjvm.rts.Fiber") || !call.name().equals("takeR")
          || !call.descriptor().equals("(I)Ljava/lang/Object;")) {
        continue;
      }
      boolean exact = i >= 2 && code.get(i - 2) instanceof LoadOp load
          && load.op().equals("aload") && load.slot() == 1
          && code.get(i - 1) instanceof LdcIntOp index
          && index.value() >= 0 && index.value() < FIBER_REGISTER_CAPACITY
          && i + 1 < code.size() && code.get(i + 1) instanceof StoreOp store
          && store.op().equals("astore") && store.slot() >= 2
          && store.slot() < maxLocals;
      if (!exact) {
        throw new FinishedRefused(
            "takeR is outside the exact bounded register read window at " + ctx);
      }
    }
  }

  /**
   * R1 single-reference carrier reads mirror the admitted R2 window:
   * a bounded Fiber.r element feeds the Con$R1 cast, followed by the
   * exact r0 Object read into a bounded non-argument reference local.
   * Every R1 r0 read must immediately follow its cast with that store.
   * The MVar enter window below owns every terminal publish.
   */
  private static void checkR1ReadWindows(
      String ctx, int maxLocals, List<Op> code) {
    String owner = "ghcjvm.rts.Con$R1";
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast && cast.cls().equals(owner)) {
        boolean bankElement = i >= 4
            && code.get(i - 4).equals(new LoadOp("aload", 1))
            && code.get(i - 3).equals(new FieldOp(
                "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
            && code.get(i - 2) instanceof LdcIntOp index
            && index.value() >= 0 && index.value() < FIBER_REGISTER_CAPACITY
            && code.get(i - 1).equals(new ArrayOp("aaload"));
        boolean fieldRead = i + 2 < code.size()
            && code.get(i + 1)
                .equals(new FieldOp("getfield", owner, "r0", "Ljava/lang/Object;"))
            && code.get(i + 2) instanceof StoreOp store
            && store.op().equals("astore")
            && store.slot() >= 2 && store.slot() < maxLocals;
        if (!bankElement) {
          throw new FinishedRefused(
              "R1 cast is not fed by a bounded Fiber.r array load at " + ctx);
        }
        if (!fieldRead) {
          throw new FinishedRefused(
              "R1 cast lacks the exact r0 reference-local window at " + ctx);
        }
      } else if (op.equals(
          new FieldOp("getfield", owner, "r0", "Ljava/lang/Object;"))) {
        boolean exact = i > 0 && code.get(i - 1).equals(new CheckCastOp(owner))
            && i + 1 < code.size() && code.get(i + 1) instanceof StoreOp store
            && store.op().equals("astore")
            && store.slot() >= 2 && store.slot() < maxLocals;
        if (!exact) {
          throw new FinishedRefused(
              "R1 field read is outside the exact reference-local window at " + ctx);
        }
      }
    }
  }

  /**
   * MVar enter window: a staged payload publish, a bounded reload into
   * {@code Con$R1}, the exact {@code r0} unwrap into a bounded local,
   * the immediate republication of that same local to
   * {@code Fiber.r[0]}, and the enter status return. Every
   * {@code Con$R1} cast names this window.
   */
  private static void checkMVarEnterWindows(
      String ctx, int maxLocals, List<Op> code) {
    checkMVarEnterWindows(ctx, maxLocals, code, Set.of());
  }

  /**
   * Generic enter check with exact exemptions: cast positions parsed as the
   * scope-declared incoming projection skip the generic stage/read/publish
   * window (the scoped prologue already validated them). Every other cast
   * keeps the exact generic refusal.
   */
  private static void checkMVarEnterWindows(
      String ctx, int maxLocals, List<Op> code, Set<Integer> exemptCasts) {
    String r1 = "ghcjvm.rts.Con$R1";
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof CheckCastOp cast) || !cast.cls().equals(r1)) {
        continue;
      }
      if (exemptCasts.contains(i)) {
        continue;
      }
      if (i < 9 || i + 10 > code.size()) {
        throw new FinishedRefused("MVar enter lacks its exact enter window at " + ctx);
      }
      int j = i - 9;
      if (!code.get(j).equals(new LoadOp("aload", 1))
          || !code.get(j + 1).equals(new FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          || !(code.get(j + 2) instanceof LdcIntOp stageIx)
          || stageIx.value() < 0 || stageIx.value() >= FIBER_REGISTER_CAPACITY
          || !(code.get(j + 3) instanceof LoadOp staged)
          || !staged.op().equals("aload")
          || staged.slot() < 2 || staged.slot() >= maxLocals
          || !code.get(j + 4).equals(new ArrayOp("aastore"))
          || !code.get(j + 5).equals(new LoadOp("aload", 1))
          || !code.get(j + 6).equals(new FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          || !(code.get(j + 7) instanceof LdcIntOp reloadIx)
          || reloadIx.value() < 0 || reloadIx.value() >= FIBER_REGISTER_CAPACITY
          || stageIx.value() != reloadIx.value()
          || !code.get(j + 8).equals(new ArrayOp("aaload"))
          || !code.get(j + 9).equals(new CheckCastOp(r1))
          || !code.get(j + 10).equals(new FieldOp(
              "getfield", r1, "r0", "Ljava/lang/Object;"))
          || !(code.get(j + 11) instanceof StoreOp stored)
          || !stored.op().equals("astore")
          || stored.slot() < 2 || stored.slot() >= maxLocals
          || !code.get(j + 12).equals(new LoadOp("aload", 1))
          || !code.get(j + 13).equals(new FieldOp(
              "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
          || !(code.get(j + 14) instanceof LdcIntOp zero)
          || zero.value() != 0
          || !(code.get(j + 15) instanceof LoadOp root)
          || !root.op().equals("aload")
          || root.slot() != stored.slot()
          || !code.get(j + 16).equals(new ArrayOp("aastore"))
          || !(code.get(j + 17) instanceof LdcIntOp status)
          || status.value() != 2
          || !(code.get(j + 18) instanceof IReturnOp)) {
        throw new FinishedRefused("MVar enter lacks its exact enter window at " + ctx);
      }
    }
  }

  /**
   * MVar allocation window for {@code newMVar#}: {@code new MVar},
   * {@code dup}, the exact {@code MVar.<init>()V}, a bounded
   * non-argument store, then the exact {@code Fiber.r[0]} bank publish
   * off the stored local and the {@code RETURN} status publish. Every
   * {@code new MVar} and every {@code invokespecial} on MVar must sit
   * in this window.
   */
  private static void checkMVarAllocWindows(
      String ctx, int maxLocals, List<Op> code) {
    String owner = "ghcjvm.rts.MVar";
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      boolean isNew = op.equals(new NewOp(owner));
      boolean isInit = op instanceof InvokeOp call
          && call.op().equals("invokespecial") && call.owner().equals(owner);
      if (!isNew && !isInit) {
        continue;
      }
      int start = isNew ? i : i - 2;
      if (!isMVarAllocWindow(maxLocals, code, start)) {
        throw new FinishedRefused(
            "MVar allocation is outside its exact new/dup/init/store/publish window at "
                + ctx);
      }
    }
  }

  /** The exact twelve-op MVar allocation window rooted at {@code start}. */
  private static boolean isMVarAllocWindow(
      int maxLocals, List<Op> code, int start) {
    String owner = "ghcjvm.rts.MVar";
    if (start < 0 || start + 10 >= code.size()) {
      return false;
    }
    if (!code.get(start).equals(new NewOp(owner))
        || !code.get(start + 1).equals(new DupOp())
        || !code.get(start + 2)
            .equals(new InvokeOp("invokespecial", owner, "<init>", "()V"))) {
      return false;
    }
    if (!(code.get(start + 3) instanceof StoreOp stored)
        || !stored.op().equals("astore")
        || stored.slot() < 2 || stored.slot() >= maxLocals) {
      return false;
    }
    return code.get(start + 4).equals(new LoadOp("aload", 1))
        && code.get(start + 5).equals(new FieldOp(
            "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
        && code.get(start + 6).equals(new LdcIntOp(0))
        && code.get(start + 7).equals(new LoadOp("aload", stored.slot()))
        && code.get(start + 8).equals(new ArrayOp("aastore"))
        && code.get(start + 9).equals(new LdcIntOp(2))
        && code.get(start + 10) instanceof IReturnOp;
  }

  /**
   * Blocking MVar transfer windows. The emitter installs its resume
   * frame into {@code Fiber.next} before parking: take installs
   * {@code ContinueResume} and calls {@code take}, put installs
   * {@code MVarPutResume}, stages the MVar local into
   * {@code Fiber.r[0]} and the value local into {@code Fiber.r[1]},
   * and calls {@code put}. Each call converts an immediate
   * {@code CONTINUE} zero into {@code RETURN} ({@code dup},
   * {@code ifeq} to the following label, fall-through return,
   * {@code pop}, {@code ldc 2}, {@code ireturn}). Every checkcast on
   * MVar and every put/take invoke must sit in its window; in a method
   * containing a put/take call every {@code Fiber.next} write must sit
   * in one too (a next write fed by anything else refuses there, while
   * methods without put/take keep the unaffected infos-fed writes).
   */
  private static void checkMVarTransferWindows(
      String ctx, int maxLocals, List<Op> code) {
    String owner = "ghcjvm.rts.MVar";
    boolean hasTransfer = false;
    for (Op op : code) {
      if (op instanceof InvokeOp call && isMVarTransferTriple(call)) {
        hasTransfer = true;
        break;
      }
    }
    for (int i = 0; i < code.size(); i++) {
      Op op = code.get(i);
      if (op instanceof CheckCastOp cast && cast.cls().equals(owner)) {
        if (!isTakeWindowAt(maxLocals, code, i - 4)
            && !isPutWindowAt(maxLocals, code, i - 14)) {
          throw new FinishedRefused(
              "MVar cast is outside its exact transfer window at " + ctx);
        }
      } else if (op instanceof InvokeOp call && isMVarTransferTriple(call)) {
        if (!isTakeWindowAt(maxLocals, code, i - 6)
            && !isPutWindowAt(maxLocals, code, i - 16)) {
          throw new FinishedRefused(
              "MVar transfer call is outside its exact transfer window at " + ctx);
        }
      } else if (hasTransfer && op instanceof FieldOp field
          && isField(field, "putfield", "ghcjvm.rts.Fiber", "next",
              "Lghcjvm/rts/Info;")) {
        if (!isTakeWindowAt(maxLocals, code, i - 2)
            && !isPutWindowAt(maxLocals, code, i - 2)) {
          throw new FinishedRefused(
              "Fiber.next write is outside its exact transfer window at " + ctx);
        }
      }
    }
  }

  /** The exact admitted blocking-transfer triple on MVar. */
  private static boolean isMVarTransferTriple(InvokeOp call) {
    return call.op().equals("invokevirtual")
        && call.owner().equals("ghcjvm.rts.MVar")
        && call.descriptor().equals("(Lghcjvm/rts/Fiber;)I")
        && (call.name().equals("put") || call.name().equals("take"));
  }

  /**
   * The exact fourteen-op blocking-take window rooted at {@code t}:
   * the {@code ContinueResume} install into {@code Fiber.next}, the
   * bounded MVar reload and cast, the Fiber load, the {@code take}
   * call, and the immediate {@code CONTINUE}-to-{@code RETURN}
   * conversion whose {@code ifeq} target is the following label. Take
   * admits {@code ContinueResume} only.
   */
  private static boolean isTakeWindowAt(
      int maxLocals, List<Op> code, int t) {
    if (t < 0 || t + 13 >= code.size()) {
      return false;
    }
    if (boundedRefSlot(code.get(t + 3), maxLocals) < 0) {
      return false;
    }
    if (!(code.get(t + 6) instanceof InvokeOp call)
        || !isMVarTransferTriple(call) || !call.name().equals("take")) {
      return false;
    }
    if (!(code.get(t + 8) instanceof IfEqOp branch)) {
      return false;
    }
    if (!(code.get(t + 10) instanceof LabelOp label)
        || !label.name().equals(branch.target())) {
      return false;
    }
    return code.get(t).equals(new LoadOp("aload", 1))
        && code.get(t + 1).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;"))
        && code.get(t + 2).equals(new FieldOp("putfield",
            "ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;"))
        && code.get(t + 4).equals(new CheckCastOp("ghcjvm.rts.MVar"))
        && code.get(t + 5).equals(new LoadOp("aload", 1))
        && code.get(t + 7).equals(new DupOp())
        && code.get(t + 9) instanceof IReturnOp
        && code.get(t + 11).equals(new PopOp())
        && code.get(t + 12).equals(new LdcIntOp(2))
        && code.get(t + 13) instanceof IReturnOp;
  }

  /**
   * The exact twenty-four-op blocking-put window rooted at {@code p}:
   * the {@code MVarPutResume} install into {@code Fiber.next}, the
   * r0/r1 bank staging of the MVar and value locals, the MVar reload
   * and cast, the Fiber load, the {@code put} call, and the immediate
   * {@code CONTINUE}-to-{@code RETURN} conversion whose
   * {@code ifeq} target is the following label. Put admits
   * {@code MVarPutResume} only.
   */
  private static boolean isPutWindowAt(
      int maxLocals, List<Op> code, int p) {
    if (p < 0 || p + 23 >= code.size()) {
      return false;
    }
    int mvarSlot = boundedRefSlot(code.get(p + 6), maxLocals);
    if (mvarSlot < 0 || boundedRefSlot(code.get(p + 11), maxLocals) < 0) {
      return false;
    }
    if (!(code.get(p + 16) instanceof InvokeOp call)
        || !isMVarTransferTriple(call) || !call.name().equals("put")) {
      return false;
    }
    if (!(code.get(p + 18) instanceof IfEqOp branch)) {
      return false;
    }
    if (!(code.get(p + 20) instanceof LabelOp label)
        || !label.name().equals(branch.target())) {
      return false;
    }
    return code.get(p).equals(new LoadOp("aload", 1))
        && code.get(p + 1).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;"))
        && code.get(p + 2).equals(new FieldOp("putfield",
            "ghcjvm.rts.Fiber", "next", "Lghcjvm/rts/Info;"))
        && code.get(p + 3).equals(new LoadOp("aload", 1))
        && code.get(p + 4).equals(new FieldOp("getfield",
            "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
        && code.get(p + 5).equals(new LdcIntOp(0))
        && code.get(p + 7).equals(new ArrayOp("aastore"))
        && code.get(p + 8).equals(new LoadOp("aload", 1))
        && code.get(p + 9).equals(new FieldOp("getfield",
            "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
        && code.get(p + 10).equals(new LdcIntOp(1))
        && code.get(p + 12).equals(new ArrayOp("aastore"))
        && code.get(p + 13).equals(new LoadOp("aload", mvarSlot))
        && code.get(p + 14).equals(new CheckCastOp("ghcjvm.rts.MVar"))
        && code.get(p + 15).equals(new LoadOp("aload", 1))
        && code.get(p + 17).equals(new DupOp())
        && code.get(p + 19) instanceof IReturnOp
        && code.get(p + 21).equals(new PopOp())
        && code.get(p + 22).equals(new LdcIntOp(2))
        && code.get(p + 23) instanceof IReturnOp;
  }

  /** A bounded non-argument reference-local load, or {@code -1}. */
  private static int boundedRefSlot(Op op, int maxLocals) {
    if (op instanceof LoadOp load && load.op().equals("aload")
        && load.slot() >= 2 && load.slot() < maxLocals) {
      return load.slot();
    }
    return -1;
  }

  /**
   * Fork window for {@code fork#}: the Fiber, one action-local load,
   * the exact {@code ForkOps.fork}, a bounded non-argument store, the
   * exact {@code Fiber.r[0]} publish off the stored local, then the
   * {@code RETURN} status with an immediate return. Every fork invoke
   * sits in this window.
   */
  private static void checkForkWindows(
      String ctx, int maxLocals, List<Op> code) {
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof InvokeOp call)
          || !call.op().equals("invokestatic")
          || !call.owner().equals("ghcjvm.rts.ForkOps")) {
        continue;
      }
      if (!isForkWindow(maxLocals, code, i)) {
        throw new FinishedRefused(
            "fork call is outside its exact spawn/store/publish window at " + ctx);
      }
    }
  }

  /** The exact fork window rooted at the {@code ForkOps} invoke. */
  private static boolean isForkWindow(int maxLocals, List<Op> code, int i) {
    if (!(code.get(i) instanceof InvokeOp call)
        || !call.op().equals("invokestatic")
        || !call.owner().equals("ghcjvm.rts.ForkOps")
        || !call.name().equals("fork")
        || !call.descriptor()
            .equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;")) {
      return false;
    }
    if (i < 2 || i + 8 >= code.size()) {
      return false;
    }
    if (!code.get(i - 2).equals(new LoadOp("aload", 1))) {
      return false;
    }
    if (boundedRefSlot(code.get(i - 1), maxLocals) < 0) {
      return false;
    }
    if (!(code.get(i + 1) instanceof StoreOp stored)
        || !stored.op().equals("astore")
        || stored.slot() < 2 || stored.slot() >= maxLocals) {
      return false;
    }
    return code.get(i + 2).equals(new LoadOp("aload", 1))
        && code.get(i + 3).equals(new FieldOp(
            "getfield", "ghcjvm.rts.Fiber", "r", "[Ljava/lang/Object;"))
        && code.get(i + 4).equals(new LdcIntOp(0))
        && code.get(i + 5).equals(new LoadOp("aload", stored.slot()))
        && code.get(i + 6).equals(new ArrayOp("aastore"))
        && code.get(i + 7).equals(new LdcIntOp(2))
        && code.get(i + 8) instanceof IReturnOp;
  }

  /* Reserve frame capacity before any admitted frame push or pop role. */
  /* STM-family dispatch installs: the atomic bool-push reserve lives inside. */
  private static final String[] BOOL_PUSH_RETRY = {"ghcjvm.rts.CatchRetryFrame",
      "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"};
  private static final String[] BOOL_PUSH_STM = {"ghcjvm.rts.CatchStmFrame",
      "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"};
  private static final String[] BOOL_PUSH_ATOMIC = {"ghcjvm.rts.AtomicallyFrame",
      "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z"};
  private static final String[] STM_NEW_TVAR = {"ghcjvm.rts.Stm", "newTVar",
      "(Ljava/lang/Object;)Lghcjvm/rts/TVar;"};
  private static final String[] ENTER_NULLARY = {"ghcjvm.rts.Stm", "enterNullaryAction",
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"};
  private static final String[] PAP_OF_FUNCTION = {"ghcjvm.rts.Pap", "ofFunction",
      "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"};

  private static void checkFrameDiscipline(
      String ctx, String owner, int maxLocals, List<Op> code) {
    List<Integer> reserves = new ArrayList<>();
    List<Integer> failed = new ArrayList<>();
    List<Integer> pushes = new ArrayList<>();
    List<Integer> popR = new ArrayList<>();
    List<Integer> popW = new ArrayList<>();
    boolean frame = false;
    boolean newCarrier = false;
    for (int i = 0; i < code.size(); i++) {
      if (!(code.get(i) instanceof InvokeOp call)) {
        continue;
      }
      if (isTriple(new String[] {"ghcjvm.rts.Fiber", "reserve", "(II)Z"},
          call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"},
              call.owner(), call.name(), call.descriptor())) reserves.add(i);
      if (isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveFailed", "()I"},
          call.owner(), call.name(), call.descriptor())) failed.add(i);
      if (isTriple(new String[] {"ghcjvm.rts.Fiber", "pushW", "(J)V"},
          call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "pushInfo",
              "(Lghcjvm/rts/Info;)V"}, call.owner(), call.name(), call.descriptor())) {
        pushes.add(i);
      }
      if (isTriple(new String[] {"ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"},
          call.owner(), call.name(), call.descriptor())) popR.add(i);
      if (isTriple(new String[] {"ghcjvm.rts.Fiber", "popW", "()J"},
          call.owner(), call.name(), call.descriptor())) popW.add(i);
      newCarrier |= isApplyFrame(call)
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"},
              call.owner(), call.name(), call.descriptor());
      frame |= isApplyFrame(call)
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "reserve", "(II)Z"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "reserveFailed", "()I"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "pushW", "(J)V"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;"},
              call.owner(), call.name(), call.descriptor())
          || isTriple(new String[] {"ghcjvm.rts.Fiber", "popW", "()J"},
              call.owner(), call.name(), call.descriptor());
    }
    // The closed STM-family bool-push role fires on its exact install
    // statics alone; every legacy reserve/pop refusal below is
    // untouched. A reserve-free method carrying a bool push runs the
    // unchanged bool-push role: the atomic reserve lives inside the
    // push, so an explicit reserve would be a second claim, not a
    // missing one. A method combining a bool push with an explicit
    // reserve is the bypass entry and runs the combined atomic-entry
    // role beside it, never the reserve-free role.
    List<Integer> boolPush = new ArrayList<>();
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof InvokeOp call && call.op().equals("invokestatic")
          && (isTriple(BOOL_PUSH_RETRY, call.owner(), call.name(), call.descriptor())
              || isTriple(BOOL_PUSH_STM, call.owner(), call.name(), call.descriptor())
              || isTriple(BOOL_PUSH_ATOMIC, call.owner(), call.name(),
                  call.descriptor()))) {
        boolPush.add(i);
      }
    }
    if (!boolPush.isEmpty()) {
      if (!reserves.isEmpty()) {
        checkAtomicEntryRole(ctx, owner, maxLocals, code, boolPush);
        return;
      }
      checkBoolPushRole(ctx, code, boolPush);
      return;
    }
    // Existing standalone operation probes remain a whitelist test. The
    // reserve and pop roles run for every frame op: a pushW-only method or
    // a bare reserve never reaches the new-carrier gate, yet pushW writes
    // without a reserve and the single-reserve refusal must still fire.
    // Pop-only resume methods keep passing: they carry pops and no
    // reserve, so neither refusal below fires for them. A method with no
    // pushes at all (such as a catch-install failure edge that only reads
    // the reserve status) carries no frame state and keeps passing too.
    if (!frame) return;
    boolean hasReserve = !reserves.isEmpty();
    boolean hasPops = !popR.isEmpty() || !popW.isEmpty();
    if (newCarrier && !hasReserve) {
      throw new FinishedRefused("application frame push without a reserve at " + ctx);
    }
    if (!hasReserve && !hasPops && !pushes.isEmpty()) {
      throw new FinishedRefused("frame carrier without a reserve or pop role at " + ctx);
    }
    if (hasReserve) {
      if (reserves.size() != 1) {
        throw new FinishedRefused(
            "frame reserve is not exactly one reserve before mutation at " + ctx);
      }
      int reserve = reserves.get(0);
      if (pushes.stream().anyMatch(push -> push < reserve)) {
        throw new FinishedRefused("frame reserve does not precede the first push at " + ctx);
      }
      if (failed.isEmpty()) {
        throw new FinishedRefused("frame reserve without a reserve_failed return at " + ctx);
      }
      for (int index : failed) {
        if (index + 1 >= code.size() || !(code.get(index + 1) instanceof IReturnOp)) {
          throw new FinishedRefused("frame reserve_failed is not returned untouched at " + ctx);
        }
      }
    }
    for (int index : popR) {
      if (index + 1 >= code.size()
          || (!(code.get(index + 1) instanceof PopOp)
              && !(code.get(index + 1) instanceof StoreOp store
                  && store.op().equals("astore")))) {
        throw new FinishedRefused("frame popR is not discarded with pop at " + ctx);
      }
    }
  }

  /**
   * Closed bool-push role for the STM-family dispatch frames: a
   * labeled entry, a straight-line prologue (bank binds, sat capture
   * construction), the receiver fiber, one or two frame operands,
   * exactly one frame-push static, the {@code IfNe} success edge, the
   * untouched {@code reserveFailed} failure return, and the success
   * edge re-entering the SAME first operand through
   * {@code Stm.enterNullaryAction}. Each operand is a complete owned
   * {@code Pap} window or a captured-action slot load; direct lanes
   * use two {@code Pap} windows, the sat lane a slot action plus the
   * handler {@code Pap}. The {@code Pap} windows keep their generic
   * {@code checkPapOperand} admission; this role only pins operand
   * identity (first operand re-entered, never a swapped sibling), the
   * install count pinned by the push triple, and no raw pushes, pops
   * or second entry call.
   */
  private static void checkBoolPushRole(String ctx, List<Op> code, List<Integer> boolPush) {
    if (boolPush.size() != 1) {
      throw new FinishedRefused("bool frame push is not exactly one install at " + ctx);
    }
    // Note [Single-pass bool census]: the loop below already walked
    // every op for the reserve/push refusal scan; it now also tallies
    // the `reserveFailed` returns and the entry calls, replacing the
    // two stream passes that used to follow it. The loop's refusals
    // still fire first, so refusal order is unchanged.
    long failed = 0;
    long enters = 0;
    for (Op op : code) {
      if (op instanceof InvokeOp call && call.op().equals("invokevirtual")
          && call.owner().equals("ghcjvm.rts.Fiber")) {
        if (call.name().equals("reserve") || call.name().equals("reserveCurrentSegment")) {
          throw new FinishedRefused("bool frame push carries an explicit reserve at " + ctx);
        }
        if (call.name().equals("pushW") || call.name().equals("pushR")
            || call.name().equals("pushInfo") || call.name().equals("popR")
            || call.name().equals("popW")) {
          throw new FinishedRefused("bool frame push carries raw push or pop effects at " + ctx);
        }
        // The old stream compared the full op record, descriptor
        // included; the descriptor check below keeps the tally exact.
        if (call.name().equals("reserveFailed") && call.descriptor().equals("()I")) failed++;
      }
      if (op instanceof InvokeOp call && call.op().equals("invokestatic")
          && isTriple(ENTER_NULLARY, call.owner(), call.name(), call.descriptor())) {
        enters++;
      }
    }
    if (failed != 1) {
      throw new FinishedRefused(
          "bool frame push lacks exactly one reserve_failed return at " + ctx);
    }
    if (enters != 1) {
      throw new FinishedRefused(
          "bool frame push carries more than its entry call at " + ctx);
    }
    int p = boolPush.get(0);
    InvokeOp push = (InvokeOp) code.get(p);
    int wantOps = push.descriptor().equals("(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")
        ? 1 : 2;
    // Operands ride immediately before the install, parsed backward
    // so a bind/capture prologue never confuses the operand count.
    List<List<Op>> operands = new ArrayList<>();
    int j = p;
    for (int k = 0; k < wantOps; k++) {
      if (j - 5 >= 0 && isPapWindow(code, j - 5)) {
        operands.add(0, List.copyOf(code.subList(j - 5, j)));
        j -= 5;
      } else if (j - 1 >= 0 && code.get(j - 1) instanceof LoadOp load
          && load.op().equals("aload") && load.slot() >= 2) {
        operands.add(0, List.of(code.get(j - 1)));
        j -= 1;
      } else {
        throw new FinishedRefused(
            "bool frame push operand is neither a Pap window nor a slot action at " + ctx);
      }
    }
    if (j - 1 < 0 || !code.get(j - 1).equals(new LoadOp("aload", 1))) {
      throw new FinishedRefused(
          "bool frame push prefix lacks the exact fiber receiver at " + ctx);
    }
    int prefixEnd = j - 1;
    if (!(code.get(0) instanceof LabelOp)) {
      throw new FinishedRefused(
          "bool frame push prefix is not a labeled entry prologue at " + ctx);
    }
    for (int k = 1; k < prefixEnd; k++) {
      Op op = code.get(k);
      if (op instanceof LabelOp || op instanceof GotoOp || op instanceof IfNeOp
          || op instanceof IfEqOp || op instanceof IfLtOp || op instanceof IReturnOp
          || op instanceof AReturnOp || op instanceof ReturnOp) {
        throw new FinishedRefused(
            "bool frame push prologue carries control flow at " + ctx);
      }
    }
    // The install, failure edge and success re-entry: push, IfNe,
    // fiber, reserveFailed, ireturn, label, fiber, then the SAME
    // first operand, enterNullaryAction, ireturn at the exact tail.
    // Truncated inputs refuse here, never as an out-of-bounds read:
    // the single-entry count above is not a bounds proof, because the
    // entry call may sit anywhere, including the prologue.
    if (code.size() < p + 8) {
      throw new FinishedRefused(
          "bool frame push lacks its exact install-failure edge at " + ctx);
    }
    if (!(code.get(p + 1) instanceof IfNeOp branch)
        || !code.get(p + 2).equals(new LoadOp("aload", 1))
        || !code.get(p + 3).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(p + 4) instanceof IReturnOp)
        || !(code.get(p + 5) instanceof LabelOp ready)
        || !ready.name().equals(branch.target())
        || !code.get(p + 6).equals(new LoadOp("aload", 1))) {
      throw new FinishedRefused(
          "bool frame push lacks its exact install-failure edge at " + ctx);
    }
    List<Op> action;
    int afterAction;
    if (isPapWindow(code, p + 7)) {
      action = List.copyOf(code.subList(p + 7, p + 12));
      afterAction = p + 12;
    } else if (code.get(p + 7) instanceof LoadOp load && load.op().equals("aload")
        && load.slot() >= 2) {
      action = List.of(code.get(p + 7));
      afterAction = p + 8;
    } else {
      throw new FinishedRefused(
          "bool frame push success edge re-enters neither a Pap nor a slot action at " + ctx);
    }
    if (afterAction + 1 != code.size() - 1
        || !(code.get(afterAction) instanceof InvokeOp enter
            && enter.op().equals("invokestatic")
            && isTriple(ENTER_NULLARY, enter.owner(), enter.name(),
                enter.descriptor()))
        || !(code.get(afterAction + 1) instanceof IReturnOp)) {
      throw new FinishedRefused(
          "bool frame push success edge does not re-enter through enterNullaryAction at " + ctx);
    }
    if (operands.isEmpty() || !operands.get(0).equals(action)) {
      throw new FinishedRefused(
          "bool frame push success edge does not re-enter the first frame operand at " + ctx);
    }
    long papOperands = operands.stream().filter(w -> w.size() == 5).count();
    long papActions = action.size() == 5 ? 1 : 0;
    long papWindows = 0;
    for (int k = 0; k + 4 < code.size(); k++) {
      if (isPapWindow(code, k)) {
        papWindows++;
      }
    }
    if (papWindows != papOperands + papActions) {
      throw new FinishedRefused("bool frame push carries a stray Pap window at " + ctx);
    }
  }

  /**
   * Combined atomic-entry role for the STM retry-bypass entry: the
   * explicit ordinary reserve, the resume {@code pushInfo} install,
   * and the single-operand {@code AtomicallyFrame.push} bool-push
   * through the {@code IfNe}/{@code reserveFailed} branch, re-entered
   * through {@code Stm.enterNullaryAction} of the same slot action.
   * The reserve-free dispatch frames keep the unchanged bool-push
   * role; this role fires only when a bool push carries an explicit
   * reserve. It pins exactly one ordinary reserve (no stable
   * reserve), two untouched {@code reserveFailed} returns (one per
   * branch), exactly one resume {@code pushInfo} with no other raw
   * push or pop, exactly one atomic install and one entry call, and
   * no {@code Stm.writeTVar} save; the capture prologue stays a
   * labeled control-flow-free prefix whose {@code Pap} windows never
   * leak past it. Two outer-reserve budgets admit: the payload-free
   * bypass lane keeps the exact {@code (0,1)} budget with no raw
   * push or pop, while the saved-payload entry lane carries
   * {@code (0,2)} with exactly one {@code pushR} TVar save
   * ({@code aload_1} plus the {@code aload} of the slot stored from
   * the method's single {@code Stm.newTVar} call result) between
   * the outer failure edge and the resume install.
   */
  private static void checkAtomicEntryRole(String ctx, String owner,
      int maxLocals, List<Op> code, List<Integer> boolPush) {
    if (boolPush.size() != 1) {
      throw new FinishedRefused(
          "atomic entry is not exactly one bool push install at " + ctx);
    }
    int p = boolPush.get(0);
    InvokeOp push = (InvokeOp) code.get(p);
    if (!push.op().equals("invokestatic")
        || !isTriple(BOOL_PUSH_ATOMIC, push.owner(), push.name(),
            push.descriptor())) {
      throw new FinishedRefused(
          "atomic entry bool push is not the atomic install at " + ctx);
    }
    int reserves = 0;
    int stableReserves = 0;
    int pushInfos = 0;
    int pushWs = 0;
    int pushRs = 0;
    int popRs = 0;
    int popWs = 0;
    int failed = 0;
    int enters = 0;
    int tvarSaves = 0;
    int newTvars = 0;
    for (Op op : code) {
      if (!(op instanceof InvokeOp call)) {
        continue;
      }
      if (call.op().equals("invokevirtual")
          && call.owner().equals("ghcjvm.rts.Fiber")) {
        if (call.name().equals("reserve")
            && call.descriptor().equals("(II)Z")) {
          reserves++;
        } else if (call.name().equals("reserveCurrentSegment")
            && call.descriptor().equals("(II)Z")) {
          stableReserves++;
        } else if (call.name().equals("reserveFailed")
            && call.descriptor().equals("()I")) {
          failed++;
        } else if (call.name().equals("pushW")
            && call.descriptor().equals("(J)V")) {
          pushWs++;
        } else if (call.name().equals("pushR")
            && call.descriptor().equals("(Ljava/lang/Object;)V")) {
          pushRs++;
        } else if (call.name().equals("pushInfo")
            && call.descriptor().equals("(Lghcjvm/rts/Info;)V")) {
          pushInfos++;
        } else if (call.name().equals("popR")
            && call.descriptor().equals("()Ljava/lang/Object;")) {
          popRs++;
        } else if (call.name().equals("popW")
            && call.descriptor().equals("()J")) {
          popWs++;
        }
      } else if (call.op().equals("invokestatic")
          && isTriple(ENTER_NULLARY, call.owner(), call.name(),
              call.descriptor())) {
        enters++;
      } else if (call.op().equals("invokestatic")
          && isTriple(STM_NEW_TVAR, call.owner(), call.name(),
              call.descriptor())) {
        newTvars++;
      } else if (call.op().equals("invokestatic")
          && call.owner().equals("ghcjvm.rts.Stm")
          && call.name().equals("writeTVar")
          && call.descriptor().equals(
              "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")) {
        tvarSaves++;
      }
    }
    if (reserves != 1 || stableReserves != 0) {
      throw new FinishedRefused(
          "atomic entry lacks exactly one explicit reserve at " + ctx);
    }
    if (failed != 2) {
      throw new FinishedRefused(
          "atomic entry lacks exactly two reserve_failed returns at " + ctx);
    }
    if (pushInfos != 1) {
      throw new FinishedRefused(
          "atomic entry lacks exactly one resume pushInfo at " + ctx);
    }
    if (enters != 1) {
      throw new FinishedRefused(
          "atomic entry carries more than its entry call at " + ctx);
    }
    if (tvarSaves != 0) {
      throw new FinishedRefused("atomic entry carries a TVar save at " + ctx);
    }
    int r = -1;
    for (int i = 0; i < code.size(); i++) {
      if (code.get(i) instanceof InvokeOp call
          && call.op().equals("invokevirtual")
          && isTriple(new String[] {"ghcjvm.rts.Fiber", "reserve", "(II)Z"},
              call.owner(), call.name(), call.descriptor())) {
        r = i;
        break;
      }
    }
    // Truncated inputs refuse here, never as an out-of-bounds read.
    if (r < 3 || code.size() < p + 10) {
      throw new FinishedRefused(
          "atomic entry lacks its exact reserve edge at " + ctx);
    }
    int reserveWords = Integer.MIN_VALUE;
    int reserveRefs = Integer.MIN_VALUE;
    if (code.get(r - 2) instanceof LdcIntOp words) {
      reserveWords = words.value();
    }
    if (code.get(r - 1) instanceof LdcIntOp refs) {
      reserveRefs = refs.value();
    }
    boolean payloadFree = reserveWords == 0 && reserveRefs == 1;
    boolean savedPayload = reserveWords == 0 && reserveRefs == 2;
    if (!payloadFree && !savedPayload) {
      throw new FinishedRefused(
          "atomic entry lacks its exact reserve edge at " + ctx);
    }
    if (popRs != 0 || popWs != 0 || pushWs != 0
        || (payloadFree ? pushRs != 0 : pushRs != 1)) {
      throw new FinishedRefused(
          "atomic entry carries raw push or pop effects at " + ctx);
    }
    int base = savedPayload ? r + 9 : r + 6;
    boolean factoryAction = p == base + 12 && isPapWindow(code, base + 7);
    if (p != base + 8 && !factoryAction) {
      throw new FinishedRefused(
          "atomic entry lacks its exact resume install at " + ctx);
    }
    if (!(code.get(0) instanceof LabelOp)) {
      throw new FinishedRefused(
          "atomic entry prefix is not a labeled entry prologue at " + ctx);
    }
    for (int k = 1; k < r - 3; k++) {
      Op op = code.get(k);
      if (op instanceof LabelOp || op instanceof GotoOp
          || op instanceof IfNeOp || op instanceof IfEqOp
          || op instanceof IfLtOp || op instanceof IReturnOp
          || op instanceof AReturnOp || op instanceof ReturnOp) {
        throw new FinishedRefused(
            "atomic entry prologue carries control flow at " + ctx);
      }
    }
    for (int k = 0; k + 4 < code.size(); k++) {
      if (k >= r - 3 && isPapWindow(code, k)
          && !(factoryAction && (k == base + 7 || k == p + 7))) {
        throw new FinishedRefused(
            "atomic entry carries a Pap window outside its capture prologue at "
                + ctx);
      }
    }
    int wantRefs = savedPayload ? 2 : 1;
    if (!code.get(r - 3).equals(new LoadOp("aload", 1))
        || !code.get(r - 2).equals(new LdcIntOp(0))
        || !code.get(r - 1).equals(new LdcIntOp(wantRefs))
        || !(code.get(r + 1) instanceof IfNeOp reserveBranch)
        || !code.get(r + 2).equals(new LoadOp("aload", 1))
        || !code.get(r + 3).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(r + 4) instanceof IReturnOp)
        || !(code.get(r + 5) instanceof LabelOp reserveReady)
        || !reserveReady.name().equals(reserveBranch.target())) {
      throw new FinishedRefused(
          "atomic entry lacks its exact reserve edge at " + ctx);
    }
    if (savedPayload) {
      if (newTvars != 1) {
        throw new FinishedRefused(
            "atomic entry TVar save lacks its exact newTVar store at " + ctx);
      }
      int t = -1;
      for (int i = 0; i < code.size(); i++) {
        if (code.get(i) instanceof InvokeOp call
            && call.op().equals("invokestatic")
            && isTriple(STM_NEW_TVAR, call.owner(), call.name(),
                call.descriptor())) {
          t = i;
          break;
        }
      }
      if (t < 0 || t >= r - 3
          || !(code.get(t + 1) instanceof StoreOp stored
              && stored.op().equals("astore")
              && stored.slot() >= 2 && stored.slot() < maxLocals)) {
        throw new FinishedRefused(
            "atomic entry TVar save lacks its exact newTVar store at " + ctx);
      }
      int tvSlot = ((StoreOp) code.get(t + 1)).slot();
      if (!code.get(r + 6).equals(new LoadOp("aload", 1))
          || !code.get(r + 7).equals(new LoadOp("aload", tvSlot))
          || !code.get(r + 8).equals(new InvokeOp("invokevirtual",
              "ghcjvm.rts.Fiber", "pushR", "(Ljava/lang/Object;)V"))) {
        throw new FinishedRefused(
            "atomic entry TVar save is outside its exact window at " + ctx);
      }
    }
    if (!code.get(base).equals(new LoadOp("aload", 1))
        || !code.get(base + 1).equals(new LoadOp("aload", 0))
        || !(code.get(base + 2) instanceof FieldOp resumeInfo
            && isField(resumeInfo, "getfield", owner, "infos",
                "[Lghcjvm/rts/Info;"))
        || !(code.get(base + 3) instanceof LdcIntOp)
        || !code.get(base + 4).equals(new ArrayOp("aaload"))
        || !code.get(base + 5).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "pushInfo", "(Lghcjvm/rts/Info;)V"))
        || !code.get(base + 6).equals(new LoadOp("aload", 1))
        || (!factoryAction && !(code.get(base + 7) instanceof LoadOp action
            && action.op().equals("aload")
            && action.slot() >= 2 && action.slot() < maxLocals))) {
      throw new FinishedRefused("atomic entry lacks its exact resume install at " + ctx);
    }
    int enterAt = p + (factoryAction ? 12 : 8);
    if (code.size() != enterAt + 2
        || !(code.get(p + 1) instanceof IfNeOp installBranch)
        || !code.get(p + 2).equals(new LoadOp("aload", 1))
        || !code.get(p + 3).equals(new InvokeOp("invokevirtual",
            "ghcjvm.rts.Fiber", "reserveFailed", "()I"))
        || !(code.get(p + 4) instanceof IReturnOp)
        || !(code.get(p + 5) instanceof LabelOp installReady)
        || !installReady.name().equals(installBranch.target())
        || !code.get(p + 6).equals(new LoadOp("aload", 1))
        || !code.get(enterAt).equals(new InvokeOp("invokestatic",
            "ghcjvm.rts.Stm", "enterNullaryAction", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"))
        || !(code.get(enterAt + 1) instanceof IReturnOp)) {
      throw new FinishedRefused("atomic entry lacks its exact success re-entry at " + ctx);
    }
    if (factoryAction) {
      if (!code.subList(base + 7, p).equals(code.subList(p + 7, enterAt))) {
        throw new FinishedRefused("atomic entry re-enters a different Pap action at " + ctx);
      }
    } else if (!code.get(base + 7).equals(code.get(p + 7))) {
      throw new FinishedRefused("atomic entry re-enters a different slot action at " + ctx);
    }
    for (int index : new int[] {r + 3, p + 3}) {
      if (index + 1 >= code.size()
          || !(code.get(index + 1) instanceof IReturnOp)) {
        throw new FinishedRefused(
            "atomic entry reserve_failed is not returned untouched at " + ctx);
      }
    }
  }

  /** One owned {@code Pap.ofFunction} operand window off the module receiver. */
  private static boolean isPapWindow(List<Op> code, int j) {
    return j + 4 < code.size()
        && code.get(j).equals(new LoadOp("aload", 0))
        && code.get(j + 1) instanceof FieldOp field
        && field.op().equals("getfield") && field.name().equals("infos")
        && field.descriptor().equals("[Lghcjvm/rts/Info;")
        && code.get(j + 2) instanceof LdcIntOp
        && code.get(j + 3) instanceof ArrayOp array && array.op().equals("aaload")
        && code.get(j + 4) instanceof InvokeOp call && call.op().equals("invokestatic")
        && isTriple(PAP_OF_FUNCTION, call.owner(), call.name(), call.descriptor());
  }

  private static boolean isField(
      FieldOp field, String op, String owner, String name, String descriptor) {
    return field.op().equals(op) && field.owner().equals(owner)
        && field.name().equals(name) && field.descriptor().equals(descriptor);
  }

  /** Module tables readable only through the window above. */
  private static boolean isTableField(String owner, FieldOp field) {
    if (!field.owner().equals(owner)) {
      return false;
    }
    if (field.name().equals("infos")
        && field.descriptor().equals("[Lghcjvm/rts/Info;")) {
      return true;
    }
    for (String[] pair : ADMITTED_MODULE_FIELDS) {
      if (pair[0].equals(field.name()) && pair[1].equals(field.descriptor())) {
        return true;
      }
    }
    return false;
  }

  /** Owner shape mirroring the scalar plan gate: {@code hs/} prefix, no dots. */
  private static boolean isMethodOwner(String owner) {
    return owner.startsWith("hs/") && !owner.contains(".") && owner.length() > 3;
  }

  /** Method names are {@code b} plus a canonical block label. */
  private static boolean isMethodName(String name) {
    if (name.length() < 2 || name.charAt(0) != 'b') {
      return false;
    }
    for (int i = 1; i < name.length(); i++) {
      if (!isLabelChar(name.charAt(i))) {
        return false;
      }
    }
    return true;
  }

  private static boolean isLabelChar(char c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c == '_' || c == '$';
  }

  /** Provenance hashes are 64 lowercase hex characters, mirroring the native decode. */
  private static void checkHexHash(String ctx, String what, String hash) {
    if (hash.length() != 64) {
      throw new FinishedRefused(what + " is not 64 hex characters at " + ctx);
    }
    for (int i = 0; i < hash.length(); i++) {
      char c = hash.charAt(i);
      boolean hex = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
      if (!hex) {
        throw new FinishedRefused(what + " is not 64 hex characters at " + ctx);
      }
    }
  }

  private static void checkInfo(String ctx, MethodInfo info) {
    String ictx = ctx + ".info(" + info.index() + ")";
    if (info.index() < 0) {
      throw new FinishedRefused("negative info index at " + ictx);
    }
    if (info.name().isEmpty()) {
      throw new FinishedRefused("empty info name at " + ictx);
    }
    checkNonNegative(ictx, "formal_arity", info.formalArity());
    checkNonNegative(ictx, "incoming_w", info.incomingW());
    checkNonNegative(ictx, "incoming_r", info.incomingR());
    checkNonNegative(ictx, "saved_w", info.savedW());
    checkNonNegative(ictx, "saved_r", info.savedR());
  }

  private static void checkNonNegative(String ictx, String key, int n) {
    if (n < 0) {
      throw new FinishedRefused("negative " + key + " at " + ictx);
    }
  }

  private static void checkOp(String ctx, String owner, int maxLocals, Op op) {
    if (op instanceof LabelOp label) {
      if (label.name().isEmpty()) {
        throw new FinishedRefused("bad label at " + ctx);
      }
      for (int i = 0; i < label.name().length(); i++) {
        if (!isLabelChar(label.name().charAt(i))) {
          throw new FinishedRefused("bad label at " + ctx);
        }
      }
    } else if (op instanceof GotoOp || op instanceof IfNeOp
        || op instanceof IfEqOp || op instanceof IfLtOp) {
      // Targets resolve against the label pre-pass above.
    } else if (op instanceof LoadOp load) {
      // The record shape alone does not admit the lane: an unknown
      // load spelling must refuse here, not at replay.
      // See Note [Wide locals occupy two slots].
      switch (load.op()) {
        case "lload" -> checkWideSlot(ctx, maxLocals, load.slot());
        case "aload", "iload" -> checkSlot(ctx, maxLocals, load.slot());
        // Sibling wide lane: a double local spans two slots exactly
        // like a long local (JVMS 2.6.1), and the float lane is not
        // admitted either. Both refuse explicitly at verify so a
        // future admission cannot repeat the top-slot overflow.
        case "dload", "fload" -> throw new FinishedRefused(
            "double/float load is not admitted at " + ctx + ": " + load.op());
        default -> throw new FinishedRefused("unknown load at " + ctx + ": " + load.op());
      }
    } else if (op instanceof StoreOp store) {
      // See Note [Wide locals occupy two slots].
      switch (store.op()) {
        case "lstore" -> checkWideSlot(ctx, maxLocals, store.slot());
        case "astore", "istore" -> checkSlot(ctx, maxLocals, store.slot());
        // Sibling wide lane: see the load arm above.
        case "dstore", "fstore" -> throw new FinishedRefused(
            "double/float store is not admitted at " + ctx + ": " + store.op());
        default -> throw new FinishedRefused("unknown store at " + ctx + ": " + store.op());
      }
    } else if (op instanceof LdcIntOp || op instanceof LdcLongOp
        || op instanceof DupOp || op instanceof PopOp
        || op instanceof Pop2Op || op instanceof IAddOp
        || op instanceof I2LOp || op instanceof LMulOp
        || op instanceof LAddOp || op instanceof LSubOp
        || op instanceof LCmpOp || op instanceof LAndOp
        || op instanceof LOrOp || op instanceof LXorOp
        || op instanceof LShlOp || op instanceof LShrOp
        || op instanceof LUshrOp || op instanceof L2IOp
        || op instanceof FAddOp || op instanceof DAddOp
        || op instanceof FMulOp || op instanceof DMulOp
        || op instanceof FDivOp || op instanceof DDivOp
        || op instanceof F2DOp || op instanceof D2FOp
        || op instanceof FCmpGOp || op instanceof FCmpLOp
        || op instanceof DCmpGOp || op instanceof DCmpLOp
        || op instanceof IReturnOp || op instanceof AReturnOp
        || op instanceof ReturnOp) {
      // Constants, stack shuffles, and returns carry no admittable
      // reference.
    } else if (op instanceof ArrayOp array) {
      switch (array.op()) {
        case "aaload", "laload", "iaload", "aastore", "lastore", "bastore" -> {
          // Array lane admitted by the decode whitelist.
        }
        default -> throw new FinishedRefused("unknown array at " + ctx + ": " + array.op());
      }
    } else if (op instanceof FieldOp f) {
      switch (f.op()) {
        case "getfield", "putfield" -> checkField(
            ctx, owner, f.op().equals("putfield"),
            f.owner(), f.name(), f.descriptor());
        default -> throw new FinishedRefused("unknown field at " + ctx + ": " + f.op());
      }
    } else if (op instanceof CheckCastOp cast) {
      if (!cast.cls().equals("ghcjvm.rts.Con")
          && !cast.cls().equals("ghcjvm.rts.Con$R2")
          && !cast.cls().equals("ghcjvm.rts.Con$W1")
          && !cast.cls().equals("ghcjvm.rts.Con$R1")
          && !cast.cls().equals("ghcjvm.rts.MVar")
          && !cast.cls().equals("ghcjvm.rts.TVar")
          && !cast.cls().equals("ghcjvm.rts.ThreadId")
          && !cast.cls().equals("[I")) {
        throw new FinishedRefused(
            "checkcast target is not an admitted constructor at " + ctx);
      }
    } else if (op instanceof NewOp n) {
      if (n.cls().equals("ghcjvm.rts.Pap")) {
        throw new FinishedRefused("ghcjvm.rts.Pap is abstract sealed; construct through"
            + " Pap.ofN or Pap.ofFunction at " + ctx);
      }
      checkRtsClass(ctx, n.cls(), owner);
    } else if (op instanceof NewWordArrayOp array) {
      checkArrayCount(ctx, array.count());
    } else if (op instanceof NewRefArrayOp array) {
      checkArrayCount(ctx, array.count());
    } else if (op instanceof NewByteArrayOp array) {
      checkArrayCount(ctx, array.count());
    } else if (op instanceof InvokeOp call) {
      switch (call.op()) {
        case "invokespecial" -> {
          if (!"<init>".equals(call.name())) {
            throw new FinishedRefused(
                "invokespecial target is not <init> at " + ctx);
          }
          if (!call.descriptor().endsWith("V")) {
            throw new FinishedRefused(
                "invokespecial descriptor is not a void method at " + ctx);
          }
          if (call.owner().equals("ghcjvm.rts.Pap")) {
            throw new FinishedRefused("ghcjvm.rts.Pap is abstract sealed; construct through"
                + " Pap.ofN or Pap.ofFunction at " + ctx);
          }
          checkRtsClass(ctx, call.owner(), owner);
        }
        case "invokestatic" -> {
          // See Note [Heap closure field unpacking] above: the exact
          // triple gate admits only the listed runtime shapes.
          boolean admitted = false;
          for (String[] triple : ADMITTED_STATICS) {
            if (isTriple(triple, call.owner(), call.name(),
                call.descriptor())) {
              admitted = true;
              break;
            }
          }
          if (!admitted) {
            throw new FinishedRefused("unlisted static call at " + ctx + ": "
                + call.owner() + "." + call.name());
          }
        }
        case "invokevirtual" -> {
          boolean admitted = false;
          for (String[] triple : ADMITTED_VIRTUAL) {
            if (isTriple(triple, call.owner(), call.name(),
                call.descriptor())) {
              admitted = true;
              break;
            }
          }
          if (!admitted) {
            throw new FinishedRefused("unlisted virtual call at " + ctx + ": "
                + call.owner() + "." + call.name());
          }
        }
        default -> throw new FinishedRefused("unknown call at " + ctx);
      }
    } else {
      throw new FinishedRefused("unknown op at " + ctx);
    }
  }

  private static void checkSlot(String ctx, int maxLocals, int slot) {
    if (slot < 0 || slot >= maxLocals) {
      throw new FinishedRefused(
          "slot outside max_locals at " + ctx + ": " + slot);
    }
  }

  /**
   * Note [Wide locals occupy two slots]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code lload}/{@code lstore} move a 64-bit word across TWO JVM
   * local slots ({@code slot} and {@code slot + 1}, JVMS 2.6.1), so a
   * wide access at {@code max_locals - 1} passes the narrow
   * {@code slot < max_locals} bound yet overflows the frame: the
   * HotSpot verifier rejects it at link time instead of failing
   * closed here. The scoped unboxed windows already pin this
   * ({@code slot < max_locals - 1}, e.g. {@code isObserveWindow});
   * this gate lifts the same invariant to every generic wide access
   * so standalone unboxed spills fail closed at verify with the
   * recorded {@code max_locals}, before the Class-File API or the
   * verifier ever sees them. Narrow ({@code aload}/{@code astore}/
   * {@code iload}/{@code istore}) slots keep the single-slot bound.
   *
   * <p>Sibling frame-map hole closed here: each wide access covers
   * {@code {w, w + 1}}, so a narrow access at {@code w} or
   * {@code w + 1} reads or clobbers half a word, and a neighbouring
   * wide access at {@code w - 1} or {@code w + 1} shares a slot, even
   * though every access is individually in-bounds. The HotSpot
   * verifier (JVMS 4.10) rejects the inconsistent frame at link time;
   * {@link #checkLocalFrameOverlap} fails it closed at verify instead.
   * Same-start wide pairs ({@code lstore 2} then {@code lload 2}) are
   * the normal spill/reload shape and stay admitted. Narrow-vs-narrow
   * reuse of one slot stays the producer's job, matching the
   * documented stack-discipline split.
   *
   * <p>Sibling wide lane: {@code dload}/{@code dstore} span two slots
   * exactly like the long lane (JVMS 2.6.1 category-2), and neither
   * the double nor the float lane is admitted by this carrier. Both
   * spellings refuse explicitly at verify (and at decode as unknown
   * ops) so a future admission cannot repeat the top-slot overflow.
   */
  private static void checkWideSlot(String ctx, int maxLocals, int slot) {
    if (slot < 0 || slot + 1 >= maxLocals) {
      throw new FinishedRefused(
          "wide slot outside max_locals at " + ctx + ": " + slot);
    }
  }

  /**
   * Fails closed when individually in-bounds local accesses overlap on
   * the frame: a narrow access landing on either half of a wide access,
   * or two wide accesses whose two-slot windows intersect at different
   * starts. See Note [Wide locals occupy two slots].
   */
  private static void checkLocalFrameOverlap(String ctx, List<Op> code) {
    List<Integer> wideStarts = new ArrayList<>();
    List<Integer> narrowSlots = new ArrayList<>();
    for (Op op : code) {
      if (op instanceof LoadOp load) {
        switch (load.op()) {
          case "lload" -> wideStarts.add(load.slot());
          case "aload", "iload" -> narrowSlots.add(load.slot());
          case "dload", "fload" -> throw new FinishedRefused(
              "double/float load is not admitted at " + ctx + ": " + load.op());
          default -> {
            // Unknown spellings already refuse in checkOp.
          }
        }
      } else if (op instanceof StoreOp store) {
        switch (store.op()) {
          case "lstore" -> wideStarts.add(store.slot());
          case "astore", "istore" -> narrowSlots.add(store.slot());
          case "dstore", "fstore" -> throw new FinishedRefused(
              "double/float store is not admitted at " + ctx + ": " + store.op());
          default -> {
            // Unknown spellings already refuse in checkOp.
          }
        }
      }
    }
    for (int w : wideStarts) {
      for (int n : narrowSlots) {
        if (n == w || n == w + 1) {
          throw new FinishedRefused(
              "local frame overlap at " + ctx + ": narrow slot " + n
                  + " splits wide slot " + w);
        }
      }
      for (int v : wideStarts) {
        if (v != w && Math.abs(v - w) == 1) {
          throw new FinishedRefused(
              "local frame overlap at " + ctx + ": wide slot " + v
                  + " shares a half with wide slot " + w);
        }
      }
    }
  }

  /** Source-bound guest-array length in {@code 0..64}, mirroring the native check. */
  private static void checkArrayCount(String ctx, int count) {
    if (count < 0 || count > FIBER_REGISTER_CAPACITY) {
      throw new FinishedRefused(
          "array count outside source-bound 0..64 at " + ctx + ": " + count);
    }
  }

  private static void checkField(
      String ctx, String owner, boolean isPut, String o, String n, String d) {
    if (isPut && o.equals("ghcjvm.rts.Fiber") && n.equals("mask") && d.equals("I")) {
      throw new FinishedRefused(
          "putfield to Fiber mask is refused at " + ctx + ": " + o + "." + n);
    }
    for (String[] triple : FIBER_FIELDS) {
      if (isTriple(triple, o, n, d)) {
        return;
      }
    }
    if (isPut) {
      if (o.equals("ghcjvm.rts.Con") || o.equals("ghcjvm.rts.Info")) {
        throw new FinishedRefused(
            "putfield to Con or Info is refused at " + ctx + ": " + o + "." + n);
      }
      throw new FinishedRefused(
          "putfield to a generated table is refused at " + ctx + ": " + o + "." + n);
    }
    if (o.equals(owner) && n.equals("infos")
        && d.equals("[Lghcjvm/rts/Info;")) {
      return;
    }
    if ((o.equals("ghcjvm.rts.Con") && n.equals("info")
            && d.equals("Lghcjvm/rts/Info;"))
        || (o.equals("ghcjvm.rts.Info") && n.equals("tag") && d.equals("I"))
        || (o.equals("ghcjvm.rts.Info") && n.equals("name")
            && d.equals("Ljava/lang/String;"))
        || (o.equals("ghcjvm.rts.Con$R2")
            && (n.equals("r0") || n.equals("r1"))
            && d.equals("Ljava/lang/Object;"))
        || (o.equals("ghcjvm.rts.Con$R1") && n.equals("r0")
            && d.equals("Ljava/lang/Object;"))
        || (o.equals("ghcjvm.rts.Con$W1") && n.equals("w0") && d.equals("J"))) {
      return;
    }
    if (o.equals(owner)) {
      for (String[] pair : ADMITTED_MODULE_FIELDS) {
        if (pair[0].equals(n) && pair[1].equals(d)) {
          return;
        }
      }
    }
    throw new FinishedRefused("unlisted field at " + ctx + ": " + o + "." + n);
  }

  private static void checkRtsClass(String ctx, String cls, String owner) {
    if (cls.equals(owner) || cls.startsWith("ghcjvm.rts.")) {
      return;
    }
    throw new FinishedRefused("class outside ghcjvm.rts at " + ctx + ": " + cls);
  }

  private static boolean isTriple(String[] triple, String o, String n, String d) {
    return triple[0].equals(o) && triple[1].equals(n) && triple[2].equals(d);
  }

  // ---- decode: wire shape only, mirroring decodeFinishedMethod ----

  private static final Set<String> TOP_KEYS = Set.of(
      "binding", "code", "descriptor", "doc_sha256", "infos",
      "max_locals", "method_schema", "name", "owner", "profile",
      "source_sha256");
  private static final Set<String> BINDING_REQUIRED = Set.of(
      "entity", "module", "name", "ns", "unit");
  private static final Set<String> BINDING_ALLOWED = Set.of(
      "entity", "module", "name", "ns", "ord", "parent", "unit");
  private static final Set<String> INFO_KEYS = Set.of(
      "capture_words_full_width", "formal_arity", "incoming_r",
      "incoming_w", "index", "kind", "name", "saved_r", "saved_w");
  private static final Set<String> LABEL_KEYS = Set.of("name", "op");
  private static final Set<String> GOTO_KEYS = Set.of("op", "target");
  private static final Set<String> SLOT_KEYS = Set.of("op", "slot");
  private static final Set<String> LDC_KEYS = Set.of("op", "value");
  private static final Set<String> REF_KEYS =
      Set.of("descriptor", "name", "op", "owner");
  private static final Set<String> BARE_KEYS = Set.of("op");
  private static final Set<String> NEW_KEYS = Set.of("class", "op");
  private static final Set<String> CHECKCAST_KEYS = Set.of("class", "op");
  private static final Set<String> ARRAY_COUNT_KEYS = Set.of("count", "op");

  private static final Set<String> KNOWN_OPS = Set.of(
      "label", "goto", "ifne", "ifeq", "iflt", "lload", "aload", "iload",
      "lstore", "astore", "istore", "ldc_int", "ldc_long", "getfield",
      "putfield", "aaload", "laload", "iaload", "aastore", "lastore", "bastore", "new", "checkcast", "dup",
      "new_word_array", "new_ref_array", "new_byte_array",
      "pop", "pop2", "invokespecial", "invokestatic", "invokevirtual",
      "iadd", "i2l", "lmul", "ladd", "lsub", "lcmp", "land", "lor",
      "lxor", "lshl", "lshr", "lushr", "l2i", "fadd", "dadd", "fmul",
      "dmul", "fdiv", "ddiv", "f2d", "d2f", "fcmpg", "fcmpl", "dcmpg",
      "dcmpl", "ireturn", "areturn", "return");

  /**
   * Decodes one finished-method document; refuses every wire-shape
   * deviation. Every semantic contract rule lives in {@link #verify}.
   *
   * @param json the exact finished-method document text
   * @return the typed method (unchecked against contract rules)
   */
  public static FinishedMethod decode(String json) {
    if (json == null) {
      throw new FinishedRefused("null method document");
    }
    if (json.getBytes(java.nio.charset.StandardCharsets.UTF_8).length
        > MAX_BYTES) {
      throw new FinishedRefused("method document exceeds " + MAX_BYTES + " bytes");
    }
    Object root;
    try {
      root = FinishedJson.parse(json);
    } catch (FinishedRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new FinishedRefused("method JSON unreadable: " + e);
    }
    try {
      return decodeRoot(obj(root, "method"));
    } catch (FinishedRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new FinishedRefused("method decode internal refusal: " + e);
    }
  }

  private static FinishedMethod decodeRoot(Map<String, Object> root) {
    exactKeys(root, TOP_KEYS, TOP_KEYS, "method");
    long schema = longVal(root.get("method_schema"), "method.method_schema");
    if (schema != METHOD_SCHEMA) {
      throw new FinishedRefused(
          "unexpected method.method_schema: " + schema);
    }
    String profile = str(root.get("profile"), "method.profile");
    if (!PROFILE.equals(profile)) {
      throw new FinishedRefused("unexpected method.profile: " + profile);
    }
    Binding binding =
        binding(obj(root.get("binding"), "method.binding"), "method.binding");
    List<Object> codeRaw = arr(root.get("code"), "method.code");
    List<Op> code = new ArrayList<>();
    for (int i = 0; i < codeRaw.size(); i++) {
      code.add(op(obj(codeRaw.get(i), "method.code[" + i + "]"), i));
    }
    String descriptor = str(root.get("descriptor"), "method.descriptor");
    String docHash =
        hexHash(str(root.get("doc_sha256"), "method.doc_sha256"), "method.doc_sha256");
    String srcHash = hexHash(
        str(root.get("source_sha256"), "method.source_sha256"),
        "method.source_sha256");
    List<Object> infosRaw = arr(root.get("infos"), "method.infos");
    List<MethodInfo> infos = new ArrayList<>();
    for (int i = 0; i < infosRaw.size(); i++) {
      infos.add(info(obj(infosRaw.get(i), "method.infos[" + i + "]"), i));
    }
    int maxLocals = word(root.get("max_locals"), "method.max_locals");
    String owner = str(root.get("owner"), "method.owner");
    String name = str(root.get("name"), "method.name");
    return new FinishedMethod(
        binding, owner, name, descriptor, docHash, srcHash, maxLocals,
        infos, code);
  }

  private static Binding binding(Map<String, Object> m, String what) {
    exactKeys(m, BINDING_REQUIRED, BINDING_ALLOWED, what);
    Integer ord = null;
    if (m.containsKey("ord")) {
      long n = longVal(m.get("ord"), what + ".ord");
      if (n < 0 || n > Integer.MAX_VALUE) {
        throw new FinishedRefused(what + ".ord out of range");
      }
      ord = (int) n;
    }
    String parent = null;
    if (m.containsKey("parent")) {
      parent = str(m.get("parent"), what + ".parent");
    }
    // Field order follows the record exactly: entity, unit, module,
    // name, ns, ord, parent. A transposed unit/module/name order
    // silently misattributes every binding, so the check pins all
    // seven fields with distinct values.
    return new Binding(
        nonEmpty(str(m.get("entity"), what + ".entity"), what + ".entity"),
        nonEmpty(str(m.get("unit"), what + ".unit"), what + ".unit"),
        nonEmpty(str(m.get("module"), what + ".module"), what + ".module"),
        nonEmpty(str(m.get("name"), what + ".name"), what + ".name"),
        nonEmpty(str(m.get("ns"), what + ".ns"), what + ".ns"),
        ord, parent);
  }

  private static MethodInfo info(Map<String, Object> m, int index) {
    return infoAt(m, "method.infos[" + index + "]");
  }

  private static MethodInfo infoAt(Map<String, Object> m, String where) {
    exactKeys(m, INFO_KEYS, INFO_KEYS, where);
    String kindText = str(m.get("kind"), where + ".kind");
    InfoKind kind = switch (kindText) {
      case "thunk" -> InfoKind.THUNK;
      case "return-point" -> InfoKind.RETURN_POINT;
      case "function" -> InfoKind.FUNCTION;
      default -> throw new FinishedRefused(
          "unknown info kind at " + where + ".kind: " + kindText);
    };
    Object flag = m.get("capture_words_full_width");
    if (!(flag instanceof Boolean fullWidth)) {
      throw new FinishedRefused(
          where + ".capture_words_full_width must be a boolean");
    }
    return new MethodInfo(
        word(m.get("index"), where + ".index"),
        kind,
        nonEmpty(str(m.get("name"), where + ".name"), where + ".name"),
        word(m.get("formal_arity"), where + ".formal_arity"),
        word(m.get("incoming_w"), where + ".incoming_w"),
        word(m.get("incoming_r"), where + ".incoming_r"),
        word(m.get("saved_w"), where + ".saved_w"),
        word(m.get("saved_r"), where + ".saved_r"),
        fullWidth);
  }

  private static Op op(Map<String, Object> m, int index) {
    String where = "method.code[" + index + "]";
    Object rawOp = m.get("op");
    if (!(rawOp instanceof String name)) {
      throw new FinishedRefused(where + ".op must be a string");
    }
    if (!KNOWN_OPS.contains(name)) {
      throw new FinishedRefused(where + " unknown method op `" + name + "`");
    }
    return switch (name) {
      case "label" -> {
        exactKeys(m, LABEL_KEYS, LABEL_KEYS, where);
        yield new LabelOp(nonEmpty(
            str(m.get("name"), where + ".name"), where + ".name"));
      }
      case "goto" -> {
        exactKeys(m, GOTO_KEYS, GOTO_KEYS, where);
        yield new GotoOp(nonEmpty(
            str(m.get("target"), where + ".target"), where + ".target"));
      }
      case "ifne" -> {
        exactKeys(m, GOTO_KEYS, GOTO_KEYS, where);
        yield new IfNeOp(nonEmpty(
            str(m.get("target"), where + ".target"), where + ".target"));
      }
      case "ifeq" -> {
        exactKeys(m, GOTO_KEYS, GOTO_KEYS, where);
        yield new IfEqOp(nonEmpty(
            str(m.get("target"), where + ".target"), where + ".target"));
      }
      case "iflt" -> {
        exactKeys(m, GOTO_KEYS, GOTO_KEYS, where);
        yield new IfLtOp(nonEmpty(
            str(m.get("target"), where + ".target"), where + ".target"));
      }
      case "lload", "aload", "iload" -> {
        exactKeys(m, SLOT_KEYS, SLOT_KEYS, where);
        yield new LoadOp(name, slot(m.get("slot"), where + ".slot"));
      }
      case "lstore", "astore", "istore" -> {
        exactKeys(m, SLOT_KEYS, SLOT_KEYS, where);
        yield new StoreOp(name, slot(m.get("slot"), where + ".slot"));
      }
      case "ldc_int" -> {
        exactKeys(m, LDC_KEYS, LDC_KEYS, where);
        long v = longVal(m.get("value"), where + ".value");
        if (v < Integer.MIN_VALUE || v > Integer.MAX_VALUE) {
          throw new FinishedRefused(where + ".value out of int32 range");
        }
        yield new LdcIntOp((int) v);
      }
      case "ldc_long" -> {
        exactKeys(m, LDC_KEYS, LDC_KEYS, where);
        yield new LdcLongOp(longVal(m.get("value"), where + ".value"));
      }
      case "getfield", "putfield" -> {
        exactKeys(m, REF_KEYS, REF_KEYS, where);
        yield new FieldOp(name,
            nonEmpty(str(m.get("owner"), where + ".owner"), where + ".owner"),
            nonEmpty(str(m.get("name"), where + ".name"), where + ".name"),
            nonEmpty(str(m.get("descriptor"), where + ".descriptor"),
                where + ".descriptor"));
      }
      case "aaload", "laload", "iaload", "aastore", "lastore", "bastore" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new ArrayOp(name);
      }
      case "new" -> {
        exactKeys(m, NEW_KEYS, NEW_KEYS, where);
        yield new NewOp(nonEmpty(
            str(m.get("class"), where + ".class"), where + ".class"));
      }
      case "new_word_array" -> {
        exactKeys(m, ARRAY_COUNT_KEYS, ARRAY_COUNT_KEYS, where);
        yield new NewWordArrayOp(arrayCount(m.get("count"), where));
      }
      case "new_ref_array" -> {
        exactKeys(m, ARRAY_COUNT_KEYS, ARRAY_COUNT_KEYS, where);
        yield new NewRefArrayOp(arrayCount(m.get("count"), where));
      }
      case "new_byte_array" -> {
        exactKeys(m, ARRAY_COUNT_KEYS, ARRAY_COUNT_KEYS, where);
        yield new NewByteArrayOp(arrayCount(m.get("count"), where));
      }
      case "checkcast" -> {
        exactKeys(m, CHECKCAST_KEYS, CHECKCAST_KEYS, where);
        yield new CheckCastOp(nonEmpty(
            str(m.get("class"), where + ".class"), where + ".class"));
      }
      case "dup" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new DupOp();
      }
      case "pop" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new PopOp();
      }
      case "pop2" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new Pop2Op();
      }
      case "invokespecial", "invokestatic", "invokevirtual" -> {
        exactKeys(m, REF_KEYS, REF_KEYS, where);
        yield new InvokeOp(name,
            nonEmpty(str(m.get("owner"), where + ".owner"), where + ".owner"),
            nonEmpty(str(m.get("name"), where + ".name"), where + ".name"),
            nonEmpty(str(m.get("descriptor"), where + ".descriptor"),
                where + ".descriptor"));
      }
      case "iadd" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new IAddOp();
      }
      case "i2l" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new I2LOp();
      }
      case "lmul" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LMulOp();
      }
      case "ladd" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LAddOp();
      }
      case "lsub" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LSubOp();
      }
      case "lcmp" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LCmpOp();
      }
      case "land" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LAndOp();
      }
      case "lor" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LOrOp();
      }
      case "lxor" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LXorOp();
      }
      case "lshl" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LShlOp();
      }
      case "lshr" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LShrOp();
      }
      case "lushr" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new LUshrOp();
      }
      case "l2i" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new L2IOp();
      }
      case "fadd" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new FAddOp();
      }
      case "dadd" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new DAddOp();
      }
      case "fmul" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new FMulOp();
      }
      case "dmul" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new DMulOp();
      }
      case "fdiv" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new FDivOp();
      }
      case "ddiv" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new DDivOp();
      }
      case "f2d" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new F2DOp();
      }
      case "d2f" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new D2FOp();
      }
      case "fcmpg" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new FCmpGOp();
      }
      case "fcmpl" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new FCmpLOp();
      }
      case "dcmpg" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new DCmpGOp();
      }
      case "dcmpl" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new DCmpLOp();
      }
      case "ireturn" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new IReturnOp();
      }
      case "areturn" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new AReturnOp();
      }
      case "return" -> {
        exactKeys(m, BARE_KEYS, BARE_KEYS, where);
        yield new ReturnOp();
      }
      default -> throw new FinishedRefused(where + " unknown method op `" + name + "`");
    };
  }

  // ---- scalar helpers ----

  private static void exactKeys(
      Map<String, Object> m, Set<String> required, Set<String> allowed,
      String what) {
    for (String key : m.keySet()) {
      if (!allowed.contains(key)) {
        throw new FinishedRefused(what + " has extra key `" + key + "`");
      }
    }
    for (String key : required) {
      if (!m.containsKey(key)) {
        throw new FinishedRefused(what + " is missing key `" + key + "`");
      }
    }
    String prev = null;
    for (String key : m.keySet()) {
      if (prev != null && key.compareTo(prev) <= 0) {
        throw new FinishedRefused(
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
    throw new FinishedRefused(what + " must be a JSON object");
  }

  private static List<Object> arr(Object v, String what) {
    if (v instanceof List<?> list) {
      @SuppressWarnings("unchecked")
      List<Object> typed = (List<Object>) list;
      return typed;
    }
    throw new FinishedRefused(what + " must be a JSON array");
  }

  private static String str(Object v, String what) {
    if (v instanceof String text) {
      return text;
    }
    throw new FinishedRefused(what + " must be a JSON string");
  }

  private static String nonEmpty(String text, String what) {
    if (text.isEmpty()) {
      throw new FinishedRefused(what + " must be a nonempty string");
    }
    return text;
  }

  /** Provenance hashes are 64 lowercase hex characters at decode time too. */
  private static String hexHash(String text, String what) {
    if (text.length() != 64) {
      throw new FinishedRefused(what + " is not 64 hex characters");
    }
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      boolean hex = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
      if (!hex) {
        throw new FinishedRefused(what + " is not 64 hex characters");
      }
    }
    return text;
  }

  private static long longVal(Object v, String what) {
    if (v instanceof Long n) {
      return n;
    }
    if (v instanceof Integer n) {
      return n.longValue();
    }
    throw new FinishedRefused(what + " must be a JSON integer");
  }

  /** Local index in {@code 0..65535}. */
  private static int word(Object v, String what) {
    long n = longVal(v, what);
    if (n < 0 || n > 65535) {
      throw new FinishedRefused(what + " out of local range");
    }
    return (int) n;
  }

  /** Slot operand in {@code 0..65535} (narrowed against max_locals at verify). */
  private static int slot(Object v, String what) {
    long n = longVal(v, what);
    if (n < 0 || n > 65535) {
      throw new FinishedRefused(what + " out of local range");
    }
    return (int) n;
  }

  /**
   * Source-bound guest-array length: an explicit immediate in
   * {@code 0..64}. Duplicates, unknown keys, negatives, and 65+ refuse
   * at decode via the caller-side key check and this bound; no
   * unlimited, dynamic, multidimensional, or arbitrary-class allocation
   * is expressible. Mirrors the native {@code arrayCountField}.
   */
  private static int arrayCount(Object v, String where) {
    long n = longVal(v, where + ".count");
    if (n < 0 || n > FIBER_REGISTER_CAPACITY) {
      throw new FinishedRefused(
          "array count outside source-bound 0..64 at " + where);
    }
    return (int) n;
  }

  /**
   * Minimal strict JSON reader for finished-method documents: the same
   * subset the scalar plan reader covers (objects, arrays, strings
   * with the standard escapes, integers, {@code true}, {@code false},
   * {@code null}), with duplicate object keys, trailing content, and
   * nesting deeper than 64 levels refused. Object insertion order is
   * preserved ({@link LinkedHashMap}) so the decoder enforces
   * canonical (sorted-keys) order. Integers that fit in a {@code long}
   * come back as {@link Long}; any other number comes back as
   * {@link Double} and is refused by the decoder.
   */
  private static final class FinishedJson {
    private static final int MAX_DEPTH = 64;

    private final String text;
    private int pos;

    private FinishedJson(String text) {
      this.text = text;
    }

    /** Parses one complete JSON value; refuses trailing content. */
    static Object parse(String text) {
      FinishedJson reader = new FinishedJson(text);
      Object value = reader.value(0);
      reader.ws();
      if (reader.pos != text.length()) {
        throw new FinishedRefused(
            "method JSON has trailing content at offset " + reader.pos);
      }
      return value;
    }

    private Object value(int depth) {
      if (depth > MAX_DEPTH) {
        throw new FinishedRefused("method JSON nests deeper than " + MAX_DEPTH);
      }
      ws();
      if (pos >= text.length()) {
        throw new FinishedRefused("unexpected end of method JSON input");
      }
      char c = text.charAt(pos);
      return switch (c) {
        case '{' -> object(depth);
        case '[' -> array(depth);
        case '"' -> string();
        case 't' -> literal("true", Boolean.TRUE);
        case 'f' -> literal("false", Boolean.FALSE);
        case 'n' -> literal("null", null);
        default -> number();
      };
    }

    private Map<String, Object> object(int depth) {
      // pos at '{'.
      pos++;
      Map<String, Object> out = new LinkedHashMap<>();
      ws();
      if (pos < text.length() && text.charAt(pos) == '}') {
        pos++;
        return out;
      }
      while (true) {
        ws();
        if (pos >= text.length() || text.charAt(pos) != '"') {
          throw new FinishedRefused("method JSON object key must be a string");
        }
        String key = string();
        if (out.containsKey(key)) {
          throw new FinishedRefused(
              "method JSON duplicate object key `" + key + "`");
        }
        ws();
        if (pos >= text.length() || text.charAt(pos) != ':') {
          throw new FinishedRefused(
              "method JSON object key `" + key + "` lacks `:`");
        }
        pos++;
        out.put(key, value(depth + 1));
        ws();
        if (pos >= text.length()) {
          throw new FinishedRefused("method JSON object ends mid-entry");
        }
        char c = text.charAt(pos++);
        if (c == ',') {
          continue;
        }
        if (c == '}') {
          return out;
        }
        throw new FinishedRefused(
            "method JSON object wants `,` or `}`, got `" + c + "`");
      }
    }

    private List<Object> array(int depth) {
      // pos at '['.
      pos++;
      List<Object> out = new ArrayList<>();
      ws();
      if (pos < text.length() && text.charAt(pos) == ']') {
        pos++;
        return out;
      }
      while (true) {
        out.add(value(depth + 1));
        ws();
        if (pos >= text.length()) {
          throw new FinishedRefused("method JSON array ends mid-entry");
        }
        char c = text.charAt(pos++);
        if (c == ',') {
          continue;
        }
        if (c == ']') {
          return out;
        }
        throw new FinishedRefused(
            "method JSON array wants `,` or `]`, got `" + c + "`");
      }
    }

    private String string() {
      // pos at opening '"'.
      StringBuilder sb = new StringBuilder();
      pos++;
      while (true) {
        if (pos >= text.length()) {
          throw new FinishedRefused("method JSON string is unterminated");
        }
        char c = text.charAt(pos++);
        if (c == '"') {
          return sb.toString();
        }
        if (c == '\\') {
          if (pos >= text.length()) {
            throw new FinishedRefused("method JSON string ends mid-escape");
          }
          char e = text.charAt(pos++);
          switch (e) {
            case '"', '\\', '/' -> sb.append(e);
            case 'b' -> sb.append('\b');
            case 'f' -> sb.append('\f');
            case 'n' -> sb.append('\n');
            case 'r' -> sb.append('\r');
            case 't' -> sb.append('\t');
            case 'u' -> {
              if (pos + 4 > text.length()) {
                throw new FinishedRefused("method JSON short \\u escape");
              }
              int cp = 0;
              for (int i = 0; i < 4; i++) {
                int d = Character.digit(text.charAt(pos++), 16);
                if (d < 0) {
                  throw new FinishedRefused("method JSON bad \\u escape");
                }
                cp = cp * 16 + d;
              }
              sb.append((char) cp);
            }
            default -> throw new FinishedRefused(
                "method JSON bad escape `\\" + e + "`");
          }
          continue;
        }
        if (c < 0x20) {
          throw new FinishedRefused("method JSON raw control char in string");
        }
        sb.append(c);
      }
    }

    private Object literal(String word, Object value) {
      if (text.startsWith(word, pos)) {
        pos += word.length();
        return value;
      }
      throw new FinishedRefused(
          "method JSON bad literal near offset " + pos);
    }

    private Object number() {
      int start = pos;
      // Strict JSON numbers: an optional leading minus only. A
      // leading plus (as in +1) is not valid JSON and refuses, and an
      // integer part with a leading zero and more than one digit (as
      // in 01 or -01) is not valid JSON either; 0, -0, 0.5, -0.5 and
      // 10 stay valid.
      if (pos < text.length() && text.charAt(pos) == '-') {
        pos++;
      } else if (pos < text.length() && text.charAt(pos) == '+') {
        throw new FinishedRefused(
            "method JSON number has a leading plus near offset " + start);
      }
      int intStart = pos;
      while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
        pos++;
      }
      int intEnd = pos;
      if (intEnd - intStart > 1 && text.charAt(intStart) == '0') {
        throw new FinishedRefused(
            "method JSON number has a leading zero near offset " + start);
      }
      boolean integral = true;
      if (pos < text.length() && text.charAt(pos) == '.') {
        integral = false;
        pos++;
        while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
          pos++;
        }
      }
      if (pos < text.length()
          && (text.charAt(pos) == 'e' || text.charAt(pos) == 'E')) {
        integral = false;
        pos++;
        if (pos < text.length()
            && (text.charAt(pos) == '-' || text.charAt(pos) == '+')) {
          pos++;
        }
        while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
          pos++;
        }
      }
      String raw = text.substring(start, pos);
      if (raw.isEmpty() || raw.equals("-") || raw.equals("+")) {
        throw new FinishedRefused(
            "method JSON bad number near offset " + start);
      }
      if (integral) {
        try {
          return Long.valueOf(raw);
        } catch (NumberFormatException e) {
          return Double.valueOf(raw);
        }
      }
      try {
        return Double.valueOf(raw);
      } catch (NumberFormatException e) {
        throw new FinishedRefused("method JSON bad number `" + raw + "`");
      }
    }

    private void ws() {
      while (pos < text.length()) {
        char c = text.charAt(pos);
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
          pos++;
          continue;
        }
        return;
      }
    }
  }
}
