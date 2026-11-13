// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import java.lang.constant.ClassDesc;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.WeakHashMap;

/**
 * W17-1: the compiler side of {@code jstg-2.3-draft} optimization facts and
 * per-callsite {@code invokedynamic ImportBootstrap} cross-module
 * {@code $direct} calls (ADR 0001/0010/0012 §1c, INV-COMP-001/002).
 *
 * <p>This class owns ~95% of the W17-1 compiler logic; {@link Codegen} holds
 * only minimal delegation hooks (a version/whnf predicate and one
 * {@code invokedynamic} emission branch). Responsibilities:
 *
 * <ul>
 *   <li>Hold the per-document 2.3 intake ({@link #registerDoc}, filed by
 *       {@link Reader}): the document version plus the per-binder
 *       {@link OptFacts}. The registry is identity-keyed (two equal
 *       documents from different reads keep independent entries) and weak
 *       (documents are collectable). Hand-built documents that never pass
 *       through {@link Reader} have no entry and compile exactly like
 *       pre-2.3 documents, so every existing fixture keeps its bytecode.
 *   <li>Decide per cross-module call site whether to link through
 *       {@code ImportBootstrap} ({@link #importSite}): only for 2.3-draft
 *       caller documents, so pre-2.3 callers keep the established
 *       {@code Info.invokeDirect*} path byte-identically.
 *   <li>Prove WHNF statically ({@link #isProvablyWhnf}): frontend
 *       {@code tag_sig == "whnf"} facts plus intra-module propagation for
 *       known {@code Con}-bound values and evaluated {@code case} binders,
 *       so redundant {@code isValue()}/{@code Enter} slow paths can be
 *       elided without changing exact results.
 *   <li>Re-check the 2.3 facts at the model level for {@link Admission}
 *       ({@link #checkOptFacts}): version gate, enum/token validity,
 *       {@code strictness}/{@code one_shot} arity against closure arguments,
 *       closure-only placement.
 * </ul>
 */
public final class ImportDirectLowering {
  private ImportDirectLowering() {}

  /** The 2.3-draft document version. */
  public static final String V23 = "2.3-draft";

  /** The normalized {@code tag_sig} vocabulary (ADR 0001 amendment). */
  public static final Set<String> TAG_SIGS =
      Set.of(
          "unknown",
          "whnf",
          "con_tag_1",
          "con_tag_2",
          "con_tag_3",
          "con_tag_4",
          "con_tag_5",
          "con_tag_6",
          "con_tag_7",
          "con_tag_8");

  /** The normalized {@code cpr} vocabulary. */
  public static final Set<String> CPRS = Set.of("none", "flat_con");

  /** The normalized {@code strictness} tokens. */
  public static final Set<String> STRICTNESS_TOKENS = Set.of("S", "L", "A");

  // ---------------------------------------------------------- BSM constants

  /**
   * The single allowlisted bootstrap method handle (ADR 0012 §1c): owner
   * {@code ghcjvm.rts.ImportBootstrap}, name {@code bootstrap}, descriptor
   * {@code (Lookup, String, MethodType, String, String, String, int)
   * CallSite}. Mirrored by {@code ImportBootstrap.BOOTSTRAP_DESC} and
   * allowlisted in {@code Loader}; the three vocabularies must stay
   * identical.
   *
   * <p>Lazy on purpose: the constant-API factories must not run in this
   * class's initializer, which the linker can first touch while {@code
   * java.lang.constant} itself is still initializing (re-entrant
   * initialization fails closed inside the JDK). First use is always from
   * compiler code paths, long after boot.
   */
  private static final class BsmHolder {
    static final ClassDesc OWNER = ClassDesc.of("ghcjvm.rts.ImportBootstrap");

    static final MethodTypeDesc TYPE = MethodTypeDesc.ofDescriptor(
        "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)Ljava/lang/invoke/CallSite;");

    static final DirectMethodHandleDesc BSM = java.lang.constant.MethodHandleDesc.ofMethod(
        DirectMethodHandleDesc.Kind.STATIC, OWNER, "bootstrap", TYPE);
  }

  // ------------------------------------------------------------ doc registry

  /** Intake for one document: its version plus per-binder 2.3 facts. */
  private record DocMeta(String version, Map<String, OptFacts> facts) {}

  /** Identity-keyed intake (equal documents from different reads stay apart). */
  private static final class DocRef {
    final Doc doc;

    DocRef(Doc doc) {
      this.doc = doc;
    }

    @Override
    public boolean equals(Object o) {
      return o instanceof DocRef other && other.doc == doc;
    }

    @Override
    public int hashCode() {
      return System.identityHashCode(doc);
    }
  }

  private static final Map<DocRef, DocMeta> METAS =
      Collections.synchronizedMap(new WeakHashMap<>());

  /**
   * File one document's intake. Called by {@link Reader} once per read;
   * later reads of equal documents file independent entries.
   */
  public static void registerDoc(Doc doc, String version, Map<String, OptFacts> facts) {
    Map<String, OptFacts> copy = Map.copyOf(new HashMap<>(facts));
    METAS.put(new DocRef(doc), new DocMeta(version, copy));
  }

  private static DocMeta metaFor(Doc doc) {
    if (doc == null) {
      return null;
    }
    return METAS.get(new DocRef(doc));
  }

  /** The filed version for a document, or null when it never passed through {@link Reader}. */
  public static String docVersion(Doc doc) {
    DocMeta meta = metaFor(doc);
    return meta == null ? null : meta.version();
  }

  /** True when the caller document is 2.3-draft (gates indy + WHNF elision). */
  public static boolean isV23(Doc doc) {
    return V23.equals(docVersion(doc));
  }

  /** The filed 2.3 facts for one binder key, or null when absent/omitted. */
  public static OptFacts optFactsFor(Doc doc, String binderKey) {
    DocMeta meta = metaFor(doc);
    if (meta == null) {
      return null;
    }
    return meta.facts().get(binderKey);
  }

  // ------------------------------------------------- Admission model re-check

  /**
   * Model-level re-check of one binding's 2.3 facts for {@link Admission}:
   * null when admitted, otherwise the refusal text. {@link Reader} already
   * enforced the same contract on raw JSON; this pass re-establishes it on
   * the model (version gate, value validity, arity, closure placement) so a
   * hand-assembled admission pipeline cannot slip malformed facts past the
   * reader.
   */
  public static String checkOptFacts(Doc doc, Bind bind) {
    String key = bind.binder().id().key();
    OptFacts facts = optFactsFor(doc, key);
    if (facts == null) {
      return null;
    }
    String version = docVersion(doc);
    if (!V23.equals(version)) {
      return "V-opt: optimization facts on " + bind.binder().id() + " need 2.3-draft, not "
          + version;
    }
    if (facts.tagSig() != null && !TAG_SIGS.contains(facts.tagSig())) {
      return "V-opt: unknown tag_sig " + facts.tagSig() + " on " + bind.binder().id();
    }
    if (facts.cpr() != null && !CPRS.contains(facts.cpr())) {
      return "V-opt: unknown cpr " + facts.cpr() + " on " + bind.binder().id();
    }
    boolean closure = bind.rhs() instanceof Closure;
    if (facts.oneShot() != null || facts.strictness() != null) {
      if (!closure) {
        return "V-opt: one_shot/strictness on " + bind.binder().id() + " need a closure RHS";
      }
      int nargs = ((Closure) bind.rhs()).args().size();
      if (facts.oneShot() != null && facts.oneShot().size() != nargs) {
        return "V-opt: one_shot has length " + facts.oneShot().size() + " but "
            + bind.binder().id() + " has " + nargs + " closure arguments";
      }
      if (facts.strictness() != null) {
        if (facts.strictness().size() != nargs) {
          return "V-opt: strictness has length " + facts.strictness().size() + " but "
              + bind.binder().id() + " has " + nargs + " closure arguments";
        }
        for (String tok : facts.strictness()) {
          if (!STRICTNESS_TOKENS.contains(tok)) {
            return "V-opt: unknown strictness token " + tok + " on " + bind.binder().id();
          }
        }
      }
    }
    return null;
  }

  // ------------------------------------------------- per-callsite indy shape

  /**
   * The {@code invokedynamic ImportBootstrap} site for one cross-module
   * direct call, or null when the caller document is not 2.3-draft (legacy
   * {@code Info.invokeDirect*} path). The invocation type is the scalar lane
   * signature the caller already computed (identical to the matching
   * {@code Info.invokeDirect*} trampoline); the static arguments are the
   * callee coordinates {@code (unit, module, symbol, arity)}.
   */
  public static DynamicCallSiteDesc importSite(
      Doc callerDoc, Ident callee, int arity, MethodTypeDesc invokeType) {
    if (!isV23(callerDoc)) {
      return null;
    }
    if (callee.isLocal() || invokeType == null) {
      return null;
    }
    if (callee.unit() == null || callee.module() == null || callee.name() == null) {
      return null;
    }
    if (arity < 0) {
      return null;
    }
    return DynamicCallSiteDesc.of(BsmHolder.BSM, "runDirect", invokeType, callee.unit(),
        callee.module(), callee.name(), arity);
  }

  // ------------------------------------------------------------- WHNF proof

  /**
   * True when the binder is provably already evaluated (WHNF) <em>and</em>
   * the document is 2.3-draft, so a {@code Thunk} probe / {@code Enter}
   * slow path on it can be elided with identical results. The version gate
   * keeps every pre-2.3 document's bytecode identical; older callers always
   * keep the probe. Sources, in order:
   *
   * <ol>
   *   <li>Frontend facts: {@code tag_sig == "whnf"} on the binding.
   *   <li>Intra-module constructor values: any binder (top-level or nested)
   *       whose RHS is a {@code ConRhs} is a constructor allocation, hence
   *       WHNF by construction.
   *   <li>Evaluated case binders: a {@code case} binder names the evaluated
   *       scrutinee, and data-alternative binders name constructor fields;
   *       both are WHNF wherever they are in scope.
   * </ol>
   *
   * <p>Binder keys carry ordinals for locals and internal tops, so shadowing
   * cannot confuse the set: equal keys name the same binding occurrence.
   */
  public static boolean isProvablyWhnf(Doc doc, String binderKey) {
    if (doc == null || binderKey == null) {
      return false;
    }
    if (!isV23(doc)) {
      return false;
    }
    OptFacts facts = optFactsFor(doc, binderKey);
    if (facts != null && facts.whnf()) {
      return true;
    }
    return whnfBinders(doc).contains(binderKey);
  }

  /** Lazily computed per-document WHNF binder set (identity-keyed cache). */
  private static final Map<DocRef, Set<String>> WHNF_CACHE =
      Collections.synchronizedMap(new WeakHashMap<>());

  private static Set<String> whnfBinders(Doc doc) {
    DocRef ref = new DocRef(doc);
    Set<String> hit = WHNF_CACHE.get(ref);
    if (hit != null) {
      return hit;
    }
    Set<String> out = new HashSet<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          collectBindWhnf(bind, out);
        }
      } else if (item instanceof StringItem) {
        // String literals are static byte arrays, never entered; nothing to add.
      }
    }
    Set<String> frozen = Set.copyOf(out);
    WHNF_CACHE.put(ref, frozen);
    return frozen;
  }

  private static void collectBindWhnf(Bind bind, Set<String> out) {
    if (bind.rhs() instanceof ConRhs) {
      out.add(bind.binder().id().key());
    }
    collectExprWhnf(bind.rhs(), out);
  }

  private static void collectExprWhnf(Object node, Set<String> out) {
    switch (node) {
      case Closure cl -> collectExprWhnf(cl.body(), out);
      case ConRhs ignored -> {}
      case App ignored -> {}
      case LitE ignored -> {}
      case ConE ignored -> {}
      case OpE ignored -> {}
      case TickE tick -> collectExprWhnf(tick.body(), out);
      case LetE let -> {
        for (Bind bind : let.binds()) {
          collectBindWhnf(bind, out);
        }
        collectExprWhnf(let.body(), out);
      }
      case CaseE c -> {
        // The case binder names the evaluated scrutinee: WHNF in the alts.
        out.add(c.binder().id().key());
        collectExprWhnf(c.scrut(), out);
        for (Alt alt : c.alts()) {
          if ("data".equals(alt.c())) {
            for (Binder b : alt.binders()) {
              out.add(b.id().key());
            }
          }
          collectExprWhnf(alt.rhs(), out);
        }
      }
      case Bind bind -> collectBindWhnf(bind, out);
      case null -> {}
      default -> {
        // Future expression shapes default to no propagation (sound: the
        // frontend tag_sig path still applies).
      }
    }
  }

  /** Test-observable: the filed facts count for a document. */
  static int filedFactsCount(Doc doc) {
    DocMeta meta = metaFor(doc);
    return meta == null ? 0 : meta.facts().size();
  }

  /** Test-observable: the cached intra-module WHNF set for a document. */
  static Set<String> whnfBindersForTests(Doc doc) {
    return whnfBinders(doc);
  }

  /** All binder identities in a document (test helper surface). */
  static List<String> allBinderKeys(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind bind : group.binds()) {
          out.add(bind.binder().id().key());
        }
      }
    }
    return List.copyOf(out);
  }
}
