// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Main;
import ghcjvm.compiler.Reader;
import java.io.IOException;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.ClassTransform;
import java.lang.constant.ClassDesc;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.DynamicConstantDesc;
import java.lang.constant.MethodHandleDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.TreeSet;

/**
 * Slice 2 compiler: {@code --link-mode=cas-condy} per-SCC emission (ADR 0031).
 *
 * <p>Partitions one {@link Jstg.Doc} into minimal SCCs via {@link
 * MstgSccHasher}, compiles each missed SCC as a self-contained mini-{@link
 * Jstg.Doc} through {@link Main#compileSccMiniDoc} (which runs the untouched
 * {@code Codegen} path; {@code Codegen.java} itself is never modified), then
 * transforms cross-SCC external linkage into {@code CONSTANT_Dynamic} /
 * {@code invokedynamic} bound to {@code ghcjvm.rts.CasLinkBootstrap} with
 * {@code java.lang.classfile}:
 *
 * <ul>
 *   <li>one {@code public static Object casDepK()} accessor per dependency
 *       slot, whose body is a single {@code ldc} of a {@code
 *       CONSTANT_Dynamic} entry ({@code condyInfo} / {@code condyClosure},
 *       one {@code CONSTANT_Integer} static argument = the linkage-table
 *       slot);</li>
 *   <li>one {@code public static int casIndyK(Fiber)} probe per slot, whose
 *       body runs the {@code indyDirect} call site for that slot;</li>
 *   <li>the dependency manifest {@code (H_dep, projIdx)} per slot, stored in
 *       {@link CasStore} alongside the verified {@code .class} blob.</li>
 * </ul>
 *
 * <p>Cache hits on {@code H_mstg} skip {@code Codegen} completely. The
 * default {@code --link-mode=aot} path never touches this class, so AOT
 * {@code .jar} bytes stay byte-for-byte identical.
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: every mini-doc
 * rewrite list is pre-sized (no buffer regrowth) and the JSON escaper
 * formats control characters without a per-character formatter. Emitted
 * classes and manifests are unchanged.
 */
public final class CasCondyEmitter {
  private CasCondyEmitter() {}

  /** Bootstrap owner for every woven linkage entry (ADR 0031). */
  static final ClassDesc CD_CASLINK = ClassDesc.of("ghcjvm.rts.CasLinkBootstrap");

  static final ClassDesc CD_OBJECT = ClassDesc.of("java.lang.Object");

  static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  static final MethodTypeDesc MTD_COND =
      MethodTypeDesc.ofDescriptor(
          "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;I)Ljava/lang/Object;");

  static final MethodTypeDesc MTD_INDY =
      MethodTypeDesc.ofDescriptor(
          "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;I)Ljava/lang/invoke/CallSite;");

  static final MethodTypeDesc MTD_DEP = MethodTypeDesc.of(CD_OBJECT);

  static final MethodTypeDesc MTD_INDY_SITE =
      MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;)I");

  static final DirectMethodHandleDesc BSM_INFO = MethodHandleDesc.ofMethod(
      DirectMethodHandleDesc.Kind.STATIC, CD_CASLINK, "condyInfo", MTD_COND);

  static final DirectMethodHandleDesc BSM_CLOSURE = MethodHandleDesc.ofMethod(
      DirectMethodHandleDesc.Kind.STATIC, CD_CASLINK, "condyClosure", MTD_COND);

  static final DirectMethodHandleDesc BSM_INDY = MethodHandleDesc.ofMethod(
      DirectMethodHandleDesc.Kind.STATIC, CD_CASLINK, "indyDirect", MTD_INDY);

  // Shared condy/indy names (constant-pool trim): the bootstrap dispatches
  // solely on the integer depSlot static argument, never on this name, so
  // one Utf8 per kind serves every slot instead of a fresh "casdepK" Utf8
  // per slot in the woven class. Method names (casDepK/...) stay per-slot.
  static final String CONDY_DEP_NAME = "casdep";
  static final String CONDY_VAL_NAME = "casval";
  static final String INDY_NAME = "casrun";

  /** One SCC of a partitioned document: its hash, members, module, mini-doc, and deps. */
  public record SccUnit(
      Hash256 hash,
      List<String> members,
      String sccModule,
      Jstg.Doc miniDoc,
      List<CasStore.DepSlot> deps,
      byte[] canonicalBytes) {
    public SccUnit {
      Objects.requireNonNull(hash, "hash");
      members = List.copyOf(members);
      Objects.requireNonNull(sccModule, "sccModule");
      Objects.requireNonNull(miniDoc, "miniDoc");
      deps = List.copyOf(deps);
      canonicalBytes = canonicalBytes.clone();
    }
  }

  /** One emitted SCC: content address, canonical bytes, woven class, linkage. */
  public record EmittedScc(
      Hash256 hash,
      byte[] canonicalBytes,
      byte[] classBytes,
      String internalName,
      List<CasStore.DepSlot> deps) {
    public EmittedScc {
      Objects.requireNonNull(hash, "hash");
      canonicalBytes = canonicalBytes.clone();
      Objects.requireNonNull(classBytes, "classBytes");
      Objects.requireNonNull(internalName, "internalName");
      deps = List.copyOf(deps);
    }
  }

  /** Outcome of linking one document: per-SCC compile/cache accounting. */
  public record LinkResult(
      List<EmittedScc> sccs, int compiledSccs, int cachedSccs, long elapsedUs) {
    public LinkResult {
      sccs = List.copyOf(sccs);
    }
  }

  /**
   * Partition one document into minimal SCC units with mini-docs and
   * cross-SCC dependency slots.
   *
   * <p>Each SCC's mini-doc is re-homed to a synthetic per-SCC module
   * ({@code <module>$cas<hex>}) with every value-namespace ident rewritten to
   * its owning SCC's module. Cross-SCC references therefore resolve as
   * ordinary cross-module imports (admitted, never refused) when the family
   * compiles against one shared admission program; constructor and type
   * identities are never rewritten (they resolve through the shared tables).
   * Hashing always runs on the original document first, so {@code H_mstg}
   * never observes the synthetic modules.
   */
  public static List<SccUnit> partition(Jstg.Doc doc) {
    Objects.requireNonNull(doc, "doc");
    MstgSccHasher.Result hashed = MstgSccHasher.hashDoc(doc);
    Map<String, String> homeModule = new TreeMap<>(MstgSccHasher.KEY_ORDER);
    java.util.Set<String> taken = new java.util.HashSet<>();
    List<Hash256> hashes = new ArrayList<>(hashed.sccMembers().keySet());
    hashes.sort(null);
    for (Hash256 h : hashes) {
      String base = doc.module() + "$cas" + h.toHex().substring(0, 16);
      String mod = base;
      for (int i = 1; !taken.add(mod); i++) {
        mod = base + "x" + i;
      }
      for (String key : hashed.sccMembers().get(h)) {
        homeModule.put(key, mod);
      }
    }
    // Canonical slot order per member for deterministic dep order.
    List<SccUnit> out = new ArrayList<>(hashes.size());
    for (Hash256 h : hashes) {
      List<String> members = new ArrayList<>(hashed.sccMembers().get(h));
      members.sort(MstgSccHasher.KEY_ORDER);
      List<CasStore.DepSlot> deps = collectDeps(doc, hashed, members);
      String mod = homeModule.get(members.get(0));
      Jstg.Doc mini = miniDoc(doc, members, mod, homeModule,
          deps.size() > 1 || hasSelfEdge(doc, members));
      out.add(new SccUnit(h, members, mod, mini, deps, hashed.canonicalBytes(h)));
    }
    return out;
  }

  /**
   * Link one document into the store: hits verify and skip {@code Codegen};
   * misses compile the mini-doc family in one shared program, weave condy
   * linkage, verify, and store the class blob plus the
   * {@code (H_dep, projIdx)} manifest.
   */
  public static LinkResult linkDoc(Jstg.Doc doc, CasStore store) throws IOException {
    Objects.requireNonNull(doc, "doc");
    Objects.requireNonNull(store, "store");
    long start = System.nanoTime();
    int compiled = 0;
    int cached = 0;
    List<SccUnit> units = partition(doc);
    List<EmittedScc> emitted = new ArrayList<>(units.size());
    Map<String, SccUnit> misses = new LinkedHashMap<>();
    for (SccUnit unit : units) {
      if (store.contains(unit.hash())) {
        // Hit: re-verify on every read (fail-closed on corruption), no Codegen.
        CasStore.Entry entry = store.readScc(unit.hash());
        List<CasStore.DepSlot> storedDeps = store.getSccDeps(unit.hash());
        byte[] classBytes = storedClassBytes(store, unit.hash());
        emitted.add(new EmittedScc(unit.hash(), entry.canonicalBytes(), classBytes,
            thisNameOf(classBytes), storedDeps));
        cached++;
      } else {
        misses.put(unit.sccModule(), unit);
      }
    }
    if (!misses.isEmpty()) {
      // One shared admission program over the WHOLE family (hits included):
      // cross-SCC references admit as cross-module imports, so a recompiled
      // SCC still resolves its unchanged dependencies. Codegen runs for
      // misses only; hits never recompile.
      Map<String, Jstg.Doc> program = new LinkedHashMap<>();
      for (SccUnit unit : units) {
        program.put(unit.sccModule(), unit.miniDoc());
      }
      Map<String, Map<String, byte[]>> allEntries;
      try {
        allEntries = Main.compileSccMiniDocs(program, misses.keySet());
      } catch (ghcjvm.rts.Json.Refused e) {
        throw new IOException("cas scc compile refused: " + e.getMessage(), e);
      }
      for (SccUnit unit : misses.values()) {
        byte[] codegenBytes = mainClassBytes(allEntries.get(unit.sccModule()));
        byte[] woven = weave(codegenBytes, unit.deps());
        String internalName = thisNameOf(woven);
        // Loader.check verification BEFORE the store owns the bytes.
        try {
          ghcjvm.rts.Loader.check(internalName, internalName, woven);
        } catch (ghcjvm.rts.Loader.Rejected e) {
          throw new IOException("cas scc failed Loader.check: " + e.getMessage(), e);
        }
        store.putScc(unit.hash(), unit.canonicalBytes(), Map.of(CLASS_ARTIFACT, woven));
        store.putSccDeps(unit.hash(), unit.deps());
        emitted.add(new EmittedScc(unit.hash(), unit.canonicalBytes(), woven, internalName,
            unit.deps()));
        compiled++;
      }
    }
    long elapsedUs = (System.nanoTime() - start) / 1_000L;
    return new LinkResult(emitted, compiled, cached, elapsedUs);
  }

  // ------------------------------------------------------------- mini-docs

  /**
   * Self-contained mini-doc holding exactly one SCC's bindings, re-homed to
   * the synthetic {@code sccModule} with all value-namespace idents rewritten
   * through {@code homeModule}.
   */
  static Jstg.Doc miniDoc(Jstg.Doc doc, List<String> members, String sccModule,
      Map<String, String> homeModule, boolean rec) {
    java.util.Set<String> want = new TreeSet<>(MstgSccHasher.KEY_ORDER);
    want.addAll(members);
    List<Jstg.Bind> binds = new ArrayList<>(members.size());
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          if (want.contains(b.binder().id().key())) {
            binds.add(rewriteBind(b, homeModule));
          }
        }
      }
    }
    List<Jstg.Item> items = new ArrayList<>(1);
    if (!binds.isEmpty()) {
      items.add(new Jstg.BindGroup(rec, List.copyOf(binds)));
    }
    return new Jstg.Doc(doc.unit(), sccModule, doc.requires(), List.copyOf(items),
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /**
   * Re-home one value-namespace ident to its owning SCC's synthetic module.
   * Locals (no unit) and constructor/type identities pass through untouched;
   * only top-level value idents recorded in {@code homeModule} move.
   */
  static Jstg.Ident rewriteIdent(Jstg.Ident id, Map<String, String> homeModule) {
    if (id.unit() == null) {
      return id;
    }
    String home = homeModule.get(id.key());
    if (home == null) {
      return id;
    }
    Map<String, Object> m = new TreeMap<>();
    m.put("entity", id.entity());
    m.put("module", home);
    if (id.name() != null) {
      m.put("name", id.name());
    }
    m.put("ns", id.ns());
    if (id.parent() != null) {
      m.put("parent", id.parent());
    }
    m.put("unit", id.unit());
    if (id.ord() >= 0) {
      m.put("ord", id.ord());
    }
    String key = ghcjvm.rts.Json.render(m);
    return new Jstg.Ident(key, id.entity(), id.unit(), home, id.ns(), id.name(), id.parent(),
        id.ord());
  }

  static Jstg.Binder rewriteBinder(Jstg.Binder b, Map<String, String> homeModule) {
    return new Jstg.Binder(rewriteIdent(b.id(), homeModule), b.reps(), b.exported());
  }

  static Jstg.Bind rewriteBind(Jstg.Bind b, Map<String, String> homeModule) {
    return new Jstg.Bind(rewriteBinder(b.binder(), homeModule), rewriteRhs(b.rhs(), homeModule));
  }

  static Jstg.Rhs rewriteRhs(Jstg.Rhs rhs, Map<String, String> homeModule) {
    if (rhs instanceof Jstg.Closure cl) {
      List<Jstg.Ident> free = new ArrayList<>(cl.free().size());
      for (Jstg.Ident f : cl.free()) {
        free.add(rewriteIdent(f, homeModule));
      }
      List<Jstg.Binder> args = new ArrayList<>(cl.args().size());
      for (Jstg.Binder a : cl.args()) {
        args.add(rewriteBinder(a, homeModule));
      }
      return new Jstg.Closure(cl.update(), cl.ccs(), List.copyOf(free), List.copyOf(args),
          rewriteExpr(cl.body(), homeModule), cl.typeReps(), cl.deadEnd());
    }
    if (rhs instanceof Jstg.ConRhs c) {
      List<Jstg.Arg> args = new ArrayList<>(c.args().size());
      for (Jstg.Arg a : c.args()) {
        args.add(rewriteArg(a, homeModule));
      }
      return new Jstg.ConRhs(c.ccs(), c.con(), List.copyOf(args), c.ticks());
    }
    throw new IllegalArgumentException("unknown rhs " + rhs.getClass());
  }

  static Jstg.Expr rewriteExpr(Jstg.Expr e, Map<String, String> homeModule) {
    if (e instanceof Jstg.App app) {
      List<Jstg.Arg> args = new ArrayList<>(app.args().size());
      for (Jstg.Arg a : app.args()) {
        args.add(rewriteArg(a, homeModule));
      }
      return new Jstg.App(rewriteIdent(app.fun(), homeModule), List.copyOf(args));
    }
    if (e instanceof Jstg.LitE || e instanceof Jstg.ConE) {
      if (e instanceof Jstg.ConE c) {
        List<Jstg.Arg> args = new ArrayList<>(c.args().size());
        for (Jstg.Arg a : c.args()) {
          args.add(rewriteArg(a, homeModule));
        }
        return new Jstg.ConE(c.con(), List.copyOf(args), c.argReps());
      }
      return e;
    }
    if (e instanceof Jstg.OpE op) {
      List<Jstg.Arg> args = new ArrayList<>(op.args().size());
      for (Jstg.Arg a : op.args()) {
        args.add(rewriteArg(a, homeModule));
      }
      return new Jstg.OpE(op.op(), List.copyOf(args), op.resultReps(), op.resultTycon());
    }
    if (e instanceof Jstg.CaseE c) {
      List<Jstg.Alt> alts = new ArrayList<>(c.alts().size());
      for (Jstg.Alt alt : c.alts()) {
        List<Jstg.Binder> binders = new ArrayList<>(alt.binders().size());
        for (Jstg.Binder b : alt.binders()) {
          binders.add(rewriteBinder(b, homeModule));
        }
        alts.add(new Jstg.Alt(alt.c(), alt.con(), alt.lit(), List.copyOf(binders),
            rewriteExpr(alt.rhs(), homeModule)));
      }
      return new Jstg.CaseE(rewriteExpr(c.scrut(), homeModule),
          rewriteBinder(c.binder(), homeModule), c.altType(), List.copyOf(alts));
    }
    if (e instanceof Jstg.LetE l) {
      List<Jstg.Bind> binds = new ArrayList<>(l.binds().size());
      for (Jstg.Bind b : l.binds()) {
        binds.add(rewriteBind(b, homeModule));
      }
      return new Jstg.LetE(l.noEscape(), l.rec(), List.copyOf(binds),
          rewriteExpr(l.body(), homeModule));
    }
    if (e instanceof Jstg.TickE t) {
      return new Jstg.TickE(t.tick(), rewriteExpr(t.body(), homeModule));
    }
    throw new IllegalArgumentException("unknown expr " + e.getClass());
  }

  static Jstg.Arg rewriteArg(Jstg.Arg a, Map<String, String> homeModule) {
    if (a instanceof Jstg.VarArg v) {
      return new Jstg.VarArg(rewriteIdent(v.id(), homeModule));
    }
    return a;
  }

  /** True when a single-member SCC references its own binder key. */
  static boolean hasSelfEdge(Jstg.Doc doc, List<String> members) {
    if (members.size() != 1) {
      return false;
    }
    String self = members.get(0);
    java.util.Set<String> refs = new TreeSet<>(MstgSccHasher.KEY_ORDER);
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          if (b.binder().id().key().equals(self)) {
            collectRefs(b.rhs(), refs);
          }
        }
      }
    }
    return refs.contains(self);
  }

  /**
   * Cross-SCC dependency slots for one SCC: every referenced binder key that
   * resolves to a *different* SCC, in deterministic
   * {@code (H_dep, projIdx)} order (sorted by dep hex, then slot).
   */
  static List<CasStore.DepSlot> collectDeps(
      Jstg.Doc doc, MstgSccHasher.Result hashed, List<String> members) {
    Hash256 self = hashed.addresses().get(members.get(0)).sccHash();
    java.util.Set<String> own = new TreeSet<>(MstgSccHasher.KEY_ORDER);
    own.addAll(members);
    java.util.Set<String> refs = new TreeSet<>(MstgSccHasher.KEY_ORDER);
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
          if (own.contains(b.binder().id().key())) {
            collectRefs(b.rhs(), refs);
          }
        }
      }
    }
    TreeMap<Hash256, TreeSet<Integer>> byDep = new TreeMap<>();
    for (String key : refs) {
      SccAddress addr = hashed.addresses().get(key);
      if (addr == null || addr.sccHash().equals(self)) {
        continue;
      }
      byDep.computeIfAbsent(addr.sccHash(), k -> new TreeSet<>()).add(addr.projectionIndex());
    }
    List<CasStore.DepSlot> out = new ArrayList<>(byDep.size());
    for (Map.Entry<Hash256, TreeSet<Integer>> e : byDep.entrySet()) {
      for (int proj : e.getValue()) {
        out.add(new CasStore.DepSlot(e.getKey(), proj));
      }
    }
    return out;
  }

  /** Every free-identifier key referenced by one right-hand side. */
  static void collectRefs(Jstg.Rhs rhs, java.util.Set<String> out) {
    switch (rhs) {
      case Jstg.Closure cl -> collectExprRefs(cl.body(), out);
      case Jstg.ConRhs c -> {
        for (Jstg.Arg a : c.args()) {
          collectArgRefs(a, out);
        }
      }
    }
  }

  static void collectExprRefs(Jstg.Expr e, java.util.Set<String> out) {
    switch (e) {
      case Jstg.App app -> {
        out.add(app.fun().key());
        for (Jstg.Arg a : app.args()) {
          collectArgRefs(a, out);
        }
      }
      case Jstg.LitE ignored -> {}
      case Jstg.ConE c -> {
        for (Jstg.Arg a : c.args()) {
          collectArgRefs(a, out);
        }
      }
      case Jstg.OpE op -> {
        for (Jstg.Arg a : op.args()) {
          collectArgRefs(a, out);
        }
      }
      case Jstg.CaseE c -> {
        collectExprRefs(c.scrut(), out);
        for (Jstg.Alt alt : c.alts()) {
          collectExprRefs(alt.rhs(), out);
        }
      }
      case Jstg.LetE l -> {
        for (Jstg.Bind b : l.binds()) {
          collectRefs(b.rhs(), out);
        }
        collectExprRefs(l.body(), out);
      }
      case Jstg.TickE t -> collectExprRefs(t.body(), out);
    }
  }

  static void collectArgRefs(Jstg.Arg a, java.util.Set<String> out) {
    switch (a) {
      case Jstg.VarArg v -> out.add(v.id().key());
      case Jstg.LitArg ignored -> {}
    }
  }

  // ------------------------------------------------------------- weaving

  /**
   * Weave CAS linkage into Codegen output with {@code java.lang.classfile}:
   * per-slot {@code casDepK} / {@code casValK} / {@code casIndyK} accessors
   * bound to {@code CasLinkBootstrap}. New {@code CONSTANT_Dynamic} /
   * {@code invokedynamic} entries merge into any {@code BootstrapMethods}
   * the Codegen output already carries (fully compiled cross-SCC calls keep
   * their {@code ImportBootstrap} lanes dormant: nothing invokes compiled
   * cross-SCC code in this slice); {@code java.lang.classfile} interns
   * bootstrap entries by value, so nothing is shadowed, and
   * {@link ghcjvm.rts.Loader#check} re-validates every merged entry —
   * including our single-{@code CONSTANT_Integer} static-argument gate —
   * before the bytes reach the store.
   */
  static byte[] weave(byte[] codegenBytes, List<CasStore.DepSlot> deps) {
    Objects.requireNonNull(codegenBytes, "codegenBytes");
    Objects.requireNonNull(deps, "deps");
    if (deps.isEmpty()) {
      return codegenBytes;
    }
    ClassModel model = ClassFile.of().parse(codegenBytes);
    ClassTransform addLinkage = ClassTransform.endHandler(builder -> {
      for (int slot = 0; slot < deps.size(); slot++) {
        final int s = slot;
        // Cross-SCC Info descriptor at this slot (condyInfo).
        builder.withMethod("casDep" + s, MTD_DEP,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
            mb -> mb.withCode(cb -> {
              cb.ldc(DynamicConstantDesc.ofNamed(BSM_INFO, CONDY_DEP_NAME, CD_OBJECT, s));
              cb.areturn();
            }));
        // Cross-SCC settled value at this slot (condyClosure).
        builder.withMethod("casVal" + s, MTD_DEP,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
            mb -> mb.withCode(cb -> {
              cb.ldc(DynamicConstantDesc.ofNamed(BSM_CLOSURE, CONDY_VAL_NAME, CD_OBJECT, s));
              cb.areturn();
            }));
        // Cross-SCC $direct call at this slot (indyDirect).
        builder.withMethod("casIndy" + s, MTD_INDY_SITE,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC | ClassFile.ACC_FINAL,
            mb -> mb.withCode(cb -> {
              cb.aload(0);
              cb.invokedynamic(DynamicCallSiteDesc.of(BSM_INDY, INDY_NAME, MTD_INDY_SITE, s));
              cb.ireturn();
            }));
      }
    });
    return ClassFile.of().transformClass(model, ClassTransform.ACCEPT_ALL.andThen(addLinkage));
  }

  /** The {@code <className>.class} entry paired with its {@code .link.json}. */
  static byte[] mainClassBytes(Map<String, byte[]> entries) throws IOException {
    String link = null;
    for (String key : entries.keySet()) {
      if (key.endsWith(".link.json")) {
        if (link != null) {
          throw new IOException("cas scc: mini-doc emitted two manifests");
        }
        link = key;
      }
    }
    if (link == null) {
      throw new IOException("cas scc: mini-doc emitted no .link.json");
    }
    byte[] cls = entries.get(link.substring(0, link.length() - 10) + ".class");
    if (cls == null) {
      throw new IOException("cas scc: mini-doc emitted no paired .class");
    }
    return cls;
  }

  /** This-class internal name of woven bytes. */
  static String thisNameOf(byte[] classBytes) {
    return ClassFile.of().parse(classBytes).thisClass().asInternalName();
  }

  /** Class artifact name recorded per stored SCC. */
  static final String CLASS_ARTIFACT = "scc";

  static byte[] storedClassBytes(CasStore store, Hash256 hash) throws IOException {
    return store.readClassArtifact(hash, CLASS_ARTIFACT);
  }

  // ------------------------------------------------------------- file link

  /**
   * Link every {@code .jstg.json} document under {@code docsDir} into
   * {@code store} (used by {@code --link-mode=cas-condy} and the hot worker).
   */
  public static LinkResult linkDocs(List<Path> docs, CasStore store) throws IOException {
    Objects.requireNonNull(docs, "docs");
    Objects.requireNonNull(store, "store");
    int compiled = 0;
    int cached = 0;
    long elapsed = 0;
    List<EmittedScc> all = new ArrayList<>(docs.size());
    for (Path p : docs) {
      Jstg.Doc doc;
      try {
        doc = Reader.read(Files.readAllBytes(p));
      } catch (ghcjvm.rts.Json.Refused e) {
        throw new IOException(p + ": " + e.getMessage(), e);
      }
      LinkResult r = linkDoc(doc, store);
      compiled += r.compiledSccs();
      cached += r.cachedSccs();
      elapsed += r.elapsedUs();
      all.addAll(r.sccs());
    }
    return new LinkResult(all, compiled, cached, elapsed);
  }

  /** Render one worker-protocol JSON result line. */
  public static String jsonResult(
      String status, String result, int compiledSccs, int cachedSccs, long elapsedUs) {
    return "{\"status\":\"" + escape(status) + "\",\"result\":\"" + escape(result)
        + "\",\"compiledSccs\":" + compiledSccs + ",\"cachedSccs\":" + cachedSccs
        + ",\"elapsedUs\":" + elapsedUs + "}";
  }

  static String escape(String s) {
    // No String.format per control character: one manual hex digit pass
    // renders identical output (See Note [B3 CAS Hash Inline Budget]).
    StringBuilder sb = new StringBuilder(s.length());
    for (int i = 0; i < s.length(); i++) {
      char c = s.charAt(i);
      switch (c) {
        case '"' -> sb.append("\\\"");
        case '\\' -> sb.append("\\\\");
        case '\n' -> sb.append("\\n");
        case '\r' -> sb.append("\\r");
        case '\t' -> sb.append("\\t");
        default -> {
          if (c < 0x20) {
            sb.append("\\u00");
            sb.append(Character.forDigit((c >>> 4) & 0xF, 16));
            sb.append(Character.forDigit(c & 0xF, 16));
          } else {
            sb.append(c);
          }
        }
      }
    }
    return sb.toString();
  }
}
