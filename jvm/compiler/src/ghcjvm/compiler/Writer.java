// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.OptFacts;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.StringItem;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 28B deliverable 1: lossless {@code Jstg.Doc -> JSON} serializer.
 *
 * <p>Emits the canonical document {@link Reader} accepts (exact top-level
 * key set, code-point-sorted keys everywhere via {@link Json#render}),
 * preserving every field {@link Reader} reads so the round-trip is exact:
 *
 * <pre>
 * Reader.read(Json.parse(Writer.write(doc))).equals(doc)
 * Writer.write(Reader.read(Json.parse(Writer.write(doc)))).equals(Writer.write(doc))
 * </pre>
 *
 * <p>The model carries no wire envelope (version, profile, producer,
 * opt flags): the writer re-emits the filed intake version when the
 * document passed through {@link Reader} (see
 * {@link ImportDirectLowering#docVersion}), defaulting to
 * {@link Abi#JSTG_ABI}, and forces {@code 2.3-draft} when per-binder
 * {@link OptFacts} are filed. Envelope defaults are stable, so re-reads
 * re-emit byte-identically (the second invariant above).
 */
public final class Writer {
  private Writer() {}

  /*
   * Note [B3 Hoisted Writer Singletons]
   *
   * <p>The hex formatter and the sorted-key lists below replace two
   * per-document costs: a fresh {@code HexFormat} instance per string
   * literal, and a {@code TreeMap} copy (one node per entry) per sorted
   * table. The sorted-key lists keep the exact code-point-sorted order the
   * canonical document requires (see {@link Json#render}), so emission is
   * byte-identical; only the temporary container changes.
   */
  /** Shared hex formatter for string literal bytes. */
  private static final HexFormat HEX = HexFormat.of();

  /** ABI version text without the {@code jstg-} prefix (hoisted: one copy per JVM, not per document). */
  private static final String ABI_VERSION = Abi.JSTG_ABI.substring("jstg-".length());

  /** Canonical JSON text of the document. */
  public static String write(Doc doc) {
    return Json.render(toJsonValue(doc));
  }

  /** Appends the canonical JSON text of the document to {@code out}. */
  public static void writeTo(Doc doc, Appendable out) {
    try {
      out.append(write(doc));
    } catch (IOException e) {
      throw new UncheckedIOException(e);
    }
  }

  /**
   * The document as canonical-JSON values ({@link String}, {@link Integer},
   * {@link Boolean}, {@code List<Object>}, {@code Map<String, Object>})
   * ready for {@link Json#render} or a pipe filter.
   */
  public static Map<String, Object> toJsonValue(Doc doc) {
    if (doc == null) {
      throw new IllegalArgumentException("doc is null");
    }
    String version = versionOf(doc);
    Map<String, Object> top = new LinkedHashMap<>();
    List<Object> bindings = new ArrayList<>(doc.bindings().size());
    for (Item item : doc.bindings()) {
      bindings.add(item(item, version, doc));
    }
    top.put("bindings", bindings);
    List<Object> constructors = new ArrayList<>(doc.constructors().size());
    for (String key : sortedKeys(doc.constructors())) {
      constructors.add(constructor(doc.constructors().get(key)));
    }
    top.put("constructors", constructors);
    List<Object> externals = new ArrayList<>(doc.externals().size());
    for (String key : sortedKeys(doc.externals())) {
      externals.add(external(doc.externals().get(key)));
    }
    top.put("externals", externals);
    top.put("format", "jstg");
    top.put("interface", iface(doc.iface()));
    Map<String, Object> module = new LinkedHashMap<>();
    module.put("name", doc.module());
    module.put("unit", doc.unit());
    top.put("module", module);
    top.put("opt", "-O1");
    top.put("opt_flags", List.of());
    Map<String, Object> producer = new LinkedHashMap<>();
    producer.put("frontend", "ghc-jvm-frontend");
    producer.put("ghc", "9.14");
    top.put("producer", producer);
    Map<String, Object> profile = new LinkedHashMap<>();
    profile.put("jstg_abi", "jstg-" + version);
    profile.put("machine_model", "jvm64");
    profile.put("profile_id", "stable-ghc-9.14");
    profile.put("source_profile", "stable-ghc-9.14");
    profile.put("word_bits", 64);
    top.put("profile", profile);
    top.put("requires", new ArrayList<>(doc.requires()));
    List<Object> tycons = new ArrayList<>(doc.tycons().size());
    for (String key : sortedKeys(doc.tycons())) {
      tycons.add(tycon(doc.tycons().get(key)));
    }
    top.put("tycons", tycons);
    top.put("version", version);
    return top;
  }


  /** B3: code-point-sorted keys without a {@code TreeMap} copy (see Note [B3 Hoisted Writer Singletons]). */
  private static List<String> sortedKeys(Map<String, ?> table) {
    List<String> keys = new ArrayList<>(table.keySet());
    keys.sort(null);
    return keys;
  }

  static String versionOf(Doc doc) {
    String filed = ImportDirectLowering.docVersion(doc);
    // B3: hoisted ABI version text (was one substring copy per document).
    String version = filed != null ? filed : ABI_VERSION;
    if (hasFacts(doc) && !"2.3-draft".equals(version)) {
      version = "2.3-draft";
    }
    return version;
  }

  private static boolean hasFacts(Doc doc) {
    return ImportDirectLowering.hasAnyOptFacts(doc);
  }

  private static Map<String, Object> iface(Interface iface) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("hash", iface.hash());
    List<Object> imports = new ArrayList<>(iface.imports().size());
    for (String name : sortedKeys(iface.imports())) {
      Map<String, Object> e = new LinkedHashMap<>();
      e.put("hash", iface.imports().get(name));
      e.put("module", name);
      imports.add(e);
    }
    m.put("imports", imports);
    return m;
  }

  private static Map<String, Object> tycon(TyConEntry t) {
    Map<String, Object> m = new LinkedHashMap<>();
    List<Object> cons = new ArrayList<>(t.constructors().size());
    for (int i = 0; i < t.constructors().size(); i++) {
      Map<String, Object> e = new LinkedHashMap<>();
      e.put("id", ident(t.constructors().get(i)));
      e.put("tag", t.tags().get(i));
      cons.add(e);
    }
    m.put("constructors", cons);
    m.put("id", ident(t.id()));
    return m;
  }

  private static Map<String, Object> constructor(Constructor c) {
    Map<String, Object> m = new LinkedHashMap<>();
    if (c.fieldReps() != null) {
      m.put("field_reps", reps(c.fieldReps()));
    }
    m.put("id", ident(c.id()));
    m.put("rep_arity", c.repArity());
    m.put("tag", c.tag());
    m.put("tycon", ident(c.tycon()));
    if (c.unboxed() != null) {
      m.put("unboxed", c.unboxed());
    }
    return m;
  }

  private static Map<String, Object> external(External e) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("arity", e.arity());
    if (e.deadEnd()) {
      m.put("dead_end", Boolean.TRUE);
    }
    m.put("details", e.details());
    m.put("id", ident(e.id()));
    m.put("lf", e.lf());
    if (e.reps() != null) {
      m.put("reps", reps(e.reps()));
    }
    return m;
  }

  private static Map<String, Object> item(Item item, String version, Doc doc) {
    if (item instanceof BindGroup g) {
      Map<String, Object> m = new LinkedHashMap<>();
      List<Object> binds = new ArrayList<>(g.binds().size());
      for (Bind b : g.binds()) {
        binds.add(bind(b, version, doc));
      }
      m.put("binds", binds);
      m.put("kind", "bind");
      m.put("rec", g.rec());
      return m;
    }
    if (item instanceof StringItem s) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("binder", binder(s.binder()));
      m.put("bytes", HEX.formatHex(s.bytes()));
      m.put("kind", "string");
      return m;
    }
    throw new IllegalArgumentException("unknown item " + item);
  }

  /**
   * One {@code binds[]} entry. {@link Reader} files 2.3-draft facts on
   * every {@code binds[]} entry, including nested {@code let} groups, so
   * facts are emitted at every level to keep re-emission byte-identical.
   */
  private static Map<String, Object> bind(Bind b, String version, Doc doc) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("binder", binder(b.binder()));
    OptFacts facts = "2.3-draft".equals(version) ? ImportDirectLowering.optFactsFor(doc, b) : null;
    if (facts != null && facts.cpr() != null) {
      m.put("cpr", facts.cpr());
    }
    if (facts != null && facts.oneShot() != null) {
      m.put("one_shot", new ArrayList<>(facts.oneShot()));
    }
    m.put("rhs", rhs(b.rhs(), version, doc));
    if (facts != null && facts.strictness() != null) {
      m.put("strictness", new ArrayList<>(facts.strictness()));
    }
    if (facts != null && facts.tagSig() != null) {
      m.put("tag_sig", facts.tagSig());
    }
    return m;
  }

  /** Identity object; mirrors {@link Reader#ident} field-for-field. */
  static Map<String, Object> ident(Ident id) {
    if (id == null) {
      throw new IllegalArgumentException("ident is null");
    }
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", id.entity());
    if (id.module() != null) {
      m.put("module", id.module());
    }
    m.put("name", id.name());
    m.put("ns", id.ns());
    if (id.ord() >= 0) {
      m.put("ord", id.ord());
    }
    if (id.parent() != null) {
      m.put("parent", id.parent());
    }
    if (id.unit() != null) {
      m.put("unit", id.unit());
    }
    return m;
  }

  private static List<Object> reps(List<Rep> reps) {
    List<Object> out = new ArrayList<>(reps.size());
    for (Rep r : reps) {
      out.add(rep(r));
    }
    return out;
  }

  /*
   * Note [B3 Hoisted Rep Names]
   *
   * <p>Every binder, literal, and signature rep used to re-derive its
   * lowercase name with {@code kind().name().toLowerCase(ROOT)}: an
   * enum-name copy plus a lowercased copy per rep occurrence in every
   * emitted document. The lowercase spellings are fixed per {@code
   * Rep.Kind}, so they are derived once per JVM lifetime and shared by
   * every emission. Rendered bytes are unchanged (no workload-name,
   * symbol, or constant special-casing: every rep takes the same
   * table); only the per-occurrence copies are gone.
   */

  /** Lowercase {@code Rep.Kind} spellings by ordinal (see Note [B3 Hoisted Rep Names]). */
  private static final String[] KIND_LOWER = lowerKindNames();

  private static String[] lowerKindNames() {
    Rep.Kind[] kinds = Rep.Kind.values();
    String[] names = new String[kinds.length];
    for (int i = 0; i < kinds.length; i++) {
      names[i] = kinds[i].name().toLowerCase(java.util.Locale.ROOT);
    }
    return names;
  }

  static String rep(Rep r) {
    if (r.kind() == Rep.Kind.VEC) {
      return "vec:" + r.vecCount() + ":" + r.vecElement();
    }
    return KIND_LOWER[r.kind().ordinal()];
  }

  private static Map<String, Object> binder(Binder b) {
    Map<String, Object> m = new LinkedHashMap<>();
    if (b.exported()) {
      m.put("exported", Boolean.TRUE);
    }
    m.put("id", ident(b.id()));
    m.put("reps", reps(b.reps()));
    return m;
  }

  private static Map<String, Object> rhs(Rhs rhs, String version, Doc doc) {
    if (rhs instanceof Closure c) {
      Map<String, Object> m = new LinkedHashMap<>();
      List<Object> args = new ArrayList<>(c.args().size());
      for (Binder a : c.args()) {
        args.add(binder(a));
      }
      m.put("args", args);
      m.put("body", expr(c.body(), version, doc));
      m.put("ccs", c.ccs());
      if (c.deadEnd()) {
        m.put("dead_end", Boolean.TRUE);
      }
      List<Object> free = new ArrayList<>(c.free().size());
      for (Ident f : c.free()) {
        free.add(ident(f));
      }
      m.put("free", free);
      m.put("kind", "closure");
      if (c.typeReps() != null) {
        m.put("type_reps", reps(c.typeReps()));
      }
      m.put("update", c.update());
      return m;
    }
    if (rhs instanceof ConRhs c) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("args", args(c.args()));
      m.put("ccs", c.ccs());
      m.put("con", ident(c.con()));
      m.put("kind", "con");
      if (!c.ticks().isEmpty()) {
        m.put("ticks", new ArrayList<>(c.ticks()));
      }
      return m;
    }
    throw new IllegalArgumentException("unknown rhs " + rhs);
  }

  private static List<Object> args(List<Arg> args) {
    List<Object> out = new ArrayList<>(args.size());
    for (Arg a : args) {
      Map<String, Object> m = new LinkedHashMap<>();
      if (a instanceof VarArg v) {
        m.put("var", ident(v.id()));
      } else if (a instanceof LitArg l) {
        m.put("lit", lit(l.lit()));
      } else {
        throw new IllegalArgumentException("unknown arg " + a);
      }
      out.add(m);
    }
    return out;
  }

  static Map<String, Object> lit(Lit l) {
    Map<String, Object> m = new LinkedHashMap<>();
    switch (l.kind()) {
      case "number" -> {
        m.put("l", "number");
        m.put("type", l.type());
        m.put("value", l.value());
      }
      case "char" -> {
        m.put("l", "char");
        m.put("value", l.value());
      }
      case "float", "double" -> {
        m.put("bits", l.bits());
        m.put("l", l.kind());
      }
      case "string" -> {
        m.put("bytes", HEX.formatHex(l.bytes()));
        m.put("l", "string");
      }
      case "null-addr" -> m.put("l", "null-addr");
      case "rubbish" -> {
        m.put("l", "rubbish");
        m.put("reps", reps(l.rubbishReps()));
      }
      case "label" -> {
        m.put("l", "label");
        m.put("name", l.labelName());
        m.put("what", l.labelWhat());
      }
      default -> throw new IllegalArgumentException("unknown literal kind " + l.kind());
    }
    return m;
  }

  private static Map<String, Object> op(Op op) {
    Map<String, Object> m = new LinkedHashMap<>();
    switch (op.k()) {
      case "primop" -> {
        m.put("k", "primop");
        m.put("name", op.name());
      }
      case "primcall" -> {
        m.put("k", "primcall");
        m.put("label", op.name());
        m.put("unit", op.unit());
      }
      case "foreign" -> {
        if ("<dynamic>".equals(op.name())) {
          m.put("conv", op.conv());
          m.put("k", "foreign");
          m.put("safety", op.safety());
          m.put("target", op.target());
        } else {
          m.put("conv", op.conv());
          m.put("is_function", op.isFunction());
          m.put("k", "foreign");
          m.put("label", op.name());
          m.put("safety", op.safety());
          m.put("target", op.target());
        }
      }
      default -> throw new IllegalArgumentException("unknown op kind " + op.k());
    }
    return m;
  }

  static Map<String, Object> expr(Expr e, String version, Doc doc) {
    if (e instanceof App a) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("args", args(a.args()));
      m.put("e", "app");
      m.put("fun", ident(a.fun()));
      return m;
    }
    if (e instanceof LitE l) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("e", "lit");
      m.put("lit", lit(l.lit()));
      return m;
    }
    if (e instanceof ConE c) {
      Map<String, Object> m = new LinkedHashMap<>();
      List<Object> argReps = new ArrayList<>(c.argReps().size());
      for (List<Rep> rs : c.argReps()) {
        argReps.add(reps(rs));
      }
      m.put("arg_reps", argReps);
      m.put("args", args(c.args()));
      m.put("con", ident(c.con()));
      m.put("e", "con");
      return m;
    }
    if (e instanceof OpE o) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("args", args(o.args()));
      m.put("e", "op");
      m.put("op", op(o.op()));
      m.put("result_reps", reps(o.resultReps()));
      if (o.resultTycon() != null) {
        m.put("result_tycon", ident(o.resultTycon()));
      }
      return m;
    }
    if (e instanceof CaseE c) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("alt_type", altType(c.altType()));
      List<Object> alts = new ArrayList<>(c.alts().size());
      for (Alt a : c.alts()) {
        alts.add(alt(a, version, doc));
      }
      m.put("alts", alts);
      m.put("binder", binder(c.binder()));
      m.put("e", "case");
      m.put("scrut", expr(c.scrut(), version, doc));
      return m;
    }
    if (e instanceof LetE l) {
      Map<String, Object> m = new LinkedHashMap<>();
      List<Object> binds = new ArrayList<>(l.binds().size());
      for (Bind b : l.binds()) {
        binds.add(bind(b, version, doc));
      }
      m.put("binds", binds);
      m.put("body", expr(l.body(), version, doc));
      m.put("e", l.noEscape() ? "let-no-escape" : "let");
      m.put("rec", l.rec());
      return m;
    }
    if (e instanceof TickE t) {
      Map<String, Object> m = new LinkedHashMap<>();
      m.put("body", expr(t.body(), version, doc));
      m.put("e", "tick");
      m.put("tick", t.tick());
      return m;
    }
    throw new IllegalArgumentException("unknown expr " + e);
  }

  private static Map<String, Object> altType(AltType t) {
    Map<String, Object> m = new LinkedHashMap<>();
    switch (t.t()) {
      case "poly" -> m.put("t", "poly");
      case "multi" -> {
        m.put("arity", t.arity());
        m.put("t", "multi");
      }
      case "alg" -> {
        m.put("t", "alg");
        m.put("tycon", ident(t.tycon()));
      }
      case "prim" -> {
        m.put("rep", rep(t.rep()));
        m.put("t", "prim");
      }
      default -> throw new IllegalArgumentException("unknown alt type " + t.t());
    }
    return m;
  }

  private static Map<String, Object> alt(Alt a, String version, Doc doc) {
    Map<String, Object> m = new LinkedHashMap<>();
    List<Object> binders = new ArrayList<>(a.binders().size());
    for (Binder b : a.binders()) {
      binders.add(binder(b));
    }
    m.put("binders", binders);
    Map<String, Object> con = new LinkedHashMap<>();
    switch (a.c()) {
      case "default" -> con.put("c", "default");
      case "data" -> {
        con.put("c", "data");
        con.put("con", ident(a.con()));
      }
      case "lit" -> {
        con.put("c", "lit");
        con.put("lit", lit(a.lit()));
      }
      default -> throw new IllegalArgumentException("unknown alt con " + a.c());
    }
    m.put("con", con);
    m.put("rhs", expr(a.rhs(), version, doc));
    return m;
  }
}
