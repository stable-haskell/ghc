// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static ghcjvm.rts.Json.arr;
import static ghcjvm.rts.Json.bool;
import static ghcjvm.rts.Json.get;
import static ghcjvm.rts.Json.num;
import static ghcjvm.rts.Json.obj;
import static ghcjvm.rts.Json.str;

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
import ghcjvm.rts.Json;
import ghcjvm.rts.Json.Refused;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Builds the {@link Jstg} model from a canonical JSON document.
 *
 * <p>The validator in {@code jstg2/} is the independent judge of a document;
 * the driver runs it first. This reader still refuses every shape it does not
 * understand, so the compiler never proceeds on a guess. Spec-carried fields
 * this compiler does not code-generate yet are read into the model and refused
 * per binding by {@link Admission} (FE-2, ADR 0012 §8). Unknown {@code requires}
 * names are document-malformed ({@code V2.4}); known-but-unsupported names are
 * carried for admission (FE-3). Non-empty {@code arg_reps} is refused ({@code
 * V6.2}, FE-5).
 */
public final class Reader {
  private Reader() {}

  private static final Set<String> TOP_KEYS =
      Set.of("bindings", "constructors", "externals", "format", "interface", "module", "opt", "opt_flags", "producer", "profile", "requires", "tycons", "version");

  private static final Set<String> PROFILE_KEYS = Set.of("jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits");

  /**
   * F1 (Goal 0024): the fixed supported target/source profile pair. Both
   * {@code profile_id} and {@code source_profile} must equal this; unknown
   * names refuse under V2.6 before any call/label admission. Source of truth
   * is {@code profiles/initial-profile.json}; the producer emits these IDs
   * from {@code frontend/src/GhcJvm/Frontend/Export.hs}. A future enabled
   * target variant needs a distinguishable versioned profile and admission
   * contract, not a silent second value here.
   */
  private static final String SUPPORTED_PROFILE = "stable-ghc-9.14";

  private static final Set<String> TICK_KINDS = Set.of("prof", "hpc", "breakpoint", "source");
  private static final Set<String> CONV = Set.of("ccall", "capi", "stdcall", "prim", "javascript");
  private static final Set<String> SAFETY = Set.of("safe", "interruptible", "unsafe");
  private static final Set<String> LABEL_WHAT = Set.of("function", "data");
  private static final Set<String> VEC_ELEMENTS =
      Set.of("int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64", "float", "double");

  private static final Pattern VEC =
      Pattern.compile("^vec:(0|[1-9][0-9]*):(int8|int16|int32|int64|word8|word16|word32|word64|float|double)$");

  /** B3: hoisted hash-literal shape (was `String.matches`, which recompiles per call). */
  private static final Pattern HASH32 = Pattern.compile("[0-9a-f]{32}");

  /** B3: shared hex codec (HexFormat is immutable and thread-safe; `of()` allocated per call). */
  private static final HexFormat HEX = HexFormat.of();

  /*
   * Note [B3 Intake Scalar Hoisting]
   *
   * <p>Document intake derives a few scalars once per document that the
   * old spelling re-derived per node or per call: the ABI version text
   * (a {@code substring} copy per document plus one per emitted
   * document in {@link Writer}) and the import-hash and fact maps (grown
   * through resizing copies from the default capacity). The hoisted
   * version literal and the pre-sized maps below keep every refusal,
   * key, and filed fact byte-identical; only the temporary copies are
   * gone. No workload-name, symbol, or constant special-casing: every
   * document takes the same path.
   */

  /** ABI version text without the {@code jstg-} prefix (see Note [B3 Intake Scalar Hoisting]). */
  private static final String ABI_VERSION = ghcjvm.rts.Abi.JSTG_ABI.substring("jstg-".length());

  // B3: hoisted exact/allowed key sets. exactKeys/allowedKeys only read them
  // (Set.equals/contains), so sharing one immutable instance per shape is
  // behavior-identical and removes one object per validated node.
  private static final Set<String> IFACE_KEYS = Set.of("hash", "imports");
  private static final Set<String> IFACE_IMPORT_KEYS = Set.of("hash", "module");
  private static final Set<String> BIND_KEYS = Set.of("binder", "rhs", "tag_sig", "one_shot", "strictness", "cpr");
  private static final Set<String> CLOSURE_RHS_KEYS =
      Set.of("args", "body", "ccs", "dead_end", "free", "kind", "type_reps", "update");
  private static final Set<String> CON_RHS_KEYS = Set.of("args", "ccs", "con", "kind", "ticks");
  private static final Set<String> ARG_VAR_KEYS = Set.of("var");
  private static final Set<String> ARG_LIT_KEYS = Set.of("lit");
  private static final Set<String> LIT_NUMBER_KEYS = Set.of("l", "type", "value");
  private static final Set<String> LIT_CHAR_KEYS = Set.of("l", "value");
  private static final Set<String> LIT_BITS_KEYS = Set.of("bits", "l");
  private static final Set<String> LIT_BYTES_KEYS = Set.of("bytes", "l");
  private static final Set<String> LIT_REPS_KEYS = Set.of("l", "reps");
  private static final Set<String> LIT_LABEL_KEYS = Set.of("l", "name", "what");
  private static final Set<String> APP_KEYS = Set.of("args", "e", "fun");
  private static final Set<String> LIT_EXPR_KEYS = Set.of("e", "lit");
  private static final Set<String> CON_EXPR_KEYS = Set.of("arg_reps", "args", "con", "e");
  private static final Set<String> OP_EXPR_KEYS = Set.of("args", "e", "op", "result_reps", "result_tycon");
  private static final Set<String> PRIMCALL_KEYS = Set.of("k", "label", "unit");
  private static final Set<String> CASE_KEYS = Set.of("alt_type", "alts", "binder", "e", "scrut");
  private static final Set<String> ALT_POLY_KEYS = Set.of("t");
  private static final Set<String> ALT_MULTI_KEYS = Set.of("arity", "t");
  private static final Set<String> ALT_ALG_KEYS = Set.of("t", "tycon");
  private static final Set<String> ALT_PRIM_KEYS = Set.of("rep", "t");
  private static final Set<String> ALT_DEFAULT_KEYS = Set.of("c");
  private static final Set<String> ALT_DATA_KEYS = Set.of("c", "con");
  private static final Set<String> ALT_LIT_KEYS = Set.of("c", "lit");
  private static final Set<String> LET_KEYS = Set.of("binds", "body", "e", "rec");
  private static final Set<String> TICK_EXPR_KEYS = Set.of("body", "e", "tick");
  private static final Set<String> FOREIGN_DYNAMIC_KEYS = Set.of("conv", "k", "safety", "target");
  private static final Set<String> FOREIGN_STATIC_KEYS =
      Set.of("conv", "is_function", "k", "label", "safety", "target");

  public static Doc read(byte[] bytes) throws Refused {
    Map<String, Object> top = obj(Json.parse(bytes), "document");
    exactKeys(top, TOP_KEYS, "document");
    if (!"jstg".equals(get(top, "format", "document"))) {
      throw new Refused("V1.2: format is not \"jstg\"");
    }
    // Revision 2 (ADR 0017 D7): the producer writes Abi.JSTG_ABI; the reader
    // also accepts pre-Revision-2 2.0-draft. V6.6 is enforced on both.
    // Revision 3 (SHOW-A1-SDR): the reader also accepts 2.2-draft, and keeps
    // 2.1-draft explicitly so the set stays {2.0, 2.1, 2.2} when Abi.JSTG_ABI
    // moves to jstg-2.2-draft with the exporter slice.
    // Revision 4 (W17-1): the reader also accepts 2.3-draft explicitly.
    // Abi.JSTG_ABI stays pinned (CompilerAbiCheck pins jstg-2.2-draft on
    // pre-2.3 fixtures), so the new version is a literal, not the ABI.
    String version = str(get(top, "version", "document"), "version");
    // B3: hoisted ABI version text (see Note [B3 Intake Scalar Hoisting]).
    String abiVersion = ABI_VERSION;
    if (!"2.0-draft".equals(version)
        && !"2.1-draft".equals(version)
        && !"2.2-draft".equals(version)
        && !"2.3-draft".equals(version)
        && !abiVersion.equals(version)) {
      throw new Refused("V1.2: unsupported version " + version);
    }
    Map<String, Object> profile = obj(get(top, "profile", "document"), "profile");
    exactKeys(profile, PROFILE_KEYS, "profile");
    if (!("jstg-" + version).equals(get(profile, "jstg_abi", "profile"))
        || !"jvm64".equals(get(profile, "machine_model", "profile"))
        || num(get(profile, "word_bits", "profile"), "word_bits") != 64) {
      throw new Refused("V2.6: this compiler was not built for profile " + Json.render(profile));
    }
    // F1: the identifiers are values, not decoration. Wrong JSON types refuse
    // with the typed str diagnostic; unknown names refuse under V2.6.
    String profileId = str(get(profile, "profile_id", "profile"), "profile_id");
    String sourceProfile = str(get(profile, "source_profile", "profile"), "source_profile");
    if (!SUPPORTED_PROFILE.equals(profileId) || !SUPPORTED_PROFILE.equals(sourceProfile)) {
      throw new Refused("V2.6: this compiler was not built for profile " + Json.render(profile));
    }
    Map<String, Object> module = obj(get(top, "module", "document"), "module");
    Map<String, Object> ifaceObj = obj(get(top, "interface", "document"), "interface");
    exactKeys(ifaceObj, IFACE_KEYS, "interface");
    List<Object> rawImports = arr(get(ifaceObj, "imports", "interface"), "interface imports");
    // B3: pre-sized from the imports below (see Note [B3 Intake Scalar Hoisting]).
    Map<String, String> importHashes = new LinkedHashMap<>(rawImports.size() * 2 + 1);
    String lastImport = "";
    for (Object o : rawImports) {
      Map<String, Object> m = obj(o, "interface import");
      exactKeys(m, IFACE_IMPORT_KEYS, "interface import");
      String importName = str(get(m, "module", "interface import"), "module");
      if (!importHashes.isEmpty() && importName.compareTo(lastImport) <= 0) {
        throw new Refused(importName.equals(lastImport)
            ? "V2.7: interface imports a module twice"
            : "V2.7: interface imports are not sorted by module");
      }
      lastImport = importName;
      importHashes.put(importName, hash(get(m, "hash", "interface import")));
    }
    Interface iface = new Interface(hash(get(ifaceObj, "hash", "interface")), Map.copyOf(importHashes));
    List<Object> rawRequires = arr(get(top, "requires", "document"), "requires");
    List<String> requires = new ArrayList<>(rawRequires.size());
    for (Object o : rawRequires) {
      String feature = str(o, "requires");
      if (!Features.isKnown(feature)) {
        throw new Refused("V2.4: feature " + feature + " is not one of " + Features.KNOWN_LIST);
      }
      requires.add(feature);
    }
    List<Object> rawItems = arr(get(top, "bindings", "document"), "bindings");
    List<Item> items = new ArrayList<>(rawItems.size());
    // W17-1: per-binding 2.3-draft optimization facts, filed both by binder
    // key (unambiguous keys) and by Bind identity (every filed Bind, so
    // sibling closures reusing a local binder key never cross-contaminate).
    // Registered with the compiled document (see ImportDirectLowering) so
    // Admission and Codegen can consume them without changing the Doc model.
    // B3: pre-sized from the bindings below (see Note [B3 Intake Scalar Hoisting]).
    FactsSink sink = new FactsSink(rawItems.size());
    for (Object o : rawItems) {
      items.add(item(obj(o, "binding item"), version, sink));
    }
    List<Object> rawCons = arr(get(top, "constructors", "document"), "constructors");
    // B3: pre-sized from the rows below (see Note [B3 Intake Scalar Hoisting]).
    Map<String, Constructor> cons = new LinkedHashMap<>(rawCons.size() * 2 + 1);
    for (Object o : rawCons) {
      Constructor c = constructor(obj(o, "constructor"));
      cons.put(c.id().key(), c);
    }
    List<Object> rawTycons = arr(get(top, "tycons", "document"), "tycons");
    // B3: pre-sized from the rows below (see Note [B3 Intake Scalar Hoisting]).
    Map<String, TyConEntry> tycons = new LinkedHashMap<>(rawTycons.size() * 2 + 1);
    for (Object o : rawTycons) {
      Map<String, Object> m = obj(o, "tycon");
      List<Object> rawTyconCtors = arr(get(m, "constructors", "tycon"), "tycon constructors");
      List<Ident> ids = new ArrayList<>(rawTyconCtors.size());
      List<Integer> tags = new ArrayList<>(rawTyconCtors.size());
      for (Object e : rawTyconCtors) {
        Map<String, Object> em = obj(e, "tycon constructor");
        ids.add(ident(get(em, "id", "tycon constructor")));
        tags.add(num(get(em, "tag", "tycon constructor"), "tag"));
      }
      Ident id = ident(get(m, "id", "tycon"));
      tycons.put(id.key(), new TyConEntry(id, List.copyOf(ids), List.copyOf(tags)));
    }
    List<Object> rawExternals = arr(get(top, "externals", "document"), "externals");
    // B3: pre-sized from the rows below (see Note [B3 Intake Scalar Hoisting]).
    Map<String, External> externals = new LinkedHashMap<>(rawExternals.size() * 2 + 1);
    for (Object o : rawExternals) {
      Map<String, Object> m = obj(o, "external");
      Ident id = ident(get(m, "id", "external"));
      List<Rep> reps = m.containsKey("reps") ? reps(m.get("reps")) : null;
      boolean deadEnd = deadEnd(m, version, "V9.4", "external");
      externals.put(id.key(), new External(id, num(get(m, "arity", "external"), "arity"), str(get(m, "lf", "external"), "lf"), str(get(m, "details", "external"), "details"), reps, deadEnd));
    }
    Doc out =
        new Doc(
            str(get(module, "unit", "module"), "unit"),
            str(get(module, "name", "module"), "name"),
            List.copyOf(requires),
            List.copyOf(items),
            Map.copyOf(cons),
            Map.copyOf(tycons),
            Map.copyOf(externals),
            iface);
    ImportDirectLowering.registerDoc(out, version, sink.keyFacts, sink.bindFacts);
    return out;
  }

  /**
   * Per-binding 2.3-draft facts intake threaded through {@link #item},
   * {@link #binds}, {@link #rhs} and {@link #expr}. Local binder ordinals
   * reset per top-level closure, so equal keys across sibling closures name
   * distinct binders: every filed {@code Bind} lands in {@link #bindFacts}
   * by identity, while {@link #keyFacts} keeps only keys filed exactly once
   * (collided keys are removed, never overwritten).
   */
  private static final class FactsSink {
    final Map<String, OptFacts> keyFacts;
    final IdentityHashMap<Bind, OptFacts> bindFacts;
    final Set<String> seenBindKeys;
    final Set<String> collidedBindKeys;

    /** Pre-sized from the binding count (see Note [B3 Intake Scalar Hoisting]). */
    FactsSink(int binds) {
      keyFacts = new LinkedHashMap<>(binds * 2 + 1);
      bindFacts = new IdentityHashMap<>(binds * 2 + 1);
      seenBindKeys = new HashSet<>(binds * 2 + 1);
      collidedBindKeys = new HashSet<>();
    }
  }

  private static String hash(Object o) throws Refused {
    String s = str(o, "hash");
    if (!HASH32.matcher(s).matches()) {
      throw new Refused("V2.7: a hash is 32 lowercase hexadecimal digits");
    }
    return s;
  }

  /** Strict V5.1/V7.2 bytes: empty is valid, with no case or whitespace normalization. */
  private static byte[] stringBytes(Object o, String field) throws Refused {
    String hex = str(o, field);
    String why = field + " must be even-length lowercase hexadecimal";
    if ((hex.length() & 1) != 0) {
      throw new Refused(why);
    }
    // Check every character, including a final LF accepted by some schema regexes.
    for (int i = 0; i < hex.length(); i++) {
      char digit = hex.charAt(i);
      if (!((digit >= '0' && digit <= '9') || (digit >= 'a' && digit <= 'f'))) {
        throw new Refused(why);
      }
    }
    try {
      return HEX.parseHex(hex);
    } catch (IllegalArgumentException e) {
      throw new Refused(why);
    }
  }

  private static void exactKeys(Map<String, Object> m, Set<String> keys, String what) throws Refused {
    if (!m.keySet().equals(keys)) {
      throw new Refused(what + ": keys " + m.keySet() + " are not " + keys);
    }
  }

  /**
   * Refuse unexpected keys while allowing a declared optional set (jstg2
   * {@code additionalProperties: false} with optional fields). Rule id is for
   * V6.1 expr/rhs agreement with the independent validator.
   */
  private static void allowedKeys(Map<String, Object> m, Set<String> allowed, String rule, String what) throws Refused {
    for (String k : m.keySet()) {
      if (!allowed.contains(k)) {
        throw new Refused(rule + ": " + what + ": '" + k + "' was unexpected");
      }
    }
  }

  /**
   * SHOW-A1 SDA-6/V6.4'c: the optional {@code dead_end} key (Revision 3).
   * True when present (schema {@code const}; the rule owner matches the jstg2
   * shallow check), and present only on 2.2-draft documents (version gate).
   */
  private static boolean deadEnd(Map<String, Object> m, String version, String rule, String what) throws Refused {
    if (!m.containsKey("dead_end")) {
      return false;
    }
    if (!Boolean.TRUE.equals(m.get("dead_end"))) {
      throw new Refused(rule + ": dead_end is true when present on " + what);
    }
    if (!"2.2-draft".equals(version) && !"2.3-draft".equals(version)) {
      throw new Refused("V6.4: dead_end is present on version " + version + "; the key needs 2.2-draft");
    }
    return true;
  }

  static Ident ident(Object o) throws Refused {
    Map<String, Object> m = obj(o, "identity");
    String entity = str(get(m, "entity", "identity"), "entity");
    String unit = m.containsKey("unit") ? str(m.get("unit"), "unit") : null;
    String module = m.containsKey("module") ? str(m.get("module"), "module") : null;
    String parent = m.containsKey("parent") ? str(m.get("parent"), "parent") : null;
    int ord = m.containsKey("ord") ? num(m.get("ord"), "ord") : -1;
    if ((unit == null) != (module == null)) {
      throw new Refused("V3.1: identity has one of unit and module");
    }
    return new Ident(Json.render(m), entity, unit, module, str(get(m, "ns", "identity"), "ns"), str(get(m, "name", "identity"), "name"), parent, ord);
  }

  private static List<Rep> reps(Object o) throws Refused {
    List<Object> raw = arr(o, "reps");
    List<Rep> out = new ArrayList<>(raw.size());
    for (Object r : raw) {
      out.add(rep(str(r, "rep")));
    }
    return List.copyOf(out);
  }

  private static Rep rep(String s) throws Refused {
    if (s.startsWith("vec:")) {
      Matcher m = VEC.matcher(s);
      if (!m.matches()) {
        if (s.length() > 4 && s.charAt(4) == '0' && s.length() > 5 && s.charAt(5) != ':') {
          throw new Refused("V8.1: vec count has a leading zero: " + s);
        }
        int colon = s.indexOf(':', 4);
        if (colon < 0) {
          throw new Refused("V8.1: unknown representation " + s);
        }
        String el = s.substring(colon + 1);
        if (!VEC_ELEMENTS.contains(el)) {
          throw new Refused("V8.1: unknown vec element " + el);
        }
        throw new Refused("V8.1: malformed vec representation " + s);
      }
      // Spec allows an unbounded decimal count; the model stores int (FE-2).
      // Overflow must be a typed V8.1 Refused, never NumberFormatException (J9R-1).
      String countText = m.group(1);
      int count;
      try {
        if (countText.length() > 10) {
          throw new Refused("V8.1: vec count out of range: " + s);
        }
        long n = Long.parseLong(countText);
        if (n > Integer.MAX_VALUE) {
          throw new Refused("V8.1: vec count out of range: " + s);
        }
        count = (int) n;
      } catch (NumberFormatException e) {
        throw new Refused("V8.1: vec count out of range: " + s);
      }
      return Rep.vec(count, m.group(2));
    }
    return switch (s) {
      case "lifted" -> Rep.LIFTED;
      case "unlifted" -> Rep.UNLIFTED;
      case "boxed" -> Rep.BOXED;
      case "int" -> Rep.INT;
      case "int8" -> Rep.INT8;
      case "int16" -> Rep.INT16;
      case "int32" -> Rep.INT32;
      case "int64" -> Rep.INT64;
      case "word" -> Rep.WORD;
      case "word8" -> Rep.WORD8;
      case "word16" -> Rep.WORD16;
      case "word32" -> Rep.WORD32;
      case "word64" -> Rep.WORD64;
      case "addr" -> Rep.ADDR;
      case "float" -> Rep.FLOAT;
      case "double" -> Rep.DOUBLE;
      default -> throw new Refused("V8.1: unknown representation " + s);
    };
  }

  private static Binder binder(Object o) throws Refused {
    Map<String, Object> m = obj(o, "binder");
    boolean exported = m.containsKey("exported") && bool(m.get("exported"), "exported");
    return new Binder(ident(get(m, "id", "binder")), reps(get(m, "reps", "binder")), exported);
  }

  private static Item item(Map<String, Object> m, String version, FactsSink sink)
      throws Refused {
    String kind = str(get(m, "kind", "item"), "kind");
    return switch (kind) {
      case "bind" -> new BindGroup(
          bool(get(m, "rec", "bind"), "rec"), binds(get(m, "binds", "bind"), version, sink));
      case "string" -> new StringItem(binder(get(m, "binder", "string")),
          stringBytes(get(m, "bytes", "string"), "V5.1: string item bytes"));
      default -> throw new Refused("V5.1: unknown item kind " + kind);
    };
  }

  private static List<Bind> binds(Object o, String version, FactsSink sink)
      throws Refused {
    List<Object> raw = arr(o, "binds");
    List<Bind> out = new ArrayList<>(raw.size());
    for (Object b : raw) {
      Map<String, Object> m = obj(b, "bind");
      // W17-1: a binds[] entry carries exactly binder/rhs plus the optional
      // 2.3-draft facts; anything else is refused fail-closed (V-opt).
      allowedKeys(
          m,
          BIND_KEYS,
          "V-opt",
          "bind");
      Binder bd = binder(get(m, "binder", "bind"));
      Rhs r = rhs(obj(get(m, "rhs", "bind"), "rhs"), version, sink);
      Bind bindNode = new Bind(bd, r);
      out.add(bindNode);
      OptFacts facts = optFacts(m, version, r, bd.id().pretty());
      String key = bd.id().key();
      if (!sink.seenBindKeys.add(key)) {
        sink.collidedBindKeys.add(key);
        sink.keyFacts.remove(key);
      }
      if (facts != null) {
        sink.bindFacts.put(bindNode, facts);
        if (!sink.collidedBindKeys.contains(key)) {
          sink.keyFacts.put(key, facts);
        }
      }
    }
    return List.copyOf(out);
  }

  /**
   * W17-1 (Revision 4): parse the optional 2.3-draft optimization facts on
   * one binds[] entry. Null when the entry carries none. The keys are
   * refused on older documents, and every present value is validated
   * strictly: {@code tag_sig}/{@code cpr} enums, {@code one_shot} booleans
   * and {@code strictness} tokens with lengths exactly matching the closure
   * argument count (closure RHS only; {@code one_shot}/{@code strictness} on
   * a constructor RHS is refused).
   */
  private static OptFacts optFacts(Map<String, Object> m, String version, Rhs r, String what)
      throws Refused {
    boolean hasOpt =
        m.containsKey("tag_sig") || m.containsKey("one_shot") || m.containsKey("strictness")
            || m.containsKey("cpr");
    if (!hasOpt) {
      return null;
    }
    if (!"2.3-draft".equals(version)) {
      throw new Refused(
          "V-opt: optimization facts (tag_sig/one_shot/strictness/cpr) on " + what
              + " need 2.3-draft, not " + version);
    }
    String tagSig = null;
    if (m.containsKey("tag_sig")) {
      tagSig = str(get(m, "tag_sig", "bind"), "tag_sig");
      if (!ImportDirectLowering.TAG_SIGS.contains(tagSig)) {
        throw new Refused("V-opt: unknown tag_sig " + tagSig + " on " + what);
      }
    }
    String cpr = null;
    if (m.containsKey("cpr")) {
      cpr = str(get(m, "cpr", "bind"), "cpr");
      if (!"none".equals(cpr) && !"flat_con".equals(cpr)) {
        throw new Refused("V-opt: unknown cpr " + cpr + " on " + what);
      }
    }
    List<Boolean> oneShot = null;
    List<String> strictness = null;
    if (m.containsKey("one_shot") || m.containsKey("strictness")) {
      if (!(r instanceof Closure cl)) {
        throw new Refused("V-opt: one_shot/strictness on " + what + " need a closure RHS");
      }
      int nargs = cl.args().size();
      if (m.containsKey("one_shot")) {
        List<Object> raw = arr(get(m, "one_shot", "bind"), "one_shot");
        List<Boolean> flags = new ArrayList<>(raw.size());
        for (Object f : raw) {
          flags.add(bool(f, "one_shot"));
        }
        if (flags.size() != nargs) {
          throw new Refused("V-opt: one_shot has length " + flags.size() + " but " + what
              + " has " + nargs + " closure arguments");
        }
        oneShot = List.copyOf(flags);
      }
      if (m.containsKey("strictness")) {
        List<Object> raw = arr(get(m, "strictness", "bind"), "strictness");
        List<String> toks = new ArrayList<>(raw.size());
        for (Object t : raw) {
          String tok = str(t, "strictness");
          if (!"S".equals(tok) && !"L".equals(tok) && !"A".equals(tok)) {
            throw new Refused("V-opt: unknown strictness token " + tok + " on " + what);
          }
          toks.add(tok);
        }
        if (toks.size() != nargs) {
          throw new Refused("V-opt: strictness has length " + toks.size() + " but " + what
              + " has " + nargs + " closure arguments");
        }
        strictness = List.copyOf(toks);
      }
    }
    return new OptFacts(tagSig, oneShot, strictness, cpr);
  }

  private static Rhs rhs(Map<String, Object> m, String version, FactsSink sink)
      throws Refused {
    String kind = str(get(m, "kind", "rhs"), "kind");
    String ccs = str(get(m, "ccs", "rhs"), "ccs");
    return switch (kind) {
      case "closure" -> {
        allowedKeys(m, CLOSURE_RHS_KEYS, "V6.1", "closure rhs");
        List<Object> rawFree = arr(get(m, "free", "closure"), "free");
        List<Ident> free = new ArrayList<>(rawFree.size());
        for (Object f : rawFree) {
          free.add(ident(f));
        }
        List<Object> rawArgs = arr(get(m, "args", "closure"), "args");
        List<Binder> args = new ArrayList<>(rawArgs.size());
        for (Object a : rawArgs) {
          args.add(binder(a));
        }
        yield new Closure(str(get(m, "update", "closure"), "update"), ccs, List.copyOf(free), List.copyOf(args), expr(get(m, "body", "closure"), version, sink),
            m.containsKey("type_reps") ? reps(m.get("type_reps")) : null, deadEnd(m, version, "V5.3", "closure rhs"));
      }
      case "con" -> {
        allowedKeys(m, CON_RHS_KEYS, "V6.1", "con rhs");
        List<String> ticks = List.of();
        if (m.containsKey("ticks")) {
          ticks = tickKinds(get(m, "ticks", "con rhs"));
        }
        yield new ConRhs(ccs, ident(get(m, "con", "con rhs")), args(get(m, "args", "con rhs")), ticks);
      }
      default -> throw new Refused("V5.3: unknown rhs kind " + kind);
    };
  }

  private static List<String> tickKinds(Object o) throws Refused {
    List<Object> raw = arr(o, "ticks");
    if (raw.isEmpty()) {
      throw new Refused("V5.4: ticks must be non-empty");
    }
    List<String> out = new ArrayList<>(raw.size());
    for (Object t : raw) {
      String kind = str(t, "tick kind");
      if (!TICK_KINDS.contains(kind)) {
        throw new Refused("V5.4: unknown tick kind " + kind);
      }
      out.add(kind);
    }
    return List.copyOf(out);
  }

  private static List<Arg> args(Object o) throws Refused {
    List<Object> raw = arr(o, "args");
    List<Arg> out = new ArrayList<>(raw.size());
    for (Object a : raw) {
      Map<String, Object> m = obj(a, "arg");
      if (m.containsKey("var")) {
        exactKeys(m, ARG_VAR_KEYS, "arg");
        out.add(new VarArg(ident(m.get("var"))));
      } else if (m.containsKey("lit")) {
        exactKeys(m, ARG_LIT_KEYS, "arg");
        out.add(new LitArg(lit(get(m, "lit", "arg"))));
      } else {
        throw new Refused("V7.1: argument must have var or lit");
      }
    }
    return List.copyOf(out);
  }

  static Lit lit(Object o) throws Refused {
    Map<String, Object> m = obj(o, "literal");
    String l = str(get(m, "l", "literal"), "l");
    // Every kind carries its exact canonical payload: contradictory extra
    // keys (a "bits" beside a number's "type"/"value", ...) are corrupt
    // input and refuse here instead of being silently ignored downstream.
    // The null-addr arm below already enforced this precedent.
    return switch (l) {
      case "number" -> {
        exactKeys(m, LIT_NUMBER_KEYS, "V7.2 literal");
        yield new Lit(l, str(get(m, "type", "number"), "type"), str(get(m, "value", "number"), "value"), null, null, null, null, null);
      }
      case "char" -> {
        exactKeys(m, LIT_CHAR_KEYS, "V7.2 literal");
        yield new Lit(l, null, str(get(m, "value", "char"), "value"), null, null, null, null, null);
      }
      case "float", "double" -> {
        exactKeys(m, LIT_BITS_KEYS, "V7.2 literal");
        yield new Lit(l, null, null, str(get(m, "bits", l), "bits"), null, null, null, null);
      }
      case "string" -> {
        exactKeys(m, LIT_BYTES_KEYS, "V7.2 literal");
        yield new Lit(l, null, null, null,
            stringBytes(get(m, "bytes", "string"), "V7.2: string literal bytes"), null, null, null);
      }
      case "null-addr" -> {
        // Exact shape: {l:null-addr} with no extra keys ("l" presence
        // was already enforced above, so size != 1 means extras).
        if (m.size() != 1) {
          throw new Refused("null-addr literal must be exactly {l:null-addr}");
        }
        yield new Lit(l, null, null, null, null, null, null, null);
      }
      case "rubbish" -> {
        exactKeys(m, LIT_REPS_KEYS, "V7.2 literal");
        yield new Lit(l, null, null, null, null, reps(get(m, "reps", "rubbish")), null, null);
      }
      case "label" -> {
        exactKeys(m, LIT_LABEL_KEYS, "V7.2 literal");
        String what = str(get(m, "what", "label"), "what");
        if (!LABEL_WHAT.contains(what)) {
          throw new Refused("V7.2: label what must be function or data, not " + what);
        }
        yield new Lit(l, null, null, null, null, null, str(get(m, "name", "label"), "name"), what);
      }
      default -> throw new Refused("V7.2: unknown literal kind " + l);
    };
  }

  private static Expr expr(Object o, String version, FactsSink sink) throws Refused {
    Map<String, Object> m = obj(o, "expression");
    String e = str(get(m, "e", "expression"), "e");
    switch (e) {
      case "app":
        allowedKeys(m, APP_KEYS, "V6.1", "app");
        return new App(ident(get(m, "fun", "app")), args(get(m, "args", "app")));
      case "lit":
        allowedKeys(m, LIT_EXPR_KEYS, "V6.1", "lit");
        return new LitE(lit(get(m, "lit", "lit")));
      case "con": {
        allowedKeys(m, CON_EXPR_KEYS, "V6.1", "con");
        List<Object> rawArgReps = arr(get(m, "arg_reps", "con"), "arg_reps");
        if (!rawArgReps.isEmpty()) {
          throw new Refused("V6.2: arg_reps must be empty in codegen-input STG");
        }
        // B3: the only admitted shape is empty, and List.copyOf of an empty
        // list is the shared List.of() — build it directly.
        return new ConE(ident(get(m, "con", "con")), args(get(m, "args", "con")), List.of());
      }
      case "op": {
        allowedKeys(m, OP_EXPR_KEYS, "V6.1", "op");
        Map<String, Object> op = obj(get(m, "op", "op"), "op");
        String k = str(get(op, "k", "op"), "k");
        Op parsed = switch (k) {
          case "primop" -> new Op(k, str(get(op, "name", "primop"), "name"), null, null, null, null, null);
          case "primcall" -> {
            exactKeys(op, PRIMCALL_KEYS, "primcall");
            yield new Op(k, str(get(op, "label", "primcall"), "label"), str(get(op, "unit", "primcall"), "unit"), null, null, null, null);
          }
          case "foreign" -> foreignOp(op);
          default -> throw new Refused("V6.3: unknown operation kind " + k);
        };
        Ident resultTycon = m.containsKey("result_tycon") ? ident(get(m, "result_tycon", "op")) : null;
        // V6.6 (Revision 2): result_tycon is present exactly on tagToEnum#
        // sites. A missing field is never defaulted (M4); a field anywhere
        // else is refused (M3). Table agreement (M1/M5/M7) is the jstg2
        // validator's finding; Codegen fails closed if it ever arrives.
        boolean isTagToEnum = "primop".equals(parsed.k()) && "tagToEnum#".equals(parsed.name());
        if (isTagToEnum && resultTycon == null) {
          throw new Refused("V6.6: a tagToEnum# op expression carries result_tycon; a missing field is never defaulted");
        }
        if (!isTagToEnum && resultTycon != null) {
          throw new Refused("V6.6: result_tycon is present exactly on tagToEnum# op expressions");
        }
        return new OpE(parsed, args(get(m, "args", "op")), reps(get(m, "result_reps", "op")), resultTycon);
      }
      case "case": {
        allowedKeys(m, CASE_KEYS, "V6.1", "case");
        Map<String, Object> at = obj(get(m, "alt_type", "case"), "alt_type");
        String t = str(get(at, "t", "alt_type"), "t");
        AltType altType = switch (t) {
          case "poly" -> {
            exactKeys(at, ALT_POLY_KEYS, "V6.4 alt type");
            yield new AltType(t, 0, null, null);
          }
          case "multi" -> {
            exactKeys(at, ALT_MULTI_KEYS, "V6.4 alt type");
            yield new AltType(t, num(get(at, "arity", "multi"), "arity"), null, null);
          }
          case "alg" -> {
            exactKeys(at, ALT_ALG_KEYS, "V6.4 alt type");
            yield new AltType(t, 0, ident(get(at, "tycon", "alg")), null);
          }
          case "prim" -> {
            exactKeys(at, ALT_PRIM_KEYS, "V6.4 alt type");
            yield new AltType(t, 0, null, rep(str(get(at, "rep", "prim"), "rep")));
          }
          default -> throw new Refused("V6.4: unknown alt type " + t);
        };
        List<Object> rawAlts = arr(get(m, "alts", "case"), "alts");
        List<Alt> alts = new ArrayList<>(rawAlts.size());
        for (Object a : rawAlts) {
          Map<String, Object> am = obj(a, "alt");
          Map<String, Object> con = obj(get(am, "con", "alt"), "alt con");
          String c = str(get(con, "c", "alt con"), "c");
          List<Object> rawBinders = arr(get(am, "binders", "alt"), "binders");
          List<Binder> bs = new ArrayList<>(rawBinders.size());
          for (Object b : rawBinders) {
            bs.add(binder(b));
          }
          Expr rhs = expr(get(am, "rhs", "alt"), version, sink);
          // Fail closed on an unknown alternative tag: any string other
          // than default/data/lit is corrupt input (an Alt with null
          // payloads would silently miscompile downstream).
          alts.add(switch (c) {
            case "default" -> {
              exactKeys(con, ALT_DEFAULT_KEYS, "V6.4 alt con");
              yield new Alt(c, null, null, List.copyOf(bs), rhs);
            }
            case "data" -> {
              exactKeys(con, ALT_DATA_KEYS, "V6.4 alt con");
              yield new Alt(c, ident(get(con, "con", "data alt")), null, List.copyOf(bs), rhs);
            }
            case "lit" -> {
              exactKeys(con, ALT_LIT_KEYS, "V6.4 alt con");
              yield new Alt(c, null, lit(get(con, "lit", "lit alt")), List.copyOf(bs), rhs);
            }
            default -> throw new Refused("V6.4: unknown alt con " + c);
          });
        }
        // SHOW-A1 V6.4'c: the empty-alts shape needs 2.2-draft.
        // (Replaces the SAC-1 blanket refusal: 2.0/2.1 still refuse here.)
        // W17-1: 2.3-draft keeps the Revision 3 shape.
        if (alts.isEmpty() && !"2.2-draft".equals(version) && !"2.3-draft".equals(version)) {
          throw new Refused("V6.4: alts is empty on version " + version + "; the empty-alts shape needs 2.2-draft");
        }
        return new CaseE(expr(get(m, "scrut", "case"), version, sink), binder(get(m, "binder", "case")), altType, List.copyOf(alts));
      }
      case "let":
      case "let-no-escape": {
        allowedKeys(m, LET_KEYS, "V6.1", e);
        boolean noEscape = e.equals("let-no-escape");
        boolean rec = bool(get(m, "rec", e), "rec");
        List<Bind> bs = binds(get(m, "binds", e), version, sink);
        // V6.5: a non-recursive let has exactly one bind (jstg2).
        if (!rec && bs.size() != 1) {
          throw new Refused("V6.5: a non-recursive " + e + " has exactly one element in binds, not " + bs.size());
        }
        // C6: LNE + ConRhs crashed Codegen with ClassCastException (exit 1).
        if (noEscape) {
          for (Bind b : bs) {
            if (b.rhs() instanceof ConRhs) {
              throw new Refused("V6.5: let-no-escape binder " + b.binder().id() + " has a constructor RHS");
            }
          }
        }
        return new LetE(noEscape, rec, bs, expr(get(m, "body", e), version, sink));
      }
      case "tick": {
        allowedKeys(m, TICK_EXPR_KEYS, "V6.1", "tick");
        String tick = str(get(m, "tick", "tick"), "tick");
        if (!TICK_KINDS.contains(tick)) {
          throw new Refused("V6.1: unknown tick kind " + tick);
        }
        return new TickE(tick, expr(get(m, "body", "tick"), version, sink));
      }
      default:
        throw new Refused("V6.1: unknown expression " + e);
    }
  }

  private static Op foreignOp(Map<String, Object> op) throws Refused {
    String target = str(get(op, "target", "foreign"), "target");
    String conv = str(get(op, "conv", "foreign"), "conv");
    String safety = str(get(op, "safety", "foreign"), "safety");
    if (!CONV.contains(conv)) {
      throw new Refused("V6.3: unknown foreign convention " + conv);
    }
    if (!SAFETY.contains(safety)) {
      throw new Refused("V6.3: unknown foreign safety " + safety);
    }
    return switch (target) {
      case "dynamic" -> {
        exactKeys(op, FOREIGN_DYNAMIC_KEYS, "foreign");
        yield new Op("foreign", "<dynamic>", null, conv, safety, target, null);
      }
      case "static" -> {
        exactKeys(op, FOREIGN_STATIC_KEYS, "foreign");
        yield new Op(
            "foreign",
            str(get(op, "label", "foreign"), "label"),
            null,
            conv,
            safety,
            target,
            bool(get(op, "is_function", "foreign"), "is_function"));
      }
      default -> throw new Refused("V6.3: unknown foreign target " + target);
    };
  }

  private static Constructor constructor(Map<String, Object> m) throws Refused {
    List<Rep> fieldReps = m.containsKey("field_reps") ? reps(m.get("field_reps")) : null;
    String unboxed = m.containsKey("unboxed") ? str(m.get("unboxed"), "unboxed") : null;
    return new Constructor(
        ident(get(m, "id", "constructor")),
        ident(get(m, "tycon", "constructor")),
        num(get(m, "tag", "constructor"), "tag"),
        num(get(m, "rep_arity", "constructor"), "rep_arity"),
        fieldReps,
        unboxed);
  }
}
