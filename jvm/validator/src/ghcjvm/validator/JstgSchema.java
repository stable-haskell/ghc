// SPDX-License-Identifier: Apache-2.0
package ghcjvm.validator;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * The JSTG v2 structural contract, ported from
 * {@code schemas/jstg-v2.schema.json} into code.
 *
 * <p>Every definition below is the <em>shallow</em> form the Python oracle
 * validates a node against ({@code validate._strip}): references to node
 * definitions (every {@code $defs} entry outside {@code name, nat, tag, hex,
 * ns, parentRule, ccs, tickKind, conv, safety}) are replaced by the empty
 * schema, and a {@code oneOf} whose branches are all node references is
 * dropped. The structure walk ({@link Structure}) descends into the nested
 * nodes itself, exactly as the oracle does.
 *
 * <p>Schema binding: this port tracks the schema file by SHA-256 (see
 * {@link Validator#SCHEMA_SHA256}). If the schema file changes, this class
 * no longer describes it: the validator refuses with an attributed finding
 * rather than validating against a stale contract (see the README).
 */
final class JstgSchema {
  private JstgSchema() {}

  private static Map<String, Object> m(Object... kv) {
    // See Note [B3 Validator Perf]: pre-sized to the pair count, so the
    // static contract build never resizes (kv.length is twice the entries).
    LinkedHashMap<String, Object> out = new LinkedHashMap<>(Math.max(16, kv.length));
    for (int k = 0; k < kv.length; k += 2) {
      out.put((String) kv[k], kv[k + 1]);
    }
    return out;
  }

  private static List<Object> l(Object... items) {
    return List.of(items);
  }

  private static Map<String, Object> ref(String name) {
    // See Note [B3 Validator Perf]: concat, never string-concat bytecode,
    // even in this static-init builder, so the package audit stays uniform.
    return m("$ref", "#/$defs/".concat(name));
  }

  /** The empty schema: every value is valid (a stripped node reference). */
  private static Map<String, Object> any() {
    return m();
  }

  // Note [Stripped opt-fact values]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The oracle validates a binds[] entry against the schema with every
  // reference to a non-leaf definition replaced by the empty schema
  // (validate._strip; only name, nat, tag, hex, ns, parentRule, ccs,
  // tickKind, conv and safety are leaves). The 2.3-draft optimization
  // facts (tag_sig, one_shot, strictness, cpr) are nodes by that rule,
  // so their values pass the structure walk unchecked and are validated
  // strictly by the semantic walk instead (Semantics V-opt, mirroring
  // validate.opt_facts: per-key version gate, enum membership, the
  // boolean / S-L-A element checks, closure-only placement, and the
  // closure-arity lengths). Resolving the optTagSig / optOneShot /
  // optStrictness / optCpr references here would refuse a mistyped fact
  // one phase early under V5.1 (top level) or V6.1 (let level) and hide
  // the V-opt version gate behind it, disagreeing with the oracle's rule
  // and path on the exact same bytes. The optTagSig / optOneShot /
  // optStrictness / optCpr definitions stay bound below (as in the
  // schema's own $defs) but unreferenced, so resolve() keeps refusing
  // only genuinely unknown references.
  /**
   * W17-1 (Revision 4): one binds[] entry ({@code {binder, rhs}} plus the optional
   * 2.3-draft optimization facts). Shared by top-level {@code bindItem}
   * binds and {@code letExpr} binds so both levels accept the same
   * normalized attributes. See Note [Stripped opt-fact values]: the fact
   * values are {@code any()} here and checked by Semantics V-opt.
   */
  private static Map<String, Object> optBindsItem() {
    return m(
        "type", "object",
        "additionalProperties", false,
        "required", l("binder", "rhs"),
        "properties",
            m(
                "binder", any(),
                "rhs", any(),
                "tag_sig", any(),
                "one_shot", any(),
                "strictness", any(),
                "cpr", any()));
  }

  private static Map<String, Object> str() {
    return m("type", "string");
  }

  private static Map<String, Object> bool() {
    return m("type", "boolean");
  }

  static Object resolve(Map<String, Object> defs, String ref) {
    String prefix = "#/$defs/";
    if (ref.startsWith(prefix) && defs.containsKey(ref.substring(prefix.length()))) {
      return defs.get(ref.substring(prefix.length()));
    }
    // See Note [B3 Validator Perf]: concat keeps even this unreachable
    // throw free of string-concat bytecode; resolve runs on the hot path.
    throw new IllegalArgumentException("unsupported schema reference ".concat(ref));
  }

  private static final Map<String, Object> DEFINITIONS = buildDefinitions();

  private static final Map<String, Object> ROOT = buildRoot();

  static Map<String, Object> definitions() {
    return DEFINITIONS;
  }

  private static Map<String, Object> buildDefinitions() {
    // See Note [B3 Validator Perf]: pre-sized past the definition count, so
    // the static contract build never resizes.
    LinkedHashMap<String, Object> defs = new LinkedHashMap<>(64);

    defs.put("name", m("type", "string", "minLength", 1L));
    defs.put("nat", m("type", "integer", "minimum", 0L, "maximum", 2147483647L));
    defs.put("tag", m("type", "integer", "minimum", 1L, "maximum", 2147483647L));
    defs.put("hex", m("type", "string", "pattern", "^([0-9a-f]{2})*$"));
    defs.put("ns", m("enum", l("v", "d", "t", "tv", "f")));
    defs.put(
        "rep",
        m(
            "type",
            "string",
            "pattern",
            "^(lifted|unlifted|boxed|int|int8|int16|int32|int64|word|word8|word16|word32|word64|addr|float|double|vec:(0|[1-9][0-9]*):(int8|int16|int32|int64|word8|word16|word32|word64|float|double))$"));
    // Stripped: items referenced reps (a node), so anything goes here; the
    // walk checks each element against rep itself.
    defs.put("reps", m("type", "array", "items", any()));

    defs.put(
        "parentRule",
        m(
            "if", m("required", l("ns"), "properties", m("ns", m("const", "f"))),
            "then", m("required", l("parent")),
            "else", m("not", m("required", l("parent")))));

    defs.put(
        "globalBinding",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("entity", "module", "name", "ns", "unit"),
            "properties",
                m(
                    "entity", m("const", "binding"),
                    "module", ref("name"),
                    "name", ref("name"),
                    "ns", ref("ns"),
                    "parent", str(),
                    "unit", ref("name")),
            "allOf", l(ref("parentRule"))));
    defs.put(
        "internalBinding",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("entity", "module", "name", "ns", "ord", "unit"),
            "properties",
                m(
                    "entity", m("const", "binding"),
                    "module", ref("name"),
                    "name", ref("name"),
                    "ns", ref("ns"),
                    "ord", ref("nat"),
                    "parent", str(),
                    "unit", ref("name")),
            "allOf", l(ref("parentRule"))));
    defs.put(
        "localBinding",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("entity", "name", "ns", "ord"),
            "properties",
                m(
                    "entity", m("const", "binding"),
                    "name", ref("name"),
                    "ns", ref("ns"),
                    "ord", ref("nat"),
                    "parent", str()),
            "allOf", l(ref("parentRule"))));
    // Stripped: the oneOf over the three binding identities is dropped.
    defs.put("bindingIdentity", any());

    defs.put(
        "constructorIdentity",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("entity", "module", "name", "ns", "unit"),
            "properties",
                m(
                    "entity", m("const", "constructor"),
                    "module", ref("name"),
                    "name", ref("name"),
                    "ns", m("const", "d"),
                    "unit", ref("name"))));
    defs.put(
        "tyconIdentity",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("entity", "module", "name", "ns", "unit"),
            "properties",
                m(
                    "entity", m("const", "tycon"),
                    "module", ref("name"),
                    "name", ref("name"),
                    "ns", m("const", "t"),
                    "unit", ref("name"))));

    defs.put("ccs", m("enum", l("current", "dont-care", "caf", "singleton")));
    defs.put("tickKind", m("enum", l("prof", "hpc", "breakpoint", "source")));
    // W17-1 (Revision 4): normalized 2.3-draft optimization facts. Structural
    // shape only; the version gate (2.3-only keys) and cross-field rules
    // (strictness/one_shot arity, closure-only placement) are semantic rules
    // in Semantics plus Reader/Admission (V-opt).
    defs.put(
        "optTagSig",
        m(
            "enum",
            l(
                "unknown",
                "whnf",
                "con_tag_1",
                "con_tag_2",
                "con_tag_3",
                "con_tag_4",
                "con_tag_5",
                "con_tag_6",
                "con_tag_7",
                "con_tag_8")));
    defs.put("optOneShot", m("type", "array", "items", m("type", "boolean")));
    defs.put("optStrictness", m("type", "array", "items", m("enum", l("S", "L", "A"))));
    defs.put("optCpr", m("enum", l("none", "flat_con")));
    defs.put("conv", m("enum", l("ccall", "capi", "stdcall", "prim", "javascript")));
    defs.put("safety", m("enum", l("safe", "interruptible", "unsafe")));

    // Stripped: id's oneOf and reps are node references.
    defs.put(
        "topBinder",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("exported", "id", "reps"),
            "properties", m("exported", bool(), "id", any(), "reps", any())));
    defs.put(
        "binder",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("id", "reps"),
            "properties", m("id", any(), "reps", any())));

    // Stripped: the item oneOf is dropped; the walk dispatches on kind.
    defs.put("item", any());
    // W17-1: top-level binds carry the optional 2.3-draft optimization
    // facts (tag_sig, one_shot, strictness, cpr); the 2.3-only version gate
    // is a semantic rule (Semantics V-opt), not a structural one.
    defs.put(
        "bindItem",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("binds", "kind", "rec"),
            "properties",
                m(
                    "kind", m("const", "bind"),
                    "rec", bool(),
                    "binds",
                        m(
                            "type", "array",
                            "minItems", 1L,
                            "items", optBindsItem()))));
    defs.put(
        "stringItem",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("binder", "bytes", "kind"),
            "properties", m("kind", m("const", "string"), "binder", any(), "bytes", ref("hex"))));

    // Stripped: the rhs oneOf is dropped; the walk dispatches on kind.
    defs.put("rhs", any());
    defs.put(
        "closure",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("args", "body", "ccs", "free", "kind", "update"),
            "properties",
                m(
                    "kind", m("const", "closure"),
                    "update", m("enum", l("reentrant", "updatable", "single-entry", "jumped-to")),
                    "ccs", ref("ccs"),
                    "free", m("type", "array", "items", any()),
                    "args", m("type", "array", "items", any()),
                    "body", any(),
                    "type_reps", any(),
                    "dead_end", m("const", true))));
    defs.put(
        "conRhs",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("args", "ccs", "con", "kind"),
            "properties",
                m(
                    "kind", m("const", "con"),
                    "ccs", ref("ccs"),
                    "con", any(),
                    "args", m("type", "array", "items", any()),
                    "ticks",
                        m("type", "array", "minItems", 1L, "items", ref("tickKind")))));

    // Stripped: the expr oneOf is dropped; the walk dispatches on e.
    defs.put("expr", any());
    defs.put(
        "appExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("args", "e", "fun"),
            "properties",
                m("e", m("const", "app"), "fun", any(), "args", m("type", "array", "items", any()))));
    defs.put(
        "litExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("e", "lit"),
            "properties", m("e", m("const", "lit"), "lit", any())));
    defs.put(
        "conExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("arg_reps", "args", "con", "e"),
            "properties",
                m(
                    "e", m("const", "con"),
                    "con", any(),
                    "args", m("type", "array", "items", any()),
                    "arg_reps", m("type", "array", "items", any()))));
    defs.put(
        "opExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("args", "e", "op", "result_reps"),
            "properties",
                m(
                    "e", m("const", "op"),
                    "op", any(),
                    "args", m("type", "array", "items", any()),
                    "result_reps", any(),
                    "result_tycon", any())));
    defs.put(
        "caseExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("alt_type", "alts", "binder", "e", "scrut"),
            "properties",
                m(
                    "e", m("const", "case"),
                    "scrut", any(),
                    "binder", any(),
                    "alt_type", any(),
                    "alts", m("type", "array", "minItems", 0L, "items", any()))));
    defs.put(
        "letExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("binds", "body", "e", "rec"),
            "properties",
                m(
                    "e", m("enum", l("let", "let-no-escape")),
                    "rec", bool(),
                    "binds",
                        m(
                            "type", "array",
                            "minItems", 1L,
                            "items", optBindsItem()),
                    "body", any())));
    defs.put(
        "tickExpr",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("body", "e", "tick"),
            "properties", m("e", m("const", "tick"), "tick", ref("tickKind"), "body", any())));

    // Kept: the arg oneOf over two inline shapes.
    defs.put(
        "arg",
        m(
            "oneOf",
                l(
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("var"),
                        "properties", m("var", any())),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("lit"),
                        "properties", m("lit", any())))));

    // Kept: the lit oneOf over eight inline shapes.
    defs.put(
        "lit",
        m(
            "oneOf",
                l(
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("l", "type", "value"),
                        "properties",
                            m(
                                "l", m("const", "number"),
                                "type",
                                    m(
                                        "enum",
                                            l(
                                                "int", "int8", "int16", "int32", "int64",
                                                "word", "word8", "word16", "word32", "word64",
                                                "bignat")),
                                "value", m("type", "string", "pattern", "^(0|-?[1-9][0-9]*)$"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("l", "value"),
                        "properties",
                            m(
                                "l", m("const", "char"),
                                "value", m("type", "string", "pattern", "^(0|[1-9][0-9]*)$"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("bytes", "l"),
                        "properties", m("l", m("const", "string"), "bytes", ref("hex"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("l"),
                        "properties", m("l", m("const", "null-addr"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("bits", "l"),
                        "properties",
                            m(
                                "l", m("const", "float"),
                                "bits", m("type", "string", "pattern", "^[0-9a-f]{8}$"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("bits", "l"),
                        "properties",
                            m(
                                "l", m("const", "double"),
                                "bits", m("type", "string", "pattern", "^[0-9a-f]{16}$"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("l", "reps"),
                        "properties", m("l", m("const", "rubbish"), "reps", any())),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("l", "name", "what"),
                        "properties",
                            m(
                                "l", m("const", "label"), "name", str(),
                                "what", m("enum", l("function", "data")))))));

    // Kept: the op oneOf over four inline shapes.
    defs.put(
        "op",
        m(
            "oneOf",
                l(
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("k", "name"),
                        "properties", m("k", m("const", "primop"), "name", ref("name"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("k", "label", "unit"),
                        "properties",
                            m("k", m("const", "primcall"), "label", str(), "unit", str())),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("conv", "k", "safety", "target"),
                        "properties",
                            m(
                                "k", m("const", "foreign"),
                                "conv", ref("conv"),
                                "safety", ref("safety"),
                                "target", m("const", "dynamic"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("conv", "is_function", "k", "label", "safety", "target"),
                        "properties",
                            m(
                                "k", m("const", "foreign"),
                                "conv", ref("conv"),
                                "safety", ref("safety"),
                                "target", m("const", "static"),
                                "label", str(),
                                "is_function", bool())))));

    // Kept: the altType oneOf over four inline shapes.
    defs.put(
        "altType",
        m(
            "oneOf",
                l(
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("t"),
                        "properties", m("t", m("const", "poly"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("arity", "t"),
                        "properties", m("t", m("const", "multi"), "arity", ref("nat"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("t", "tycon"),
                        "properties", m("t", m("const", "alg"), "tycon", any())),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("rep", "t"),
                        // Stripped: rep is a node reference, so the shallow
                        // contract carries the empty schema here; the walk
                        // checks the value against rep itself (V8.1).
                        "properties", m("t", m("const", "prim"), "rep", any())))));

    defs.put(
        "alt",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("binders", "con", "rhs"),
            "properties",
                m("binders", m("type", "array", "items", any()), "con", any(), "rhs", any())));

    // Kept: the altCon oneOf over three inline shapes.
    defs.put(
        "altCon",
        m(
            "oneOf",
                l(
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("c"),
                        "properties", m("c", m("const", "default"))),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("c", "con"),
                        "properties", m("c", m("const", "data"), "con", any())),
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("c", "lit"),
                        "properties", m("c", m("const", "lit"), "lit", any())))));

    // Kept: the constructorEntry oneOf (field_reps xor unboxed).
    defs.put(
        "constructorEntry",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("id", "rep_arity", "tag", "tycon"),
            "properties",
                m(
                    "id", any(),
                    "rep_arity", ref("nat"),
                    "tag", ref("tag"),
                    "tycon", any(),
                    "field_reps", any(),
                    "unboxed", m("enum", l("tuple", "sum"))),
            "oneOf",
                l(
                    m("required", l("field_reps"), "not", m("required", l("unboxed"))),
                    m("required", l("unboxed"), "not", m("required", l("field_reps"))))));

    defs.put(
        "tyconEntry",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("constructors", "id"),
            "properties",
                m(
                    "id", any(),
                    "constructors",
                        m(
                            "type", "array",
                            "items",
                                m(
                                    "type", "object",
                                    "additionalProperties", false,
                                    "required", l("id", "tag"),
                                    "properties", m("id", any(), "tag", ref("tag")))))));

    defs.put(
        "externalEntry",
        m(
            "type", "object",
            "additionalProperties", false,
            "required", l("arity", "details", "id", "lf"),
            "properties",
                m(
                    "id", any(),
                    "arity", ref("nat"),
                    "lf",
                        m(
                            "enum",
                                l(
                                    "function", "thunk", "constructor", "unknown", "unlifted",
                                    "let-no-escape", "absent")),
                    "details",
                        m(
                            "enum",
                                l(
                                    "con-worker", "con-wrapper", "record-selector", "class-op",
                                    "primop", "foreign", "other")),
                    "reps", any(),
                    "dead_end", m("const", true))));

    return defs;
  }

  /** The stripped document root: node references in section arrays become empty schemas. */
  static Map<String, Object> root() {
    return ROOT;
  }

  private static Map<String, Object> buildRoot() {
    return m(
        "type", "object",
        "additionalProperties", false,
        "required",
            l(
                "bindings", "constructors", "externals", "format", "interface", "module", "opt",
                "opt_flags", "producer", "profile", "requires", "tycons", "version"),
        "properties",
            m(
                "format", m("const", "jstg"),
                "version", m("enum", l("2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft")),
                "producer",
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("frontend", "ghc"),
                        "properties", m("frontend", str(), "ghc", str())),
                "module",
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("name", "unit"),
                        "properties", m("name", ref("name"), "unit", ref("name"))),
                "opt", str(),
                "opt_flags", m("type", "array", "items", str(), "uniqueItems", true),
                "interface",
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required", l("hash", "imports"),
                        "properties",
                            m(
                                "hash", m("type", "string", "pattern", "^[0-9a-f]{32}$"),
                                "imports",
                                    m(
                                        "type", "array",
                                        "items",
                                            m(
                                                "type", "object",
                                                "additionalProperties", false,
                                                "required", l("hash", "module"),
                                                "properties",
                                                    m(
                                                        "hash",
                                                            m(
                                                                "type", "string",
                                                                "pattern", "^[0-9a-f]{32}$"),
                                                        "module",
                                                            m(
                                                                "type", "string",
                                                                "minLength", 1L)))))),
                "profile",
                    m(
                        "type", "object",
                        "additionalProperties", false,
                        "required",
                            l("jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits"),
                        "properties",
                            m(
                                "jstg_abi",
                                    m(
                                        "enum",
                                        l(
                                            "jstg-2.0-draft",
                                            "jstg-2.1-draft",
                                            "jstg-2.2-draft",
                                            "jstg-2.3-draft")),
                                "machine_model", m("const", "jvm64"),
                                "profile_id", str(),
                                "source_profile", str(),
                                "word_bits", m("const", 64L))),
                "requires",
                    m(
                        "type", "array",
                        "uniqueItems", true,
                        "items",
                            m(
                                "enum",
                                    l(
                                        "bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks",
                                        "vec"))),
                "bindings", m("type", "array", "items", any()),
                "constructors", m("type", "array", "items", any()),
                "tycons", m("type", "array", "items", any()),
                "externals", m("type", "array", "items", any())));
  }
}
