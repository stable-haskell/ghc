// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Json;
import java.io.IOException;
import java.io.OutputStream;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Native envelope CLI for the finished-module slice: {@code [--check-prim-bounds]
 * --jar program.jar --envelope envelope.json [--envelope more.json ...]}.
 * {@code --envelope} repeats in argv order; at most one envelope may
 * carry an entry, and duplicate class or link output across envelopes
 * refuses.
 *
 * <p>The envelope is Haskell's document/IR agreement rendered as closed
 * JSON (schema below); Java enforces the closed encoding, collection and
 * reference ownership, bounds, and the RTS-JVM ABI, then mechanically
 * replays through the collection path ({@code
 * ModuleCodeWriter.buildCollection}, byte-identical where the envelope
 * is Hello-shaped): every label, index, owner, name, descriptor, and
 * table position travels from the envelope into the writer, the link
 * manifest mirrors {@code Codegen.manifest} for this slice, and the
 * entry record mirrors {@code Main.recordEntry}. No Reader, Admission,
 * Codegen, or PlanBridge call runs here.
 *
 * <p>Envelope schema, wire v2 (all keys exact, no extras; Haskell owns
 * the wire, Java aligns without re-inference):
 *
 * <pre>
 * {"envelope_schema":1,"profile":"finished-module-v1","coverage":"full",
 *  "doc_sha256":"&lt;64 lowercase hex&gt;","source_sha256":"&lt;64 lowercase hex&gt;",
 *  "unit":"main","module":"Main","owner":"hs/main/Main","class":"hs/main/Main",
 *  "entry_label":4,"entry":{"declaring_module":"Main","id":{...root...}},
 *  "methods":[{@code five finished-method documents}],
 *  "imports":[{@code raw identities}],"statics":[{@code raw identities}],
 *  "data_bindings":[{@code raw identities}],
 *  "manifest":{"bindings":[{@code rows}],"imports":[{@code rows}],
 *  "statics":[{"id":{...},"kind":"binding|constructor|caf|addr|closure"}],
 *  "constructors":[{"id":{...},"tag":n,"field_reps":[...]}],
 *  "static_defs":[{"id":{...},"con":{...},"args":[{...}]}}}
 * </pre>
 *
 * <p>Both {@code owner} and {@code class} are the slash binary form
 * ({@code tailOwner}); their agreement is plain equality, and the
 * dotted binary name the writer takes is derived mechanically for the
 * spec only. The top-level {@code imports}, {@code statics}, and
 * {@code data_bindings} are raw identity lists; the full row shapes
 * live under {@code manifest} only. {@code entry} is the declaring
 * module plus the root id, validated and rendered through; a library
 * envelope omits both {@code entry} and {@code entry_label} and writes
 * no entry record.
 *
 * <p>An executable Main envelope may carry an optional {@code
 * captured_thunk_infos} array of {@code {"owner","label"}} rows naming
 * the source-proven captured THUNKs of its Main-placed bindings. The
 * key is omitted when empty, and a present-but-empty array refuses
 * like {@code private_infos}. Every listed pair resolves to exactly
 * one same-owner {@code b<label>} method with one same-index
 * capture-geometry THUNK info; those validated methods leave the
 * public entry count and ride the private/capture validation like
 * private rows.
 *
 * <p>An executable or library Main envelope may carry an optional
 * {@code main_group_infos} array of {@code {"owner","labels"}} rows
 * (plus an optional {@code "sat_labels"} array) naming the
 * source-proven Main worker/continuation/driver groups of its
 * Main-placed bindings (one record per Main-placed binding; the Info
 * labels ride in coordinator dispatch order, read from the envelope
 * and never by name). The key is omitted when empty, and a
 * present-but-empty array refuses like {@code private_infos}. Every
 * listed row resolves 1:1 to same-owner {@code b<label>} single-info
 * methods in envelope position order with info indices exactly the
 * listed order; the first listed label is the FUNCTION entry, every
 * non-captured non-sat listed label is a RETURN_POINT resume, every
 * captured-listed (and not sat-listed) label is a capture-geometry
 * THUNK already proven by {@code captured_thunk_infos}, and every
 * sat-listed label is a source-proven private sat-action FUNCTION
 * named {@code <owner>_sat} with arity 1|2 and no incoming words.
 * The optional {@code "sat_labels"} is omitted when empty, and every
 * sat label must be a non-entry group label. The owned frame edges
 * across the full group equal the RETURN_POINT label set. Listed
 * groups route into the writer ahead of every generic classifier;
 * the generic REF-case check stays strict and unchanged.
 *
 * <p>Kind fields mirror {@code Codegen.manifest} exactly: a {@code
 * function} row carries {@code label}, {@code arity}, {@code arg_reps}
 * and {@code result_reps} only when present; a {@code caf} row carries
 * {@code label} only (a {@code result_reps} on a caf row refuses, kept
 * as dead-but-harmless defense: the producer emits none); an {@code
 * addr} row carries {@code bytes}; a {@code static} row carries
 * neither. Static entry kinds pass through verbatim ({@code
 * binding}, {@code constructor}, {@code caf}, {@code addr}, {@code
 * closure} per the source-proven static classifier). Closure rows
 * retain a complete binding identity with entity {@code binding} and
 * namespace {@code v}. A {@code refused} row refuses the envelope
 * outright: this lane asserts full coverage, so a refused binding
 * never reaches the manifest.
 *
 * <p>The envelope's {@code methods} decode through {@link
 * FinishedModuleReplay#decode} (any placed count; Hello-shaped
 * envelopes carry five), and every method's {@code doc_sha256} and
 * {@code source_sha256} must equal the envelope hashes
 * (record-equality binding). The spec's method bindings come from the
 * methods' own bindings in order; imports, statics, and data bindings
 * travel from the envelope's raw top-level tables (checked
 * record-equal against the manifest rows) and are re-pinned by {@link
 * ModuleCodeWriter}.
 *
 * <p>Exit status: 0 success; 2 usage; 1 any envelope, build, or JAR
 * failure (the input JAR is left untouched: entries are staged to a
 * sibling temp and moved atomically; an owned-name collision, a second
 * entry, or duplicate output across envelopes refuses before the move).
 */
public final class ModuleEnvelopeMain {
  private ModuleEnvelopeMain() {}

  /** Required {@code envelope_schema} value. */
  static final int ENVELOPE_SCHEMA = 1;

  /** Required wire profile, distinct from the method profile. */
  static final String PROFILE = "finished-module-v1";

  /** Required coverage tag: this lane only ships whole modules. */
  static final String COVERAGE = "full";

  /**
   * Closed physical reference-carrier vocabulary for a REF-case
   * entry: every zero-incomingW argument must ride the reference
   * bank. Word/int stay refused; void never survives erasure.
   */
  static final Set<String> REF_CASE_ARG_REPS = Set.of("lifted", "unlifted", "addr");

  /**
   * Admitted REF-case result shapes: the old code allocated this list of
   * lists per entry row for one membership test. The constant set below
   * answers the same test with no per-row allocation.
   */
  static final Set<List<String>> REF_CASE_RESULT_REPS =
      Set.of(List.of(), List.of("lifted"), List.of("int"));

  /**
   * One envelope method identity for the manifest single-pass index:
   * the owner binding, the rendered method name, and the sole info
   * index. See Note [Provenance single pass].
   */
  private record EnvelopeMethodKey(
      FinishedModuleReplay.Binding owner, String name, int infoIndex) {}

  /** Program-entry resource, the same entry name {@code Main} records. */
  static final String ENTRY_RESOURCE = "META-INF/ghcjvm/entry.json";

  /** Fixed JAR entry time for new entries, mirroring {@code Main}. */
  private static final LocalDateTime ENTRY_TIME = LocalDateTime.of(2000, 1, 1, 0, 0);

  /** Exact keys of an entry-carrying (executable) envelope. */
  private static final List<String> EXECUTABLE_KEYS = List.of("class", "coverage",
      "data_bindings", "doc_sha256", "entry", "entry_label", "envelope_schema",
      "imports", "manifest", "methods", "module", "owner", "profile",
      "source_sha256", "statics", "unit");

  /** Exact keys of an entryless (library) envelope: no entry, no entry_label. */
  private static final List<String> LIBRARY_KEYS = List.of("class", "coverage",
      "data_bindings", "doc_sha256", "envelope_schema", "imports", "manifest",
      "methods", "module", "owner", "profile", "source_sha256", "statics",
      "unit");

  public static void main(String[] argv) {
    System.exit(run(argv));
  }

  /**
   * Runs the CLI; separated for testability. {@code --envelope} is
   * repeatable: every occurrence appends in argv order, so {@code --jar}
   * may appear before, between, or after the envelopes.
   */
  static int run(String[] argv) {
    Path jar = null;
    List<Path> envelopes = new ArrayList<>();
    boolean checkPrimBounds = false;
    for (int i = 0; i < argv.length; i++) {
      String arg = argv[i];
      if (arg.equals("--jar") || arg.equals("--envelope")) {
        if (i + 1 >= argv.length) {
          return usage(arg + " needs a value");
        }
        Path value = Path.of(argv[++i]);
        if (arg.equals("--jar")) {
          jar = value;
        } else {
          envelopes.add(value);
        }
      } else if (arg.equals("--check-prim-bounds")) {
        checkPrimBounds = true;
      } else if (arg.startsWith("--")) {
        return usage("unknown option " + arg);
      } else {
        return usage("unexpected argument " + arg);
      }
    }
    if (jar == null || envelopes.isEmpty()) {
      return usage("--jar and at least one --envelope are required");
    }
    List<byte[]> envelopeBytes = new ArrayList<>();
    for (int i = 0; i < envelopes.size(); i++) {
      try {
        envelopeBytes.add(Files.readAllBytes(envelopes.get(i)));
      } catch (IOException e) {
        System.err.println("ghcjvm.compiler.finished.ModuleEnvelopeMain: cannot read envelope["
            + i + "]: " + e.getMessage());
        return 1;
      }
    }
    Map<String, byte[]> entries;
    try {
      entries = buildEntries(envelopeBytes);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      System.err.println("ghcjvm.compiler.finished.ModuleEnvelopeMain: " + e.getMessage());
      return 1;
    }
    if (checkPrimBounds) {
      // Package-time metadata like the compiler-owned Main lane: the
      // flagged envelope run carries the exact prim-bounds marker the
      // assembly allowlist preserves and the target wrapper maps onto
      // -Dghcjvm.checkPrimBounds=true. Unflagged runs keep no such entry.
      entries.put(
          ghcjvm.compiler.Main.CHECK_PRIM_BOUNDS_MARKER,
          ghcjvm.compiler.Main.checkPrimBoundsMarkerBytes());
    }
    try {
      appendOwned(jar, entries);
    } catch (IOException e) {
      System.err.println("ghcjvm.compiler.finished.ModuleEnvelopeMain: cannot update jar: " + e.getMessage());
      return 1;
    }
    return 0;
  }

  /** Prints usage to stderr; exit 2. */
  private static int usage(String message) {
    System.err.println("ghcjvm.compiler.finished.ModuleEnvelopeMain: " + message);
    System.err.println("usage: ghcjvm.compiler.finished.ModuleEnvelopeMain [--check-prim-bounds] --jar OUT.jar --envelope ENVELOPE.json [--envelope MORE.json ...]");
    return 2;
  }

  /**
   * Parses and validates one envelope, builds the module class, and
   * returns the owned entries keyed by entry name: the class and link
   * manifest always, plus the entry record when the envelope carries
   * an entry.
   *
   * @param envelopeBytes the exact envelope document bytes
   * @return the class, link manifest, and (entry-carrying only) entry
   *     record bytes by JAR name
   */
  static Map<String, byte[]> buildEntries(byte[] envelopeBytes) {
    if (envelopeBytes == null) {
      throw new FinishedModuleReplay.FinishedRefused("envelope needs bytes");
    }
    try {
      return buildChecked(envelopeBytes);
    } catch (FinishedModuleReplay.FinishedRefused r) {
      throw r;
    } catch (RuntimeException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope internal refusal: " + e);
    }
  }

  /**
   * Parses and validates every envelope in order and merges the owned
   * entries: at most one envelope may carry an entry (a second entry
   * refuses), and duplicate class or link output across envelopes
   * refuses instead of overwriting. Refusals name the envelope index.
   *
   * @param envelopes the exact envelope document bytes in argv order
   * @return the merged owned entries by JAR name
   */
  static Map<String, byte[]> buildEntries(List<byte[]> envelopes) {
    if (envelopes == null || envelopes.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "need at least one envelope");
    }
    List<Map<String, byte[]>> parts = new ArrayList<>();
    int withEntry = 0;
    for (int i = 0; i < envelopes.size(); i++) {
      if (envelopes.get(i) == null) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope[" + i + "] needs bytes");
      }
      Map<String, byte[]> one;
      try {
        one = buildChecked(envelopes.get(i));
      } catch (FinishedModuleReplay.FinishedRefused r) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope[" + i + "] refused: " + r.getMessage());
      } catch (RuntimeException e) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope[" + i + "] internal refusal: " + e);
      }
      if (one.containsKey(ENTRY_RESOURCE)) {
        withEntry++;
      }
      parts.add(one);
    }
    if (withEntry > 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "more than one envelope carries an entry");
    }
    Map<String, byte[]> merged = new LinkedHashMap<>();
    for (Map<String, byte[]> one : parts) {
      for (Map.Entry<String, byte[]> owned : one.entrySet()) {
        if (merged.containsKey(owned.getKey())) {
          throw new FinishedModuleReplay.FinishedRefused(
              "duplicate owned entry " + owned.getKey() + " across envelopes");
        }
        merged.put(owned.getKey(), owned.getValue());
      }
    }
    return merged;
  }

  /**
   * Validates one envelope and assembles its owned entries: the class
   * and link manifest always, plus the entry record when the envelope
   * carries an entry.
   */
  private static Map<String, byte[]> buildChecked(byte[] envelopeBytes) {
    String text = decodeUtf8(envelopeBytes, "envelope");
    Map<String, Object> env = EnvelopeJson.obj(
        EnvelopeJson.parse(text), "envelope");
    // Two closed shapes on one schema: entry-carrying (executable)
    // envelopes carry entry+entry_label, entryless (library) envelopes
    // omit both keys entirely (never null).
    boolean hasEntry = env.containsKey("entry");
    boolean hasEntryLabel = env.containsKey("entry_label");
    if (hasEntry != hasEntryLabel) {
      throw new FinishedModuleReplay.FinishedRefused(
          hasEntry ? "envelope carries \"entry\" without \"entry_label\""
              : "envelope carries \"entry_label\" without \"entry\"");
    }
    if (hasEntry) {
      EnvelopeJson.exactKeys(env, EXECUTABLE_KEYS, "envelope",
          keysWithPrivateInfos(EXECUTABLE_KEYS));
    } else {
      EnvelopeJson.exactKeys(env, LIBRARY_KEYS, "envelope",
          keysWithPrivateInfos(LIBRARY_KEYS));
    }
    if (EnvelopeJson.num(env.get("envelope_schema"), "envelope.envelope_schema")
        != ENVELOPE_SCHEMA) {
      throw new FinishedModuleReplay.FinishedRefused(
          "unexpected envelope.envelope_schema: " + env.get("envelope_schema"));
    }
    if (!PROFILE.equals(EnvelopeJson.str(env.get("profile"), "envelope.profile"))) {
      throw new FinishedModuleReplay.FinishedRefused(
          "unexpected envelope.profile: " + env.get("profile"));
    }
    if (!COVERAGE.equals(EnvelopeJson.str(env.get("coverage"), "envelope.coverage"))) {
      throw new FinishedModuleReplay.FinishedRefused(
          "unexpected envelope.coverage: " + env.get("coverage"));
    }
    String docHash = hexHash(env.get("doc_sha256"), "envelope.doc_sha256");
    String srcHash = hexHash(env.get("source_sha256"), "envelope.source_sha256");
    String unit = EnvelopeJson.nonEmpty(
        EnvelopeJson.str(env.get("unit"), "envelope.unit"), "envelope.unit");
    String module = EnvelopeJson.nonEmpty(
        EnvelopeJson.str(env.get("module"), "envelope.module"), "envelope.module");
    String owner = EnvelopeJson.nonEmpty(
        EnvelopeJson.str(env.get("owner"), "envelope.owner"), "envelope.owner");
    String className = EnvelopeJson.nonEmpty(
        EnvelopeJson.str(env.get("class"), "envelope.class"), "envelope.class");
    // Mechanical owner/class agreement on wire v2: both fields carry the
    // slash binary form (tailOwner), so the agreement is plain equality.
    // The writer takes the dotted binary name, derived mechanically for
    // the spec only; a dotted owner would convert lossily, so it
    // refuses instead.
    if (!className.equals(owner)) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope class disagrees with owner: " + className);
    }
    if (owner.contains(".")) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope owner is not slash binary form: " + owner);
    }
    String ownerBinary = owner.replace('/', '.');
    String declaringModule = null;
    Map<String, Object> entryId = null;
    int entryLabel = -1;
    if (hasEntry) {
      entryLabel = EnvelopeJson.num(env.get("entry_label"), "envelope.entry_label");
      if (entryLabel < 0) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope entry_label out of range: " + entryLabel);
      }
      Map<String, Object> entryObj =
          EnvelopeJson.obj(env.get("entry"), "envelope.entry");
      EnvelopeJson.exactKeys(entryObj,
          List.of("declaring_module", "id"), "envelope.entry");
      declaringModule = EnvelopeJson.nonEmpty(
          EnvelopeJson.str(entryObj.get("declaring_module"),
              "envelope.entry.declaring_module"),
          "envelope.entry.declaring_module");
      if (!declaringModule.equals(module)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope entry declares " + declaringModule
                + " but the module is " + module);
      }
      entryId = EnvelopeJson.obj(entryObj.get("id"), "envelope.entry.id");
      checkRootEntry(entryId);
    }
    List<FinishedModuleReplay.FinishedMethod> methods =
        decodeMethods(env.get("methods"), docHash, srcHash);
    List<PrivateInfoContext> privateInfos = env.containsKey("private_infos")
        ? privateInfoContexts(env.get("private_infos")) : List.of();
    List<CapturedThunkInfoContext> capturedThunkInfos = env.containsKey("captured_thunk_infos")
        ? CapturedThunkInfoContext.parse(env.get("captured_thunk_infos")) : List.of();
    List<MainGroupInfoContext> mainGroupInfos = env.containsKey("main_group_infos")
        ? MainGroupInfoContext.parse(env.get("main_group_infos")) : List.of();
    List<LexicalInfoContext> lexicalInfos = env.containsKey("lexical_infos")
        ? LexicalInfoContext.parse(env.get("lexical_infos")) : List.of();
    List<BodyLiteralContext> bodyLiterals = env.containsKey("body_literals")
        ? BodyLiteralContext.parse(env.get("body_literals")) : List.of();
    List<AlgebraicInfoContext> algebraicInfos = env.containsKey("algebraic_infos")
        ? AlgebraicInfoContext.parse(env.get("algebraic_infos")) : List.of();
    List<LocalFunctionInfoContext> localFunctionInfos = env.containsKey("local_function_infos")
        ? LocalFunctionInfoContext.parse(env.get("local_function_infos")) : List.of();
    List<FinishedModuleReplay.SpineMethodScope> spineScopes = env.containsKey("spine_scopes")
        ? FinishedModuleReplay.parseSpineScopes(env.get("spine_scopes")) : List.of();
    if (env.containsKey("algebraic_infos") && algebraicInfos.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.algebraic_infos must be omitted when empty");
    }
    if (env.containsKey("body_literals") && bodyLiterals.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.body_literals must be omitted when empty");
    }
    if (env.containsKey("local_function_infos") && localFunctionInfos.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.local_function_infos must be omitted when empty");
    }
    if (env.containsKey("spine_scopes") && spineScopes.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.spine_scopes must be omitted when empty");
    }
    if (!localFunctionInfos.isEmpty() && (!privateInfos.isEmpty() || !algebraicInfos.isEmpty())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "local_function_infos may coexist with lexical_infos, but not private_infos or algebraic_infos");
    }
    int contextModes = (privateInfos.isEmpty() ? 0 : 1) + (lexicalInfos.isEmpty() ? 0 : 1)
        + (algebraicInfos.isEmpty() ? 0 : 1);
    if (contextModes > 1) {
      throw new FinishedModuleReplay.FinishedRefused(
          "private_infos, lexical_infos, and algebraic_infos are mutually exclusive");
    }
    if (!capturedThunkInfos.isEmpty()
        && (!lexicalInfos.isEmpty() || !algebraicInfos.isEmpty())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "captured_thunk_infos may coexist with private_infos, but not lexical_infos or algebraic_infos");
    }
    checkCapturedThunkProvenance(methods, capturedThunkInfos);
    Set<Integer> mainGroupSatPositions =
        checkMainGroupProvenance(methods, mainGroupInfos, capturedThunkInfos);
    Set<FinishedModuleReplay.Binding> mainGroupOwners = new LinkedHashSet<>();
    for (MainGroupInfoContext row : mainGroupInfos) {
      mainGroupOwners.add(row.owner());
    }
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>();
    for (FinishedModuleReplay.FinishedMethod m : methods) {
      bindings.add(m.binding());
    }
    Set<Integer> localFunctionPositions = LocalFunctionFinishedChecks.validate(
        methods, localFunctionInfos, lexicalInfos);
    if (!lexicalInfos.isEmpty()) {
      Map<FinishedModuleReplay.Binding, Set<Integer>> allLabels =
          new LinkedHashMap<>(methods.size() * 2 + 1);
      for (FinishedModuleReplay.FinishedMethod method : methods) {
        for (FinishedModuleReplay.MethodInfo info : method.infos()) {
          allLabels.computeIfAbsent(method.binding(), ignored -> new LinkedHashSet<>(2))
              .add(info.index());
        }
      }
      List<FinishedModuleReplay.FinishedMethod> publicCandidates = new ArrayList<>(methods.size());
      for (int i = 0; i < methods.size(); i++) {
        if (!localFunctionPositions.contains(i)) publicCandidates.add(methods.get(i));
      }
      LexicalInfoContext.validatePlacement(
          lexicalInfos, LexicalInfoContext.publicEntryIndices(lexicalInfos, publicCandidates),
          localLabelsByOwner(localFunctionInfos));
      BodyLiteralContext.validatePhysicalMethods(bodyLiterals, allLabels);
    } else if (!bodyLiterals.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "body_literals require lexical_infos");
    }
    Map<String, Object> manifestObj =
        EnvelopeJson.obj(env.get("manifest"), "envelope.manifest");
    EnvelopeJson.exactKeys(manifestObj,
        List.of("bindings", "constructors", "imports", "static_defs",
            "statics"),
        "envelope.manifest");
    List<Map<String, Object>> bindingRows =
        bindingRows(manifestObj.get("bindings"), methods, privateInfos, lexicalInfos,
            algebraicInfos, localFunctionPositions, spineScopes, capturedThunkInfos,
            mainGroupSatPositions, mainGroupOwners);
    List<FinishedModuleReplay.Binding> imports =
        identities(env.get("imports"), "envelope.imports");
    List<Map<String, Object>> importRows = importRows(manifestObj.get("imports"));
    List<FinishedModuleReplay.Binding> statics =
        identities(env.get("statics"), "envelope.statics");
    List<Map<String, Object>> staticRows = staticRows(manifestObj.get("statics"));
    List<FinishedModuleReplay.Binding> data =
        identities(env.get("data_bindings"), "envelope.data_bindings");
    List<Map<String, Object>> constructors =
        constructorRows(manifestObj.get("constructors"));
    List<Map<String, Object>> staticDefs =
        staticDefRows(manifestObj.get("static_defs"));
    agreeTableIds(imports, importRows, "envelope.imports");
    agreeTableIds(statics, staticRows, "envelope.statics");
    // The writer gate needs a placed label even for entryless envelopes;
    // pin the first method's own info index (never published: no entry
    // record is rendered, and the label never reaches the class bytes).
    int specLabel;
    if (hasEntry) {
      specLabel = entryLabel;
    } else if (!methods.isEmpty() && !methods.get(0).infos().isEmpty()) {
      specLabel = methods.get(0).infos().get(0).index();
    } else {
      specLabel = -1;
    }
    ModuleCodeWriter.ModuleSpec spec = new ModuleCodeWriter.ModuleSpec(
        ownerBinary, methods, bindings, imports, statics, data, specLabel, module,
        constructorBindings(constructors), privateInfos, lexicalInfos, bodyLiterals,
        constructorLayouts(constructors), algebraicInfos, localFunctionInfos, spineScopes,
        capturedThunkInfos, mainGroupInfos);
    byte[] cls = ModuleCodeWriter.buildCollection(spec);
    String manifest = renderManifest(
        unit, module, className, bindingRows, importRows, staticRows,
        constructors, staticDefs);
    Map<String, byte[]> entries = new LinkedHashMap<>();
    entries.put(className + ".class", cls);
    entries.put(className + ".link.json",
        manifest.getBytes(StandardCharsets.UTF_8));
    if (hasEntry) {
      String entry = renderEntry(declaringModule, entryId);
      entries.put(ENTRY_RESOURCE, entry.getBytes(StandardCharsets.UTF_8));
    }
    return entries;
  }

  /** Validated local-function labels by owner for the anchored lexical seam. */
  private static Map<FinishedModuleReplay.Binding, Set<Integer>> localLabelsByOwner(
      List<LocalFunctionInfoContext> localFunctionInfos) {
    Map<FinishedModuleReplay.Binding, Set<Integer>> byOwner =
        new LinkedHashMap<>(localFunctionInfos.size() * 2 + 1);
    for (LocalFunctionInfoContext context : localFunctionInfos) {
      byOwner.computeIfAbsent(context.owner(), ignored -> new LinkedHashSet<>(4))
          .add(context.label());
    }
    return Map.copyOf(byOwner);
  }

  private static List<String> keysWithPrivateInfos(List<String> keys) {
    List<String> allowed = new ArrayList<>(keys);
    allowed.add("captured_thunk_infos");
    allowed.add("main_group_infos");
    allowed.add("private_infos");
    allowed.add("lexical_infos");
    allowed.add("body_literals");
    allowed.add("algebraic_infos");
    allowed.add("local_function_infos");
    allowed.add("spine_scopes");
    return List.copyOf(allowed);
  }

  /** Optional source metadata for allocated, non-public thunk infos. */
  private static List<PrivateInfoContext> privateInfoContexts(Object value) {
    List<Object> rows = EnvelopeJson.arr(value, "envelope.private_infos");
    if (rows.isEmpty()) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.private_infos must be omitted when empty");
    }
    List<PrivateInfoContext> contexts = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "envelope.private_infos[" + i + "]";
      Map<String, Object> row = EnvelopeJson.obj(rows.get(i), where);
      EnvelopeJson.exactKeys(row,
          List.of("info_index", "label", "local", "owner", "path"), where);
      FinishedModuleReplay.Binding owner = identity(row.get("owner"), where + ".owner");
      Map<String, Object> local = EnvelopeJson.obj(row.get("local"), where + ".local");
      EnvelopeJson.exactKeys(local, List.of("entity", "name", "ns", "ord"),
          where + ".local", List.of("entity", "name", "ns", "ord", "parent"));
      String parent = local.containsKey("parent")
          ? EnvelopeJson.nonEmpty(EnvelopeJson.str(local.get("parent"), where + ".local.parent"),
              where + ".local.parent")
          : null;
      PrivateInfoContext.LocalKey localKey = new PrivateInfoContext.LocalKey(
          EnvelopeJson.nonEmpty(EnvelopeJson.str(local.get("entity"), where + ".local.entity"),
              where + ".local.entity"),
          EnvelopeJson.nonEmpty(EnvelopeJson.str(local.get("ns"), where + ".local.ns"),
              where + ".local.ns"),
          EnvelopeJson.nonEmpty(EnvelopeJson.str(local.get("name"), where + ".local.name"),
              where + ".local.name"),
          EnvelopeJson.num(local.get("ord"), where + ".local.ord"), parent);
      List<Object> rawPath = EnvelopeJson.arr(row.get("path"), where + ".path");
      List<Integer> path = new ArrayList<>();
      for (int n = 0; n < rawPath.size(); n++) {
        int index = EnvelopeJson.num(rawPath.get(n), where + ".path[" + n + "]");
        if (index < 0) {
          throw new FinishedModuleReplay.FinishedRefused(where + ".path contains a negative index");
        }
        path.add(index);
      }
      int label = rowInt(row, "label", where);
      int infoIndex = rowInt(row, "info_index", where);
      contexts.add(new PrivateInfoContext(owner, localKey, path, label, infoIndex));
    }
    return List.copyOf(contexts);
  }

  /**
   * Validates source-proven captured-THUNK provenance: every pair's
   * owner is a recorded method binding, every pair resolves to exactly
   * one same-owner {@code b<label>} method with exactly one same-index
   * info, no pair aliases its public primary, and the resolved info
   * carries the capture geometry. Only validated listed methods leave
   * the public entry count downstream.
   */
  private static void checkCapturedThunkProvenance(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<CapturedThunkInfoContext> captured) {
    // Note [Provenance single pass]: the old per-row work ran an owner
    // scan, a full method scan with a `b<label>` render per method, and
    // a per-row owner-info minimum. Owner bindings, owner positions,
    // and per-owner primary indices are each built once; rows below
    // scan only their owner's methods with one render per row. Refusal
    // order is unchanged (owner, then empty, then multiple, then
    // primary alias, then geometry), so every input refuses as before.
    Set<FinishedModuleReplay.Binding> boundOwners = new LinkedHashSet<>(methods.size() * 2 + 1);
    Map<FinishedModuleReplay.Binding, List<FinishedModuleReplay.FinishedMethod>> methodsByOwner =
        new LinkedHashMap<>(methods.size() * 2 + 1);
    Map<FinishedModuleReplay.Binding, Integer> primaryByOwner =
        new LinkedHashMap<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      boundOwners.add(method.binding());
      List<FinishedModuleReplay.FinishedMethod> bucket = methodsByOwner.computeIfAbsent(
          method.binding(), ignored -> new ArrayList<>(2));
      bucket.add(method);
      for (FinishedModuleReplay.MethodInfo info : method.infos()) {
        primaryByOwner.merge(method.binding(), info.index(), Math::min);
      }
    }
    for (int i = 0; i < captured.size(); i++) {
      CapturedThunkInfoContext pair = captured.get(i);
      String where = "envelope.captured_thunk_infos[" + i + "]";
      if (!boundOwners.contains(pair.owner())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " owner is not a recorded method binding");
      }
      String want = "b" + pair.label();
      List<FinishedModuleReplay.FinishedMethod> targets = new ArrayList<>(2);
      for (FinishedModuleReplay.FinishedMethod method
          : methodsByOwner.getOrDefault(pair.owner(), List.of())) {
        if (method.name().equals(want)
            && method.infos().size() == 1
            && method.infos().get(0).index() == pair.label()) {
          targets.add(method);
        }
      }
      if (targets.isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " label is not a recorded same-owner b<label> info");
      }
      if (targets.size() > 1) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " resolves to more than one same-owner b<label> method");
      }
      int primary = primaryByOwner.getOrDefault(pair.owner(), pair.label());
      if (pair.label() <= primary) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " aliases its public primary info");
      }
      // Normative rule: FinishedModuleReplay.isCaptureGeometry (THUNK,
      // formal arity 1, incoming 1W0R, saved 1W0R, full-width true).
      // That predicate is private to the replay file, so this gate
      // restates its exact field list until the replay exposes a
      // callable check; the two must agree field for field.
      FinishedModuleReplay.MethodInfo info = targets.get(0).infos().get(0);
      if (info.kind() != FinishedModuleReplay.InfoKind.THUNK || info.formalArity() != 1
          || info.incomingW() != 1 || info.incomingR() != 0
          || info.savedW() != 1 || info.savedR() != 0 || !info.captureWordsFullWidth()) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " target is not one declared capture-geometry THUNK method");
      }
    }
  }

  /**
   * Validates source-proven Main-group routing: every row's owner is a
   * recorded method binding; every row's labels resolve 1:1 to
   * same-owner {@code b<label>} single-info methods in envelope
   * position order with info indices exactly the listed order (the
   * ordered walk skips interleaved captured rows of the same owner,
   * so contiguity compares sequences, never {@code entry.index() +
   * k}); the first listed label is the FUNCTION entry; every
   * non-captured non-sat listed label is a RETURN_POINT resume with
   * resume geometry while every captured-listed (and not sat-listed)
   * label is a capture-geometry THUNK already proven by {@link
   * #checkCapturedThunkProvenance} (membership cross-check only, never
   * re-derived) and every sat-listed label is a sat-action FUNCTION
   * passing the backstop below; and the owned frame edges across the
   * full group equal the RETURN_POINT label set with no duplicates
   * and no foreign frame owner (mirroring the REF edge gate). Only
   * listed groups route into the writer; the generic REF-case
   * classifier stays strict and unchanged.
   *
   * @return the sat-action method positions, for the manifest join to
   *     carry as private positions
   */
  private static Set<Integer> checkMainGroupProvenance(
      List<FinishedModuleReplay.FinishedMethod> methods,
      List<MainGroupInfoContext> mainGroups,
      List<CapturedThunkInfoContext> capturedThunkInfos) {
    // Note [Provenance single pass]: the old per-row work rescanned the
    // method list for the owner check, rescanned the captured list for
    // same-owner labels, ran a linear `labels.contains` per candidate,
    // and recomputed every method's resume references per row. Owner
    // bindings, per-owner captured labels, and per-position resume
    // references are each built once per call; rows below reuse them
    // with O(1) membership tests. Resolution order is unchanged (the
    // candidate scan still walks envelope position order), so every
    // refusal below fires on the same inputs as before.
    Set<FinishedModuleReplay.Binding> boundOwners = new LinkedHashSet<>(methods.size() * 2 + 1);
    for (FinishedModuleReplay.FinishedMethod method : methods) {
      boundOwners.add(method.binding());
    }
    Map<FinishedModuleReplay.Binding, Set<Integer>> capturedLabelsByOwner =
        new LinkedHashMap<>(capturedThunkInfos.size() * 2 + 1);
    for (CapturedThunkInfoContext pair : capturedThunkInfos) {
      capturedLabelsByOwner.computeIfAbsent(pair.owner(), ignored -> new LinkedHashSet<>(4))
          .add(pair.label());
    }
    Map<Integer, List<Integer>> refsByPosition = new LinkedHashMap<>(methods.size() * 2 + 1);
    for (int n = 0; n < methods.size(); n++) {
      refsByPosition.put(n, ModuleCodeWriter.ownedResumeReferences(methods.get(n)));
    }
    Set<Integer> satPositions = new LinkedHashSet<>();
    Set<FinishedModuleReplay.Binding> seenOwners = new LinkedHashSet<>();
    for (int i = 0; i < mainGroups.size(); i++) {
      MainGroupInfoContext row = mainGroups.get(i);
      String where = "envelope.main_group_infos[" + i + "]";
      if (!seenOwners.add(row.owner())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " duplicates a main-group owner");
      }
      if (!boundOwners.contains(row.owner())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " owner is not a recorded method binding");
      }
      Set<Integer> capturedLabels =
          capturedLabelsByOwner.getOrDefault(row.owner(), Set.of());
      Set<Integer> labelSet = new LinkedHashSet<>(row.labels());
      Set<Integer> satSet = new LinkedHashSet<>(row.satLabels());
      List<Integer> groupPositions = new ArrayList<>(row.labels().size());
      List<Integer> sequence = new ArrayList<>(row.labels().size());
      for (int n = 0; n < methods.size(); n++) {
        FinishedModuleReplay.FinishedMethod method = methods.get(n);
        if (!method.binding().equals(row.owner()) || method.infos().size() != 1) {
          continue;
        }
        int index = method.infos().get(0).index();
        if (!labelSet.contains(index)) {
          continue;
        }
        if (!method.name().equals("b" + index)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " label does not name a same-owner b<label> method");
        }
        groupPositions.add(n);
        sequence.add(index);
      }
      if (!sequence.equals(row.labels())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " labels do not resolve 1:1 to same-owner b<label> methods"
                + " in envelope position order");
      }
      FinishedModuleReplay.MethodInfo entry =
          methods.get(groupPositions.get(0)).infos().get(0);
      if (entry.kind() != FinishedModuleReplay.InfoKind.FUNCTION) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " entry is not a FUNCTION method");
      }
      for (int k = 1; k < row.labels().size(); k++) {
        int label = row.labels().get(k);
        FinishedModuleReplay.MethodInfo info =
            methods.get(groupPositions.get(k)).infos().get(0);
        if (satSet.contains(label)) {
          if (!isSatActionGeometry(row, info)) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " label " + label + " is not a sat FUNCTION method");
          }
          satPositions.add(groupPositions.get(k));
          continue;
        }
        if (capturedLabels.contains(label)) {
          if (info.kind() != FinishedModuleReplay.InfoKind.THUNK) {
            throw new FinishedModuleReplay.FinishedRefused(
                where + " label " + label + " is not a captured THUNK method");
          }
          continue;
        }
        if (info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " label " + label + " is not a RETURN_POINT resume method");
        }
        if ((!isMainResumeGeometry(info) && !isNullaryTerminalResume(info))
            || info.incomingW() < 0 || info.incomingR() < 0
            || info.savedW() < 0 || info.savedR() < 0
            || info.captureWordsFullWidth()) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " label " + label + " resume geometry disagrees");
        }
      }
      // See Note [Provenance single pass]: resume references come from
      // the per-call cache, and both membership tests below are O(1)
      // set lookups instead of linear list scans. The foreign-owner
      // scan still visits methods in envelope position order and still
      // throws on the first foreign edge, so refusal behavior is
      // unchanged.
      List<Integer> labels = new ArrayList<>(groupPositions.size());
      for (int n : groupPositions) {
        FinishedModuleReplay.MethodInfo info = methods.get(n).infos().get(0);
        if (info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT) {
          labels.add(info.index());
        }
      }
      Set<Integer> resumeLabelSet = new LinkedHashSet<>(labels);
      Set<Integer> groupSet = new LinkedHashSet<>(groupPositions);
      List<Integer> references = new ArrayList<>(labels.size());
      for (int n : groupPositions) {
        references.addAll(refsByPosition.get(n));
      }
      for (int n = 0; n < methods.size(); n++) {
        if (!groupSet.contains(n)
            && refsByPosition.get(n).stream().anyMatch(resumeLabelSet::contains)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " resume has a foreign frame owner");
        }
      }
      Set<Integer> referenceSet = new LinkedHashSet<>(references);
      if (references.size() != labels.size()
          || referenceSet.size() != references.size()
          || !referenceSet.equals(resumeLabelSet)) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " resume frame edges are not the complete owned label set");
      }
    }
    return Set.copyOf(satPositions);
  }

  /**
   * Source-proven private sat-action FUNCTION backstop: a FUNCTION
   * named {@code <owner>_sat} taking its reference payload as incoming
   * refs only (formal arity 1|2, no incoming words, no saved banks,
   * no full-width capture).
   */
  private static boolean isSatActionGeometry(
      MainGroupInfoContext row, FinishedModuleReplay.MethodInfo info) {
    return info.kind() == FinishedModuleReplay.InfoKind.FUNCTION
        && info.name().equals(row.owner().name() + "_sat")
        && (info.formalArity() == 1 || info.formalArity() == 2)
        && info.incomingW() == 0
        && info.incomingR() == info.formalArity()
        && info.savedW() == 0
        && info.savedR() == 0
        && !info.captureWordsFullWidth();
  }

  /**
   * Listed-group resume equation backstop: formal arity covers exactly
   * the incoming payload banks.
   */
  private static boolean isMainResumeGeometry(
      FinishedModuleReplay.MethodInfo info) {
    return info.formalArity() == info.incomingW() + info.incomingR();
  }

  /**
   * Nullary-terminal resume backstop (observed: {@code main1} resume
   * {@code b38}, the sole native-proven profile of its kind among the
   * Main groups): formal arity 1 with no incoming or saved banks. The
   * resume pops and discards its fiber-stack value and returns a
   * constant; its frame still carries the slot ({@code max_locals}
   * covers it) with the same descriptor and code pattern as the
   * equation-holding resumes, and the full native join admits it, so
   * the equation alone would refuse a proven shape. Any other count
   * combination still refuses, so forged mismatches keep failing.
   */
  private static boolean isNullaryTerminalResume(
      FinishedModuleReplay.MethodInfo info) {
    return info.formalArity() == 1
        && info.incomingW() == 0
        && info.incomingR() == 0
        && info.savedW() == 0
        && info.savedR() == 0;
  }

  /** Decodes UTF-8 bytes, refusing malformed input instead of replacing. */
  private static String decodeUtf8(byte[] bytes, String what) {
    try {
      return StandardCharsets.UTF_8.newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT)
          .decode(ByteBuffer.wrap(bytes)).toString();
    } catch (CharacterCodingException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          what + " is not valid UTF-8");
    }
  }

  /** Requires a 64-character lowercase hex hash. */
  private static String hexHash(Object value, String what) {
    String text = EnvelopeJson.str(value, what);
    if (text.length() != 64) {
      throw new FinishedModuleReplay.FinishedRefused(
          what + " is not 64 hex characters");
    }
    for (int i = 0; i < text.length(); i++) {
      char c = text.charAt(i);
      boolean hex = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f');
      if (!hex) {
        throw new FinishedModuleReplay.FinishedRefused(
            what + " is not lowercase hex");
      }
    }
    return text;
  }

  /**
   * Pins the entry identity to GHC's exact root shape (the same gate
   * {@code Main.recordEntry} applies: entity {@code binding}, unit
   * {@code main}, module {@code :Main}, name {@code main}, ns {@code
   * v}, with neither {@code ord} nor {@code parent}).
   */
  private static void checkRootEntry(Map<String, Object> entry) {
    EnvelopeJson.exactKeys(entry,
        List.of("entity", "module", "name", "ns", "unit"), "envelope.entry.id");
    if (!"binding".equals(entry.get("entity"))
        || !"main".equals(entry.get("unit"))
        || !":Main".equals(entry.get("module"))
        || !"main".equals(entry.get("name"))
        || !"v".equals(entry.get("ns"))) {
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope.entry.id is not the :Main.main root identity");
    }
  }

  /**
   * Requires the top-level raw identity list and the manifest row table
   * to name the same identities in the same order: two carried
   * spellings of one table must agree record-wise (Haskell owns the
   * values, Java owns the agreement).
   */
  private static void agreeTableIds(
      List<FinishedModuleReplay.Binding> top, List<Map<String, Object>> rows,
      String what) {
    if (top.size() != rows.size()) {
      throw new FinishedModuleReplay.FinishedRefused(
          what + " names " + top.size()
              + " identities but the manifest carries " + rows.size());
    }
    for (int i = 0; i < top.size(); i++) {
      String want = renderBinding(top.get(i));
      String got;
      try {
        got = Json.render(rows.get(i).get("id"));
      } catch (IllegalArgumentException e) {
        throw new FinishedModuleReplay.FinishedRefused(
            what + " manifest row id is not canonical JSON");
      }
      if (!want.equals(got)) {
        throw new FinishedModuleReplay.FinishedRefused(
            what + "[" + i + "] disagrees with the manifest row id");
      }
    }
  }

  // Method opcodes carry signed 64-bit ldc_long operands. The RTS metadata
  // canonical renderer deliberately accepts only non-negative int32 numbers;
  // keep that separate contract unchanged. Re-render only this method subtree
  // in the integer domain its existing decoder accepts. That decoder still
  // enforces its byte bound, exact keys, field ranges and instruction whitelist.
  /**
   * Renders one envelope-parsed method row back to canonical JSON for
   * {@link FinishedModuleReplay#decode}. Package-visible so focused
   * regression checks replay the exact production rendering (including
   * long operands) instead of duplicating it.
   */
  static String renderMethodJson(Object value) {
    if (value instanceof Integer || value instanceof Long) {
      return value.toString();
    }
    if (value instanceof List<?> values) {
      List<String> parts = new ArrayList<>();
      for (Object element : values) parts.add(renderMethodJson(element));
      return "[" + String.join(",", parts) + "]";
    }
    if (value instanceof Map<?, ?> fields) {
      List<String> keys = new ArrayList<>();
      for (Object key : fields.keySet()) {
        if (!(key instanceof String text)) {
          throw new IllegalArgumentException("method JSON object key must be a string");
        }
        keys.add(text);
      }
      // Valid method-schema keys are ASCII. Unknown keys still reach the
      // unchanged exact-key decoder and refuse, including non-ASCII keys.
      keys.sort(String::compareTo);
      List<String> parts = new ArrayList<>();
      for (String key : keys) {
        parts.add(Json.render(key) + ":" + renderMethodJson(fields.get(key)));
      }
      return "{" + String.join(",", parts) + "}";
    }
    return Json.render(value); // Strings, booleans, null; floats still refuse.
  }

  /**
   * Decodes the finished-method documents (any placed count;
   * Hello-shaped envelopes carry five) and asserts every method's
   * provenance hashes equal the envelope hashes (record-equality
   * binding: Haskell owns the hashes, Java owns the agreement).
   */
  private static List<FinishedModuleReplay.FinishedMethod> decodeMethods(
      Object value, String docHash, String srcHash) {
    List<Object> raw = EnvelopeJson.arr(value, "envelope.methods");
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      String where = "envelope.methods[" + i + "]";
      Map<String, Object> doc = EnvelopeJson.obj(raw.get(i), where);
      String text;
      try {
        text = renderMethodJson(doc);
      } catch (IllegalArgumentException e) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " is not canonical JSON: " + e.getMessage());
      }
      FinishedModuleReplay.FinishedMethod method;
      try {
        method = FinishedModuleReplay.decode(text);
      } catch (FinishedModuleReplay.FinishedRefused r) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " refused: " + r.getMessage());
      }
      if (!docHash.equals(method.docHash()) || !srcHash.equals(method.srcHash())) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " provenance disagrees with the envelope hashes");
      }
      methods.add(method);
    }
    return methods;
  }

  /**
   * Validates a source-proven Main-group entry's representations
   * against its own entry info instead of the legacy REF-case
   * profile: every {@code int} argument spell rides one incoming
   * word, every {@code lifted}/{@code unlifted} spell rides one
   * incoming ref, any other spell refuses, the totals equal the
   * entry's incoming counts, and {@code result_reps} is present with
   * spells in {@code {int, lifted, unlifted}}.
   */
  private static void checkMainGroupEntryReps(
      Map<String, Object> row, List<Object> args,
      FinishedModuleReplay.MethodInfo entry, String where) {
    int words = 0;
    int refs = 0;
    for (Object rep : args) {
      if ("int".equals(rep)) {
        words++;
      } else if (REF_CASE_ARG_REPS.contains(rep)) {
        refs++;
      } else {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " main-group entry representations disagree");
      }
    }
    if (words != entry.incomingW() || refs != entry.incomingR()) {
      throw new FinishedModuleReplay.FinishedRefused(
          where + " main-group entry representations disagree");
    }
    if (!row.containsKey("result_reps")) {
      throw new FinishedModuleReplay.FinishedRefused(
          where + " main-group entry result representations disagree");
    }
    for (Object rep : repList(row, "result_reps", where)) {
      if (!"int".equals(rep) && !"lifted".equals(rep) && !"unlifted".equals(rep)) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " main-group entry result representations disagree");
      }
    }
  }

  /**
   * Validates the ordered binding rows and renders them in {@code
   * Codegen.manifest} order. Every method binding must appear exactly
   * once per executable entry, including all checked same-binding resume
   * methods, with label and kind agreeing with the entry record (a
   * THUNK decodes to kind {@code caf}, anything else the writer admits
   * to kind {@code function}); anything else in the row travels
   * verbatim from the envelope. A {@code refused} row refuses the
   * envelope: this lane ships full coverage only.
   */
  private static List<Map<String, Object>> bindingRows(
      Object value, List<FinishedModuleReplay.FinishedMethod> methods,
      List<PrivateInfoContext> privateInfos, List<LexicalInfoContext> lexicalInfos,
      List<AlgebraicInfoContext> algebraicInfos, Set<Integer> localFunctionPositions,
      List<FinishedModuleReplay.SpineMethodScope> spineScopes,
      List<CapturedThunkInfoContext> capturedThunkInfos,
      Set<Integer> satPositions, Set<FinishedModuleReplay.Binding> mainGroupOwners) {
    List<Object> raw = EnvelopeJson.arr(value, "envelope.manifest.bindings");
    List<Map<String, Object>> rows = new ArrayList<>();
    List<String> methodKeys = new ArrayList<>();
    List<Integer> publicMethods = new ArrayList<>();
    // Note [Provenance single pass]: both loops below used to walk every
    // method per private/captured row with a `b<label>` render per
    // candidate. The index resolves each row O(1) with one render per
    // row; refusal order is preserved (ambiguous before
    // missing/duplicated), so every input refuses with its old message.
    Map<EnvelopeMethodKey, Integer> firstByMethod = new LinkedHashMap<>(methods.size() * 2 + 1);
    Set<EnvelopeMethodKey> ambiguousMethods = new LinkedHashSet<>();
    for (int n = 0; n < methods.size(); n++) {
      FinishedModuleReplay.FinishedMethod method = methods.get(n);
      if (method.infos().size() != 1) continue;
      EnvelopeMethodKey key = new EnvelopeMethodKey(method.binding(), method.name(),
          method.infos().get(0).index());
      if (firstByMethod.putIfAbsent(key, n) != null) {
        ambiguousMethods.add(key);
      }
    }
    Set<Integer> privatePositions = new LinkedHashSet<>();
    for (PrivateInfoContext context : privateInfos) {
      EnvelopeMethodKey key = new EnvelopeMethodKey(context.owner(), "b" + context.label(),
          context.infoIndex());
      if (ambiguousMethods.contains(key)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info local method is ambiguous in the envelope");
      }
      Integer found = firstByMethod.get(key);
      if (found == null || !privatePositions.add(found)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "private-info local method is missing or duplicated in the envelope");
      }
    }
    Set<Integer> capturedPositions = new LinkedHashSet<>();
    for (CapturedThunkInfoContext pair : capturedThunkInfos) {
      EnvelopeMethodKey key = new EnvelopeMethodKey(pair.owner(), "b" + pair.label(),
          pair.label());
      if (ambiguousMethods.contains(key)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk local method is ambiguous in the envelope");
      }
      Integer found = firstByMethod.get(key);
      if (found == null || !capturedPositions.add(found)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "captured-thunk local method is missing or duplicated in the envelope");
      }
    }
    privatePositions.addAll(capturedPositions);
    privatePositions.addAll(satPositions);
    privatePositions.addAll(LexicalInfoContext.methodPositions(lexicalInfos, methods));
    privatePositions.addAll(AlgebraicInfoContext.methodPositions(algebraicInfos, methods));
    privatePositions.addAll(localFunctionPositions);
    privatePositions.addAll(FinishedModuleReplay.spinePrivatePositions(spineScopes, methods));
    for (int n = 0; n < methods.size(); n++) {
      if (privatePositions.contains(n)) continue;
      FinishedModuleReplay.FinishedMethod method = methods.get(n);
      publicMethods.add(n);
      methodKeys.add(renderBinding(method.binding()));
    }
    // Note [Provenance single pass]: the row loop below used
    // `methodKeys.indexOf(key)` (a linear string scan per row) and
    // rebuilt the same-owner algebraic label set per candidate method.
    // The key-to-rows index and the per-owner label sets are built once
    // here; rows below reuse them with O(1) lookups. Row order,
    // candidate order within a row, and every refusal are unchanged.
    Map<String, List<Integer>> ownedByKey = new LinkedHashMap<>(methodKeys.size() * 2 + 1);
    for (int n = 0; n < methodKeys.size(); n++) {
      ownedByKey.computeIfAbsent(methodKeys.get(n), ignored -> new ArrayList<>(2)).add(n);
    }
    Map<FinishedModuleReplay.Binding, Set<Integer>> algebraicLabelsByOwner =
        new LinkedHashMap<>(algebraicInfos.size() * 2 + 1);
    for (AlgebraicInfoContext context : algebraicInfos) {
      algebraicLabelsByOwner.computeIfAbsent(context.owner(), ignored -> new LinkedHashSet<>(4))
          .add(context.label());
    }
    List<Boolean> seen = new ArrayList<>();
    for (int n = 0; n < methodKeys.size(); n++) {
      seen.add(false);
    }
    for (int i = 0; i < raw.size(); i++) {
      String where = "envelope.manifest.bindings[" + i + "]";
      Map<String, Object> row = EnvelopeJson.obj(raw.get(i), where);
      Map<String, Object> id = EnvelopeJson.obj(
          EnvelopeJson.req(row, "id", where), where + ".id");
      String key;
      try {
        key = Json.render(id);
      } catch (IllegalArgumentException e) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + ".id is not canonical JSON");
      }
      String kind = EnvelopeJson.str(
          EnvelopeJson.req(row, "kind", where), where + ".kind");
      List<Object> refs = EnvelopeJson.arr(
          EnvelopeJson.req(row, "refs", where), where + ".refs");
      // See Note [Provenance single pass]: the first matching key row
      // is what `indexOf` returned; an empty list keeps the old -1 path.
      List<Integer> ownedRows = ownedByKey.getOrDefault(key, List.of());
      int method = ownedRows.isEmpty() ? -1 : ownedRows.get(0);
      if (kind.equals("refused")) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " is a refused binding; the envelope asserts full coverage");
      }
      Map<String, Object> out = new LinkedHashMap<>();
      out.put("id", id);
      out.put("refs", sortedRefs(refs, where));
      out.put("kind", kind);
      if (method >= 0) {
        // One manifest row belongs to the unique executable entry, not
        // to each return point sharing that full source binding. The
        // writer checks the complete owned resume graph independently.
        // `ownedRows` is already the ascending row list the old scan
        // collected, so it is reused read-only below.
        List<Integer> owned = ownedRows;
        int entry = -1;
        for (int n : ownedRows) {
          int methodPosition = publicMethods.get(n);
          FinishedModuleReplay.FinishedMethod candidate = methods.get(methodPosition);
          Set<Integer> ownedAlgebraicLabels =
              algebraicLabelsByOwner.getOrDefault(candidate.binding(), Set.of());
          List<FinishedModuleReplay.MethodInfo> executableInfos = candidate.infos().stream()
              .filter(info -> !ownedAlgebraicLabels.contains(info.index()))
              .filter(info -> info.kind() != FinishedModuleReplay.InfoKind.RETURN_POINT)
              .toList();
          if (!algebraicInfos.isEmpty() && candidate.binding().equals(algebraicInfos.getFirst().owner())) {
            if (executableInfos.size() != 1
                || executableInfos.getFirst().kind() != FinishedModuleReplay.InfoKind.FUNCTION) {
              throw new FinishedModuleReplay.FinishedRefused(
                  where + " algebraic owner lacks one public FUNCTION info");
            }
            if (entry >= 0) {
              throw new FinishedModuleReplay.FinishedRefused(where + " has multiple executable entry methods");
            }
            entry = n;
          } else if (candidate.infos().size() != 1) {
            throw new FinishedModuleReplay.FinishedRefused(where + " method needs exactly one info");
          } else if (candidate.infos().get(0).kind()
              != FinishedModuleReplay.InfoKind.RETURN_POINT) {
            if (entry >= 0) {
              throw new FinishedModuleReplay.FinishedRefused(where + " has multiple executable entry methods");
            }
            entry = n;
          }
        }
        if (entry < 0) {
          throw new FinishedModuleReplay.FinishedRefused(where + " has no executable entry method");
        }
        method = entry;
        if (seen.get(method)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " repeats a method binding");
        }
        for (int n : owned) seen.set(n, true);
        FinishedModuleReplay.FinishedMethod m = methods.get(publicMethods.get(method));
        if (m.infos().isEmpty()) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " method declares no info");
        }
        String wantKind =
            m.infos().get(0).kind().equals(FinishedModuleReplay.InfoKind.THUNK)
                ? "caf" : "function";
        if (!kind.equals(wantKind)) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " kind disagrees with the decoded info kind");
        }
        int label = rowInt(row, "label", where);
        if (label != m.infos().get(0).index()) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " label disagrees with the decoded info index");
        }
        out.put("label", label);
        if (kind.equals("function")) {
          EnvelopeJson.exactKeys(row,
              List.of("arity", "id", "kind", "label", "refs"),
              where, List.of("arg_reps", "arity", "id", "kind", "label",
                  "refs", "result_reps"));
          int arity = rowInt(row, "arity", where);
          if (arity != m.infos().get(0).formalArity()) {
            throw new FinishedModuleReplay.FinishedRefused(where + " arity disagrees with the entry info");
          }
          out.put("arity", arity);
          List<Object> args = repList(row, "arg_reps", where);
          if (mainGroupOwners.contains(m.binding())) {
            checkMainGroupEntryReps(row, args, m.infos().get(0), where);
          } else {
            boolean refCase = owned.size() > 1 && m.infos().get(0).incomingW() == 0
                && owned.stream().allMatch(n ->
                    methods.get(publicMethods.get(n)).infos().get(0).incomingW() == 0);
            // A REF-case entry carries only reference-bank arguments:
            // the pinned producer spells them lifted (heap closures),
            // unlifted (unboxed-but-heap carriers such as MVar# or
            // ThreadId#, whose state token is erased) or addr (raw
            // addresses kept as references). Word/int ride the word
            // bank and stay refused in a zero-incomingW row, and void
            // never survives erasure into a physical list. The result
            // rides its own lane, so a zero-incomingW entry may still
            // return a word-bank int (readerChild's Int#); the Linker
            // still enforces manifest-emission equality downstream.
            if (refCase && (args.size() != m.infos().get(0).incomingR()
                || !args.stream().allMatch(REF_CASE_ARG_REPS::contains)
                || !row.containsKey("result_reps")
                || !REF_CASE_RESULT_REPS.contains(repList(row, "result_reps", where)))) {
              throw new FinishedModuleReplay.FinishedRefused(where + " REF case entry representations disagree");
            }
          }
          out.put("arg_reps", args);
          if (row.containsKey("result_reps")) {
            out.put("result_reps", repList(row, "result_reps", where));
          }
        } else {
          EnvelopeJson.exactKeys(row,
              List.of("id", "kind", "label", "refs"), where,
              List.of("id", "kind", "label", "refs"));
        }
      } else if (kind.equals("addr")) {
        EnvelopeJson.exactKeys(row,
            List.of("bytes", "id", "kind", "refs"), where,
            List.of("bytes", "id", "kind", "refs"));
        out.put("bytes", EnvelopeJson.str(row.get("bytes"), where + ".bytes"));
      } else if (kind.equals("static")) {
        EnvelopeJson.exactKeys(row, List.of("id", "kind", "refs"), where,
            List.of("id", "kind", "refs"));
      } else if (kind.equals("function") || kind.equals("caf")) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " names a non-method " + kind + " binding");
      } else {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " has unknown kind: " + kind);
      }
      rows.add(out);
    }
    for (int n = 0; n < seen.size(); n++) {
      if (!seen.get(n)) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope.manifest.bindings is missing the method binding "
                + methods.get(publicMethods.get(n)).name());
      }
    }
    return rows;
  }

  /** Renders one binding identity canonically for record-equality. */
  private static String renderBinding(FinishedModuleReplay.Binding binding) {
    Map<String, Object> id = new LinkedHashMap<>();
    id.put("entity", binding.entity());
    id.put("unit", binding.unit());
    id.put("module", binding.module());
    id.put("name", binding.name());
    id.put("ns", binding.ns());
    if (binding.ord() != null) {
      id.put("ord", binding.ord());
    }
    if (binding.parent() != null) {
      id.put("parent", binding.parent());
    }
    try {
      return Json.render(id);
    } catch (IllegalArgumentException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          "method binding is not canonical JSON");
    }
  }

  /** Sorts rendered refs exactly like {@code Codegen.manifest}. */
  private static List<Object> sortedRefs(List<Object> refs, String where) {
    TreeSet<String> sorted = new TreeSet<>();
    for (int i = 0; i < refs.size(); i++) {
      if (!(refs.get(i) instanceof Map)) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + ".refs[" + i + "] is not an object");
      }
      try {
        sorted.add(Json.render(refs.get(i)));
      } catch (IllegalArgumentException e) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + ".refs[" + i + "] is not canonical JSON");
      }
    }
    List<Object> out = new ArrayList<>();
    for (String key : sorted) {
      try {
        out.add(Json.parse(key.getBytes(StandardCharsets.UTF_8)));
      } catch (Json.Refused e) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " ref re-parse failed: " + e.getMessage());
      }
    }
    return out;
  }

  /** Reads a non-negative manifest integer. */
  private static int rowInt(Map<String, Object> row, String key, String where) {
    int value = EnvelopeJson.num(
        EnvelopeJson.req(row, key, where), where + "." + key);
    if (value < 0) {
      throw new FinishedModuleReplay.FinishedRefused(
          where + "." + key + " is negative");
    }
    return value;
  }

  /** Reads a representation list (every element a string). */
  private static List<Object> repList(
      Map<String, Object> row, String key, String where) {
    List<Object> raw = EnvelopeJson.arr(
        EnvelopeJson.req(row, key, where), where + "." + key);
    List<Object> out = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      out.add(EnvelopeJson.str(raw.get(i), where + "." + key + "[" + i + "]"));
    }
    return out;
  }

  /** Decodes a binding-identity array for the module spec. */
  private static List<FinishedModuleReplay.Binding> identities(
      Object value, String what) {
    List<Object> raw = EnvelopeJson.arr(value, what);
    List<FinishedModuleReplay.Binding> out = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      out.add(identity(raw.get(i), what + "[" + i + "]"));
    }
    return out;
  }

  /** Decodes one seven-field binding identity (closed shape). */
  private static FinishedModuleReplay.Binding identity(Object value, String what) {
    Map<String, Object> m = EnvelopeJson.obj(value, what);
    EnvelopeJson.exactKeys(m,
        List.of("entity", "module", "name", "ns", "unit"),
        what, List.of("entity", "module", "name", "ns", "ord", "parent",
            "unit"));
    Integer ord = null;
    if (m.containsKey("ord")) {
      int n = EnvelopeJson.num(m.get("ord"), what + ".ord");
      if (n < 0) {
        throw new FinishedModuleReplay.FinishedRefused(what + ".ord is negative");
      }
      ord = n;
    }
    String parent = null;
    if (m.containsKey("parent")) {
      parent = EnvelopeJson.str(m.get("parent"), what + ".parent");
    }
    return new FinishedModuleReplay.Binding(
        EnvelopeJson.nonEmpty(EnvelopeJson.str(m.get("entity"), what + ".entity"),
            what + ".entity"),
        EnvelopeJson.nonEmpty(EnvelopeJson.str(m.get("unit"), what + ".unit"),
            what + ".unit"),
        EnvelopeJson.nonEmpty(EnvelopeJson.str(m.get("module"), what + ".module"),
            what + ".module"),
        EnvelopeJson.nonEmpty(EnvelopeJson.str(m.get("name"), what + ".name"),
            what + ".name"),
        EnvelopeJson.nonEmpty(EnvelopeJson.str(m.get("ns"), what + ".ns"),
            what + ".ns"),
        ord, parent);
  }

  /** Validates the manifest import rows; the spec feeds from the raw top-level list. */
  private static List<Map<String, Object>> importRows(Object value) {
    List<Object> raw = EnvelopeJson.arr(value, "envelope.manifest.imports");
    List<Map<String, Object>> rows = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      String where = "envelope.manifest.imports[" + i + "]";
      Map<String, Object> row = EnvelopeJson.obj(raw.get(i), where);
      EnvelopeJson.exactKeys(row,
          List.of("arg_reps", "arity", "id"), where,
          List.of("arg_reps", "arity", "id", "result_reps"));
      Map<String, Object> out = new LinkedHashMap<>();
      out.put("id", EnvelopeJson.obj(
          EnvelopeJson.req(row, "id", where), where + ".id"));
      out.put("arity", rowInt(row, "arity", where));
      out.put("arg_reps", repList(row, "arg_reps", where));
      // Mirrors Codegen.manifest: result_reps only when present.
      if (row.containsKey("result_reps")) {
        out.put("result_reps", repList(row, "result_reps", where));
      }
      rows.add(out);
    }
    return rows;
  }

  /** Validates the manifest static-slot rows (Codegen static-kind vocabulary). */
  private static List<Map<String, Object>> staticRows(Object value) {
    List<Object> raw = EnvelopeJson.arr(value, "envelope.manifest.statics");
    List<Map<String, Object>> rows = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      String where = "envelope.manifest.statics[" + i + "]";
      Map<String, Object> row = EnvelopeJson.obj(raw.get(i), where);
      EnvelopeJson.exactKeys(row, List.of("id", "kind"), where,
          List.of("id", "kind"));
      String kind = EnvelopeJson.str(row.get("kind"), where + ".kind");
      if (!kind.equals("binding") && !kind.equals("constructor")
          && !kind.equals("caf") && !kind.equals("addr")
          && !kind.equals("closure")) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " has unknown static kind: " + kind);
      }
      Map<String, Object> id = EnvelopeJson.obj(
          EnvelopeJson.req(row, "id", where), where + ".id");
      if (kind.equals("closure")) {
        FinishedModuleReplay.Binding target = identity(id, where + ".id");
        if (!target.entity().equals("binding") || !target.ns().equals("v")) {
          throw new FinishedModuleReplay.FinishedRefused(
              where + " closure target is not a lifted binding identity");
        }
      }
      Map<String, Object> out = new LinkedHashMap<>();
      out.put("id", id);
      out.put("kind", kind);
      rows.add(out);
    }
    return rows;
  }

  /** Validates the manifest constructor-descriptor rows. */
  private static List<Map<String, Object>> constructorRows(Object value) {
    List<Object> raw = EnvelopeJson.arr(value, "envelope.manifest.constructors");
    List<Map<String, Object>> rows = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      String where = "envelope.manifest.constructors[" + i + "]";
      Map<String, Object> row = EnvelopeJson.obj(raw.get(i), where);
      EnvelopeJson.exactKeys(row, List.of("field_reps", "id", "tag"), where,
          List.of("field_reps", "id", "tag"));
      Map<String, Object> out = new LinkedHashMap<>();
      out.put("id", EnvelopeJson.obj(
          EnvelopeJson.req(row, "id", where), where + ".id"));
      out.put("tag", rowInt(row, "tag", where));
      out.put("field_reps", repList(row, "field_reps", where));
      rows.add(out);
    }
    return rows;
  }

  /** Extracts full constructor identities from validated rows in manifest order. */
  private static List<FinishedModuleReplay.Binding> constructorBindings(
      List<Map<String, Object>> rows) {
    List<FinishedModuleReplay.Binding> bindings = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      String where = "envelope.manifest.constructors[" + i + "].id";
      FinishedModuleReplay.Binding binding = identity(rows.get(i).get("id"), where);
      if (!binding.entity().equals("constructor") || !binding.ns().equals("d")) {
        throw new FinishedModuleReplay.FinishedRefused(
            where + " is not a data-constructor identity");
      }
      bindings.add(binding);
    }
    return List.copyOf(bindings);
  }

  /** Retains exact constructor layout rows in the same order as the module {@code cons} table. */
  private static List<ConstructorLayoutContext> constructorLayouts(
      List<Map<String, Object>> rows) {
    List<ConstructorLayoutContext> layouts = new ArrayList<>();
    for (int i = 0; i < rows.size(); i++) {
      Map<String, Object> row = rows.get(i);
      List<String> fieldReps = new ArrayList<>();
      List<Object> rawReps = EnvelopeJson.arr(row.get("field_reps"),
          "envelope.manifest.constructors[" + i + "].field_reps");
      for (Object rep : rawReps) {
        fieldReps.add(EnvelopeJson.str(rep,
            "envelope.manifest.constructors[" + i + "].field_reps"));
      }
      layouts.add(new ConstructorLayoutContext(
          identity(row.get("id"), "envelope.manifest.constructors[" + i + "].id"),
          rowInt(row, "tag", "envelope.manifest.constructors[" + i + "]"), fieldReps));
    }
    return List.copyOf(layouts);
  }

  /** Validates the manifest static-definition rows (Codegen static-argument shapes). */
  private static List<Map<String, Object>> staticDefRows(Object value) {
    List<Object> raw = EnvelopeJson.arr(value, "envelope.manifest.static_defs");
    List<Map<String, Object>> rows = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      String where = "envelope.manifest.static_defs[" + i + "]";
      Map<String, Object> row = EnvelopeJson.obj(raw.get(i), where);
      EnvelopeJson.exactKeys(row, List.of("args", "con", "id"), where,
          List.of("args", "con", "id"));
      Map<String, Object> out = new LinkedHashMap<>();
      out.put("id", EnvelopeJson.obj(
          EnvelopeJson.req(row, "id", where), where + ".id"));
      out.put("con", EnvelopeJson.obj(
          EnvelopeJson.req(row, "con", where), where + ".con"));
      out.put("args", staticArgs(EnvelopeJson.arr(
          EnvelopeJson.req(row, "args", where), where + ".args"), where));
      rows.add(out);
    }
    return rows;
  }

  /** Validates one static-definition argument row. */
  private static List<Object> staticArgs(List<Object> raw, String where) {
    List<Object> out = new ArrayList<>();
    for (int i = 0; i < raw.size(); i++) {
      String at = where + ".args[" + i + "]";
      Map<String, Object> arg = EnvelopeJson.obj(raw.get(i), at);
      if (arg.containsKey("word")) {
        EnvelopeJson.exactKeys(arg, List.of("word"), at, List.of("word"));
        out.add(Map.of("word", staticWord(arg.get("word"), at)));
      } else if (arg.containsKey("null_addr")) {
        // Static null address marker: the exact singleton, boolean TRUE
        // only (the same shape Codegen.manifest carries verbatim).
        EnvelopeJson.exactKeys(arg, List.of("null_addr"), at,
            List.of("null_addr"));
        if (!Boolean.TRUE.equals(arg.get("null_addr"))) {
          throw new FinishedModuleReplay.FinishedRefused(
              at + " null_addr is not true");
        }
        out.add(Map.of("null_addr", Boolean.TRUE));
      } else if (arg.containsKey("label")) {
        EnvelopeJson.exactKeys(arg, List.of("label"), at, List.of("label"));
        out.add(Map.of("label",
            EnvelopeJson.str(arg.get("label"), at + ".label")));
      } else if (arg.containsKey("static")) {
        EnvelopeJson.exactKeys(arg, List.of("kind", "static"), at,
            List.of("kind", "static"));
        Map<String, Object> ref = new LinkedHashMap<>();
        ref.put("static", EnvelopeJson.obj(arg.get("static"), at + ".static"));
        ref.put("kind", EnvelopeJson.str(arg.get("kind"), at + ".kind"));
        out.add(ref);
      } else {
        throw new FinishedModuleReplay.FinishedRefused(
            at + " is not a static-definition argument");
      }
    }
    return out;
  }

  /** Validates a static word as a canonical signed decimal long bit pattern. */
  static String staticWord(Object value, String at) {
    String text = EnvelopeJson.str(value, at + ".word");
    try {
      if (!Long.toString(Long.parseLong(text)).equals(text)) {
        throw new FinishedModuleReplay.FinishedRefused(
            at + ".word is not a canonical signed decimal long");
      }
    } catch (NumberFormatException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          at + ".word is out of range");
    }
    return text;
  }

  /**
   * Renders the link manifest as an exact mechanical mirror of {@code
   * Codegen.manifest} for this slice: the LinkedHashMap order is
   * format, version, rts_abi, unit, module, class, bindings, imports,
   * statics, constructors, static_defs, and the ABI tag comes from
   * {@link Abi#RTS_ABI}.
   */
  private static String renderManifest(
      String unit, String module, String className,
      List<Map<String, Object>> bindings, List<Map<String, Object>> imports,
      List<Map<String, Object>> statics, List<Map<String, Object>> constructors,
      List<Map<String, Object>> staticDefs) {
    Map<String, Object> manifest = new LinkedHashMap<>();
    manifest.put("format", "ghc-jvm-link");
    manifest.put("version", 2);
    manifest.put("rts_abi", Abi.RTS_ABI);
    manifest.put("unit", unit);
    manifest.put("module", module);
    manifest.put("class", className);
    manifest.put("bindings", new ArrayList<>(bindings));
    manifest.put("imports", new ArrayList<>(imports));
    manifest.put("statics", new ArrayList<>(statics));
    manifest.put("constructors", new ArrayList<>(constructors));
    manifest.put("static_defs", new ArrayList<>(staticDefs));
    try {
      return Json.render(manifest);
    } catch (IllegalArgumentException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          "manifest is not canonical JSON: " + e.getMessage());
    }
  }

  /**
   * Renders the entry record exactly as {@code Main.recordEntry}: the
   * envelope-carried declaring module, the envelope-carried root entry
   * id (already pinned to the {@code :Main.main} root by {@code
   * checkRootEntry}), {@code io} true, schema 1. Both travel from the
   * envelope, they are never re-spelled here.
   */
  private static String renderEntry(
      String declaringModule, Map<String, Object> id) {
    Map<String, Object> record = new TreeMap<>();
    record.put("declaring_module", declaringModule);
    record.put("entry", id);
    record.put("io", Boolean.TRUE);
    record.put("schema", 1);
    try {
      return Json.render(record);
    } catch (IllegalArgumentException e) {
      throw new FinishedModuleReplay.FinishedRefused(
          "entry record is not canonical JSON: " + e.getMessage());
    }
  }

  /**
   * Appends the owned entries into the program JAR atomically: the
   * staging temp is uniquely created in the JAR's own directory
   * (mkstemp-style, mirroring {@code Main.writeTargetRecord}: no fixed
   * sibling name is ever clobbered and no preexisting symlink is
   * followed), existing entries are staged to it with their bytes,
   * times, and methods preserved, then the owned entries follow in
   * sorted order with the fixed compiler entry time, and the temp is
   * renamed over the JAR. A JAR output that is itself a symlink refuses
   * before anything is created, so the preserve-then-rename never
   * follows symlinks; only the owned temp is ever deleted. An owned
   * name already present in the input refuses before the move; any
   * failure deletes the temp and leaves the input untouched.
   */
  private static void appendOwned(Path jar, Map<String, byte[]> owned)
      throws IOException {
    if (Files.isSymbolicLink(jar)) {
      throw new IOException(
          "jar output is a symlink; refusing to follow it: " + jar);
    }
    Path dir = jar.toAbsolutePath().getParent();
    if (dir == null) {
      throw new IOException("jar output has no parent directory: " + jar);
    }
    Path tmp = Files.createTempFile(dir, ".envelope", ".new");
    try {
      ZipFile in = null;
      try {
        if (Files.exists(jar)) {
          in = new ZipFile(jar.toFile());
        }
        try (OutputStream os = Files.newOutputStream(tmp);
            ZipOutputStream out = new ZipOutputStream(os)) {
          if (in != null) {
            Enumeration<? extends ZipEntry> entries = in.entries();
            while (entries.hasMoreElements()) {
              ZipEntry src = entries.nextElement();
              if (owned.containsKey(src.getName())) {
                throw new IOException(
                    "jar already owns entry " + src.getName());
              }
              ZipEntry dst = new ZipEntry(src.getName());
              if (src.getTimeLocal() != null) {
                dst.setTimeLocal(src.getTimeLocal());
              }
              dst.setMethod(src.getMethod());
              if (src.getMethod() == ZipEntry.STORED) {
                dst.setSize(src.getSize());
                dst.setCrc(src.getCrc());
              }
              dst.setComment(src.getComment());
              dst.setExtra(src.getExtra());
              out.putNextEntry(dst);
              try (java.io.InputStream data = in.getInputStream(src)) {
                data.transferTo(out);
              }
              out.closeEntry();
            }
          }
          for (String name : new TreeMap<>(owned).keySet()) {
            ZipEntry z = new ZipEntry(name);
            z.setTimeLocal(ENTRY_TIME);
            out.putNextEntry(z);
            out.write(owned.get(name));
            out.closeEntry();
          }
        }
      } finally {
        if (in != null) {
          in.close();
        }
      }
      Files.move(tmp, jar,
          java.nio.file.StandardCopyOption.REPLACE_EXISTING,
          java.nio.file.StandardCopyOption.ATOMIC_MOVE);
    } catch (IOException | RuntimeException e) {
      Files.deleteIfExists(tmp);
      throw e;
    }
  }

  /**
   * Minimal strict JSON reader for the envelope document, mirroring
   * {@code FinishedModuleReplay}'s private reader behavior (objects,
   * arrays, strings with the standard escapes, integers, {@code true},
   * {@code false}, {@code null}; duplicate keys and trailing content
   * refused; nesting past 64 refused). It lives here rather than
   * reusing that reader because the reader is private to {@code
   * FinishedModuleReplay} and this file may not widen another file's
   * surface. One documented divergence: integral values that fit in
   * an {@code int} come back as {@link Integer} (larger ones as {@link
   * Long}, fractional ones as {@link Double}), so the decoded method
   * documents re-render through the method-only signed-integer renderer.
   * RTS metadata retains its separate non-negative int32 canonical JSON
   * contract. Fractional and out-of-int64 values still fail closed.
   */
  static final class EnvelopeJson {
    /** Maximum nesting depth, matching the method reader. */
    private static final int MAX_DEPTH = 64;

    private final String text;
    private int pos;

    private EnvelopeJson(String text) {
      this.text = text;
    }

    /** Parses one complete JSON value; refuses trailing content. */
    static Object parse(String text) {
      EnvelopeJson reader = new EnvelopeJson(text);
      Object value = reader.value(0);
      reader.ws();
      if (reader.pos != text.length()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope JSON has trailing content at offset " + reader.pos);
      }
      return value;
    }

    /** Casts to object or fails with a refusal, never a cast error. */
    static Map<String, Object> obj(Object value, String what) {
      if (value instanceof Map<?, ?> map) {
        @SuppressWarnings("unchecked")
        Map<String, Object> typed = (Map<String, Object>) map;
        return typed;
      }
      throw new FinishedModuleReplay.FinishedRefused(what + " must be a JSON object");
    }

    /** Casts to array or fails with a refusal, never a cast error. */
    static List<Object> arr(Object value, String what) {
      if (value instanceof List<?> list) {
        @SuppressWarnings("unchecked")
        List<Object> typed = (List<Object>) list;
        return typed;
      }
      throw new FinishedModuleReplay.FinishedRefused(what + " must be a JSON array");
    }

    /** Casts to string or fails with a refusal, never a cast error. */
    static String str(Object value, String what) {
      if (value instanceof String text) {
        return text;
      }
      throw new FinishedModuleReplay.FinishedRefused(what + " must be a JSON string");
    }

    /** Casts to int or fails with a refusal, never a cast error. */
    static int num(Object value, String what) {
      if (value instanceof Integer n) {
        return n;
      }
      throw new FinishedModuleReplay.FinishedRefused(what + " must be a JSON number");
    }

    /** Requires a present key. */
    static Object req(Map<String, Object> map, String key, String what) {
      if (!map.containsKey(key)) {
        throw new FinishedModuleReplay.FinishedRefused(
            what + " is missing \"" + key + "\"");
      }
      return map.get(key);
    }

    /** Requires a non-empty string. */
    static String nonEmpty(String text, String what) {
      if (text.isEmpty()) {
        throw new FinishedModuleReplay.FinishedRefused(what + " is empty");
      }
      return text;
    }

    /** Requires exactly the allowed keys with all required keys present. */
    static void exactKeys(
        Map<String, Object> map, List<String> required, String what,
        List<String> allowed) {
      for (String key : required) {
        if (!map.containsKey(key)) {
          throw new FinishedModuleReplay.FinishedRefused(
              what + " is missing \"" + key + "\"");
        }
      }
      for (String key : map.keySet()) {
        if (!allowed.contains(key)) {
          throw new FinishedModuleReplay.FinishedRefused(
              what + " has unknown key \"" + key + "\"");
        }
      }
    }

    /** Requires exactly the given keys. */
    static void exactKeys(Map<String, Object> map, List<String> keys, String what) {
      exactKeys(map, keys, what, keys);
    }

    private Object value(int depth) {
      if (depth > MAX_DEPTH) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope JSON nests deeper than " + MAX_DEPTH);
      }
      ws();
      if (pos >= text.length()) {
        throw new FinishedModuleReplay.FinishedRefused(
            "unexpected end of envelope JSON input");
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
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON object key must be a string");
        }
        String key = string();
        if (out.containsKey(key)) {
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON duplicate object key `" + key + "`");
        }
        ws();
        if (pos >= text.length() || text.charAt(pos) != ':') {
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON object key `" + key + "` lacks `:`");
        }
        pos++;
        out.put(key, value(depth + 1));
        ws();
        if (pos >= text.length()) {
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON object ends mid-entry");
        }
        char c = text.charAt(pos++);
        if (c == ',') {
          continue;
        }
        if (c == '}') {
          return out;
        }
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope JSON object wants `,` or `}`, got `" + c + "`");
      }
    }

    private List<Object> array(int depth) {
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
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON array ends mid-entry");
        }
        char c = text.charAt(pos++);
        if (c == ',') {
          continue;
        }
        if (c == ']') {
          return out;
        }
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope JSON array wants `,` or `]`, got `" + c + "`");
      }
    }

    private String string() {
      StringBuilder sb = new StringBuilder();
      pos++;
      while (true) {
        if (pos >= text.length()) {
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON string is unterminated");
        }
        char c = text.charAt(pos++);
        if (c == '"') {
          return sb.toString();
        }
        if (c == '\\') {
          if (pos >= text.length()) {
            throw new FinishedModuleReplay.FinishedRefused(
                "envelope JSON string ends mid-escape");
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
                throw new FinishedModuleReplay.FinishedRefused(
                    "envelope JSON short \\u escape");
              }
              int cp = 0;
              for (int i = 0; i < 4; i++) {
                int d = Character.digit(text.charAt(pos++), 16);
                if (d < 0) {
                  throw new FinishedModuleReplay.FinishedRefused(
                      "envelope JSON bad \\u escape");
                }
                cp = cp * 16 + d;
              }
              sb.append((char) cp);
            }
            default -> throw new FinishedModuleReplay.FinishedRefused(
                "envelope JSON bad escape `\\" + e + "`");
          }
          continue;
        }
        if (c < 0x20) {
          throw new FinishedModuleReplay.FinishedRefused(
              "envelope JSON raw control char in string");
        }
        sb.append(c);
      }
    }

    private Object literal(String word, Object value) {
      if (text.startsWith(word, pos)) {
        pos += word.length();
        return value;
      }
      throw new FinishedModuleReplay.FinishedRefused(
          "envelope JSON bad literal near offset " + pos);
    }

    private Object number() {
      int start = pos;
      if (pos < text.length() && text.charAt(pos) == '-') {
        pos++;
      }
      while (pos < text.length() && Character.isDigit(text.charAt(pos))) {
        pos++;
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
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope JSON bad number near offset " + start);
      }
      if (integral) {
        try {
          long parsed = Long.parseLong(raw);
          if (parsed >= Integer.MIN_VALUE && parsed <= Integer.MAX_VALUE) {
            return Integer.valueOf((int) parsed);
          }
          return Long.valueOf(parsed);
        } catch (NumberFormatException e) {
          return Double.valueOf(raw);
        }
      }
      try {
        return Double.valueOf(raw);
      } catch (NumberFormatException e) {
        throw new FinishedModuleReplay.FinishedRefused(
            "envelope JSON bad number `" + raw + "`");
      }
    }

    private void ws() {
      while (pos < text.length()) {
        char c = text.charAt(pos);
        if (c == ' ' || c == '\t' || c == '\n' || c == '\r') {
          pos++;
        } else {
          return;
        }
      }
    }
  }
}
