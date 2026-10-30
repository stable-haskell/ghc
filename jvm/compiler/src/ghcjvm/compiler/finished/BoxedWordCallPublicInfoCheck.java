// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/**
 * Public-info probe for the boxed-word-call profile: the helper worker
 * entry stays public while the Main entry/resume pair splits into a
 * public entry and a {@code bN} resume.
 *
 * <p>Both envelopes run through the production path only:
 * {@link ModuleEnvelopeMain#buildEntries(byte[])} assembles the entries,
 * {@link Loader#verify(String, String)} and {@link Loader#load(String,
 * String)} check and define every built class (mirroring {@code
 * ByteArrayLifecycleEnvelopeCheck}), each methods row decodes via {@link
 * FinishedModuleReplay#decode(String)}, and the module
 * class named by the envelope top-level {@code class} key is
 * instantiated through its {@code (Info[], Object[], Info[])} constructor
 * with manifest-sized arrays from the top-level {@code imports}, {@code
 * statics}, and {@code manifest.constructors} sizes. Instantiation
 * registers test CAFs in the process-local CafRegistry only; that is
 * constructor behaviour under test, not linking.
 *
 * <p>HELPER: the worker is located structurally as the single FUNCTION
 * method with formal arity 1 and one incoming word (no binding name is
 * ever selected); its info index is the public label, and {@link
 * Code#info(int)} there must carry kind FUNCTION, formal arity 1, one
 * incoming word, and the name derived from that same method's own
 * binding record as {@code binding.module() + "." + binding.name()}
 * plus {@code #ord} exactly when the binding carries an ordinal.
 * MAIN: every THUNK method must expose the same derived pretty name
 * with kind THUNK, and every RETURN_POINT method must keep the {@code
 * b<index>} resume name. The shared-binding discriminator locates the
 * one binding owning both a THUNK and a RETURN_POINT method and reports
 * both names, pinning the entry-public vs resume-bN split. Every
 * inspected method additionally agrees with its decoded kind.
 *
 * <p>Real {@code Linker.link} is out of scope: {@link Code#info(int)} is
 * the exact refused field this probe reads, so no link is attempted.
 *
 * <p>Run from the repository root via {@code
 * compiler-boxed-word-call-public-info-check} with {@code
 * BOXED_WORD_CALL_HELPER_JSON} and {@code BOXED_WORD_CALL_MAIN_JSON}
 * pointing at the two native-produced envelopes.
 */
public final class BoxedWordCallPublicInfoCheck {
  private BoxedWordCallPublicInfoCheck() {}

  private static int checks;
  private static int failures;

  /** Counts one named check, echoing the plan check idiom. */
  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
    }
    System.out.println((ok ? "PASS " : "FAIL ") + name);
  }

  /** One assembled envelope: its decoded methods and instantiated Code. */
  private static final class Loaded {
    final String tag;
    final List<FinishedModuleReplay.FinishedMethod> methods;
    final Code code;

    Loaded(
        String tag, List<FinishedModuleReplay.FinishedMethod> methods, Code code) {
      this.tag = tag;
      this.methods = methods;
      this.code = code;
    }
  }

  /** Maps a decoded info kind to the integer Abi kind Code.info carries. */
  private static int abiKind(FinishedModuleReplay.InfoKind kind) {
    if (kind == FinishedModuleReplay.InfoKind.FUNCTION) {
      return Abi.FUNCTION;
    }
    if (kind == FinishedModuleReplay.InfoKind.RETURN_POINT) {
      return Abi.RETURN_POINT;
    }
    if (kind == FinishedModuleReplay.InfoKind.THUNK) {
      return Abi.THUNK;
    }
    throw new AssertionError("unmapped decoded info kind: " + kind);
  }

  /**
   * The public pretty name derived from a method's own binding record,
   * mirroring the runtime Linker contract: {@code module.name} plus {@code
   * #ord} exactly when the binding carries an ordinal.
   */
  private static String pretty(FinishedModuleReplay.FinishedMethod method) {
    return prettyBinding(method.binding());
  }

  /** The public pretty name derived from one binding record. */
  private static String prettyBinding(FinishedModuleReplay.Binding binding) {
    String base = binding.module() + "." + binding.name();
    return binding.ord() == null ? base : base + "#" + binding.ord();
  }

  /**
   * Runs one envelope through the production assembly/loading path and
   * instantiates its module Code, or null when a fatal gate refuses
   * (the refusal is already recorded as a failed check).
   */
  private static Loaded loadEnvelope(String tag, byte[] envelopeBytes) {
    Map<String, byte[]> entries;
    try {
      entries = ModuleEnvelopeMain.buildEntries(envelopeBytes);
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("production ModuleEnvelopeMain.buildEntries accepts the " + tag + " envelope", false);
      System.out.println("  build refused: " + e.getMessage());
      return null;
    }
    check("production ModuleEnvelopeMain.buildEntries accepts the " + tag + " envelope", true);

    Map<String, byte[]> classes = new TreeMap<>();
    for (Map.Entry<String, byte[]> entry : entries.entrySet()) {
      if (entry.getKey().endsWith(".class")) {
        String internal = entry.getKey().substring(0, entry.getKey().length() - 6);
        check("production builder emits no duplicate class resource " + internal,
            classes.put(internal, entry.getValue()) == null);
      }
    }
    System.out.println("BoxedWordCallPublicInfoCheck: " + tag + " classes=" + classes.size());
    check("the " + tag + " envelope builds at least one class", !classes.isEmpty());
    if (classes.isEmpty()) {
      return null;
    }

    Loader loader = new Loader(Map.copyOf(classes));
    Map<String, Class<?>> loaded = new LinkedHashMap<>();
    for (String internal : classes.keySet()) {
      try {
        loader.verify(internal, internal);
      } catch (Loader.Rejected e) {
        check("production Loader.verify accepts " + internal, false);
        System.out.println("  verify rejected: " + e.getMessage());
        continue;
      }
      check("production Loader.verify accepts " + internal, true);
      Class<?> defined;
      try {
        defined = loader.load(internal, internal);
      } catch (Loader.Rejected e) {
        check("production Loader.load defines " + internal, false);
        System.out.println("  load rejected: " + e.getMessage());
        continue;
      }
      boolean named = internal.replace('/', '.').equals(defined.getName())
          && defined.getClassLoader() == loader;
      check("production Loader.load defines " + internal, named);
      if (named) {
        loaded.put(internal, defined);
      }
    }

    Map<String, Object> root;
    List<Object> rows;
    String classKey;
    int importCount;
    int staticCount;
    int constructorCount;
    try {
      root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelopeBytes, StandardCharsets.UTF_8)),
          "envelope");
      rows = ModuleEnvelopeMain.EnvelopeJson.arr(
          ModuleEnvelopeMain.EnvelopeJson.req(root, "methods", "envelope"), "envelope.methods");
      classKey = ModuleEnvelopeMain.EnvelopeJson.str(
          ModuleEnvelopeMain.EnvelopeJson.req(root, "class", "envelope"), "envelope.class");
      importCount = ModuleEnvelopeMain.EnvelopeJson.arr(
          ModuleEnvelopeMain.EnvelopeJson.req(root, "imports", "envelope"), "envelope.imports")
          .size();
      staticCount = ModuleEnvelopeMain.EnvelopeJson.arr(
          ModuleEnvelopeMain.EnvelopeJson.req(root, "statics", "envelope"), "envelope.statics")
          .size();
      Map<String, Object> manifest = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.req(root, "manifest", "envelope"), "envelope.manifest");
      constructorCount = ModuleEnvelopeMain.EnvelopeJson.arr(
          ModuleEnvelopeMain.EnvelopeJson.req(manifest, "constructors", "envelope.manifest"),
          "envelope.manifest.constructors").size();
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("the " + tag + " envelope exposes its class/methods/tables", false);
      System.out.println("  envelope read refused: " + e.getMessage());
      return null;
    }
    check("the " + tag + " envelope exposes its class/methods/tables", true);

    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    try {
      for (Object row : rows) {
        methods.add(FinishedModuleReplay.decode(ModuleEnvelopeMain.renderMethodJson(row)));
      }
    } catch (FinishedModuleReplay.FinishedRefused e) {
      check("the " + tag + " envelope methods decode", false);
      System.out.println("  method decode refused: " + e.getMessage());
      return null;
    }
    check("the " + tag + " envelope methods decode (" + methods.size() + ")", !methods.isEmpty());
    if (methods.isEmpty()) {
      return null;
    }

    Class<?> module = loaded.get(classKey);
    check("the " + tag + " top-level class key resolves to a built class", module != null);
    if (module == null) {
      return null;
    }
    Code code;
    try {
      code = (Code) module.getConstructor(Info[].class, Object[].class, Info[].class).newInstance(
          new Info[importCount], new Object[staticCount], new Info[constructorCount]);
    } catch (ReflectiveOperationException | LinkageError e) {
      check("the " + tag + " module Code instantiates", false);
      System.out.println("  instantiation failed: " + e);
      return null;
    }
    check("the " + tag + " module Code instantiates", code != null);
    if (code == null) {
      return null;
    }
    return new Loaded(tag, methods, code);
  }

  /** HELPER: the arity-1 incomingW-1 FUNCTION worker stays public. */
  private static void helperWorkerChecks(Loaded helper) {
    FinishedModuleReplay.FinishedMethod worker = null;
    FinishedModuleReplay.MethodInfo workerInfo = null;
    int workerCount = 0;
    for (FinishedModuleReplay.FinishedMethod method : helper.methods) {
      for (FinishedModuleReplay.MethodInfo info : method.infos()) {
        if (info.kind() == FinishedModuleReplay.InfoKind.FUNCTION
            && info.formalArity() == 1
            && info.incomingW() == 1) {
          worker = method;
          workerInfo = info;
          workerCount++;
        }
      }
    }
    check("helper carries exactly one FUNCTION arity-1 incomingW-1 worker", workerCount == 1);
    if (workerCount != 1 || worker == null || workerInfo == null) {
      return;
    }
    int label = workerInfo.index();
    Info info = helper.code.info(label);
    String expected = pretty(worker);
    System.out.println("BoxedWordCallPublicInfoCheck: helper worker b"
        + label + " public name " + info.name);
    check("helper worker Code.info(" + label + ") has kind FUNCTION", info.kind == Abi.FUNCTION);
    check("helper worker Code.info(" + label + ") has formal arity 1", info.formalArity == 1);
    check("helper worker Code.info(" + label + ") has one incoming word", info.wordArgs == 1);
    check("helper worker Code.info(" + label + ") name equals the derived pretty form",
        expected.equals(info.name));
  }

  /** MAIN: THUNK entries stay public, RETURN_POINT resumes stay bN. */
  private static void mainEntryResumeChecks(Loaded main) {
    int thunks = 0;
    int resumes = 0;
    for (FinishedModuleReplay.FinishedMethod method : main.methods) {
      for (FinishedModuleReplay.MethodInfo decoded : method.infos()) {
        Info info = main.code.info(decoded.index());
        if (decoded.kind() == FinishedModuleReplay.InfoKind.THUNK) {
          thunks++;
          check("main THUNK b" + decoded.index() + " Code.info name is the derived pretty form",
              info.kind == Abi.THUNK && pretty(method).equals(info.name));
        } else if (decoded.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT) {
          resumes++;
          check("main RETURN_POINT b" + decoded.index() + " Code.info name preserves bN",
              info.kind == Abi.RETURN_POINT && ("b" + decoded.index()).equals(info.name));
        }
      }
    }
    check("main carries at least one THUNK entry", thunks > 0);
    check("main carries at least one RETURN_POINT resume", resumes > 0);
  }

  /** MAIN: the one binding owning both entry and resume pins the split. */
  private static void sharedBindingChecks(Loaded main) {
    Map<FinishedModuleReplay.Binding, List<FinishedModuleReplay.FinishedMethod>> byBinding =
        new LinkedHashMap<>();
    for (FinishedModuleReplay.FinishedMethod method : main.methods) {
      byBinding.computeIfAbsent(method.binding(), _ -> new ArrayList<>()).add(method);
    }
    FinishedModuleReplay.Binding shared = null;
    int sharedCount = 0;
    for (Map.Entry<FinishedModuleReplay.Binding,
        List<FinishedModuleReplay.FinishedMethod>> entry : byBinding.entrySet()) {
      boolean hasThunk = false;
      boolean hasResume = false;
      for (FinishedModuleReplay.FinishedMethod method : entry.getValue()) {
        for (FinishedModuleReplay.MethodInfo info : method.infos()) {
          if (info.kind() == FinishedModuleReplay.InfoKind.THUNK) {
            hasThunk = true;
          }
          if (info.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT) {
            hasResume = true;
          }
        }
      }
      if (hasThunk && hasResume) {
        shared = entry.getKey();
        sharedCount++;
      }
    }
    check("main carries exactly one shared THUNK+RETURN_POINT binding", sharedCount == 1);
    if (sharedCount != 1 || shared == null) {
      return;
    }
    String entryName = null;
    String resumeName = null;
    for (FinishedModuleReplay.FinishedMethod method : byBinding.get(shared)) {
      for (FinishedModuleReplay.MethodInfo decoded : method.infos()) {
        Info info = main.code.info(decoded.index());
        if (decoded.kind() == FinishedModuleReplay.InfoKind.THUNK) {
          entryName = info.name;
        }
        if (decoded.kind() == FinishedModuleReplay.InfoKind.RETURN_POINT) {
          resumeName = info.name;
        }
      }
    }
    System.out.println("BoxedWordCallPublicInfoCheck: shared binding " + shared.module() + "."
        + shared.name() + " entry " + entryName + " resume " + resumeName);
    check("shared entry stays public while the resume stays bN",
        entryName != null
            && entryName.equals(prettyBinding(shared))
            && resumeName != null
            && resumeName.startsWith("b"));
  }

  /** Every inspected method agrees with its decoded kind. */
  private static void kindAgreementChecks(Loaded loaded) {
    for (FinishedModuleReplay.FinishedMethod method : loaded.methods) {
      for (FinishedModuleReplay.MethodInfo decoded : method.infos()) {
        Info info = loaded.code.info(decoded.index());
        check(loaded.tag + " b" + decoded.index() + " Code.info kind matches the decoded kind",
            info.kind == abiKind(decoded.kind()));
      }
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 2) {
      System.err.println(
          "usage: ghcjvm.compiler.finished.BoxedWordCallPublicInfoCheck HELPER.json MAIN.json");
      System.exit(2);
      return;
    }
    Path helperPath = Path.of(args[0]);
    Path mainPath = Path.of(args[1]);
    if (!Files.isRegularFile(helperPath) || !Files.isRegularFile(mainPath)) {
      System.err.println(
          "ghcjvm.compiler.finished.BoxedWordCallPublicInfoCheck: both HELPER.json and MAIN.json"
              + " must be regular files");
      System.err.println(
          "usage: ghcjvm.compiler.finished.BoxedWordCallPublicInfoCheck HELPER.json MAIN.json");
      System.exit(2);
      return;
    }
    Loaded helper = loadEnvelope("helper", Files.readAllBytes(helperPath));
    Loaded main = loadEnvelope("main", Files.readAllBytes(mainPath));
    if (helper != null) {
      helperWorkerChecks(helper);
      kindAgreementChecks(helper);
    }
    if (main != null) {
      mainEntryResumeChecks(main);
      sharedBindingChecks(main);
      kindAgreementChecks(main);
    }
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " boxed-word-call public-info checks failed");
    }
    System.out.println("BoxedWordCallPublicInfoCheck: " + checks + " checks passed");
  }
}
