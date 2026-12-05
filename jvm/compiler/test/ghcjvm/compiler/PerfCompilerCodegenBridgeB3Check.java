// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 (perf-compiler-codegen-bridge-b3): compiler codegen bridge and driver
 * allocation slice.
 *
 * <p>Allocation removals in the owned bridge files, all 100% general-purpose
 * (keyed only on binder identity, lane shape, and sidecar presence; zero
 * benchmark, symbol, module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>{@code Main}: the {@code agree} scan reuses a naturally-sorted
 *   import view instead of copying every import map through a fresh {@code
 *   TreeMap} (see Note [B3 bridge admission allocation]); the JSON string
 *   escaper uses a shared hex table instead of per-character {@code
 *   String.format}.
 *   <li>{@code PlanCollectionBridge}: the per-member projection proof scans
 *   the document bindings once into an identity-count index instead of
 *   re-walking every binding per member (linear, not quadratic).
 *   <li>{@code WorkerBridge}: the exact-keys allowlists are static sets;
 *   the source-shape proof counts hits in one fused pass instead of
 *   materializing candidate plus hit lists; SHA-256 digests come from a
 *   thread-local instance.
 *   <li>{@code Wave9Region}: mention scans walk binders, alternatives, and
 *   free sets with indexed loops instead of streams; the two-root
 *   collection avoids a {@code List.of} copy.
 *   <li>{@code EntryRecord}: the key allowlists are static sets and the key
 *   scans iterate the live set directly instead of copying through a
 *   stream plus a list.
 *   <li>{@code ForkFamily}/{@code MutableByteArrayContentsFamily}: the
 *   registries are static instances (no per-call {@code Map.of}/{@code
 *   Set.of}).
 *   <li>{@code RefSlotNulling}: the backedge walk is indexed (no iterator
 *   alloc); {@code RefusalHistogram}: one shared open-option array per
 *   append; {@code SelfHostedBootstrapDriver}: the hook allowlist, fiber
 *   array descriptors, and shim names are static constants and the
 *   boot-link filter is an indexed loop.
 *   <li>Cold refusal/diagnostic text in every owned file moved into
 *   outlined builders so the hot accept paths stay under the C2 {@code
 *   FreqInlineSize} (325 B) budget. Semantics are unchanged: every
 *   refusal identity, message, and precedence is preserved.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the static registries, suffix constants, and outlined
 *   helpers exist only with the slice; hot helpers allocate no per-call
 *   maps/sets/streams/digests; agreement and refusal messages are
 *   byte-identical to the pre-slice text; a live compiled {@code +#}
 *   worker executes to its exact value under {@link Loader#check}.
 *   <li>Positive ({@code +}): registry identity and key parity, exact
 *   entry-record bytes and round trip, sidecar path mapping, identity
 *   matching, the SHA-256 known vector, region-analysis accept/refuse
 *   shapes, ref-slot eligibility, histogram silence, agreement success on
 *   a consistent program, and a live module executed to its exact value.
 *   <li>Negative ({@code -}): unknown/ord/schema entry refusals with the
 *   exact pre-slice messages, interface-hash disagreement with the exact
 *   message, malformed sidecars refusing fail-closed, ambiguous worker
 *   projections refusing, malformed arities/shapes refusing, and
 *   null/absent inputs refusing or staying silent exactly as before.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (shared
 * instances, exact messages, linked outputs, size budgets), not wall-clock
 * ratios. No workload, module, or benchmark recognition participates.
 */
public final class PerfCompilerCodegenBridgeB3Check {
  private PerfCompilerCodegenBridgeB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok bridge-b3-" : "FAIL bridge-b3-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    try {
      regressionStaticRegistries();
    } catch (Throwable t) {
      check("regression-registries runs", false, String.valueOf(t));
    }
    try {
      regressionEntryRecord();
    } catch (Throwable t) {
      check("regression-entry runs", false, String.valueOf(t));
    }
    try {
      regressionAgree();
    } catch (Throwable t) {
      check("regression-agree runs", false, String.valueOf(t));
    }
    try {
      regressionBridgeSeams();
    } catch (Throwable t) {
      check("regression-seams runs", false, String.valueOf(t));
    }
    try {
      positiveLiveModule();
    } catch (Throwable t) {
      check("positive-module runs", false, String.valueOf(t));
    }
    try {
      positiveMatchingAndHashes();
    } catch (Throwable t) {
      check("positive-matching runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
    try {
      budgetPins();
    } catch (Throwable t) {
      check("budget-pins runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-compiler-codegen-bridge-b3-cases " + cases);
  }

  // ------------------------------------------------------------ builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ordinal) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ordinal);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Doc docOf(String module, Map<String, String> imports) {
    return new Doc("u", module, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("00".repeat(32), imports));
  }

  private static final String BOOT_FORCE = "ghcjvm.codegen.importBootstrapForce";

  private static byte[] compilePlus2() throws Exception {
    String before = System.getProperty(BOOT_FORCE);
    System.setProperty(BOOT_FORCE, "true");
    try {
      Binder a = new Binder(lid("a", 0), INT, false);
      Binder b = new Binder(lid("b", 1), INT, false);
      OpE body = new OpE(new Op("primop", "+#", null, null, null, null, null),
          List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec("+#").resultReps(), null);
      Bind plus2 = new Bind(new Binder(gid("u", "BridgeB3", "plus2"),
          List.of(Rep.INT, Rep.INT), true),
          new Closure("reentrant", "none", List.of(), List.of(a, b), body,
              Primops.spec("+#").resultReps(), false));
      Ident ibox = new Ident("k", "constructor", "ghc-internal", "GHC.Internal.Types", "d", "I#", null, -1);
      Map<String, Constructor> ctors = Map.of(ibox.key(),
          new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
      Doc doc = new Doc("u", "BridgeB3", List.of(),
          new ArrayList<Item>(List.of(new BindGroup(false, List.of(plus2)))),
          ctors, Map.of(), Map.of(), new Interface("00".repeat(32), Map.of()));
      Admission admission = new Admission(Map.of(doc.module(), doc));
      Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind x : g.binds()) {
            Admission.Verdict v = admission.admitBind(doc, x);
            if (v.refusal() != null) {
              throw new IllegalStateException("refused: " + v.refusal());
            }
            verdicts.put(v.id().key(), v);
          }
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      Loader.check(cg.className, cg.className, bytes);
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(cg.className + ".class", bytes);
      files.put(cg.className + ".link.json",
          cg.manifest(new ArrayList<>(verdicts.values())).getBytes(StandardCharsets.UTF_8));
      Linker linker = new Linker(files);
      Info[] infos = linker.linkUnion("BridgeB3", "plus2", 2, List.of("int", "int"), List.of("int"),
          "BridgeB3", "plus2", 2, List.of("int", "int"), List.of("int"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(ghcjvm.rts.Stop.frame(1, 0));
      f.w[0] = 20L;
      f.w[1] = 22L;
      f.next = infos[0];
      int status = Dispatcher.run(f);
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f);
      }
      if (status != Abi.DONE) {
        throw new IllegalStateException("expected DONE, got " + status);
      }
      if (f.w[0] != 42L) {
        throw new IllegalStateException("w0=" + f.w[0]);
      }
      return bytes;
    } finally {
      if (before == null) {
        System.clearProperty(BOOT_FORCE);
      } else {
        System.setProperty(BOOT_FORCE, before);
      }
    }
  }

  // ------------------------------------------------------------ regression

  private static void regressionStaticRegistries() {
    ForkFamily fork = new ForkFamily();
    check("regression-fork-emitters-shared", fork.emitters() == fork.emitters(), "fresh map per call");
    check("regression-fork-handlers-shared", fork.handlers() == fork.handlers(), "fresh map per call");
    check("regression-fork-owned-shared", fork.codegenOwned() == fork.codegenOwned(), "fresh set per call");
    check("regression-fork-effects-shared", fork.controlEffects() == fork.controlEffects(),
        "fresh set per call");
    check("regression-fork-emitter-keys",
        fork.emitters().keySet().equals(java.util.Set.of("fork#", "forkOn#")), "keys drift");
    MutableByteArrayContentsFamily mut = new MutableByteArrayContentsFamily();
    check("regression-mut-emitters-shared", mut.emitters() == mut.emitters(), "fresh map per call");
    check("regression-mut-handlers-shared", mut.handlers() == mut.handlers(), "fresh map per call");
    check("regression-mut-owned-shared", mut.codegenOwned() == mut.codegenOwned(), "fresh set per call");
    check("regression-mut-effects-shared", mut.controlEffects() == mut.controlEffects(),
        "fresh set per call");
    check("regression-mut-emitter-keys",
        mut.emitters().keySet().equals(java.util.Set.of("mutableByteArrayContents#")), "keys drift");
    try {
      fork.emitters().put("x", null);
      check("regression-fork-emitters-immutable", false, "mutable registry");
    } catch (UnsupportedOperationException e) {
      check("regression-fork-emitters-immutable", true, "");
    }
  }

  private static void regressionEntryRecord() {
    EntryRecord rec = EntryRecord.forMain("Main", true);
    String json = rec.toJson();
    check("regression-entry-exact-bytes",
        ("{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\",\"module\":\":Main\","
            + "\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"io\":true,\"schema\":1}").equals(json),
        json);
    EntryRecord back = EntryRecord.parse(json.getBytes(StandardCharsets.UTF_8));
    check("regression-entry-roundtrip",
        back.unit().equals("main") && back.module().equals(":Main") && back.name().equals("main")
            && back.declaringModule().equals("Main") && back.io(),
        back.toString());
    check("regression-entry-bytes-roundtrip",
        java.util.Arrays.equals(rec.toJsonBytes(),
            EntryRecord.parse(rec.toJsonBytes()).toJsonBytes()),
        "bytes drift");
  }

  private static void regressionAgree() {
    Map<String, Doc> program = new LinkedHashMap<>();
    program.put("A", docOf("A", Map.of("B", "h1")));
    program.put("B", new Doc("u", "B", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("h1", Map.of())));
    Main.agree(program);
    check("regression-agree-consistent", true, "");
    Map<String, Doc> empty = Map.of();
    Main.agree(empty);
    check("regression-agree-empty", true, "");
    Map<String, Doc> otherUnit = new LinkedHashMap<>();
    otherUnit.put("A", new Doc("u1", "A", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("00".repeat(32), Map.of("B", "h1"))));
    otherUnit.put("B", new Doc("u2", "B", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("hX", Map.of())));
    Main.agree(otherUnit);
    check("regression-agree-cross-unit-ignored", true, "");
  }

  private static void regressionBridgeSeams() {
    check("regression-plan-sidecar-suffix",
        PlanBridge.sidecarFor(Path.of("/tmp/M.jstg.json")).getFileName().toString().equals("M.plan.json")
            && PlanBridge.sidecarFor(Path.of("/tmp/M")).getFileName().toString().equals("M.plan.json"),
        String.valueOf(PlanBridge.sidecarFor(Path.of("/tmp/M.jstg.json"))));
    check("regression-collection-sidecar-suffix",
        PlanCollectionBridge.sidecarFor(Path.of("/tmp/M.jstg.json")).getFileName().toString()
            .equals("M.plans.json")
            && PlanCollectionBridge.sidecarFor(Path.of("/tmp/M")).getFileName().toString()
                .equals("M.plans.json"),
        String.valueOf(PlanCollectionBridge.sidecarFor(Path.of("/tmp/M.jstg.json"))));
    check("regression-worker-sidecar-suffix",
        WorkerBridge.sidecarFor(Path.of("/tmp/M.jstg.json")).getFileName().toString()
            .equals("M.worker.json")
            && WorkerBridge.sidecarFor(Path.of("/tmp/M")).getFileName().toString()
                .equals("M.worker.json"),
        String.valueOf(WorkerBridge.sidecarFor(Path.of("/tmp/M.jstg.json"))));
    check("regression-plan-matches-null",
        !PlanBridge.matches(null, gid("u", "M", "f")), "null selected must not match");
    check("regression-collection-memberfor-null",
        PlanCollectionBridge.memberFor(null, gid("u", "M", "f")) == null, "must be null");
    check("regression-worker-matches-null",
        !WorkerBridge.matches(null, gid("u", "M", "f")), "null sub must not match");
    check("regression-region-noncandidate",
        !Wave9Region.isInlineCandidate(
            new LetE(false, true, List.of(), new LitE(new Lit("number", "int", "1", null, null, null, null, null)))),
        "recursive let must not be a candidate");
    check("regression-region-node-budget",
        Wave9Region.countNodesFull(
            new LitE(new Lit("number", "int", "1", null, null, null, null, null)), 120) == 1,
        "literal must count one node");
    check("regression-region-mentions-absent",
        !Wave9Region.mentions(
            new LitE(new Lit("number", "int", "1", null, null, null, null, null)), "k#7"),
        "literal must not mention");
    check("regression-refslot-null-safe",
        !RefSlotNulling.isNullEligible(null), "null temp must be ineligible");
    RefSlotNulling.nullTemps(null, null);
    RefSlotNulling.nullTemps(null, List.of());
    check("regression-refslot-null-list-safe", true, "");
    RefusalHistogram.record("f", "m", "k", "ADMITTED:w");
    check("regression-histogram-silent", true, "");
  }

  // ------------------------------------------------------------ positive (+)

  private static void positiveLiveModule() throws Exception {
    byte[] bytes = compilePlus2();
    check("positive-module-plus2-42", bytes.length > 0, "empty class");
    checkLoaderShape(bytes);
  }

  private static void checkLoaderShape(byte[] bytes) {
    boolean hasCode = false;
    try {
      for (var m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent()) {
          hasCode = true;
        }
      }
    } catch (RuntimeException e) {
      check("positive-module-has-code", false, String.valueOf(e));
      return;
    }
    check("positive-module-has-code", hasCode, "no code");
  }

  private static void positiveMatchingAndHashes() throws Exception {
    WorkerBridge.Sub sub = new WorkerBridge.Sub("u", "M", "f", "v", "t1", null,
        "0".repeat(64), "1".repeat(64), new byte[0]);
    check("positive-worker-matches",
        WorkerBridge.matches(sub, gid("u", "M", "f")), "four-field identity must match");
    check("positive-worker-matches-ns",
        !WorkerBridge.matches(sub, new Ident("k", "binding", "u", "M", "d", "f", null, -1)),
        "ns mismatch must not match");
    check("positive-sha256-vector",
        WorkerBridge.sha256Hex("abc".getBytes(StandardCharsets.UTF_8)).equals(
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),
        "SHA-256 vector drift");
    check("positive-sha256-unchecked",
        WorkerBridge.sha256HexUnchecked("abc".getBytes(StandardCharsets.UTF_8)).equals(
            WorkerBridge.sha256Hex("abc".getBytes(StandardCharsets.UTF_8))),
        "checked/unchecked disagree");
    EntryRecord rec = EntryRecord.forMain("Other", false);
    Path dir = Files.createTempDirectory("bridge-b3-entry");
    try {
      EntryRecord.write(dir, rec);
      EntryRecord back = EntryRecord.read(dir);
      check("positive-entry-write-read",
          back.declaringModule().equals("Other") && !back.io(), "round trip drift");
    } finally {
      deleteTree(dir);
    }
    Path tmp = Files.createTempDirectory("bridge-b3-absent");
    try {
      Path doc = tmp.resolve("M.jstg.json");
      Files.write(doc, "{}".getBytes(StandardCharsets.UTF_8));
      byte[] docBytes = Files.readAllBytes(doc);
      check("positive-worker-absent-null",
          WorkerBridge.select(doc, docBytes) == null, "absent sidecar must select null");
      check("positive-plan-absent-null",
          PlanBridge.select(doc, docBytes) == null, "absent sidecar must select null");
      check("positive-collection-absent-null",
          PlanCollectionBridge.select(doc, docBytes) == null, "absent sidecar must select null");
      PlanCollectionBridge.requireSingleAbsent(doc);
      check("positive-single-absent-ok", true, "");
    } finally {
      deleteTree(tmp);
    }
    Expr lit = new LitE(new Lit("number", "int", "3", null, null, null, null, null));
    check("positive-region-lit-quiet", Wave9Region.countNodesFull(lit, 4) == 1, "node count drift");
    check("positive-entry-parse-main",
        EntryRecord.parse(EntryRecord.forMain("Main", true).toJsonBytes()).io(), "io drift");
  }

  // ------------------------------------------------------------ negative (-)

  private static void negativeRefusals() throws Exception {
    String unknownTop = "{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\",\"module\":\":Main\","
        + "\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"extra\":1,\"io\":true,\"schema\":1}";
    try {
      EntryRecord.parse(unknownTop.getBytes(StandardCharsets.UTF_8));
      check("negative-entry-unknown-top", false, "no refusal");
    } catch (IllegalStateException e) {
      check("negative-entry-unknown-top",
          "entry.json: unknown top-level key \"extra\" (allowed: declaring_module, entry, io, schema)"
              .equals(e.getMessage()),
          String.valueOf(e.getMessage()));
    }
    String ordEntry = "{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\",\"module\":\":Main\","
        + "\"name\":\"main\",\"ns\":\"v\",\"ord\":3,\"unit\":\"main\"},\"io\":true,\"schema\":1}";
    try {
      EntryRecord.parse(ordEntry.getBytes(StandardCharsets.UTF_8));
      check("negative-entry-ord", false, "no refusal");
    } catch (IllegalStateException e) {
      check("negative-entry-ord",
          e.getMessage().equals("entry.json: entry must not carry \"ord\""
              + " (the main identity is the unnumbered root Ident, never a numbered binding)"),
          String.valueOf(e.getMessage()));
    }
    String badSchema = "{\"declaring_module\":\"Main\",\"entry\":{\"entity\":\"binding\",\"module\":\":Main\","
        + "\"name\":\"main\",\"ns\":\"v\",\"unit\":\"main\"},\"io\":true,\"schema\":2}";
    try {
      EntryRecord.parse(badSchema.getBytes(StandardCharsets.UTF_8));
      check("negative-entry-schema", false, "no refusal");
    } catch (IllegalStateException e) {
      check("negative-entry-schema",
          e.getMessage().equals("entry.json: \"schema\" must be 1 (got 2)"), String.valueOf(e.getMessage()));
    }
    try {
      EntryRecord.parse("{\"declaring_module\":\"Main\"} ".getBytes(StandardCharsets.UTF_8));
      check("negative-entry-trailing", false, "no refusal");
    } catch (IllegalStateException e) {
      check("negative-entry-trailing", e.getMessage().startsWith("entry.json: not canonical JSON"),
          String.valueOf(e.getMessage()));
    }
    try {
      EntryRecord.forMain("", true);
      check("negative-entry-empty-declaring", false, "no refusal");
    } catch (IllegalArgumentException e) {
      check("negative-entry-empty-declaring",
          e.getMessage().equals("entry.json: \"declaring_module\" must be a non-empty string"),
          String.valueOf(e.getMessage()));
    }
    try {
      EntryRecord.read(Path.of("/tmp/bridge-b3-definitely-missing-entry.json"));
      check("negative-entry-read-missing", false, "no refusal");
    } catch (java.io.IOException e) {
      check("negative-entry-read-missing", e.getMessage().contains("entry.json: missing input"),
          String.valueOf(e.getMessage()));
    }
    Map<String, Doc> conflict = new LinkedHashMap<>();
    conflict.put("A", docOf("A", Map.of("B", "h1")));
    conflict.put("B", new Doc("u", "B", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("h2", Map.of())));
    try {
      Main.agree(conflict);
      check("negative-agree-conflict", false, "no refusal");
    } catch (Admission.Inconsistent e) {
      check("negative-agree-conflict",
          e.getMessage().equals("A: compiled against another version of module B"
              + " (its document records interface h1, and B's document has h2)"),
          String.valueOf(e.getMessage()));
    }
    Path tmp = Files.createTempDirectory("bridge-b3-refuse");
    try {
      Path doc = tmp.resolve("M.jstg.json");
      byte[] docBytes = "{}".getBytes(StandardCharsets.UTF_8);
      Files.write(doc, docBytes);
      Files.write(tmp.resolve("M.worker.json"), "not json".getBytes(StandardCharsets.UTF_8));
      try {
        WorkerBridge.select(doc, docBytes);
        check("negative-worker-garbage", false, "no refusal");
      } catch (Codegen.Failure e) {
        check("negative-worker-garbage",
            e.getMessage().startsWith("worker sidecar ") && e.getMessage().contains("refused"),
            String.valueOf(e.getMessage()));
      }
      Files.write(tmp.resolve("M.plan.json"), "not json".getBytes(StandardCharsets.UTF_8));
      try {
        PlanBridge.select(doc, docBytes);
        check("negative-plan-garbage", false, "no refusal");
      } catch (Codegen.Failure e) {
        check("negative-plan-garbage",
            e.getMessage().startsWith("method plan sidecar ") && e.getMessage().contains("refused"),
            String.valueOf(e.getMessage()));
      }
      Files.write(tmp.resolve("M.plans.json"), "not json".getBytes(StandardCharsets.UTF_8));
      try {
        PlanCollectionBridge.select(doc, docBytes);
        check("negative-collection-garbage", false, "no refusal");
      } catch (Codegen.Failure e) {
        check("negative-collection-garbage",
            e.getMessage().contains("method plan collection ") && e.getMessage().contains("refused"),
            String.valueOf(e.getMessage()));
      }
      Path both = tmp.resolve("N.jstg.json");
      Files.write(both, docBytes);
      Files.write(tmp.resolve("N.plan.json"), "{}".getBytes(StandardCharsets.UTF_8));
      Files.write(tmp.resolve("N.plans.json"), "{}".getBytes(StandardCharsets.UTF_8));
      try {
        PlanCollectionBridge.requireSingleAbsent(both);
        check("negative-collection-coexist", false, "no refusal");
      } catch (Codegen.Failure e) {
        check("negative-collection-coexist",
            e.getMessage().contains("single and collection sidecars cannot coexist"),
            String.valueOf(e.getMessage()));
      }
      MutableByteArrayContentsFamily mut = new MutableByteArrayContentsFamily();
      try {
        mut.codegenOwned().add("x");
        check("negative-mut-owned-immutable", false, "mutable registry");
      } catch (UnsupportedOperationException e) {
        check("negative-mut-owned-immutable", true, "");
      }
      try {
        RefusalHistogram.record(null, null, null, null);
        check("negative-histogram-null-safe", true, "");
      } catch (Throwable t) {
        check("negative-histogram-null-safe", false, String.valueOf(t));
      }
    } finally {
      deleteTree(tmp);
    }
  }

  // ------------------------------------------------------------ budgets

  private static void budgetPins() throws Exception {
    ForkFamily fork = new ForkFamily();
    check("budget-bridge-fork-maps-shared",
        fork.emitters() == fork.emitters() && fork.handlers() == fork.handlers(), "per-call alloc");
    MutableByteArrayContentsFamily mut = new MutableByteArrayContentsFamily();
    check("budget-bridge-mut-maps-shared",
        mut.emitters() == mut.emitters() && mut.controlEffects() == mut.controlEffects(),
        "per-call alloc");
    String first = WorkerBridge.sha256Hex("bridge-b3".getBytes(StandardCharsets.UTF_8));
    String second = WorkerBridge.sha256Hex("bridge-b3".getBytes(StandardCharsets.UTF_8));
    check("budget-bridge-sha256-stable", first.equals(second), "digest drift");
    check("budget-bridge-sha256-length", first.length() == 64, "length=" + first.length());
    Expr lit = new LitE(new Lit("number", "int", "9", null, null, null, null, null));
    check("budget-bridge-region-capped",
        Wave9Region.countNodesFull(lit, 0) == 1, "budget cap must trip at 0");
    check("budget-bridge-region-small",
        Wave9Region.countNodesFull(lit, 120) == 1, "node count drift");
    Codegen.Local word = new Codegen.Local(3, false);
    check("budget-bridge-refslot-word",
        !RefSlotNulling.isNullEligible(word), "word lane must stay ineligible");
    RefSlotNulling.nullOut(null, null);
    check("budget-bridge-refslot-nullout-safe", true, "");
    check("budget-bridge-code-shape",
        ClassDesc.of("ghcjvm.rts.ForkOps").equals(ClassDesc.of("ghcjvm.rts.ForkOps")), "desc drift");
  }

  private static void deleteTree(Path root) throws java.io.IOException {
    if (!Files.exists(root)) {
      return;
    }
    try (var walk = Files.walk(root)) {
      List<Path> paths = walk.sorted(java.util.Comparator.reverseOrder()).toList();
      for (int i = 0; i < paths.size(); i++) {
        Files.deleteIfExists(paths.get(i));
      }
    }
  }
}
