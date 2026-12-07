// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.CafRegistry;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.FdWrite;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.MVar;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Stm;
import ghcjvm.rts.TVar;
import ghcjvm.rts.Thunk;
import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
/**
 * W0.8 / W1.10 compiler ABI freeze checks: Spec inventory digest, PR-3 / PR-7,
 * State# void slots, A8T-2 primop Spec guard, exception-family Specs, D6
 * size-limit pre-check, and a test-only reference-lane emit+run.
 * Driven as a standalone main for the module gate (Makefile {@code check}
 * wiring is W0.3-r3; see freeze §6 / A8-1).
 */
public final class CompilerAbiCheck {
  private CompilerAbiCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static String ar6First(List<String> failures, String prefix) {
    for (String failure : failures) {
      if (failure.startsWith(prefix)) {
        return failure;
      }
    }
    return null;
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    specInventory();
    specNarrowWide();
    voidStateSlots();
    positivePlus();
    refuseWrongArity();
    refuseWrongResultCount();
    refuseMultiBinderMismatch();
    refuseWordPrimopGivenRef();
    refuseDoubleIntoPlus();
    refuseResultRepMismatch();
    referenceLaneEmitRun();
    a8t2ForeignDoesNotCallPrimopsSpec();
    exceptionFamilySpecs();
    arrayFamilySpecs();
    liveInventoryMatchesTable();
    arrayOutOfIntExact();
    sizedQuotRemDiv0();
    wideCharOffAddrEmitRun();
    sizeLimitPreCheck();
    classSizeSharding();
    implementedNamesMatchPrimops();
    voidResultCrossModuleCompileLinkRun();
    mVarBlockingNonTailResume();
    stmRetryParkWake();
    h0StringAddr();
    h0PassAddr();
    h1ExprWrite();
    md5Foreign();
    libdwDisabled();
    ipeForeign();
    if (PerfCompilerTier1Check.run() != 0) {
      FAILURES.add("PerfCompilerTier1Check");
    }
    if (PerfAndDefectsTier2Check.run() != 0) {
      FAILURES.add("PerfAndDefectsTier2Check");
    }
    if (FFIAdmissionCheck.run() != 0) {
      FAILURES.add("FFIAdmissionCheck");
    }
    if (SrcLocFileSharingCheck.run() != 0) {
      FAILURES.add("SrcLocFileSharingCheck");
    }
    if (DirectCallAndLoopPerfCheck.run() != 0) {
      FAILURES.add("DirectCallAndLoopPerfCheck");
    }
    if (StringLiteralPruneCheck.run() != 0) {
      FAILURES.add("StringLiteralPruneCheck");
    }
    if (Wave3CodegenPerfCheck.run() != 0) {
      FAILURES.add("Wave3CodegenPerfCheck");
    }
    if (CodegenEmitAuditCheck.run() != 0) {
      FAILURES.add("CodegenEmitAuditCheck");
    }
    if (CodegenSpeedCheck.run() != 0) {
      FAILURES.add("CodegenSpeedCheck");
    }
    if (DocMemoIntakeCheck.run() != 0) {
      FAILURES.add("DocMemoIntakeCheck");
    }
    if (Wave4DirectCallPerfCheck.run() != 0) {
      FAILURES.add("Wave4DirectCallPerfCheck");
    }
    if (Wave5OptimizedClosureCheck.run() != 0) {
      FAILURES.add("Wave5OptimizedClosureCheck");
    }
    if (Wave5BigNatIntrinsicCheck.run() != 0) {
      FAILURES.add("Wave5BigNatIntrinsicCheck");
    }
    if (Wave6IntegerShowIntrinsicCheck.run() != 0) {
      FAILURES.add("Wave6IntegerShowIntrinsicCheck");
    }
    if (Wave6ConcSyncIntrinsicCheck.run() != 0) {
      FAILURES.add("Wave6ConcSyncIntrinsicCheck");
    }
    if (Wave6FlatThunkCodegenCheck.run() != 0) {
      FAILURES.add("Wave6FlatThunkCodegenCheck");
    }
    if (Wave41UnboxedPrimThunkCheck.run() != 0) {
      FAILURES.add("Wave41UnboxedPrimThunkCheck");
    }
    if (Wave7ConShapesAndCodegenCheck.run() != 0) {
      FAILURES.add("Wave7ConShapesAndCodegenCheck");
    }
    if (Wave8ContinuationCheck.run() != 0) {
      FAILURES.add("Wave8ContinuationCheck");
    }
    if (Wave9BigNatIntrinsicCheck.run() != 0) {
      FAILURES.add("Wave9BigNatIntrinsicCheck");
    }
    try {
      if (Wave9ListIntrinsicCheck.run() != 0) {
        FAILURES.add("Wave9ListIntrinsicCheck");
      }
    } catch (Exception e) {
      FAILURES.add("Wave9ListIntrinsicCheck: " + e);
    }
    if (Wave9LoopRegionCheck.run() != 0) {
      FAILURES.add("Wave9LoopRegionCheck");
    }
    if (Wave9DirectWorkerCheck.run() != 0) {
      FAILURES.add("Wave9DirectWorkerCheck");
    }
    if (DefectsAdmissionWaveCheck.run() != 0) {
      FAILURES.add("DefectsAdmissionWaveCheck");
    }
    cloneStackSeam();
    decodeStackSeam();
    failClosedZeroWidth();
    s6ExtendedMultiRefVoid();
    s1VoidArityProofs();
    cs10FormalArityGate();
    emptyAltsTailLowering();
    emptyAltsReaderRefusal();
    emptyAltsDispatchGuards();
    sdrReaderIntake();
    sdrAdmissionGate();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void specInventory() {
    List<String> names = Primops.names().stream().filter(n -> !n.startsWith("__test_")).toList();
    // D1 (SG4-4): the ABI-id and inventory-digest source pins are retired
    // (D6); removed/reshaped/added rows are the baseline guard's verdict.
    // This keeps an additive backstop: live rows must cover the baseline.
    int baseline = baselineRowCount();
    check("spec: production rows cover baseline",
        baseline >= 0 && names.size() >= baseline,
        "live=" + names.size() + " baseline=" + baseline);
    check("spec: +# present", Primops.supported("+#"), "missing");
    check("spec: quotRemInt# present", Primops.supported("quotRemInt#"), "missing");
    Primops.Spec plus = Primops.spec("+#");
    check("spec: +# arity 2", plus.arity() == 2, "arity " + plus.arity());
    check("spec: +# results 1", plus.results() == 1, "results " + plus.results());
    check("spec: +# argReps INT,INT",
        plus.argReps().equals(List.of(Rep.INT, Rep.INT)),
        String.valueOf(plus.argReps()));
    check("spec: +# resultReps INT",
        plus.resultReps().equals(List.of(Rep.INT)),
        String.valueOf(plus.resultReps()));
    Primops.Spec qr = Primops.spec("quotRemInt#");
    check("spec: quotRemInt# results 2", qr.results() == 2 && qr.resultReps().size() == 2,
        "results " + qr.results());
    Primops.Spec shift = Primops.spec("uncheckedIShiftL#");
    check("spec: shift count is INT",
        shift.argReps().equals(List.of(Rep.INT, Rep.INT)),
        String.valueOf(shift.argReps()));
  }

  /**
   * D1 (SG4-4): baseline row count for the additive backstop above. The
   * precise removed/reshaped/added verdict lives in the Python baseline
   * guard; this fails closed (-1) when the baseline file is unreadable.
   */
  private static int baselineRowCount() {
    Path baseline = Path.of("primops/baseline/spec-inventory.txt");
    if (!Files.isRegularFile(baseline)) {
      baseline = Path.of("../primops/baseline/spec-inventory.txt");
    }
    try {
      int n = 0;
      for (String line : Files.readAllLines(baseline, StandardCharsets.UTF_8)) {
        if (!line.isEmpty()) {
          n++;
        }
      }
      return n;
    } catch (Exception e) {
      return -1;
    }
  }

  /**
   * AR-6 names gate: {@code primops/implemented-names.txt} and
   * {@code implemented-specs.tsv} must equal production {@link Primops#names()}
   * (excluding {@code __test_*}), including arity/results.
   */
  private static void implementedNamesMatchPrimops() {
    Path namesPath = Path.of("primops/implemented-names.txt");
    Path specsPath = Path.of("primops/implemented-specs.tsv");
    if (!Files.isRegularFile(namesPath)) {
      namesPath = Path.of("../primops/implemented-names.txt");
      specsPath = Path.of("../primops/implemented-specs.tsv");
    }
    if (!Files.isRegularFile(namesPath) || !Files.isRegularFile(specsPath)) {
      check("AR-6 names gate: inventory files present", false, "missing names/specs");
      return;
    }
    try {
      Set<String> fromFile = new LinkedHashSet<>();
      for (String line : Files.readAllLines(namesPath, StandardCharsets.UTF_8)) {
        String n = line.trim();
        if (!n.isEmpty()) {
          fromFile.add(n);
        }
      }
      Map<String, int[]> fromSpecs = new LinkedHashMap<>();
      for (String line : Files.readAllLines(specsPath, StandardCharsets.UTF_8)) {
        if (line.isBlank()) {
          continue;
        }
        String[] parts = line.split("\t");
        if (parts.length != 3) {
          check("AR-6 names gate: specs row shape", false, line);
          continue;
        }
        fromSpecs.put(parts[0], new int[] {Integer.parseInt(parts[1]), Integer.parseInt(parts[2])});
      }
      Map<String, int[]> arity = new LinkedHashMap<>();
      for (String n : Primops.names()) {
        Primops.Spec s = Primops.spec(n);
        arity.put(n, new int[] {s.arity(), s.results()});
      }
      // Comparison lives in Ar6Gate. Do not filter names here.
      List<String> ar6 = Ar6Gate.failures(fromFile, Primops.names(), fromSpecs, arity);
      String countMsg = ar6First(ar6, "count");
      check("AR-6 names gate: count", countMsg == null, countMsg == null ? "" : countMsg);
      String namesMsg = ar6First(ar6, "names");
      check("AR-6 names gate: names == Primops.names()",
          namesMsg == null, namesMsg == null ? "" : namesMsg);
      String keysMsg = ar6First(ar6, "specs-keys");
      check("AR-6 names gate: names == specs keys",
          keysMsg == null, keysMsg == null ? "" : keysMsg);
      List<String> arityMismatches = new ArrayList<>();
      for (String failure : ar6) {
        if (failure.contains("missing from implemented-specs.tsv")
            || failure.contains("arity/results")) {
          arityMismatches.add(failure);
        }
      }
      check("AR-6 names gate: specs arity/results == Spec",
          arityMismatches.isEmpty(),
          arityMismatches.isEmpty() ? "" : String.join("; ", arityMismatches.subList(
              0, Math.min(5, arityMismatches.size()))));

      // D15 (SG4-5): the vector trap routes through the LIVE overlay (live
      // Spec names), not the committed flag alone. The committed flags must
      // equal the live-derived overlay on every row; the named Vec* checks
      // keep their sharp labels on the committed (overlay-output) flag.
      Path table = Path.of("primops/generated/table.jsonl");
      if (!Files.isRegularFile(table)) {
        table = Path.of("../primops/generated/table.jsonl");
      }
      if (!Files.isRegularFile(table)) {
        check("AR-6 vector trap: table.jsonl present", false, "missing");
        return;
      }
      List<String> liveNames = Primops.names();
      int vectorImpl = 0;
      List<String> overlayMismatch = new ArrayList<>();
      for (String line : Files.readAllLines(table, StandardCharsets.UTF_8)) {
        String name = jsonStringField(line, "name");
        String vector = jsonStringField(line, "vector");
        boolean committed = line.contains("\"implemented\":true");
        boolean vectorRow = vector != null && !vector.equals("[]") && !vector.isEmpty();
        boolean expected = liveNames.contains(name) && !vectorRow;
        if (name != null && committed != expected) {
          overlayMismatch.add(name);
        }
        if (committed && vectorRow) {
          vectorImpl++;
        }
        if (("readArray#".equals(name) || "writeArray#".equals(name)
                || "indexArray#".equals(name))
            && vector != null && vector.contains("VECTOR")) {
          check("AR-6 vector trap: " + name + " Vec* not implemented",
              !committed, "vector=" + vector);
        }
      }
      check("AR-6 vector trap: zero vector implemented rows", vectorImpl == 0,
          "count=" + vectorImpl);
      check("AR-6 vector trap: committed flags equal live overlay", overlayMismatch.isEmpty(),
          "mismatch=" + overlayMismatch.subList(0, Math.min(5, overlayMismatch.size())));
    } catch (Exception e) {
      check("AR-6 names gate", false, e.toString());
    }
  }

  private static void specNarrowWide() {
    for (String name : List.of(
        "narrow8Int#", "narrow16Int#", "narrow32Int#",
        "narrow8Word#", "narrow16Word#", "narrow32Word#")) {
      Primops.Spec s = Primops.spec(name);
      Rep wide = name.contains("Word") ? Rep.WORD : Rep.INT;
      check("spec: " + name + " result is wide",
          s.resultReps().equals(List.of(wide)) && s.argReps().equals(List.of(wide)),
          "args=" + s.argReps() + " results=" + s.resultReps());
    }
  }

  private static void voidStateSlots() {
    Primops.Spec s = new Primops.Spec(
        2, 2,
        List.of(Rep.VOID, Rep.INT),
        List.of(Rep.INT, Rep.VOID),
        (cb, a, r) -> {
          cb.lload(a[0]);
          cb.lstore(r[0]);
        });
    check("spec: void argSlots skips State#", s.argSlots() == 1 && s.arity() == 2,
        "argSlots=" + s.argSlots() + " arity=" + s.arity());
    check("spec: void resultSlots skips State#", s.resultSlots() == 1 && s.results() == 2,
        "resultSlots=" + s.resultSlots() + " results=" + s.results());
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit numberLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static void positivePlus() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT), null),
        List.of()));
    check("admit: +# with two int lits", v.refusal() == null, String.valueOf(v.refusal()));
  }

  private static void refuseWrongArity() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1)),
            List.of(Rep.INT), null),
        List.of()));
    check("admit: PR-3 wrong arity",
        v.refusal() != null && v.refusal().contains("arity"),
        String.valueOf(v.refusal()));
  }

  private static void refuseWrongResultCount() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT, Rep.INT), null),
        List.of()));
    check("admit: PR-3 wrong result count",
        v.refusal() != null && v.refusal().contains("results"),
        String.valueOf(v.refusal()));
  }

  /** PR-3 plant: multi alt with two binders over a one-result primop. */
  private static void refuseMultiBinderMismatch() {
    Ident p = local("p");
    Ident q = local("q");
    Binder pb = new Binder(p, List.of(Rep.INT), false);
    Binder qb = new Binder(q, List.of(Rep.INT), false);
    CaseE c = new CaseE(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT), null),
        new Binder(local("s"), List.of(Rep.INT), false),
        new AltType("multi", 1, null, null),
        List.of(new Alt("default", null, null, List.of(pb, qb),
            new LitE(numberLit("int", "0")))));
    Verdict v = admit(opBody(c, List.of()));
    check("admit: PR-3 multi binder count",
        v.refusal() != null && v.refusal().contains("binders"),
        String.valueOf(v.refusal()));

    // Control: one binder over +# is admitted.
    CaseE ok = new CaseE(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.INT), null),
        new Binder(local("s2"), List.of(Rep.INT), false),
        new AltType("multi", 1, null, null),
        List.of(new Alt("default", null, null, List.of(pb),
            new LitE(numberLit("int", "0")))));
    Verdict vOk = admit(opBody(ok, List.of()));
    check("admit: PR-3 multi one binder control",
        vOk.refusal() == null, String.valueOf(vOk.refusal()));
  }

  private static void refuseWordPrimopGivenRef() {
    Ident x = local("x");
    Binder xb = new Binder(x, List.of(Rep.LIFTED), false);
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(new VarArg(x), intLit(1)),
            List.of(Rep.INT), null),
        List.of(xb)));
    check("admit: PR-7 word primop given ref",
        v.refusal() != null && v.refusal().contains("INT"),
        String.valueOf(v.refusal()));
  }

  /** PR-7 named case: DOUBLE lane into +# must refuse (not only LIFTED). */
  private static void refuseDoubleIntoPlus() {
    Ident x = local("d");
    Binder xb = new Binder(x, List.of(Rep.DOUBLE), false);
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(new VarArg(x), intLit(1)),
            List.of(Rep.INT), null),
        List.of(xb)));
    check("admit: PR-7 DOUBLE into +#",
        v.refusal() != null && v.refusal().contains("INT") && v.refusal().contains("DOUBLE"),
        String.valueOf(v.refusal()));

    Verdict vRes = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.DOUBLE), null),
        List.of()));
    check("admit: PR-7 DOUBLE result on +#",
        vRes.refusal() != null && vRes.refusal().contains("DOUBLE"),
        String.valueOf(vRes.refusal()));
  }

  private static void refuseResultRepMismatch() {
    Verdict v = admit(opBody(
        new OpE(primop("+#"),
            List.of(intLit(1), intLit(2)),
            List.of(Rep.LIFTED), null),
        List.of()));
    check("admit: PR-7 result rep mismatch",
        v.refusal() != null && v.refusal().contains("LIFTED"),
        String.valueOf(v.refusal()));
  }

  /**
   * A8-9: emit and run a reference-lane stub Spec row in-process so the
   * aload/astore path is not dead code for Wave 1.
   */
  private static void referenceLaneEmitRun() {
    String name = "__test_ref_id#";
    Primops.Spec stub = new Primops.Spec(
        1, 1,
        List.of(Rep.LIFTED),
        List.of(Rep.LIFTED),
        (cb, a, r) -> {
          cb.aload(a[0]);
          cb.astore(r[0]);
        });
    Primops.putTestSpec(name, stub);
    try {
      Primops.Spec s = Primops.spec(name);
      check("spec: test stub is ref lane", s.argIsRef(0) && s.resultIsRef(0), "");
      Object sentinel = new Object();
      Object out = emitAndRunRefIdentity(s, sentinel);
      check("emit+run: reference-lane stub returns same object",
          out == sentinel, "out=" + out);
    } catch (Throwable t) {
      check("emit+run: reference-lane stub", false, t.toString());
    } finally {
      Primops.removeTestSpec(name);
    }
  }

  /**
   * A8T-2 structural proof: every {@code Primops.spec(} in the OpE arm must sit
   * inside {@code case "primop"} (total scan — not only the first occurrence).
   *
   * <p>A behavioural foreign→Spec proof is <b>impossible</b> until {@code ffi}
   * enters {@link Features#SUPPORTED}: today {@code needFeature("ffi")} refuses
   * first, so an injected bare {@code Primops.spec} after the OpE switch would
   * never run. The WP that admits {@code ffi} into {@code Features.SUPPORTED}
   * (foreign-call family; not W1.10) must replace this structural scan with a
   * behavioural test that reaches Spec on a foreign OpE.
   */
  private static void a8t2ForeignDoesNotCallPrimopsSpec() {
    a8t2SpecOnlyInsidePrimopCase();
  }

  /**
   * Structural backup (X10R3-A): <em>every</em> {@code Primops.spec(} in the OpE
   * arm is after {@code case "primop"} — a later Spec in {@code case "foreign"}
   * (or any non-primop arm) must go red even when an earlier primop Spec exists.
   */
  private static void a8t2SpecOnlyInsidePrimopCase() {
    Path src = admissionSourcePath();
    if (src == null) {
      check("A8T-2: Admission.java readable for structure", false, "source not found");
      return;
    }
    try {
      String text = Files.readString(src, StandardCharsets.UTF_8);
      int ope = text.indexOf("case OpE op ->");
      int caseE = text.indexOf("case CaseE c ->", ope);
      check("A8T-2: OpE arm located", ope >= 0 && caseE > ope, "ope=" + ope + " caseE=" + caseE);
      if (ope < 0 || caseE <= ope) {
        return;
      }
      String region = text.substring(ope, caseE);
      int primopCase = region.indexOf("case \"primop\"");
      check("A8T-2: case primop located", primopCase >= 0, "primopCase=" + primopCase);
      if (primopCase < 0) {
        return;
      }
      int from = 0;
      int n = 0;
      boolean allInside = true;
      int badAt = -1;
      while (true) {
        int spec = region.indexOf("Primops.spec(", from);
        if (spec < 0) {
          break;
        }
        n++;
        if (spec <= primopCase) {
          allInside = false;
          badAt = spec;
          break;
        }
        from = spec + 1;
      }
      check("A8T-2: at least one Primops.spec in OpE", n > 0, "count=" + n);
      check("A8T-2: every Primops.spec after case primop",
          allInside,
          "primopCase=" + primopCase + " badAt=" + badAt + " count=" + n);
    } catch (Exception e) {
      check("A8T-2: Admission.java structure", false, e.toString());
    }
  }

  private static Path admissionSourcePath() {
    Path[] candidates = {
      Path.of("jvm/compiler/src/ghcjvm/compiler/Admission.java"),
      Path.of("../jvm/compiler/src/ghcjvm/compiler/Admission.java"),
    };
    for (Path p : candidates) {
      if (Files.isRegularFile(p)) {
        return p;
      }
    }
    return null;
  }

  /** W1.10 exception-family Spec rows: State# void + reference lanes; mask arity 2. */
  private static void exceptionFamilySpecs() {
    for (String name : List.of(
        "catch#", "raise#", "raiseIO#",
        "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#",
        "getMaskingState#")) {
      check("spec: exception family " + name, Primops.supported(name), "missing");
    }
    Primops.Spec catchSpec = Primops.spec("catch#");
    check("spec: catch# arity 3", catchSpec.arity() == 3, "arity " + catchSpec.arity());
    check("spec: catch# State# void arg",
        catchSpec.argReps().get(2).isVoid(), String.valueOf(catchSpec.argReps()));
    check("spec: catch# ref args",
        catchSpec.argIsRef(0) && catchSpec.argIsRef(1), "");
    check("spec: catch# argSlots omits State#",
        catchSpec.argSlots() == 2, "argSlots=" + catchSpec.argSlots());
    check("spec: catch# resultSlots omits State#",
        catchSpec.resultSlots() == 1, "resultSlots=" + catchSpec.resultSlots());

    Primops.Spec raise = Primops.spec("raise#");
    check("spec: raise# ref arg", raise.argIsRef(0), "");
    Primops.Spec raiseIo = Primops.spec("raiseIO#");
    check("spec: raiseIO# void State#",
        raiseIo.argReps().get(1).isVoid() && raiseIo.resultReps().get(0).isVoid(),
        String.valueOf(raiseIo.argReps()) + " / " + raiseIo.resultReps());

    for (String maskName : List.of(
        "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#")) {
      Primops.Spec mask = Primops.spec(maskName);
      check("spec: " + maskName + " arity 2", mask.arity() == 2, "arity " + mask.arity());
      check("spec: " + maskName + " results 2", mask.results() == 2, "results " + mask.results());
      boolean shapeOk = mask.argReps().size() >= 2 && mask.resultReps().size() >= 2
          && mask.argIsRef(0) && mask.argReps().get(1).isVoid()
          && mask.resultReps().get(0).isVoid() && mask.resultIsRef(1);
      check("spec: " + maskName + " [LIFTED,VOID]->[VOID,LIFTED]",
          shapeOk,
          String.valueOf(mask.argReps()) + " / " + mask.resultReps());
    }

    // GHC-shaped maskAsyncExceptions# [action, void#] must admit.
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false); // empty reps = void
    OpE goodMask = new OpE(primop("maskAsyncExceptions#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))),
        List.of(Rep.LIFTED), null); // frontend elides VOID result
    Verdict vm = admit(opBody(goodMask, List.of(actB, sB)));
    check("admit: maskAsyncExceptions# GHC shape",
        vm.refusal() == null, String.valueOf(vm.refusal()));

    // Admission: catch# with wrong arity refuses (PR-3), not an unchecked throw.
    OpE badCatch = new OpE(primop("catch#"),
        List.of(new VarArg(local("io")), new VarArg(local("h"))),
        List.of(Rep.LIFTED), null);
    Binder ioB = new Binder(local("io"), List.of(Rep.LIFTED), false);
    Binder hB = new Binder(local("h"), List.of(Rep.LIFTED), false);
    Verdict v = admit(opBody(badCatch, List.of(ioB, hB)));
    check("admit: catch# wrong arity",
        v.refusal() != null && v.refusal().contains("arity"),
        String.valueOf(v.refusal()));

    // Wrong-lane: catch# io as word lane (INT) must refuse.
    Binder badIo = new Binder(local("ioW"), List.of(Rep.INT), false);
    Binder h2 = new Binder(local("h2"), List.of(Rep.LIFTED), false);
    Binder s2 = new Binder(local("s2"), List.of(), false);
    OpE badLane = new OpE(primop("catch#"),
        List.of(new VarArg(local("ioW")), new VarArg(local("h2")), new VarArg(local("s2"))),
        List.of(Rep.LIFTED), null);
    Verdict vl = admit(opBody(badLane, List.of(badIo, h2, s2)));
    check("admit: catch# wrong lane on io",
        vl.refusal() != null && (vl.refusal().contains("expects") || vl.refusal().contains("lane")
            || vl.refusal().contains("lifted") || vl.refusal().contains("LIFTED")),
        String.valueOf(vl.refusal()));
  }

  /** W1.12 Array#/SmallArray# Spec rows: State# void + LIFTED payloads; table×Spec. */
  private static void arrayFamilySpecs() {
    for (String name : List.of(
        "newArray#", "readArray#", "writeArray#",
        "newSmallArray#", "readSmallArray#", "writeSmallArray#",
        "copyMutableArray#", "copySmallMutableArray#",
        "unsafeFreezeArray#", "unsafeFreezeSmallArray#",
        "freezeArray#", "freezeSmallArray#",
        "cloneMutableArray#", "cloneSmallMutableArray#",
        "casArray#", "casSmallArray#",
        "indexArray#", "indexSmallArray#")) {
      check("spec: array family " + name, Primops.supported(name), "missing");
      check("spec: isArrayFamily " + name, Primops.isArrayFamily(name), "flag");
    }
    Primops.Spec neu = Primops.spec("newArray#");
    check("spec: newArray# arity 3", neu.arity() == 3, "arity " + neu.arity());
    check("spec: newArray# results 2", neu.results() == 2, "results " + neu.results());
    check("spec: newArray# State# void arg",
        neu.argReps().get(2).isVoid(), String.valueOf(neu.argReps()));
    check("spec: newArray# argSlots omits State#",
        neu.argSlots() == 2, "argSlots=" + neu.argSlots());
    check("spec: newArray# resultSlots omits State#",
        neu.resultSlots() == 1, "resultSlots=" + neu.resultSlots());
    check("spec: newArray# init poly", Primops.argRepPoly("newArray#", 1), "");

    Primops.Spec wr = Primops.spec("writeArray#");
    check("spec: writeArray# arity 4", wr.arity() == 4, "arity " + wr.arity());
    check("spec: writeArray# results 1 void",
        wr.results() == 1 && wr.resultReps().get(0).isVoid(),
        String.valueOf(wr.resultReps()));
    check("spec: writeArray# argSlots 3", wr.argSlots() == 3, "argSlots=" + wr.argSlots());

    Primops.Spec rd = Primops.spec("readArray#");
    check("spec: readArray# result poly", Primops.resultRepPoly("readArray#", 1), "");

    Primops.Spec copy = Primops.spec("copyMutableArray#");
    check("spec: copyMutableArray# arity 6", copy.arity() == 6, "arity " + copy.arity());
    check("spec: copyMutableArray# argSlots 5",
        copy.argSlots() == 5, "argSlots=" + copy.argSlots());

    Primops.Spec cas = Primops.spec("casArray#");
    check("spec: casArray# results 3", cas.results() == 3, "results " + cas.results());
    check("spec: casArray# resultSlots 2",
        cas.resultSlots() == 2, "resultSlots=" + cas.resultSlots());

    // Admit GHC-shaped newArray# [n, init, s].
    Binder nB = new Binder(local("n"), List.of(Rep.INT), false);
    Binder initB = new Binder(local("init"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE goodNew = new OpE(primop("newArray#"),
        List.of(new VarArg(local("n")), new VarArg(local("init")), new VarArg(local("s"))),
        List.of(Rep.UNLIFTED), null);
    Verdict vn = admit(opBody(goodNew, List.of(nB, initB, sB)));
    check("admit: newArray# GHC shape",
        vn.refusal() == null, String.valueOf(vn.refusal()));

    // SmallArray write shape.
    Binder arrB = new Binder(local("arr"), List.of(Rep.UNLIFTED), false);
    Binder ixB = new Binder(local("ix"), List.of(Rep.INT), false);
    Binder valB = new Binder(local("val"), List.of(Rep.LIFTED), false);
    Binder s2 = new Binder(local("s2"), List.of(), false);
    OpE goodW = new OpE(primop("writeSmallArray#"),
        List.of(new VarArg(local("arr")), new VarArg(local("ix")),
            new VarArg(local("val")), new VarArg(local("s2"))),
        List.of(), null);
    Verdict vw = admit(opBody(goodW, List.of(arrB, ixB, valB, s2)));
    check("admit: writeSmallArray# GHC shape",
        vw.refusal() == null, String.valueOf(vw.refusal()));
  }

  /**
   * AR-7 / AS-6: sizes and indices outside the Java int range must fault via
   * {@code Math.toIntExact} (no silent {@code l2i}). Covers {@code newArray#}
   * with {@code 4294967299#} and an index of {@code 2^32+1}.
   */
  private static void arrayOutOfIntExact() {
    Primops.Spec neu = Primops.spec("newArray#");
    try {
      emitAndRunNewArray(neu, 4294967299L, "init");
      check("AR-7: newArray# 4294967299# faults", false, "no throw");
    } catch (ArithmeticException e) {
      check("AR-7: newArray# 4294967299# faults", true, e.toString());
    } catch (Throwable t) {
      Throwable c = rootCause(t);
      check("AR-7: newArray# 4294967299# faults",
          c instanceof ArithmeticException, String.valueOf(c));
    }

    Primops.Spec rd = Primops.spec("readArray#");
    ghcjvm.rts.HsArray arr = ghcjvm.rts.HsArray.newFilled(2, "z");
    long badIx = (1L << 32) + 1L;
    try {
      emitAndRunReadArray(rd, arr, badIx);
      check("AR-7: index 2^32+1 faults", false, "no throw");
    } catch (ArithmeticException e) {
      check("AR-7: index 2^32+1 faults", true, e.toString());
    } catch (Throwable t) {
      Throwable c = rootCause(t);
      check("AR-7: index 2^32+1 faults",
          c instanceof ArithmeticException, String.valueOf(c));
    }

    // In-range still works (positive control).
    try {
      Object got = emitAndRunNewArray(neu, 3L, "ok");
      check("AR-7: newArray# 3# admits",
          got instanceof ghcjvm.rts.HsArray
              && ((ghcjvm.rts.HsArray) got).length() == 3
              && "ok".equals(((ghcjvm.rts.HsArray) got).read(0)),
          String.valueOf(got));
    } catch (Throwable t) {
      check("AR-7: newArray# 3# admits", false, rootCause(t).toString());
    }
  }

  private static Throwable rootCause(Throwable t) {
    Throwable c = t;
    while (c.getCause() != null && c.getCause() != c) {
      c = c.getCause();
    }
    return c;
  }

  /**
   * R8-05: emit and run sized quot/rem Primops bytecode with divisor 0.
   * Covers each Primops.sized lowering branch: narrowed signed {@code ldiv}/
   * {@code lrem}, non-64 unsigned {@code ldiv}/{@code lrem}, and Word64
   * {@code Long.divideUnsigned}/{@code remainderUnsigned}.
   */
  private static void sizedQuotRemDiv0() {
    String[] names = {
        "quotInt8#",   // narrowed signed ldiv
        "remWord16#",  // non-64 unsigned → lrem on zero-extended
        "quotWord64#", // Long.divideUnsigned
        "remInt64#"    // signed lrem @ 64
    };
    for (String name : names) {
      Primops.Spec s = Primops.spec(name);
      try {
        emitAndRunBinaryLong(s, name, 1L, 0L);
        check("R8-05: " + name + " /0 ArithmeticException", false, "no throw");
      } catch (ArithmeticException e) {
        check("R8-05: " + name + " /0 ArithmeticException", true, e.toString());
      } catch (Throwable t) {
        Throwable c = rootCause(t);
        check(
            "R8-05: " + name + " /0 ArithmeticException",
            c instanceof ArithmeticException,
            String.valueOf(c));
      }
    }
    // Positive: non-zero divisor still returns a value.
    try {
      long got = emitAndRunBinaryLong(Primops.spec("quotInt8#"), "quotInt8#_pos", 42L, 6L);
      check("R8-05: quotInt8# 42/6 admits", got == 7L, "got=" + got);
    } catch (Throwable t) {
      check("R8-05: quotInt8# 42/6 admits", false, rootCause(t).toString());
    }
  }

  /** Emit a binary long primop Spec and invoke it with two long args. */
  private static long emitAndRunBinaryLong(Primops.Spec s, String tag, long a, long b)
      throws Throwable {
    String simple = "SizedBin_" + tag.replace('#', '_').replace('-', '_');
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler." + simple);
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.ofDescriptor("J"),
        ClassDesc.ofDescriptor("J"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // long a @0, long b @2, result @4
        s.emitter().emit(cb, new int[] {0, 2}, new int[] {4});
        cb.lload(4);
        cb.lreturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return (long) lookup.findStatic(
            lookup.lookupClass(),
            "op",
            java.lang.invoke.MethodType.methodType(long.class, long.class, long.class))
        .invoke(a, b);
  }

  private static Object emitAndRunNewArray(Primops.Spec neu, long n, Object init)
      throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ArrNewExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("mk", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // a[0]=long slot 0, a[1]=ref slot 2 (long takes 2 slots)
        neu.emitter().emit(cb, new int[] {0, 2}, new int[] {3});
        cb.aload(3);
        cb.areturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "mk",
            java.lang.invoke.MethodType.methodType(Object.class, long.class, Object.class))
        .invoke(n, init);
  }

  private static Object emitAndRunReadArray(Primops.Spec rd, Object arr, long ix)
      throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ArrReadExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.of("java.lang.Object"),
        ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("rd", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // a[0]=ref slot 0, a[1]=long slot 1
        rd.emitter().emit(cb, new int[] {0, 1}, new int[] {3});
        cb.aload(3);
        cb.areturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "rd",
            java.lang.invoke.MethodType.methodType(Object.class, Object.class, long.class))
        .invoke(arr, ix);
  }

  /**
   * Emit a {@code (ref, long) -> long} OffAddr-read Spec and invoke it.
   * Slots mirror {@link #emitAndRunReadArray}: ref@0, long@1, result@3.
   */
  private static long emitAndRunReadWideCharOffAddr(Primops.Spec rd, Object addr, long ix)
      throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.WideCharReadExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("rd", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // a[0]=ref slot 0, a[1]=long slot 1
        rd.emitter().emit(cb, new int[] {0, 1}, new int[] {3});
        cb.lload(3);
        cb.lreturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return (long) lookup.findStatic(lookup.lookupClass(), "rd",
            java.lang.invoke.MethodType.methodType(long.class, Object.class, long.class))
        .invoke(addr, ix);
  }

  /**
   * WHC-1: the {@code readWideCharOffAddr#} emitter must forward the index
   * operand to {@code Addr.readWideCharOff}. Drives the Spec emitter (not
   * {@code Addr} directly) against a native segment with index != 0,
   * closing the WC-1 residual: the exec test cannot see the index because
   * the static profile refuses first, so index-&gt;0 and negated-index
   * mutants survive it. Values mirror the MemCheck {@code widechar-*}
   * pins and the native conformance twins.
   */
  private static void wideCharOffAddrEmitRun() {
    Primops.Spec s = Primops.spec("readWideCharOffAddr#");
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) i);
      }
      try {
        long got = emitAndRunReadWideCharOffAddr(s, seg.addr(0), 2L);
        check("WHC-1: readWideCharOffAddr# emit+run ix=2",
            got == 185207048L, "got=" + got);
      } catch (Throwable t) {
        check("WHC-1: readWideCharOffAddr# emit+run ix=2", false, rootCause(t).toString());
      }
      try {
        long got = emitAndRunReadWideCharOffAddr(s, seg.addr(1), 1L);
        check("WHC-1: readWideCharOffAddr# emit+run base+1 ix=1",
            got == 134678021L, "got=" + got);
      } catch (Throwable t) {
        check("WHC-1: readWideCharOffAddr# emit+run base+1 ix=1", false, rootCause(t).toString());
      }
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      byte[] sign = {(byte) 0xFF, (byte) 0xFF, 0x00, (byte) 0x80, 0x41, 0x42, 0x43, 0x44};
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, sign[i]);
      }
      try {
        long got = emitAndRunReadWideCharOffAddr(s, seg.addr(0), 0L);
        check("WHC-1: readWideCharOffAddr# emit+run zero-extends",
            got == 2147549183L, "got=" + got);
      } catch (Throwable t) {
        check("WHC-1: readWideCharOffAddr# emit+run zero-extends", false, rootCause(t).toString());
      }
    }
  }

  /**
   * D7 (SG4-4): one generic TABLE×Spec cross-check over the full live
   * inventory, replacing the six per-family *MatchesTable twins. Every live
   * Spec row's arity/results must agree with its table row under the Java
   * stgCallArity port (kept as the independent shape implementation per
   * SG2-11); colliding external names resolve to the scalar (non-vector)
   * table row. A new family adds no method here.
   */
  private static void liveInventoryMatchesTable() {
    Path table = Path.of("primops/generated/table.jsonl");
    if (!Files.isRegularFile(table)) {
      table = Path.of("../primops/generated/table.jsonl");
    }
    if (!Files.isRegularFile(table)) {
      check("table×Spec: table.jsonl present", false, "missing");
      return;
    }
    try {
      // First non-vector row per external name (a vector twin of a colliding
      // Array name never backs a live Spec).
      Map<String, String> scalarRow = new LinkedHashMap<>();
      for (String line : Files.readAllLines(table, StandardCharsets.UTF_8)) {
        String name = jsonStringField(line, "name");
        String vector = jsonStringField(line, "vector");
        if (name == null || scalarRow.containsKey(name)) {
          continue;
        }
        if (vector != null && !vector.equals("[]") && !vector.isEmpty()) {
          continue;
        }
        scalarRow.put(name, line);
      }
      List<String> missing = new ArrayList<>();
      for (String name : Primops.names()) {
        if (name.startsWith("__test_")) {
          continue;
        }
        String line = scalarRow.get(name);
        if (line == null) {
          missing.add(name);
          continue;
        }
        List<String> ops = jsonStringArrayField(line, "operand_reps");
        List<String> res = jsonStringArrayField(line, "result_reps");
        if (ops == null || res == null) {
          check("table×Spec: " + name + " parse", false, "missing operand/result arrays");
          continue;
        }
        int[] call = stgCallArity(ops, res);
        Primops.Spec s = Primops.spec(name);
        check("table×Spec: " + name + " arity",
            s.arity() == call[0],
            "spec=" + s.arity() + " table+rule=" + call[0] + " typeOps=" + ops.size());
        check("table×Spec: " + name + " results",
            s.results() == call[1],
            "spec=" + s.results() + " table+rule=" + call[1] + " typeRes=" + res.size());
      }
      check("table×Spec: every live row present in TABLE", missing.isEmpty(),
          "missing=" + missing.subList(0, Math.min(5, missing.size())));
    } catch (Exception e) {
      check("table×Spec cross-check", false, e.toString());
    }
  }

  /**
   * Java port of {@code generate_primops.stg_call_arity}: type arity + one
   * State# saturation on a result function {@code State# -> R}, with R
   * flattened when it is an unboxed tuple.
   */
  static int[] stgCallArity(List<String> operandReps, List<String> resultReps) {
    int ops = operandReps.size();
    if (resultReps.size() != 1) {
      return new int[] { ops, resultReps.size() };
    }
    String fn = unwrapParens(resultReps.get(0).trim());
    if (!fn.contains("->")) {
      return new int[] { ops, 1 };
    }
    List<String> parts = splitTopArrows(fn);
    if (parts.size() != 2) {
      return new int[] { ops, 1 };
    }
    String firstArg = parts.get(0).trim();
    if (!firstArg.startsWith("State#")) {
      return new int[] { ops, 1 };
    }
    List<String> flat = explodeResult(parts.get(1).trim());
    return new int[] { ops + 1, flat.size() };
  }

  private static String unwrapParens(String r) {
    while (r.startsWith("(") && !r.startsWith("(#") && r.endsWith(")")) {
      int depth = 0;
      int end = -1;
      for (int i = 0; i < r.length(); i++) {
        if (i + 1 < r.length() && r.charAt(i) == '(' && r.charAt(i + 1) == '#') {
          depth++;
          i++;
          continue;
        }
        if (i + 1 < r.length() && r.charAt(i) == '#' && r.charAt(i + 1) == ')') {
          depth = Math.max(0, depth - 1);
          i++;
          continue;
        }
        char ch = r.charAt(i);
        if (ch == '(') {
          depth++;
        } else if (ch == ')') {
          depth--;
          if (depth == 0) {
            end = i;
            break;
          }
        }
      }
      if (end != r.length() - 1) {
        break;
      }
      r = r.substring(1, r.length() - 1).trim();
    }
    return r;
  }

  private static List<String> splitTopArrows(String sig) {
    List<String> parts = new ArrayList<>();
    StringBuilder buf = new StringBuilder();
    int depthParen = 0;
    int depthUnboxed = 0;
    for (int i = 0; i < sig.length(); i++) {
      if (i + 1 < sig.length() && sig.charAt(i) == '(' && sig.charAt(i + 1) == '#') {
        depthUnboxed++;
        buf.append("(#");
        i++;
        continue;
      }
      if (i + 1 < sig.length() && sig.charAt(i) == '#' && sig.charAt(i + 1) == ')') {
        depthUnboxed = Math.max(0, depthUnboxed - 1);
        buf.append("#)");
        i++;
        continue;
      }
      char ch = sig.charAt(i);
      if (ch == '(') {
        depthParen++;
        buf.append(ch);
      } else if (ch == ')') {
        depthParen = Math.max(0, depthParen - 1);
        buf.append(ch);
      } else if (ch == '-' && i + 1 < sig.length() && sig.charAt(i + 1) == '>'
          && depthParen == 0 && depthUnboxed == 0) {
        parts.add(buf.toString().trim());
        buf.setLength(0);
        i++;
      } else {
        buf.append(ch);
      }
    }
    String tail = buf.toString().trim();
    if (!tail.isEmpty()) {
      parts.add(tail);
    }
    return parts;
  }

  private static List<String> explodeResult(String res) {
    res = res.trim();
    if (res.startsWith("(#") && res.endsWith("#)")) {
      String inner = res.substring(2, res.length() - 2).trim();
      if (inner.isEmpty()) {
        return List.of();
      }
      return splitUnboxedTuple(inner);
    }
    return List.of(res);
  }

  private static List<String> splitUnboxedTuple(String inner) {
    List<String> parts = new ArrayList<>();
    StringBuilder buf = new StringBuilder();
    int depthParen = 0;
    int depthUnboxed = 0;
    for (int i = 0; i < inner.length(); i++) {
      if (i + 1 < inner.length() && inner.charAt(i) == '(' && inner.charAt(i + 1) == '#') {
        depthUnboxed++;
        buf.append("(#");
        i++;
        continue;
      }
      if (i + 1 < inner.length() && inner.charAt(i) == '#' && inner.charAt(i + 1) == ')') {
        depthUnboxed = Math.max(0, depthUnboxed - 1);
        buf.append("#)");
        i++;
        continue;
      }
      char ch = inner.charAt(i);
      if (ch == '(') {
        depthParen++;
        buf.append(ch);
      } else if (ch == ')') {
        depthParen = Math.max(0, depthParen - 1);
        buf.append(ch);
      } else if (ch == ',' && depthParen == 0 && depthUnboxed == 0) {
        parts.add(buf.toString().trim());
        buf.setLength(0);
      } else {
        buf.append(ch);
      }
    }
    String tail = buf.toString().trim();
    if (!tail.isEmpty()) {
      parts.add(tail);
    }
    return parts;
  }

  private static String jsonStringField(String line, String key) {
    String needle = "\"" + key + "\":\"";
    int i = line.indexOf(needle);
    if (i < 0) {
      return null;
    }
    int start = i + needle.length();
    int end = line.indexOf('"', start);
    return end < 0 ? null : line.substring(start, end);
  }

  private static List<String> jsonStringArrayField(String line, String key) {
    String needle = "\"" + key + "\":";
    int i = line.indexOf(needle);
    if (i < 0) {
      return null;
    }
    int start = line.indexOf('[', i + needle.length());
    if (start < 0) {
      return null;
    }
    int depth = 0;
    int end = -1;
    for (int j = start; j < line.length(); j++) {
      char ch = line.charAt(j);
      if (ch == '[') {
        depth++;
      } else if (ch == ']') {
        depth--;
        if (depth == 0) {
          end = j;
          break;
        }
      }
    }
    if (end < 0) {
      return null;
    }
    String body = line.substring(start + 1, end);
    List<String> out = new ArrayList<>();
    StringBuilder cur = new StringBuilder();
    boolean inStr = false;
    for (int j = 0; j < body.length(); j++) {
      char ch = body.charAt(j);
      if (ch == '"' && (j == 0 || body.charAt(j - 1) != '\\')) {
        if (inStr) {
          out.add(cur.toString());
          cur.setLength(0);
        }
        inStr = !inStr;
        continue;
      }
      if (inStr) {
        cur.append(ch);
      }
    }
    return inStr ? null : out;
  }

  /** D6 / W1.10: ClassLimits refuse oversized method code with an owner name. */
  private static void sizeLimitPreCheck() {
    check("limits: METHOD_CODE_MAX", ClassLimits.METHOD_CODE_MAX == 65535, "");
    check("limits: POOL_MAX", ClassLimits.POOL_MAX == 65535, "");
    try {
      ClassLimits.requireMethodCode("Owner.binding", ClassLimits.METHOD_CODE_MAX + 1);
      check("limits: refuse oversized method", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("limits: refuse oversized method",
          f.getMessage().contains("Owner.binding")
              && f.getMessage().contains("METHOD_CODE_MAX"),
          f.getMessage());
    } catch (Throwable t) {
      check("limits: refuse oversized method", false, t.toString());
    }
    try {
      ClassLimits.requireMethodCode("ok", 100);
      check("limits: admit small method", true, "");
    } catch (Throwable t) {
      check("limits: admit small method", false, t.toString());
    }
    try {
      ClassLimits.requireMethodCount("M.f", ClassLimits.METHODS_COUNT_MAX + 1);
      check("limits: refuse method count", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("limits: refuse method count",
          f.getMessage().contains("METHODS_COUNT_MAX"), f.getMessage());
    }
  }

  /**
   * S1 (Goal 0024 D6): class-size sharding. Pins the 33 B/block worst-case
   * bound (CS1-2: derived from the shared emitter, see
   * {@link #shardDerivedBound}), the shard-count rule, the fail-closed
   * estimate checks, and the sharded emission shape on synthetic modules
   * ({@code f_i = i +# 0}, one block per binding): helper counts, method
   * sizes, infos contents via the Linker constructor signature, boundary
   * dispatch via link+run, the CS-8 no-imports-read rule, and rebuild-twice
   * identity.
   */
  private static void classSizeSharding() {
    check("shard: SHARD_BLOCKS", ClassLimits.SHARD_BLOCKS == 1818,
        String.valueOf(ClassLimits.SHARD_BLOCKS));
    check("shard: RUN_SHARD_BLOCKS", ClassLimits.RUN_SHARD_BLOCKS == 250,
        String.valueOf(ClassLimits.RUN_SHARD_BLOCKS));
    check("shard: INIT_BYTES_PER_BLOCK_MAX", ClassLimits.INIT_BYTES_PER_BLOCK_MAX == 33,
        String.valueOf(ClassLimits.INIT_BYTES_PER_BLOCK_MAX));
    check("shard: CAF_BYTES_PER_ENTRY_MAX", ClassLimits.CAF_BYTES_PER_ENTRY_MAX == 29,
        String.valueOf(ClassLimits.CAF_BYTES_PER_ENTRY_MAX));
    check("shard: RUN_BYTES_PER_BLOCK_MAX", ClassLimits.RUN_BYTES_PER_BLOCK_MAX == 10,
        String.valueOf(ClassLimits.RUN_BYTES_PER_BLOCK_MAX));
    // CSF-2: the built helper is N fills plus the 1-byte return epilogue
    // (59995 B, not 59994); the inequality must carry the +1.
    check("shard: full shard fits the backstop",
        ClassLimits.SHARD_BLOCKS * ClassLimits.INIT_BYTES_PER_BLOCK_MAX + 1 == 59995
            && ClassLimits.SHARD_BLOCKS * ClassLimits.INIT_BYTES_PER_BLOCK_MAX + 1
                <= ClassLimits.SHARD_CODE_MAX,
        "bytes=" + (ClassLimits.SHARD_BLOCKS * ClassLimits.INIT_BYTES_PER_BLOCK_MAX + 1));
    check("shard: SHARD_CODE_MAX under JVMS cap",
        ClassLimits.SHARD_CODE_MAX == 60000 && ClassLimits.SHARD_CODE_MAX < ClassLimits.METHOD_CODE_MAX,
        "max=" + ClassLimits.SHARD_CODE_MAX);
    // CSF-3: the estimate ceiling is (65535-64)/33 = 1983, not 65535/33:
    // requireShardEstimate refuses at entries*33+64 > 65535.
    check("shard: worst-case ceiling",
        (ClassLimits.METHOD_CODE_MAX - 64) / ClassLimits.INIT_BYTES_PER_BLOCK_MAX == 1983
            && ClassLimits.SHARD_BLOCKS
                < (ClassLimits.METHOD_CODE_MAX - 64) / ClassLimits.INIT_BYTES_PER_BLOCK_MAX,
        "ceiling=" + (ClassLimits.METHOD_CODE_MAX - 64) / ClassLimits.INIT_BYTES_PER_BLOCK_MAX);
    check("shard: POOL_SAFE", ClassLimits.POOL_SAFE == 60000, String.valueOf(ClassLimits.POOL_SAFE));
    check("shard: METHODS_SAFE", ClassLimits.METHODS_SAFE == 60000,
        String.valueOf(ClassLimits.METHODS_SAFE));
    int[][] initCounts = {{0, 1}, {1, 1}, {1817, 1}, {1818, 1}, {1819, 2}, {3636, 2}, {3637, 3}};
    for (int[] c : initCounts) {
      check("shard: init count n=" + c[0],
          ClassLimits.shardCount(c[0], ClassLimits.SHARD_BLOCKS) == c[1],
          "got " + ClassLimits.shardCount(c[0], ClassLimits.SHARD_BLOCKS));
    }
    int[][] runCounts = {{0, 1}, {1, 1}, {249, 1}, {250, 1}, {251, 2}, {500, 2}, {501, 3}};
    for (int[] c : runCounts) {
      check("shard: run count n=" + c[0],
          ClassLimits.shardCount(c[0], ClassLimits.RUN_SHARD_BLOCKS) == c[1],
          "got " + ClassLimits.shardCount(c[0], ClassLimits.RUN_SHARD_BLOCKS));
    }
    try {
      ClassLimits.requireShardEstimate(null, "initInfos$9", 1984, ClassLimits.INIT_BYTES_PER_BLOCK_MAX);
      check("shard: estimate drift refuses", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("shard: estimate drift refuses",
          f.owner() == null && f.getMessage().contains("<module>")
              && f.getMessage().contains("METHOD_CODE_MAX"),
          f.getMessage());
    }
    try {
      ClassLimits.requireShardEstimate(null, "initInfos$0", 1818, ClassLimits.INIT_BYTES_PER_BLOCK_MAX);
      check("shard: estimate operating point passes", true, "");
    } catch (Throwable t) {
      check("shard: estimate operating point passes", false, t.toString());
    }
    try {
      ClassLimits.requireShardEstimate(null, "initInfos$0", 1983, ClassLimits.INIT_BYTES_PER_BLOCK_MAX);
      check("shard: estimate ceiling passes", true, "");
    } catch (Throwable t) {
      check("shard: estimate ceiling passes", false, t.toString());
    }
    try {
      ClassLimits.requireShardCode(null, "initInfos$0", 60001);
      check("shard: helper backstop refuses", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("shard: helper backstop refuses",
          f.owner() == null && f.getMessage().contains("SHARD_CODE_MAX"), f.getMessage());
    }
    try {
      ClassLimits.requireStage1Footprint(null, 60001, 10);
      check("shard: pool trigger names Stage 2", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("shard: pool trigger names Stage 2",
          f.owner() == null && f.getMessage().contains("Stage 2"), f.getMessage());
    }
    try {
      ClassLimits.requireStage1Footprint(null, 10, 60001);
      check("shard: methods trigger names Stage 2", false, "no Failure");
    } catch (Codegen.Failure f) {
      check("shard: methods trigger names Stage 2",
          f.owner() == null && f.getMessage().contains("Stage 2"), f.getMessage());
    }
    syntheticShardEmission();
    shardFormalArity();
    shardDerivedBound();
    shardBoundSeamTriad();
    shardFillCafs();
    shardInfosEquality();
  }

  /** Synthetic {@code f_i = i +# 0} module: one block per binding, all admitted. */
  private static Doc shardDoc(int n) {
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Ident f = top("f" + i);
      Binder dummy = new Binder(local("x" + i), List.of(Rep.INT), false);
      binds.add(new Bind(new Binder(f, List.of(Rep.INT), true),
          new Closure("reentrant", "none", List.of(), List.of(dummy),
              new OpE(primop("+#"), List.of(intLit(i), intLit(0)), List.of(Rep.INT), null),
              List.of(Rep.INT), false)));
    }
    return new Doc("u", "M", List.of(), List.of(new ghcjvm.compiler.Jstg.BindGroup(false, binds)),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  /** Admits and compiles a synthetic module; fails checks (never throws) on refusal. */
  private static byte[] shardCompile(String tag, Doc doc, List<Verdict> orderOut, String[] manifestOut) {
    try {
      Admission admission = new Admission(Map.of("M", doc));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (ghcjvm.compiler.Jstg.Item item : doc.bindings()) {
        ghcjvm.compiler.Jstg.BindGroup g = (ghcjvm.compiler.Jstg.BindGroup) item;
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
          order.add(v);
        }
      }
      for (Verdict v : order) {
        if (v.refusal() != null) {
          check(tag + ": all admitted", false, v.id().pretty() + ": " + v.refusal());
          return null;
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] bytes = cg.compile();
      orderOut.addAll(order);
      manifestOut[0] = cg.manifest(order);
      return bytes;
    } catch (Throwable t) {
      check(tag + ": compiles", false, t.toString());
      return null;
    }
  }

  /** Method name to code_length (-1 when the method has no Code attribute). */
  private static Map<String, Integer> shardMethods(byte[] bytes) {
    Map<String, Integer> out = new LinkedHashMap<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      int len = -1;
      Optional<CodeModel> code = m.code();
      if (code.isPresent() && code.get() instanceof CodeAttribute attr) {
        len = attr.codeLength();
      }
      out.put(name, len);
    }
    return out;
  }

  private static void syntheticShardEmission() {
    for (int n : new int[] {0, 1, 2000, 2001, 4001}) {
      String tag = "shard: n=" + n;
      List<Verdict> order = new ArrayList<>();
      String[] manifest = new String[1];
      byte[] bytes = shardCompile(tag, shardDoc(n), order, manifest);
      if (bytes == null) {
        continue;
      }
      Map<String, Integer> methods = shardMethods(bytes);
      long blocks = methods.keySet().stream().filter(m -> m.matches("b\\d+")).count();
      check(tag + ": one block per binding", blocks == n, "blocks=" + blocks);
      // Wave 33E packs every infos table into ldc+invokestatic chunk calls, so
      // <init> needs no per-shard initInfos$k helpers in any shape (the
      // fillCafs$k helpers still shard CAF registration; runRange$k still
      // shards run). A CAF-free module therefore has zero init helpers even
      // past SHARD_BLOCKS; the sharded <init> stays a small dispatcher below.
      long initHelpers = methods.keySet().stream().filter(m -> m.startsWith("initInfos$")).count();
      long cafHelpers = methods.keySet().stream().filter(m -> m.startsWith("fillCafs$")).count();
      long runHelpers = methods.keySet().stream().filter(m -> m.startsWith("runRange$")).count();
      int expectRun =
          n > ClassLimits.RUN_SHARD_BLOCKS ? ClassLimits.shardCount(n, ClassLimits.RUN_SHARD_BLOCKS) : 0;
      check(tag + ": init helper count", initHelpers == 0, "helpers=" + initHelpers);
      check(tag + ": run helper count", runHelpers == expectRun, "helpers=" + runHelpers);
      check(tag + ": no CAF helpers without CAF uses", cafHelpers == 0, "helpers=" + cafHelpers);
      boolean sizesOk = true;
      String sizeDetail = "";
      for (Map.Entry<String, Integer> e : methods.entrySet()) {
        int cap = e.getKey().startsWith("initInfos$") ? ClassLimits.SHARD_CODE_MAX : ClassLimits.METHOD_CODE_MAX;
        if (e.getValue() > cap) {
          sizesOk = false;
          sizeDetail = e.getKey() + "=" + e.getValue();
        }
      }
      check(tag + ": every method within cap", sizesOk, sizeDetail);
      if (n > ClassLimits.SHARD_BLOCKS) {
        check(tag + ": sharded <init> is a dispatcher",
            methods.get("<init>") != null && methods.get("<init>") <= 512, "<init>=" + methods.get("<init>"));
      }
      if (n > ClassLimits.RUN_SHARD_BLOCKS) {
        check(tag + ": sharded run is a dispatcher",
            methods.get("run") != null && methods.get("run") <= 512, "run=" + methods.get("run"));
      }
      shardInfosAndScans(tag, bytes, n);
    }
    // Rebuild-twice identity for sharded emission (Goal 0026 reproducibility).
    List<Verdict> order = new ArrayList<>();
    String[] manifest = new String[1];
    byte[] first = shardCompile("shard: rebuild", shardDoc(2001), order, manifest);
    order.clear();
    byte[] second = shardCompile("shard: rebuild", shardDoc(2001), order, manifest);
    check("shard: rebuild-twice identical",
        first != null && second != null && Arrays.equals(first, second),
        first == null || second == null ? "compile failed"
            : ("len " + first.length + " vs " + second.length));
    // Live boundary dispatch through the sharded dispatcher (link+run).
    shardBoundaryDispatch();
  }

  /** Defines emitted module bytes under a child loader (any package; verifies). */
  private static Class<?> shardDefine(byte[] bytes) {
    ClassLoader parent = CompilerAbiCheck.class.getClassLoader();
    return new ClassLoader(parent) {
      Class<?> define() {
        return defineClass(null, bytes, 0, bytes.length);
      }
    }.define();
  }

  /**
   * Instantiates emitted bytes through the Linker constructor signature, checks
   * every infos entry, proves no {@code <init>}/{@code run}/helper reads the
   * {@code imports} contents (CS-8), and checks the fault parity of
   * out-of-range labels with the single shape.
   */
  private static void shardInfosAndScans(String tag, byte[] bytes, int n) {
    try {
      Class<?> cls = shardDefine(bytes);
      ghcjvm.rts.Code code = (ghcjvm.rts.Code) cls.getConstructor(
          ghcjvm.rts.Info[].class, Object[].class, ghcjvm.rts.Info[].class)
          .newInstance(new ghcjvm.rts.Info[0], new Object[0], new ghcjvm.rts.Info[0]);
      boolean infosOk = true;
      String infosDetail = "";
      for (int i = 0; i < n; i++) {
        ghcjvm.rts.Info info = code.info(i);
        if (info == null || info.label != i || info.code != code) {
          infosOk = false;
          infosDetail = "info(" + i + ")";
          break;
        }
      }
      check(tag + ": infos contents complete", infosOk, infosDetail);
      List<String> violations = new ArrayList<>();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        String name = m.methodName().stringValue();
        if (!name.equals("<init>") && !name.equals("run")
            && !name.startsWith("initInfos$") && !name.startsWith("fillCafs$")
            && !name.startsWith("runRange$") && !name.startsWith("runMid$")) {
          continue;
        }
        Optional<CodeModel> codeModel = m.code();
        if (codeModel.isEmpty()) {
          continue;
        }
        for (CodeElement el : codeModel.get()) {
          if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
              && fi.field().name().stringValue().equals("imports")) {
            violations.add(name + " reads imports");
          }
          if (el instanceof InvokeInstruction ii
              && ii.method().name().stringValue().equals("putIfAbsent")) {
            violations.add(name + " registers CAFs despite no CAF uses");
          }
        }
      }
      check(tag + ": no imports read, no stray CAF registration", violations.isEmpty(),
          String.join("; ", violations));
      Scheduler sched = new Scheduler(1);
      int faultLow = code.run(-1, sched.newFiber(0));
      int faultHigh = code.run(n + 100, sched.newFiber(0));
      check(tag + ": fault parity",
          faultLow == Abi.FAULT && faultHigh == Abi.FAULT,
          "run(-1)=" + faultLow + " run(n+100)=" + faultHigh);
    } catch (Throwable t) {
      check(tag + ": instantiate+scan", false, t.toString());
    }
  }

  /** Boundary labels of a 3-shard module dispatch to the right block (link+run). */
  private static void shardBoundaryDispatch() {
    String tag = "shard: dispatch";
    try {
      int n = 4001;
      List<Verdict> order = new ArrayList<>();
      String[] manifest = new String[1];
      byte[] bytes = shardCompile(tag, shardDoc(n), order, manifest);
      if (bytes == null) {
        return;
      }
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      jarFiles.put("hs/u/M.class", bytes);
      jarFiles.put("hs/u/M.link.json", manifest[0].getBytes(StandardCharsets.UTF_8));
      for (int label : new int[] {0, 1999, 2000, 2001, 3999, 4000}) {
        ghcjvm.rts.Info entry =
            new Linker(jarFiles).link("M", "f" + label, 1, List.of("int"), List.of("int"));
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(0, 1)) {
          check(tag + ": label " + label, false, "reserve: " + f.faultMessage());
          continue;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = 0;
        f.next = entry;
        int st = Dispatcher.run(f);
        check(tag + ": label " + label + " reaches block " + label,
            st == Abi.DONE && f.w[0] == label, "status=" + st + " w0=" + f.w[0]);
      }
    } catch (Throwable t) {
      check(tag + ": boundary dispatch", false, t.toString());
    }
  }

  /**
   * Synthetic CAF module: {@code pairs} of ({@code c_i} updatable thunk
   * {@code Box i}, {@code f_i} reentrant {@code \x s(void) -> enter c_i})
   * plus one trailing unused thunk {@code cu}, all under {@code prefix}.
   * Every {@code f_i} block is a FUNCTION with formal arity 2 over one lane,
   * so the {@code Info.block} lanes-sum default (1) is observably wrong;
   * every {@code c_i} is used (tail enter) and takes a statics slot while
   * {@code cu} takes none.
   */
  private static Doc cafDoc(int pairs, String prefix) {
    Map<String, Object> conM = new LinkedHashMap<>();
    conM.put("entity", "constructor");
    conM.put("module", "M");
    conM.put("name", "Box");
    conM.put("ns", "d");
    conM.put("unit", "u");
    Ident boxId = new Ident(Json.render(conM), "constructor", "u", "M", "d", "Box", null, -1);
    Map<String, Object> tcM = new LinkedHashMap<>();
    tcM.put("entity", "tycon");
    tcM.put("module", "M");
    tcM.put("name", "Box");
    tcM.put("ns", "tc");
    tcM.put("unit", "u");
    Ident boxTc = new Ident(Json.render(tcM), "tycon", "u", "M", "tc", "Box", null, -1);
    Jstg.Constructor boxCon =
        new Jstg.Constructor(boxId, boxTc, 1, 1, List.of(Rep.INT), null);
    List<Bind> binds = new ArrayList<>();
    for (int i = 0; i < pairs; i++) {
      Ident c = top(prefix + "c" + i);
      binds.add(new Bind(new Binder(c, List.of(Rep.LIFTED), true),
          new Closure("updatable", "none", List.of(), List.of(),
              new Jstg.ConE(boxId, List.of(intLit(i)), List.of(List.of(Rep.INT))),
              List.of(Rep.LIFTED), false)));
      Ident f = top(prefix + "f" + i);
      binds.add(new Bind(new Binder(f, List.of(Rep.LIFTED), true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(local("x" + i), List.of(Rep.INT), false),
                  new Binder(local("s" + i), List.of(), false)),
              new App(c, List.of()),
              List.of(Rep.LIFTED), false)));
    }
    Ident cu = top(prefix + "cu");
    binds.add(new Bind(new Binder(cu, List.of(Rep.LIFTED), true),
        new Closure("updatable", "none", List.of(), List.of(),
            new Jstg.ConE(boxId, List.of(intLit(7)), List.of(List.of(Rep.INT))),
            List.of(Rep.LIFTED), false)));
    return new Doc("u", "M", List.of(), List.of(new ghcjvm.compiler.Jstg.BindGroup(false, binds)),
        Map.of(boxId.key(), boxCon), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  /** Instantiates emitted module bytes through the Linker constructor signature. */
  private static ghcjvm.rts.Code shardInstantiate(String tag, byte[] bytes, Object[] statics) {
    try {
      Class<?> cls = shardDefine(bytes);
      return (ghcjvm.rts.Code) cls.getConstructor(
          ghcjvm.rts.Info[].class, Object[].class, ghcjvm.rts.Info[].class)
          .newInstance(new ghcjvm.rts.Info[0], statics, new ghcjvm.rts.Info[0]);
    } catch (Throwable t) {
      check(tag + ": instantiate", false, t.toString());
      return null;
    }
  }

  /**
   * CS1-2: the per-block bound is DERIVED from the shared emitter, not
   * merely pinned. A probe class bloats its constant pool past 255 entries
   * so every block constant takes {@code ldc_w}, then measures the
   * code-length delta of one {@code emitBlockInfo} fill per kind. A future
   * extra {@code ldc} (or any wider encoding) moves the delta and fails the
   * suite, forcing the bound and the envelope to be re-proved together.
   */
  private static void shardDerivedBound() {
    String tag = "shard: derived-bound";
    try {
      Codegen.BlockSpec fun =
          new Codegen.BlockSpec(50000, Abi.FUNCTION, "derived-bound-fun", top("dbf"));
      fun.wordArgs = 70000;
      fun.refArgs = 80000;
      fun.formalArity = 2;
      fun.wordSlots = 90000;
      fun.refSlots = 3;
      Codegen.BlockSpec th =
          new Codegen.BlockSpec(60000, Abi.THUNK, "derived-bound-thunk", top("dbt"));
      th.wordArgs = 1;
      th.refArgs = 0;
      th.wordSlots = 4;
      th.refSlots = 5;
      byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.ShardBoundProbe"), clb -> {
        boundProbeMethod(clb, "q", null);
        boundProbeMethod(clb, "pFun", fun);
        boundProbeMethod(clb, "pThunk", th);
      });
      Map<String, Integer> lens = shardMethods(bytes);
      int deltaFun = lens.get("pFun") - lens.get("q");
      int deltaThunk = lens.get("pThunk") - lens.get("q");
      // CS-2 arithmetic: aload (1) + 9x ldc_w (27) + aload_0 (1) +
      // invokestatic (3) + aastore (1) = 33; non-FUNCTION fills have 8 ldc.
      check(tag + ": FUNCTION fill measures 33 B", deltaFun == 33, "delta=" + deltaFun);
      check(tag + ": THUNK fill measures 30 B", deltaThunk == 30, "delta=" + deltaThunk);
      check(tag + ": INIT bound equals the derived FUNCTION bytes",
          ClassLimits.INIT_BYTES_PER_BLOCK_MAX == deltaFun,
          "bound=" + ClassLimits.INIT_BYTES_PER_BLOCK_MAX + " delta=" + deltaFun);
      // CSF-2: the built helper ends with a 1-byte return (exactly the +1
      // that broke the old 2000x30 proof); the derived inequality carries it.
      check(tag + ": derived full shard fits the backstop",
          (long) ClassLimits.SHARD_BLOCKS * deltaFun + 1 <= ClassLimits.SHARD_CODE_MAX,
          "bytes=" + ((long) ClassLimits.SHARD_BLOCKS * deltaFun + 1));
      check(tag + ": derived full-shard estimate fits the JVMS cap",
          (long) ClassLimits.SHARD_BLOCKS * deltaFun + 64 <= ClassLimits.METHOD_CODE_MAX,
          "estimate=" + ((long) ClassLimits.SHARD_BLOCKS * deltaFun + 64));
    } catch (Throwable t) {
      check(tag + ": probe", false, t.toString());
    }
  }

  /**
   * INV-QUAL-007 triad for the CS1-2 reference seam (P0 {@code a9c9c1551}:
   * {@code ldcInt} folding shrank the reference fills to FUNCTION 27 B /
   * THUNK 20 B, breaking the derived 33 B / 30 B bound). {@code emitBlockInfo}
   * / {@code emitThunkBlockInfo} must stay plain-{@code ldc} so every int
   * operand keeps its worst-case {@code ldc_w} width under a bloated pool;
   * production uses {@code emitPackedInfosCalls}, so the seam carries no
   * hot-path cost either way.
   */
  private static void shardBoundSeamTriad() {
    String tag = "seam: blockinfo-ldc";
    try {
      // Regression: all-small-int specs maximize the old fold signal (every
      // int operand sits in -1..5 and would have become a 1-byte iconst).
      // Measured 15 B / 14 B before the fix; the bound demands 33 B / 30 B.
      Codegen.BlockSpec smallFun =
          new Codegen.BlockSpec(5, Abi.FUNCTION, "seam-small-fun", top("ssf"));
      smallFun.wordArgs = 4;
      smallFun.refArgs = 0;
      smallFun.formalArity = 2;
      smallFun.wordSlots = 3;
      smallFun.refSlots = 1;
      Codegen.BlockSpec smallTh =
          new Codegen.BlockSpec(6, Abi.THUNK, "seam-small-thunk", top("sst"));
      smallTh.wordArgs = 1;
      smallTh.refArgs = 2;
      smallTh.wordSlots = 3;
      smallTh.refSlots = 4;
      byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.SeamLdcProbe"), clb -> {
        boundProbeMethod(clb, "q", null);
        boundProbeMethod(clb, "pFun", smallFun);
        boundProbeMethod(clb, "pThunk", smallTh);
      });
      Map<String, Integer> lens = shardMethods(bytes);
      int deltaFun = lens.get("pFun") - lens.get("q");
      int deltaThunk = lens.get("pThunk") - lens.get("q");
      check(tag + ": regression FUNCTION fill measures 33 B", deltaFun == 33, "delta=" + deltaFun);
      check(tag + ": regression THUNK fill measures 30 B", deltaThunk == 30, "delta=" + deltaThunk);
      // Positive (+): the repaired encoding carries boundary values exactly,
      // end to end through load and execution.
      ClassDesc cd = ClassDesc.of("ghcjvm.compiler.SeamLdcValues");
      ClassDesc cdCode = ClassDesc.of("ghcjvm.rts.Code");
      ClassDesc cdInfo = ClassDesc.of("ghcjvm.rts.Info");
      MethodTypeDesc mt = MethodTypeDesc.of(cdInfo, cdCode);
      Codegen.BlockSpec con = new Codegen.BlockSpec(7, Abi.CONSTRUCTOR, "seam-con", top("sc"));
      con.wordArgs = 1;
      con.refArgs = 1;
      con.wordSlots = 2;
      con.refSlots = 3;
      Codegen.BlockSpec proofTh =
          new Codegen.BlockSpec(8, Abi.THUNK, "seam-proof-thunk", top("spt"));
      proofTh.wordArgs = 1;
      proofTh.refArgs = 0;
      proofTh.wordSlots = 2;
      proofTh.refSlots = 3;
      proofTh.captureWordsFullWidth = true;
      byte[] vbytes = ClassFile.of().build(cd, clb -> {
        valueProbeMethod(clb, "makeSmallFun", mt, smallFun);
        valueProbeMethod(clb, "makeCon", mt, con);
        valueProbeMethod(clb, "makeProofThunk", mt, proofTh);
      });
      MethodHandles.Lookup lookup = MethodHandles.lookup()
          .defineHiddenClass(vbytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
      java.lang.invoke.MethodType sig =
          java.lang.invoke.MethodType.methodType(ghcjvm.rts.Info.class, ghcjvm.rts.Code.class);
      ghcjvm.rts.Info f = (ghcjvm.rts.Info) lookup.findStatic(lookup.lookupClass(), "makeSmallFun", sig)
          .invoke((ghcjvm.rts.Code) null);
      check(tag + ": + small FUNCTION values",
          f.label == 5 && f.kind == Abi.FUNCTION && f.name.equals("seam-small-fun")
              && f.wordArgs == 4 && f.refArgs == 0 && f.formalArity == 2
              && f.wordSlots == 3 && f.refSlots == 1,
          infoString(f));
      ghcjvm.rts.Info c = (ghcjvm.rts.Info) lookup.findStatic(lookup.lookupClass(), "makeCon", sig)
          .invoke((ghcjvm.rts.Code) null);
      // Non-FUNCTION kinds take the lanes-sum default arity (wordArgs +
      // refArgs), not an explicit formal: see Info.block.
      check(tag + ": + CONSTRUCTOR values",
          c.label == 7 && c.kind == Abi.CONSTRUCTOR && c.name.equals("seam-con")
              && c.wordArgs == 1 && c.refArgs == 1 && c.formalArity == 2
              && c.wordSlots == 2 && c.refSlots == 3,
          infoString(c));
      ghcjvm.rts.Info t = (ghcjvm.rts.Info) lookup.findStatic(lookup.lookupClass(), "makeProofThunk", sig)
          .invoke((ghcjvm.rts.Code) null);
      check(tag + ": + proof-bit THUNK values",
          t.label == 8 && t.kind == Abi.THUNK && t.name.equals("seam-proof-thunk")
              && t.wordArgs == 1 && t.refArgs == 0 && t.formalArity == 1
              && t.wordSlots == 2 && t.refSlots == 3 && t.captureWordsFullWidth,
          infoString(t));
      // Negative (-): the probe trips on any wider encoding (one extra
      // ldc_w plus its pop moves the delta by exactly 4 B), so a future
      // widening cannot pass silently; and without pool bloat the same fill
      // measures strictly below the bound, proving the bloat is load-bearing
      // rather than decorative.
      ClassDesc cdCode2 = ClassDesc.of("ghcjvm.rts.Code");
      ClassDesc cdInfoArr = ClassDesc.of("ghcjvm.rts.Info").arrayType();
      MethodTypeDesc mt2 = MethodTypeDesc.of(ConstantDescs.CD_void, cdCode2, cdInfoArr);
      byte[] tamper = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.SeamLdcTamper"), clb -> {
        boundProbeMethod(clb, "q", null);
        clb.withMethodBody("pTampered", mt2, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          for (int i = 0; i < 300; i++) {
            cb.ldc("shard-bound-filler-" + i);
            cb.pop();
          }
          cb.aload(1);
          Codegen.emitBlockInfo(cb, smallFun);
          cb.ldc("seam-tamper");
          cb.pop();
          cb.return_();
        });
      });
      Map<String, Integer> tlens = shardMethods(tamper);
      int deltaTampered = tlens.get("pTampered") - tlens.get("q");
      check(tag + ": - one extra ldc moves the delta by 4 B",
          deltaTampered == deltaFun + 4, "delta=" + deltaTampered + " clean=" + deltaFun);
      byte[] lean = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.SeamLdcLean"), clb -> {
        clb.withMethodBody("q", mt2, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> cb.return_());
        clb.withMethodBody("pFun", mt2, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(1);
          Codegen.emitBlockInfo(cb, smallFun);
          cb.return_();
        });
      });
      Map<String, Integer> llens = shardMethods(lean);
      int deltaLean = llens.get("pFun") - llens.get("q");
      check(tag + ": - unbloathed fill measures below the bound", deltaLean < 33, "delta=" + deltaLean);
    } catch (Throwable t) {
      check(tag + ": probe", false, t.toString());
    }
  }

  /**
   * One bound-probe method: 300 filler constants (shared pool entries, so
   * the filler cancels in the delta) plus, unless {@code spec} is null, the
   * exact shard-helper sequence ({@code aload_1} array load, then the shared
   * emitter). Never loaded; only measured.
   */
  private static void boundProbeMethod(ClassBuilder clb, String name, Codegen.BlockSpec spec) {
    ClassDesc cdCode = ClassDesc.of("ghcjvm.rts.Code");
    ClassDesc cdInfoArr = ClassDesc.of("ghcjvm.rts.Info").arrayType();
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_void, cdCode, cdInfoArr);
    clb.withMethodBody(name, mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
      for (int i = 0; i < 300; i++) {
        cb.ldc("shard-bound-filler-" + i);
        cb.pop();
      }
      if (spec != null) {
        cb.aload(1);
        Codegen.emitBlockInfo(cb, spec);
      }
      cb.return_();
    });
  }

  /**
   * CS1-1 (ADR 0018): the sharded shape must record the explicit FUNCTION
   * formal arity, exactly like the single shape (Wave 33E: both shapes share
   * the packed infos emitter). Compares the same logical blocks (labels 0..1:
   * {@code c0}, {@code f0}) between a 3-block unsharded module and a module
   * just past one shard.
   */
  private static void shardFormalArity() {
    String tag = "shard: formal-arity";
    int pairs = ClassLimits.SHARD_BLOCKS / 2 + 1;
    List<Verdict> orderSmall = new ArrayList<>();
    String[] manifestSmall = new String[1];
    byte[] small = shardCompile(tag + " small", cafDoc(1, ""), orderSmall, manifestSmall);
    List<Verdict> orderBig = new ArrayList<>();
    String[] manifestBig = new String[1];
    byte[] big = shardCompile(tag + " big", cafDoc(pairs, ""), orderBig, manifestBig);
    if (small == null || big == null) {
      return;
    }
    ghcjvm.rts.Code unsharded = shardInstantiate(tag + " small", small, new Object[1]);
    ghcjvm.rts.Code sharded = shardInstantiate(tag + " big", big, new Object[pairs]);
    if (unsharded == null || sharded == null) {
      return;
    }
    check(tag + ": f0 is FUNCTION",
        unsharded.info(1).kind == Abi.FUNCTION && sharded.info(1).kind == Abi.FUNCTION,
        "unsharded=" + unsharded.info(1).kind + " sharded=" + sharded.info(1).kind);
    check(tag + ": unsharded void-formal function records arity 2",
        unsharded.info(1).formalArity == 2,
        "formal=" + unsharded.info(1).formalArity);
    boolean ok = true;
    String detail = "";
    for (int i = 0; i < 2; i++) {
      int a = unsharded.info(i).formalArity;
      int b = sharded.info(i).formalArity;
      if (a != b) {
        ok = false;
        detail = "label " + i + ": unsharded formal=" + a + " sharded formal=" + b;
        break;
      }
    }
    check(tag + ": sharded formal arity == unsharded", ok, detail);
    check(tag + ": sharded void-formal function records arity 2",
        sharded.info(1).formalArity == 2,
        "formal=" + sharded.info(1).formalArity);
  }

  /**
   * CS1-3: multi-shard {@code fillCafs$k}. A 3-shard CAF module with used
   * CAFs in every shard must fill every used CAF's statics slot with the
   * Thunk registered under its key (label 0 shared with the single-shape
   * registration via {@code putIfAbsent}, the rest freshly registered),
   * while the unused trailing CAF registers nothing.
   */
  private static void shardFillCafs() {
    String tag = "shard: fill-cafs";
    int pairs = 1900;
    List<Verdict> orderSmall = new ArrayList<>();
    String[] manifestSmall = new String[1];
    byte[] small = shardCompile(tag + " small", cafDoc(1, "m"), orderSmall, manifestSmall);
    List<Verdict> orderBig = new ArrayList<>();
    String[] manifestBig = new String[1];
    byte[] big = shardCompile(tag + " big", cafDoc(pairs, "m"), orderBig, manifestBig);
    if (small == null || big == null) {
      return;
    }
    Map<String, Integer> methods = shardMethods(big);
    // Wave 33E: the 3801-block module still spans three shards, but the packed
    // <init> needs no initInfos$k helpers; CAF registration still shards.
    long initHelpers = methods.keySet().stream().filter(m -> m.startsWith("initInfos$")).count();
    long cafHelpers = methods.keySet().stream().filter(m -> m.startsWith("fillCafs$")).count();
    check(tag + ": no initInfos helpers in the packed shape", initHelpers == 0, "helpers=" + initHelpers);
    check(tag + ": one fillCafs helper per non-empty shard", cafHelpers == 3, "helpers=" + cafHelpers);
    Object[] staticsSmall = new Object[1];
    ghcjvm.rts.Code unsharded = shardInstantiate(tag + " small", small, staticsSmall);
    Object[] staticsBig = new Object[pairs];
    ghcjvm.rts.Code sharded = shardInstantiate(tag + " big", big, staticsBig);
    if (unsharded == null || sharded == null) {
      return;
    }
    Map<Integer, Thunk> byLabel = new LinkedHashMap<>();
    boolean slotsOk = true;
    String slotsDetail = "";
    for (int i = 0; i < staticsBig.length; i++) {
      Object cell = staticsBig[i];
      if (!(cell instanceof Thunk th)) {
        slotsOk = false;
        slotsDetail = "slot " + i + " is " + cell;
        break;
      }
      if (byLabel.put(th.info.label, th) != null) {
        slotsOk = false;
        slotsDetail = "duplicate label " + th.info.label;
        break;
      }
    }
    check(tag + ": every statics slot holds a distinct Thunk", slotsOk, slotsDetail);
    boolean labelsOk = byLabel.size() == pairs;
    String labelsDetail = "thunks=" + byLabel.size() + " pairs=" + pairs;
    for (int i = 0; labelsOk && i < pairs; i++) {
      if (!byLabel.containsKey(2 * i)) {
        labelsOk = false;
        labelsDetail = "missing thunk label " + (2 * i);
      }
    }
    check(tag + ": one Thunk per used CAF label", labelsOk, labelsDetail);
    check(tag + ": unused CAF takes no slot", !byLabel.containsKey(2 * pairs),
        "label " + (2 * pairs) + " present");
    boolean regOk = true;
    String regDetail = "";
    for (int i = 0; i < pairs; i++) {
      Thunk th = byLabel.get(2 * i);
      if (th == null) {
        continue;
      }
      Object reg = CafRegistry.RUNTIME.get("M." + top("mc" + i).key());
      if (reg != th) {
        regOk = false;
        regDetail = "mc" + i + " not registered under its key";
        break;
      }
      if (i == 0) {
        if (staticsSmall[0] != th) {
          regOk = false;
          regDetail = "label 0 not shared with the single-shape registration";
          break;
        }
      } else if (th.info.code != sharded) {
        regOk = false;
        regDetail = "mc" + i + " not freshly registered here";
        break;
      }
    }
    check(tag + ": Thunks registered under their keys", regOk, regDetail);
    check(tag + ": unused CAF registers nothing",
        CafRegistry.RUNTIME.get("M." + top("mcu").key()) == null, "mcu registered");
  }

  /**
   * CS1-4: sharded {@code infos} equal unsharded emission on every field
   * (kind, name, word/ref args, formal arity, word/ref slots), plus absolute
   * pins and an emitter value probe. The module comparison cannot see a
   * same-shape field swap (both shapes share the emitter), so the value
   * probe executes the emitter on fabricated specs with distinct slots.
   * CSF-4: the cross-shape comparison also covers shard 1 via the common
   * prefix of an unsharded 1401-block module with the sharded 1821-block
   * module, plus an absolute FUNCTION pin at label 1819 (shard 1). (Wave 33E
   * packs <init>, so even 1817 blocks fit the single shape; 1401 stays the
   * comparison vehicle because its labels are a strict prefix of the 1821
   * module's.)
   */
  private static void shardInfosEquality() {
    String tag = "shard: infos-equality";
    int pairs = ClassLimits.SHARD_BLOCKS / 2 + 1;
    List<Verdict> orderSmall = new ArrayList<>();
    String[] manifestSmall = new String[1];
    byte[] small = shardCompile(tag + " small", cafDoc(1, "e"), orderSmall, manifestSmall);
    List<Verdict> orderBig = new ArrayList<>();
    String[] manifestBig = new String[1];
    byte[] big = shardCompile(tag + " big", cafDoc(pairs, "e"), orderBig, manifestBig);
    if (small == null || big == null) {
      return;
    }
    ghcjvm.rts.Code unsharded = shardInstantiate(tag + " small", small, new Object[1]);
    ghcjvm.rts.Code sharded = shardInstantiate(tag + " big", big, new Object[pairs]);
    if (unsharded == null || sharded == null) {
      return;
    }
    // Labels 0..1 are the same logical blocks in both shapes (ec0, ef0).
    boolean eqOk = true;
    String eqDetail = "";
    for (int i = 0; i < 2; i++) {
      String diff = infoDiff(unsharded.info(i), sharded.info(i));
      if (diff != null) {
        eqOk = false;
        eqDetail = "label " + i + ": " + diff;
        break;
      }
    }
    check(tag + ": sharded infos equal unsharded on every field", eqOk, eqDetail);
    ghcjvm.rts.Info c0 = unsharded.info(0);
    check(tag + ": thunk fields absolute",
        c0.kind == Abi.THUNK && c0.name.equals("M.ec0") && c0.wordArgs == 0 && c0.refArgs == 0
            && c0.formalArity == 0 && c0.wordSlots == 0 && c0.refSlots == 0,
        infoString(c0));
    ghcjvm.rts.Info f0 = unsharded.info(1);
    check(tag + ": function fields absolute",
        f0.kind == Abi.FUNCTION && f0.name.equals("M.ef0") && f0.wordArgs == 1 && f0.refArgs == 0
            && f0.formalArity == 2 && f0.wordSlots == 0 && f0.refSlots == 0,
        infoString(f0));
    ghcjvm.rts.Info cu = sharded.info(2 * pairs);
    check(tag + ": sharded trailing thunk absolute",
        cu.kind == Abi.THUNK && cu.name.equals("M.ecu") && cu.formalArity == 0,
        infoString(cu));
    // CSF-4: the labels 0..1 comparison above covers shard 0 only. Compare
    // the common prefix of an unsharded 1401-block module with the sharded
    // 1821-block module, and pin one FUNCTION living in shard 1.
    List<Verdict> orderMid = new ArrayList<>();
    String[] manifestMid = new String[1];
    byte[] mid = shardCompile(tag + " mid", cafDoc(700, "e"), orderMid, manifestMid);
    if (mid == null) {
      return;
    }
    // Wave 33E: the single shape has no shard helpers at all (packed <init>
    // fills infos inline and there are no per-shard helpers to emit).
    Map<String, Integer> midMethods = shardMethods(mid);
    check(tag + ": 1401-block module keeps the single shape",
        midMethods.keySet().stream()
            .noneMatch(n -> n.startsWith("initInfos$") || n.startsWith("fillCafs$")),
        midMethods.keySet().toString());
    // Wave 33E: the 1821-block module spans two shards via the block-count
    // route. Infos fill through packed chunk calls in a small <init>
    // dispatcher; only CAF registration shards (one fillCafs$k helper per
    // non-empty shard).
    Map<String, Integer> bigMethods = shardMethods(big);
    boolean noInitHelpers =
        bigMethods.keySet().stream().noneMatch(n -> n.startsWith("initInfos$"));
    check(tag + ": 1821-block module shards fillCafs, not initInfos",
        noInitHelpers && bigMethods.containsKey("fillCafs$0") && bigMethods.containsKey("fillCafs$1")
            && !bigMethods.containsKey("fillCafs$2"),
        bigMethods.keySet().toString());
    check(tag + ": 1821-block sharded <init> is a dispatcher",
        bigMethods.get("<init>") != null && bigMethods.get("<init>") <= 512,
        "<init>=" + bigMethods.get("<init>"));
    ghcjvm.rts.Code midCode = shardInstantiate(tag + " mid", mid, new Object[700]);
    if (midCode == null) {
      return;
    }
    // Labels 0..1399 are the same logical blocks (ec0..ef699) in both
    // shapes; label 1400 diverges (trailing ecu vs ec700).
    boolean prefixOk = true;
    String prefixDetail = "";
    for (int i = 0; i < 1400; i++) {
      String diff = infoDiff(midCode.info(i), sharded.info(i));
      if (diff != null) {
        prefixOk = false;
        prefixDetail = "label " + i + ": " + diff;
        break;
      }
    }
    check(tag + ": unsharded prefix equals sharded on every field", prefixOk, prefixDetail);
    // Label 1819 is ef909, a FUNCTION in shard 1 (labels 1818..1820).
    ghcjvm.rts.Info f909 = sharded.info(1819);
    check(tag + ": sharded shard-1 function absolute",
        f909.kind == Abi.FUNCTION && f909.name.equals("M.ef909") && f909.wordArgs == 1 && f909.refArgs == 0
            && f909.formalArity == 2 && f909.wordSlots == 0 && f909.refSlots == 0,
        infoString(f909));
    shardEmitterValues(tag);
  }

  /** Field-by-field diff of two infos, or null when every field matches. */
  private static String infoDiff(ghcjvm.rts.Info a, ghcjvm.rts.Info b) {
    if (a.kind != b.kind) {
      return "kind " + a.kind + " vs " + b.kind;
    }
    if (!a.name.equals(b.name)) {
      return "name " + a.name + " vs " + b.name;
    }
    if (a.wordArgs != b.wordArgs) {
      return "wordArgs " + a.wordArgs + " vs " + b.wordArgs;
    }
    if (a.refArgs != b.refArgs) {
      return "refArgs " + a.refArgs + " vs " + b.refArgs;
    }
    if (a.formalArity != b.formalArity) {
      return "formalArity " + a.formalArity + " vs " + b.formalArity;
    }
    if (a.wordSlots != b.wordSlots) {
      return "wordSlots " + a.wordSlots + " vs " + b.wordSlots;
    }
    if (a.refSlots != b.refSlots) {
      return "refSlots " + a.refSlots + " vs " + b.refSlots;
    }
    return null;
  }

  private static String infoString(ghcjvm.rts.Info i) {
    return "kind=" + i.kind + " name=" + i.name + " w=" + i.wordArgs + " r=" + i.refArgs
        + " formal=" + i.formalArity + " ws=" + i.wordSlots + " rs=" + i.refSlots;
  }

  /** Executes the shared emitter on fabricated specs and checks every Info field. */
  private static void shardEmitterValues(String tag) {
    try {
      Codegen.BlockSpec fun =
          new Codegen.BlockSpec(50001, Abi.FUNCTION, "value-fun", top("vf"));
      fun.wordArgs = 7;
      fun.refArgs = 8;
      fun.formalArity = 2;
      fun.wordSlots = 11;
      fun.refSlots = 12;
      Codegen.BlockSpec th =
          new Codegen.BlockSpec(60001, Abi.THUNK, "value-thunk", top("vt"));
      th.wordArgs = 1;
      th.refArgs = 2;
      th.wordSlots = 13;
      th.refSlots = 14;
      ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ShardValueProbe");
      ClassDesc cdCode = ClassDesc.of("ghcjvm.rts.Code");
      ClassDesc cdInfo = ClassDesc.of("ghcjvm.rts.Info");
      MethodTypeDesc mt = MethodTypeDesc.of(cdInfo, cdCode);
      byte[] bytes = ClassFile.of().build(cd, clb -> {
        valueProbeMethod(clb, "makeFun", mt, fun);
        valueProbeMethod(clb, "makeThunk", mt, th);
      });
      MethodHandles.Lookup lookup = MethodHandles.lookup()
          .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
      java.lang.invoke.MethodType sig =
          java.lang.invoke.MethodType.methodType(ghcjvm.rts.Info.class, ghcjvm.rts.Code.class);
      ghcjvm.rts.Info f = (ghcjvm.rts.Info) lookup.findStatic(lookup.lookupClass(), "makeFun", sig)
          .invoke((ghcjvm.rts.Code) null);
      check(tag + ": emitter FUNCTION values",
          f.label == 50001 && f.kind == Abi.FUNCTION && f.name.equals("value-fun")
              && f.wordArgs == 7 && f.refArgs == 8 && f.formalArity == 2
              && f.wordSlots == 11 && f.refSlots == 12,
          infoString(f));
      ghcjvm.rts.Info t = (ghcjvm.rts.Info) lookup.findStatic(lookup.lookupClass(), "makeThunk", sig)
          .invoke((ghcjvm.rts.Code) null);
      check(tag + ": emitter THUNK values",
          t.label == 60001 && t.kind == Abi.THUNK && t.name.equals("value-thunk")
              && t.wordArgs == 1 && t.refArgs == 2 && t.formalArity == 3
              && t.wordSlots == 13 && t.refSlots == 14,
          infoString(t));
    } catch (Throwable t) {
      check(tag + ": emitter value probe", false, t.toString());
    }
  }

  /** One executed probe method: fills one array slot via the shared emitter, returns it. */
  private static void valueProbeMethod(ClassBuilder clb, String name, MethodTypeDesc mt,
      Codegen.BlockSpec spec) {
    ClassDesc cdInfo = ClassDesc.of("ghcjvm.rts.Info");
    clb.withMethodBody(name, mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
      cb.ldc(spec.label + 1);
      cb.anewarray(cdInfo);
      cb.dup();
      Codegen.emitBlockInfo(cb, spec);
      cb.ldc(spec.label);
      cb.aaload();
      cb.areturn();
    });
  }

  /** Build a tiny class that applies {@code stub}'s emitter and invoke it. */
  private static Object emitAndRunRefIdentity(Primops.Spec stub, Object arg) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.RefLaneStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.of("java.lang.Object"), ClassDesc.of("java.lang.Object"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("id", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // arg in slot 0; result local in slot 1
        stub.emitter().emit(cb, new int[] {0}, new int[] {1});
        cb.aload(1);
        cb.areturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "id",
            java.lang.invoke.MethodType.methodType(Object.class, Object.class))
        .invoke(arg);
  }

  private static Verdict admit(Bind bind) {
    Doc doc = doc(bind);
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static Doc doc(Bind bind) {
    return new Doc(
        "u",
        "M",
        List.of(),
        List.of(new ghcjvm.compiler.Jstg.BindGroup(false, List.of(bind))),
        Map.of(),
        Map.of(),
        Map.of(),
        new Interface("0", Map.of()));
  }

  private static Bind opBody(Expr body, List<Binder> args) {
    Ident f = top("f");
    Binder fb = new Binder(f, List.of(Rep.INT), true);
    // Top-level reentrant closures must have at least one argument.
    List<Binder> params = args.isEmpty()
        ? List.of(new Binder(local("dummy"), List.of(Rep.INT), false))
        : args;
    Closure cl = new Closure("reentrant", "none", List.of(), params, body, List.of(Rep.INT), false);
    return new Bind(fb, cl);
  }

  private static LitArg intLit(long n) {
    return new LitArg(numberLit("int", Long.toString(n)));
  }

  private static Ident top(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, -1);
  }

  /**
   * LR-1: two-module compile+link+run where VA calls VB.f :: Int# → (# #).
   * Tip Codegen must emit {@code "result_reps":[]} on the import so the tip
   * linker accepts the program (parent tip omitted the key → exit 3).
   *
   * <p>Documents are the reconstructed fixtures under
   * {@code oracle/0000/evidence/2026-09-26-r9-r10-fix/void/} (canonical JSON).
   */
  private static void voidResultCrossModuleCompileLinkRun() {
    try {
      Path vbSrc = Path.of("oracle/0000/evidence/2026-09-26-r9-r10-fix/void/VB.jstg.json");
      Path vaSrc = Path.of("oracle/0000/evidence/2026-09-26-r9-r10-fix/void/VA.jstg.json");
      if (!Files.isRegularFile(vbSrc) || !Files.isRegularFile(vaSrc)) {
        check("LR-1: VA→VB.f void-result fixtures present", false,
            "missing " + vbSrc.toAbsolutePath() + " or " + vaSrc.toAbsolutePath());
        return;
      }
      Path dir = Files.createTempDirectory("ghc-jvm-lr1-void-");
      Path vb = dir.resolve("VB.jstg.json");
      Path va = dir.resolve("VA.jstg.json");
      Files.copy(vbSrc, vb);
      Files.copy(vaSrc, va);
      Map<String, byte[]> entries = Main.compile(List.of(vb, va));
      String vaManifest = new String(entries.get("hs/main/VA.link.json"), StandardCharsets.UTF_8);
      check("LR-1: VA import carries result_reps:[]",
          vaManifest.contains("\"result_reps\":[]"),
          vaManifest);
      check("LR-1: link manifest version is 2",
          vaManifest.contains("\"version\":2"),
          vaManifest);
      Path jar = dir.resolve("out.jar");
      Main.writeJar(jar, entries);
      String java = ProcessHandle.current().info().command().orElse("java");
      ProcessBuilder pb = new ProcessBuilder(
          java, "-cp", System.getProperty("java.class.path"),
          "ghcjvm.rts.Main", jar.toString(), "VA.entry", "0");
      pb.redirectErrorStream(true);
      Process p = pb.start();
      ByteArrayOutputStream buf = new ByteArrayOutputStream();
      try (InputStream in = p.getInputStream()) {
        in.transferTo(buf);
      }
      int exit = p.waitFor();
      String out = buf.toString(StandardCharsets.UTF_8).trim();
      // Main prints the Int# result on stdout; link refusals go to stderr (merged).
      String last = out.lines().reduce((a, b) -> b).orElse(out);
      check("LR-1: VA→VB.f void-result compile+link+run exit 0", exit == 0, "exit " + exit + " out=" + out);
      check("LR-1: VA→VB.f prints 42", last.equals("42"), out);
    } catch (Throwable t) {
      check("LR-1: VA→VB.f void-result compile+link+run", false, t.toString());
    }
  }

  /**
   * MV17-1 / MF17 follow-ups: blocked take/read/put in non-tail position must
   * resume the continuation (BcTake/BcRead → 105 for n=5; BcPut → 1085 for n=85).
   * Fixtures live under {@code jvm/compiler/test/.../fixtures/mvar-block-cont/}
   * (not the evidence folder). A second registered fiber wakes the parked one.
   */
  private static void mVarBlockingNonTailResume() {
    mVarBlockContProbe("BcTake", 5, 105, /*wakeByPut*/ true);
    mVarBlockContProbe("BcRead", 5, 105, /*wakeByPut*/ true);
    mVarBlockContProbe("BcPut", 85, 1085, /*wakeByPut*/ false);
  }

  private static void mVarBlockContProbe(
      String module, long n, long expect, boolean wakeByPut) {
    String tag = module;
    try {
      Path src = Path.of(
          "jvm/compiler/test/ghcjvm/compiler/fixtures/mvar-block-cont/"
              + module + ".jstg.json");
      if (!Files.isRegularFile(src)) {
        // compiler-test cwd may be jvm/compiler
        Path alt = Path.of("test/ghcjvm/compiler/fixtures/mvar-block-cont/"
            + module + ".jstg.json");
        if (Files.isRegularFile(alt)) {
          src = alt;
        } else {
          check(tag + ": JSTG fixture present", false, src.toAbsolutePath().toString());
          return;
        }
      }
      Path dir = Files.createTempDirectory("ghc-jvm-mv17-" + module.toLowerCase() + "-");
      Path jstg = dir.resolve(module + ".jstg.json");
      Files.copy(src, jstg);
      Map<String, byte[]> entries = Main.compile(List.of(jstg));
      Path jar = dir.resolve("block.jar");
      Main.writeJar(jar, entries);
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
        while (en.hasMoreElements()) {
          java.util.jar.JarEntry e = en.nextElement();
          if (!e.isDirectory()) {
            try (InputStream in = jf.getInputStream(e)) {
              jarFiles.put(e.getName(), in.readAllBytes());
            }
          }
        }
      }
      Info entry = new Linker(jarFiles)
          .link(module, "entry", 1, List.of("int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(0, 1)) {
        check(tag + ": reserve Stop", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = n;
      f.next = entry;
      int first = Dispatcher.run(f);
      check(tag + ": first run BLOCKs", first == Abi.BLOCK, "status=" + first);
      check(tag + ": blocked on MVar", f.blockedOn instanceof MVar, "on=" + f.blockedOn);
      MVar m = (MVar) f.blockedOn;
      Fiber waker = sched.newFiber(0);
      waker.next = ghcjvm.rts.ContinueResume.frame();
      int wakeSt;
      if (wakeByPut) {
        waker.r[1] = new Object(); // payload ignored; continuation uses free n
        wakeSt = m.put(waker);
      } else {
        wakeSt = m.take(waker);
      }
      check(tag + ": wake (CONTINUE)", wakeSt == Abi.CONTINUE, "st=" + wakeSt);
      sched.caps.get(0).drainInbox();
      check(tag + ": fiber READY after drain", f.state == FiberState.READY, "state=" + f.state);
      int second = Dispatcher.run(f);
      check(tag + ": resume DONE", second == Abi.DONE,
          "status=" + second + " fault=" + f.faultMessage());
      check(tag + ": w[0]=" + expect, f.w[0] == expect, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check(tag + ": compile+park+wake+resume", false, t.toString());
    }
  }

  /**
   * SF-1: compiled {@code atomically#}+{@code retry#} park+wake with a free-var
   * continuation ({@code n +# 100#} → 105). Fixture under
   * {@code fixtures/stm-retry-park/}; wake writes the blocked TVar via a second
   * registered fiber. {@code StmRetryWake} corpus is a non-parking twin.
   */
  private static void stmRetryParkWake() {
    try {
      Path src = Path.of(
          "jvm/compiler/test/ghcjvm/compiler/fixtures/stm-retry-park/SfRetryPark.jstg.json");
      if (!Files.isRegularFile(src)) {
        Path alt = Path.of("test/ghcjvm/compiler/fixtures/stm-retry-park/SfRetryPark.jstg.json");
        if (Files.isRegularFile(alt)) {
          src = alt;
        } else {
          check("SF-1: SfRetryPark JSTG fixture present", false, src.toAbsolutePath().toString());
          return;
        }
      }
      Path dir = Files.createTempDirectory("ghc-jvm-sf1-retry-");
      Path jstg = dir.resolve("SfRetryPark.jstg.json");
      Files.copy(src, jstg);
      Map<String, byte[]> entries = Main.compile(List.of(jstg));
      Path jar = dir.resolve("retry.jar");
      Main.writeJar(jar, entries);
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
        while (en.hasMoreElements()) {
          java.util.jar.JarEntry e = en.nextElement();
          if (!e.isDirectory()) {
            try (InputStream in = jf.getInputStream(e)) {
              jarFiles.put(e.getName(), in.readAllBytes());
            }
          }
        }
      }
      Info entry = new Linker(jarFiles)
          .link("SfRetryPark", "entry", 1, List.of("int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(0, 1)) {
        check("SF-1: reserve Stop", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 5;
      f.next = entry;
      int first = Dispatcher.run(f);
      check("SF-1: first run BLOCKs", first == Abi.BLOCK, "status=" + first);
      check("SF-1: blocked on TVar", f.blockedOn instanceof TVar, "on=" + f.blockedOn);
      TVar tv = (TVar) f.blockedOn;
      // Payload must be an I# Con — the compiled action cases on I# then lit 0 → retry#.
      Con wakeVal = Con.make(
          Info.constructor("I#", 1, new byte[] {Abi.REP_INT}),
          new long[] {5},
          new Object[0]);
      Fiber waker = sched.newFiber(0);
      java.util.ArrayList<String> trace = new java.util.ArrayList<>();
      Stm.atomically(waker, trace, txn -> txn.write(tv, wakeVal));
      sched.caps.get(0).drainInbox();
      check("SF-1: fiber READY after wake", f.state == FiberState.READY, "state=" + f.state);
      int second = Dispatcher.run(f);
      check("SF-1: resume DONE", second == Abi.DONE,
          "status=" + second + " fault=" + f.faultMessage());
      check("SF-1: w[0]=105 (n+#100# after wake)", f.w[0] == 105, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("SF-1: compile+park+wake+resume", false, t.toString());
    }
  }

  /**
   * H0: top-level string literals become static {@code Addr#} bytes, and an
   * {@code addr} field ({@code TrNameS}'s shape) holds that {@code Addr}.
   * The bytes are {@code Hello JVM!}, the empty string, and a string with a
   * NUL. {@code :Main.main} in this document must link (validator V3.2 / linker N1).
   * A string item whose reps are not {@code addr} stays refused.
   *
   * <p>Shape note (Wave 33E + JstgOpt): the plain {@code entry} folds to the
   * identity (its unused-binder case chain over known static constructors is
   * dead code), so it carries no string payload and the module {@code statics}
   * array is empty. Runtime payload pins therefore go through the live
   * {@code entryHello/entryEmpty/entryNul} returns: each returns its static
   * {@code S} box, which must hold the exact {@code Addr} bytes. The same
   * folding makes the bad-reps {@code entry} unreachable from the refused
   * string, so the refusal leg links {@code entryHello} (genuinely
   * reachable) while the folded {@code entry} must still link (no false
   * positive on dead code).
   */
  private static void h0StringAddr() {
    byte[] hello = "Hello JVM!".getBytes(StandardCharsets.UTF_8);
    byte[] empty = new byte[0];
    byte[] nul = new byte[] {'H', 'e', 'l', 'l', 'o', 0, 'J', 'V', 'M'};
    try {
      Path src = h0Fixture("H0Str.jstg.json");
      if (src == null) {
        check("H0: fixture present", false, "H0Str.jstg.json");
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, "h0-string-");
      String manifest = new String(jarFiles.get("hs/main/H0Str.link.json"), StandardCharsets.UTF_8);
      check("H0: hello bytes in the link manifest",
          manifest.contains("\"bytes\":\"48656c6c6f204a564d21\""), manifest);
      check("H0: empty static bytes", manifest.contains("\"bytes\":\"\""), "missing empty");
      check("H0: NUL static bytes", manifest.contains("\"bytes\":\"48656c6c6f004a564d\""), manifest);
      check("H0: string items are kind addr",
          manifest.contains("\"kind\":\"addr\""), manifest);
      check("H0: no top-level string refusal",
          !manifest.contains("top-level string literal"), manifest);
      Info entry = new Linker(jarFiles).link("H0Str", "entry", 1, List.of("int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      check("H0: reserve Stop", f.reserve(0, 1), f.faultMessage());
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 7;
      f.next = entry;
      int status = Dispatcher.run(f);
      check("H0: entry DONE", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      check("H0: entry returns its Int#", f.w[0] == 7, "w0=" + f.w[0]);
      // Live materialization legs (see shape note above): each entry returns
      // its static S box, which must be a one-field constructor holding the
      // exact static Addr bytes.
      checkBoxAddr(jarFiles, "entryHello", hello);
      checkBoxAddr(jarFiles, "entryEmpty", empty);
      checkBoxAddr(jarFiles, "entryNul", nul);
    } catch (Throwable t) {
      check("H0: compile+link static Addr bytes", false, t.toString());
    }
    try {
      Path src = h0Fixture("H0Str-bad-reps.jstg.json");
      if (src == null) {
        check("H0: bad-reps fixture present", false, "H0Str-bad-reps.jstg.json");
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, "h0-bad-reps-");
      String manifest = new String(jarFiles.get("hs/main/H0Str.link.json"), StandardCharsets.UTF_8);
      check("H0: non-addr string literal refused",
          manifest.contains("top-level string literal must have representation addr"), manifest);
      // The folded entry is unreachable from the refused string, so it must
      // still link and run (refusing dead code would be a false positive).
      boolean foldedLinks = false;
      String foldedDetail = "";
      try {
        Info folded = new Linker(jarFiles).link("H0Str", "entry", 1, List.of("int"), List.of("int"));
        Fiber f = runIntEntry(folded, 7, "H0: bad-reps folded entry");
        foldedLinks = f.w[0] == 7;
        foldedDetail = "w0=" + f.w[0];
      } catch (Throwable t) {
        foldedDetail = t.toString();
      }
      check("H0: unreachable refusal is not a false positive", foldedLinks, foldedDetail);
      // entryHello genuinely reaches boxHello, whose static def needs the
      // refused bytes, so the link must refuse with the genuine diagnostic.
      // entryEmpty/entryNul touch only good strings and stay linkable: the
      // refusal is surgical, not module-wide.
      boolean refused = false;
      String msg = "";
      try {
        new Linker(jarFiles).link("H0Str", "entryHello", 1, List.of("int"), List.of("lifted"));
      } catch (Linker.Refused r) {
        refused = true;
        msg = r.getMessage();
      }
      check("H0: reachable non-addr string refuses the link",
          refused && msg.contains("top-level string literal must have representation addr"), msg);
      checkBoxAddr(jarFiles, "entryEmpty", empty);
      checkBoxAddr(jarFiles, "entryNul", nul);
    } catch (Throwable t) {
      check("H0: non-addr string boundary", false, t.toString());
    }
  }

  /**
   * Links {@code entryName} ({@code int -> lifted}, returning one static
   * {@code S} box) and pins the returned constructor's {@code Addr} payload
   * to {@code want} byte-for-byte.
   */
  private static void checkBoxAddr(Map<String, byte[]> jarFiles, String entryName, byte[] want) {
    try {
      Info box = new Linker(jarFiles).link("H0Str", entryName, 1, List.of("int"), List.of("lifted"));
      Fiber f = runIntEntry(box, 7, "H0: " + entryName);
      Object r = f.r[0];
      boolean ok =
          r instanceof Con.R1 c && c.r0 instanceof Addr a && Arrays.equals(a.staticPayload(), want);
      check("H0: " + entryName + " holds its static Addr bytes", ok, String.valueOf(r));
    } catch (Throwable t) {
      check("H0: " + entryName + " box payload", false, t.toString());
    }
  }

  /**
   * HZ-2: a top-level {@code addr} string passed to a function that takes
   * {@code [addr]} must compile. {@code entry 5} is {@code f lit 5} where
   * {@code f _ i = i +# 100#}, so the result is 105. A non-addr string item
   * stays refused by {@link #h0StringAddr}.
   */
  private static void h0PassAddr() {
    try {
      Path src = h0Fixture("H0Pass.jstg.json");
      if (src == null) {
        check("H0: pass fixture present", false, "H0Pass.jstg.json");
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, "h0-pass-");
      Info entry = new Linker(jarFiles).link("H0Pass", "entry", 1, List.of("int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      check("H0: pass reserve", f.reserve(0, 1), f.faultMessage());
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 5;
      f.next = entry;
      int status = Dispatcher.run(f);
      check("H0: pass addr binder DONE", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
      check("H0: pass addr binder returns i +# 100#", f.w[0] == 105, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("H0: pass top-level addr binder to Addr#", false, t.toString());
    }
  }

  /**
   * H1: an expression-level string is a static {@code Addr} (the parent refused
   * {@code H1Pass.entry} with {@code literal string is not supported}). A string
   * case alternative stays refused. {@code argReps} of a string literal is
   * {@code [addr]}. The one allowlisted {@code capi unsafe} write copies those
   * bytes to {@link java.io.FileDescriptor#out}. Every other foreign op is refused.
   * {@code ffi} is not in {@link Features#SUPPORTED}.
   */
  private static void h1ExprWrite() {
    byte[] hello = new byte[] {
        0x48, 0x65, 0x6c, 0x6c, 0x6f, 0x20, 0x4a, 0x56, 0x4d, 0x21, 0x0a
    };
    byte[] nul = new byte[] {'H', 'e', 'l', 'l', 'o', 0, 'J', 'V', 'M'};
    check("H1: ffi is not in Features.SUPPORTED", !Features.SUPPORTED.contains("ffi"),
        Features.SUPPORTED.toString());
    try {
      Addr pure = Addr.pure(1);
      FdWrite.write(1, pure, 1);
      check("H1: non-static Addr is a loud fault", false, "wrote");
    } catch (IllegalStateException e) {
      check("H1: non-static Addr is a loud fault",
          e.getMessage() != null && e.getMessage().contains("STATIC"), e.getMessage());
    }
    try {
      // H2F-1: count 4 over a 3-byte suffix is the terminator write (allowed);
      // one past the terminator (5) refuses.
      FdWrite.write(1, Addr.staticBytes(new byte[] {1, 2, 3}), 5);
      check("H1: count past payload is a loud fault", false, "wrote");
    } catch (IllegalStateException e) {
      check("H1: count past payload is a loud fault",
          e.getMessage() != null && e.getMessage().contains("past payload"), e.getMessage());
    }
    try {
      FdWrite.write(2, Addr.staticBytes(new byte[] {1}), 1);
      check("H1: fd other than 1 is a loud fault", false, "wrote");
    } catch (IllegalStateException e) {
      check("H1: fd other than 1 is a loud fault",
          e.getMessage() != null && e.getMessage().contains("not 1"), e.getMessage());
    }
    try (InputStream in = FdWrite.class.getClassLoader().getResourceAsStream("ghcjvm/rts/FdWrite.class")) {
      byte[] raw = in == null ? new byte[0] : in.readAllBytes();
      String text = new String(raw, StandardCharsets.ISO_8859_1);
      check("H1: FdWrite uses FileDescriptor", text.contains("java/io/FileDescriptor"), "");
      check("H1: FdWrite uses FileOutputStream", text.contains("java/io/FileOutputStream"), "");
      check("H1: FdWrite does not name java.lang.System", !text.contains("java/lang/System"), "");
      check("H1: FdWrite does not name java.nio.charset", !text.contains("java/nio/charset"), "");
    } catch (Throwable t) {
      check("H1: FdWrite class bytes", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJar(h1Fixture("H1Pass.jstg.json"), "h1-pass-");
      String manifest = new String(jarFiles.get("hs/main/H1Pass.link.json"), StandardCharsets.UTF_8);
      check("H1: expression hello bytes", manifest.contains("\"bytes\":\"48656c6c6f204a564d210a\""), manifest);
      check("H1: expression hello has no NUL", !manifest.contains("48656c6c6f204a564d210a00"), manifest);
      check("H1: embedded NUL bytes", manifest.contains("\"bytes\":\"48656c6c6f004a564d\""), manifest);
      check("H1: no expression-string refusal", !manifest.contains("literal string is not supported"), manifest);
      Info entry = new Linker(jarFiles).link("H1Pass", "entry", 1, List.of("int"), List.of("int"));
      List<byte[]> payloads = staticPayloads(entry);
      check("H1: two expression Addrs", payloads.size() == 2, describe(payloads));
      check("H1: hello payload is 11 bytes", containsBytes(payloads, hello), describe(payloads));
      check("H1: NUL payload is not terminated", containsBytes(payloads, nul), describe(payloads));
      Fiber f = runIntEntry(entry, 5, "H1 pass");
      check("H1: pass string lit returns i +# 100#", f.w[0] == 105, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("H1: expression string literal", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJar(h1Fixture("H1Case.jstg.json"), "h1-case-");
      Info entry = new Linker(jarFiles).link("H1Case", "entry", 1, List.of("int"), List.of("int"));
      List<byte[]> payloads = staticPayloads(entry);
      check("H1: case scrutinee is the hello Addr", containsBytes(payloads, hello), describe(payloads));
      Fiber f = runIntEntry(entry, 5, "H1 case");
      check("H1: case scrutinee returns i +# 100#", f.w[0] == 105, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("H1: string scrutinee", false, t.toString());
    }
    try {
      compileJar(h1Fixture("H1Bad.jstg.json"), "h1-bad-");
      check("H1: string lit where Int# is expected", false, "compiled");
    } catch (Admission.Inconsistent e) {
      check("H1: argReps of a string literal is addr",
          e.getMessage() != null && e.getMessage().contains("[addr]") && e.getMessage().contains("[int]"),
          String.valueOf(e.getMessage()));
    } catch (Throwable t) {
      check("H1: argReps of a string literal is addr", false, t.toString());
    }
    refuseLink("H1Alt.jstg.json", "H1Alt", "literal string is not supported", "H1: string alternative");
    refuseLink("H1ForeignWrite.jstg.json", "H1ForeignWrite", "foreign operation write", "H1: label write");
    refuseLink("H1ForeignSafe.jstg.json", "H1ForeignSafe", "foreign operation " + Admission.H1_WRITE_LABEL, "H1: capi safe");
    refuseLink("H1ForeignCcall.jstg.json", "H1ForeignCcall", "foreign operation " + Admission.H1_WRITE_LABEL, "H1: ccall");
    try {
      Map<String, byte[]> jarFiles = compileJar(h1Fixture("H1Write.jstg.json"), "h1-write-");
      String manifest = new String(jarFiles.get("hs/main/H1Write.link.json"), StandardCharsets.UTF_8);
      check("H1: write entry is not a foreign refusal",
          !manifest.contains("foreign operation"), manifest);
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check("H1: generated code calls FdWrite", text.contains("ghcjvm/rts/FdWrite"), "");
      check("H1: generated code does not name java.lang.System", !text.contains("java/lang/System"), "");
      check("H1: generated code does not name java.nio.charset", !text.contains("java/nio/charset"), "");
      Info entry = new Linker(jarFiles).link("H1Write", "entry", 1, List.of("int"), List.of("int"));
      Fiber f = runIntEntry(entry, 0, "H1 write");
      check("H1: write returns the count", f.w[0] == 11, "w0=" + f.w[0]);
      check("H1: write errno is 0", FdWrite.errno() == 0, "errno=" + FdWrite.errno());
    } catch (Throwable t) {
      check("H1: allowlisted write", false, t.toString());
    }
  }

  /**
   * MD5 foreign allowlist v4 (Goal 0024): the three {@code __hsbase} {@code
   * ccall unsafe} ops admit and lower to {@code FingerprintMd5}; any other
   * conv/safety/target/function/arity/result/label/lane refuses. Link-only:
   * the emitted calls are not run here (they need BC plus live segments);
   * ka5 runs them.
   */
  private static void md5Foreign() {
    try {
      Map<String, byte[]> jarFiles = compileJar(md5Fixture("Md5ForeignOk.jstg.json"), "md5-ok-");
      String manifest = new String(jarFiles.get("hs/main/Md5ForeignOk.link.json"), StandardCharsets.UTF_8);
      check("MD5: ok manifest has no foreign refusal", !manifest.contains("foreign operation"), manifest);
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check("MD5: generated code names FingerprintMd5", text.contains("ghcjvm/rts/FingerprintMd5"), "");
      check("MD5: init descriptor emitted", text.contains("(Lghcjvm/rts/Addr;)V"), "");
      check("MD5: update descriptor emitted", text.contains("(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;I)V"), "");
      check("MD5: finish descriptor emitted", text.contains("(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)V"), "");
      // No ClassFile.verify(byte[]) here: the module class self-references
      // (thisClass field access), which only resolves on the defining
      // loader. link() below loads through Loader (verify + defineClass),
      // which is the real gate ka5 uses; a mistyped call dies there.
      Info entry = new Linker(jarFiles).link("Md5ForeignOk", "entry", 1, List.of("int"), List.of("int"));
      check("MD5: ok links", entry != null, "");
    } catch (Throwable t) {
      check("MD5: allowlisted calls", false, t.toString());
    }
    refuseLink("Md5ForeignCapi.jstg.json", "Md5ForeignCapi", "foreign operation __hsbase_MD5Init", "MD5: capi conv");
    refuseLink("Md5ForeignSafe.jstg.json", "Md5ForeignSafe", "foreign operation __hsbase_MD5Update", "MD5: safe");
    refuseLink("Md5ForeignArity.jstg.json", "Md5ForeignArity", "foreign operation __hsbase_MD5Final", "MD5: arity");
    refuseLink("Md5ForeignBogus.jstg.json", "Md5ForeignBogus", "foreign operation __hsbase_MD5Bogus", "MD5: label");
    refuseLink("Md5ForeignLenRep.jstg.json", "Md5ForeignLenRep", "foreign operation __hsbase_MD5Update", "MD5: len rep");
    refuseLink("Md5ForeignDynamic.jstg.json", "Md5ForeignDynamic", "foreign operation <dynamic>", "MD5: dynamic target");
    refuseLink("Md5ForeignNonFunction.jstg.json", "Md5ForeignNonFunction", "foreign operation __hsbase_MD5Init", "MD5: non-function");
    refuseLink("Md5ForeignResult.jstg.json", "Md5ForeignResult", "foreign operation __hsbase_MD5Init", "MD5: non-void result");
  }

  /**
   * IPE foreign allowlist (Goal 0024, IPE-META-001): the exact {@code
   * lookupIPE} {@code ccall safe} op admits and lowers to {@code
   * IpeOps.lookup}; every other conv/safety/arity/label/rep/target stays
   * refused with the operation recorded in the manifest.
   */
  private static void ipeForeign() {
    try {
      Map<String, byte[]> jarFiles = compileJar(ipeFixture("IpeForeignOk.jstg.json"), "ipe-ok-");
      String manifest = new String(jarFiles.get("hs/main/IpeForeignOk.link.json"), StandardCharsets.UTF_8);
      check("IPE: ok manifest has no foreign refusal", !manifest.contains("foreign operation"), manifest);
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check("IPE: generated code names IpeOps", text.contains("ghcjvm/rts/IpeOps"), "");
      check("IPE: lookup descriptor emitted", text.contains("(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Z"), "");
      Info entry = new Linker(jarFiles).link("IpeForeignOk", "entry", 1, List.of("int"), List.of("int"));
      check("IPE: ok links", entry != null, "");
    } catch (Throwable t) {
      check("IPE: allowlisted call", false, t.toString());
    }
    refuseLink("IpeForeignCapi.jstg.json", "IpeForeignCapi", "foreign operation lookupIPE", "IPE: capi conv");
    refuseLink("IpeForeignUnsafe.jstg.json", "IpeForeignUnsafe", "foreign operation lookupIPE", "IPE: unsafe");
    refuseLink("IpeForeignArity.jstg.json", "IpeForeignArity", "foreign operation lookupIPE", "IPE: arity");
    refuseLink("IpeForeignLabel.jstg.json", "IpeForeignLabel", "foreign operation lookupIPEBogus", "IPE: label");
    refuseLink("IpeForeignLane.jstg.json", "IpeForeignLane", "foreign operation lookupIPE", "IPE: addr lane");
    refuseLink("IpeForeignDynamic.jstg.json", "IpeForeignDynamic", "foreign operation <dynamic>", "IPE: dynamic target");
    refuseLink("IpeForeignNonFunction.jstg.json", "IpeForeignNonFunction", "foreign operation lookupIPE", "IPE: non-function");
    refuseLink("IpeForeignResult.jstg.json", "IpeForeignResult", "foreign operation lookupIPE", "IPE: non-word8 result");
  }

  /**
   * No-libdw disabled-profile allowlist v5 (Goal 0024): the four {@code
   * ccall unsafe} call shapes admit and lower to {@code LibdwDisabled},
   * and the two function-label literals admit as token addresses; any
   * other conv/safety/target/function/arity/result/label/lane refuses.
   * Link-only: the emitted calls are not run here (ka10 runs them).
   */
  private static void libdwDisabled() {
    try {
      Map<String, byte[]> jarFiles = compileJar(libdwFixture("LibdwOk.jstg.json"), "libdw-ok-");
      String manifest = new String(jarFiles.get("hs/main/LibdwOk.link.json"), StandardCharsets.UTF_8);
      check("libdw: ok manifest has no foreign refusal", !manifest.contains("foreign operation"), manifest);
      check("libdw: ok manifest has no label refusal", !manifest.contains("literal label"), manifest);
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check("libdw: generated code names LibdwDisabled", text.contains("ghcjvm/rts/LibdwDisabled"), "");
      check("libdw: take call emitted",
          text.contains("poolTake") && text.contains("()Lghcjvm/rts/Addr;"), "");
      check("libdw: clear call emitted", text.contains("poolClear") && text.contains("()V"), "");
      check("libdw: backtrace call emitted",
          text.contains("getBacktrace") && text.contains("(Ljava/lang/Object;)Lghcjvm/rts/Addr;"), "");
      check("libdw: lookup call emitted",
          text.contains("lookupLocation")
              && text.contains("(Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I"),
          "");
      check("libdw: release token call emitted",
          text.contains("poolReleaseAddress") && text.contains("()Lghcjvm/rts/Addr;"), "");
      check("libdw: free token call emitted",
          text.contains("backtraceFreeAddress") && text.contains("()Lghcjvm/rts/Addr;"), "");
      // As in md5Foreign: no ClassFile.verify(byte[]) here (module
      // self-reference); link() through Loader is the real gate.
      Info entry = new Linker(jarFiles).link("LibdwOk", "entry", 1, List.of("int"), List.of("int"));
      check("libdw: ok links", entry != null, "");
    } catch (Throwable t) {
      check("libdw: allowlisted calls", false, t.toString());
    }
    refuseLink("LibdwCapi.jstg.json", "LibdwCapi", "foreign operation libdwPoolTake", "libdw: capi conv");
    refuseLink("LibdwSafe.jstg.json", "LibdwSafe", "foreign operation libdwPoolClear", "libdw: safe");
    refuseLink("LibdwArity.jstg.json", "LibdwArity", "foreign operation libdwLookupLocation", "libdw: arity");
    refuseLink("LibdwBogus.jstg.json", "LibdwBogus", "foreign operation libdwBogus", "libdw: label");
    refuseLink("LibdwLaneRep.jstg.json", "LibdwLaneRep", "foreign operation libdwLookupLocation", "libdw: lane rep");
    refuseLink("LibdwDynamic.jstg.json", "LibdwDynamic", "foreign operation <dynamic>", "libdw: dynamic target");
    refuseLink("LibdwNonFunction.jstg.json", "LibdwNonFunction", "foreign operation libdwPoolClear", "libdw: non-function");
    refuseLink("LibdwResult.jstg.json", "LibdwResult", "foreign operation libdwPoolTake", "libdw: non-addr result");
    refuseLink("LibdwDataLabel.jstg.json", "LibdwDataLabel", "literal label is not supported", "libdw: data label");
    refuseLink("LibdwUnknownLabel.jstg.json", "LibdwUnknownLabel", "literal label is not supported", "libdw: unknown label");
    // F1 (Root LIBDW-SHARED-DELTA review): unknown profile identifiers stay
    // refused at Reader intake, before call/label admission. Mutate each ID,
    // both, and the JSON type of each; the LibdwOk positive above is retained.
    refuseProfile("LibdwProfileId.jstg.json", "V2.6", "libdw: profile_id");
    refuseProfile("LibdwSourceProfile.jstg.json", "V2.6", "libdw: source_profile");
    refuseProfile("LibdwProfilesBoth.jstg.json", "V2.6", "libdw: profiles both");
    refuseProfile("LibdwProfileIdType.jstg.json", "profile_id: expected a string", "libdw: profile_id type");
    refuseProfile("LibdwSourceProfileType.jstg.json", "source_profile: expected a string", "libdw: source_profile type");
  }

  /** F1: the fixture must refuse at {@link Reader} intake with the needle in the message. */
  private static void refuseProfile(String fixture, String needle, String label) {
    try {
      Path src = anyFixture(fixture);
      if (src == null) {
        check(label + " fixture", false, fixture);
        return;
      }
      boolean refused = false;
      String msg = "";
      try {
        Reader.read(Files.readAllBytes(src));
      } catch (Json.Refused r) {
        refused = true;
        msg = r.getMessage();
      }
      check(label + " refuses at Reader intake", refused && msg.contains(needle), msg);
    } catch (Throwable t) {
      check(label, false, t.toString());
    }
  }

  /**
   * ka7 stack-clone seam proofs: the exact primcall bind {@code
   * (stg_cloneMyStackzh, ghc-internal, [VOID] -> [UNLIFTED])} admits,
   * lowers through the spill-and-bounce capture block, and links; every
   * other label, unit, arity, result, or state lane stays refused. The
   * {@code main}-unit shape pins the author's finding: a home-module
   * {@code foreign import prim} of the same label is not admitted.
   * Fixtures mirror the real Backtrace {@code MkSolo#} case wrapper.
   */
  private static void cloneStackSeam() {
    try {
      Map<String, byte[]> jarFiles = compileJar(cloneFixture("CloneOk.jstg.json"), "clone-ok-");
      String manifest = new String(jarFiles.get("hs/main/CloneOk.link.json"), StandardCharsets.UTF_8);
      check("CLONE: ok manifest has no primcall refusal", !manifest.contains("primcall operation"), manifest);
      check("CLONE: entry admits to function",
          manifest.contains("\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""), manifest);
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check("CLONE: generated code names StackClone", text.contains("ghcjvm/rts/StackClone"), "");
      check("CLONE: snapshot descriptor emitted",
          text.contains("(Lghcjvm/rts/Fiber;)Lghcjvm/rts/StackClone$Snapshot;"), "");
      Info entry = new Linker(jarFiles).link("CloneOk", "entry", 1, List.of("int"), List.of("int"));
      check("CLONE: ok links", entry != null, "");
    } catch (Throwable t) {
      check("CLONE: exact bind admits", false, t.toString());
    }
    refuseLink("CloneBadLabel.jstg.json", "CloneBadLabel", "primcall operation stg_sendCloneStackMessagezh", "CLONE: label");
    refuseLink("CloneBadUnit.jstg.json", "CloneBadUnit", "primcall operation stg_cloneMyStackzh", "CLONE: unit");
    refuseLink("CloneBadArity.jstg.json", "CloneBadArity", "primcall operation stg_cloneMyStackzh", "CLONE: arity");
    refuseLink("CloneBadResult.jstg.json", "CloneBadResult", "primcall operation stg_cloneMyStackzh", "CLONE: result");
    refuseLink("CloneBadState.jstg.json", "CloneBadState", "primcall operation stg_cloneMyStackzh", "CLONE: state");
  }

  /**
   * Hello StackDecode seam proofs: the 13 admitted {@code
   * GHC.Internal.Stack.Decode} primcalls lower to pure facade reads (9
   * live entries with exact JVM descriptors) or checked never-emit
   * faults (4 BCO/RET_FUN getters, link-green, no aliasing to the
   * same-shape real entries); every other label, unit, arity, result,
   * or lane stays refused, and {@code aToWordzh} stays out of scope.
   * The literal-0 offset fixture mirrors the real Decode call sites.
   */
  private static void decodeStackSeam() {
    // Live entries: module, facade method, JVM descriptor, arg lanes, result lanes.
    String[][] live = {
      {"DecodeFields", "getStackFields", "(Ljava/lang/Object;)J", "unlifted", "word32"},
      {"DecodeItblAddr", "getStackInfoTableAddr", "(Ljava/lang/Object;)Lghcjvm/rts/Addr;",
          "unlifted", "addr"},
      {"DecodeClosure", "getStackClosure", "(Ljava/lang/Object;J)Ljava/lang/Object;",
          "unlifted,word", "lifted"},
      {"DecodeWord", "getWord", "(Ljava/lang/Object;J)J", "unlifted,word", "word"},
      {"DecodeUnderflow", "getUnderflowFrameNextChunk", "(Ljava/lang/Object;J)Ljava/lang/Object;",
          "unlifted,word", "unlifted"},
      {"DecodeAdvance", "advanceStackFrameLocation",
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V", "unlifted,word", "unlifted,word,int"},
      {"DecodeSmall", "getSmallBitmap", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V",
          "unlifted,word", "word,word"},
      {"DecodeItbls", "getInfoTableAddrs", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V",
          "unlifted,word", "addr,addr"},
      {"DecodeLarge", "getLargeBitmap", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)V",
          "unlifted,word", "addr,word"},
    };
    for (String[] row : live) {
      decodeOk(row[0], row[1], row[2], List.of(row[3].split(",")), List.of(row[4].split(",")));
    }
    decodeOk("DecodeWordLit0", "getWord", "(Ljava/lang/Object;J)J",
        List.of("unlifted"), List.of("word"));
    // Never-emit: link-green fault pins + no-aliasing pins.
    decodeNever("DecodeRetFunSmall", "getRetFunSmallBitmapzh", "getSmallBitmap",
        List.of("unlifted", "word"), List.of("word", "word"));
    decodeNever("DecodeBcoLarge", "getBCOLargeBitmapzh", "getLargeBitmap",
        List.of("unlifted", "word"), List.of("addr", "word"));
    decodeNever("DecodeRetFunLarge", "getRetFunLargeBitmapzh", "getLargeBitmap",
        List.of("unlifted", "word"), List.of("addr", "word"));
    decodeNever("DecodeIsArgGen", "isArgGenBigRetFunTypezh", null,
        List.of("unlifted", "word"), List.of("int"));
    refuseLink("DecodeBadLabel.jstg.json", "DecodeBadLabel",
        "primcall operation stg_bogusDecodezh", "DECODE: label");
    refuseLink("DecodeBadUnit.jstg.json", "DecodeBadUnit", "primcall operation getWordzh",
        "DECODE: unit");
    refuseLink("DecodeBadArity.jstg.json", "DecodeBadArity", "primcall operation getWordzh",
        "DECODE: arity");
    refuseLink("DecodeBadResult.jstg.json", "DecodeBadResult", "primcall operation getWordzh",
        "DECODE: result");
    refuseLink("DecodeBadLane.jstg.json", "DecodeBadLane", "primcall operation getWordzh",
        "DECODE: lane");
    refuseLink("DecodeAToWord.jstg.json", "DecodeAToWord", "primcall operation aToWordzh",
        "DECODE: atoword");
  }

  /** One live decode entry: manifest-kind + descriptor pin + link. */
  private static void decodeOk(String module, String method, String descriptor,
      List<String> argLanes, List<String> resultLanes) {
    String tag = "DECODE: " + module;
    try {
      Path src = decodeFixture(module + ".jstg.json");
      if (src == null) {
        check(tag + " fixture", false, module);
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, tag + "-");
      String manifest = "";
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".link.json")) {
          manifest = new String(e.getValue(), StandardCharsets.UTF_8);
        }
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      check(tag + " manifest has no primcall refusal", !manifest.contains("primcall operation"),
          manifest);
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check(tag + " names StackDecodeFacade", text.contains("ghcjvm/rts/StackDecodeFacade"), "");
      check(tag + " descriptor " + method, text.contains(method) && text.contains(descriptor), "");
      Info entry = new Linker(jarFiles)
          .link(module, "entry", argLanes.size(), argLanes, resultLanes);
      check(tag + " links", entry != null, "");
    } catch (Throwable t) {
      check(tag + " admits", false, t.toString());
    }
  }

  /** One never-emit getter: link-green fault message + no-aliasing pin. */
  private static void decodeNever(String module, String label, String aliasedMethod,
      List<String> argLanes, List<String> resultLanes) {
    String tag = "DECODE: " + module;
    try {
      Path src = decodeFixture(module + ".jstg.json");
      if (src == null) {
        check(tag + " fixture", false, module);
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, tag + "-");
      String manifest = "";
      byte[] cls = null;
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".link.json")) {
          manifest = new String(e.getValue(), StandardCharsets.UTF_8);
        }
        if (e.getKey().endsWith(".class")) {
          cls = e.getValue();
        }
      }
      check(tag + " manifest has no primcall refusal", !manifest.contains("primcall operation"),
          manifest);
      String text = cls == null ? "" : new String(cls, StandardCharsets.ISO_8859_1);
      check(tag + " never-emit message", text.contains("stack-decode never-emit: " + label), "");
      if (aliasedMethod != null) {
        check(tag + " no alias to " + aliasedMethod, !text.contains(aliasedMethod), "");
      }
      Info entry = new Linker(jarFiles)
          .link(module, "entry", argLanes.size(), argLanes, resultLanes);
      check(tag + " links", entry != null, "");
    } catch (Throwable t) {
      check(tag + " admits", false, t.toString());
    }
  }

  /**
   * S1 void-arity compiler proofs (ADR 0018 §5): the {@code ek} admitted
   * control (known saturated call with a trailing void actual — the native
   * -O0 shape per VD-4b — runs 7) and the kept end-to-end refusals for
   * {@code pu}/{@code gu}/{@code mv} (unknown mixed void apply, the
   * {@code fident}-completion shape). Fixture
   * {@code fixtures/failclosed/FVoidKeep.jstg.json} plus
   * {@code FCallee.jstg.json} for the unknown {@code f}; the lane
   * stand-ins ({@code k}, {@code p}) pin the refusal site, not the
   * probe's payload. S2 (Goal 0024 queue2) flips {@code th} (unknown
   * exact single-void apply, the {@code runThunk} body shape) to
   * admitted through {@code Queue2VoidApply}; the single-void surplus
   * migration flips {@code pu}/{@code gu} (known call, one zero-width
   * surplus) and keeps {@code mv} (word plus void surplus) refused.
   * The Hello205 known-oversaturation generalization migrates {@code mvE}
   * (known surplus {@code [W,V]}) to admitted with an echo run leg, and
   * adds {@code rrvE} (known surplus {@code [R,R,V]}) with a recorder run
   * leg: the void-deepest plus rightmost-first frame structure and the
   * left-to-right order argument are lane-kind agnostic, matching the
   * uniform {@code genericApply} rule, and Hello205 production (Handle
   * {@code flushWriteBuffer/newBuffer/seek}) requires it. Three-or-more
   * all-void unknown apply keeps the owned refusal (Queue2VoidCheck pins
   * the three-void row; Queue2VvCheck owns the exact-two legs).
   */
  private static void s1VoidArityProofs() {
    try {
      Map<String, byte[]> jarFiles =
          compileJarMulti(List.of("FCallee.jstg.json", "FVoidKeep.jstg.json"), "s1-vk-");
      String manifest =
          new String(jarFiles.get("hs/main/FVoidKeep.link.json"), StandardCharsets.UTF_8);
      check("S1-VK: jar emits the keeper module class",
          jarFiles.containsKey("hs/main/FVoidKeep.class"), jarFiles.keySet().toString());
      check("S1-VK: ek stays admitted",
          manifest.contains("\"name\":\"ek\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info ek = new Linker(jarFiles).link("FVoidKeep", "ek", 1, List.of("int"), List.of("int"));
      Fiber f = runIntEntry(ek, 7, "S1-VK: ek control");
      check("S1-VK: ek runs k n void# to 7", f.w[0] == 7, "w0=" + f.w[0]);
      for (String b : List.of("puE", "guE")) {
        check("S1-VK: " + b + " migrates to admitted (known single-void surplus)",
            manifest.contains("\"name\":\"" + b + "\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
            manifest);
      }
      for (String b : List.of("mvE", "rrvE")) {
        check("S1-VK: " + b + " migrates to admitted (known void-trailing surplus)",
            manifest.contains("\"name\":\"" + b + "\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
            manifest);
      }
      Info puLink = new Linker(jarFiles).link("FVoidKeep", "puE", 1, List.of("int"), List.of("int"));
      check("S1-VK: puE links", puLink != null, "");
      Info guLink = new Linker(jarFiles).link("FVoidKeep", "guE", 1, List.of("lifted"), List.of("lifted"));
      check("S1-VK: guE links", guLink != null, "");
      Info mvLink = new Linker(jarFiles).link("FVoidKeep", "mvE", 1, List.of("int"), List.of("int"));
      check("S1-VK: mvE links", mvLink != null, "");
      Fiber mvFiber = runIntEntry(mvLink, 7, "S1-VK: mvE echo");
      check("S1-VK: mvE echoes 7 through [W,V]", mvFiber.w[0] == 7, "w0=" + mvFiber.w[0]);
      Info rrvLink = new Linker(jarFiles).link("FVoidKeep", "rrvE", 3,
          List.of("lifted", "lifted", "lifted"), List.of("lifted"));
      check("S1-VK: rrvE links", rrvLink != null, "");
      runRrvOrder(rrvLink);
      check("S1-VK: no all-void unknown-apply refusal remains for thE",
          !manifest.contains("\"name\":\"thE\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"refused\""),
          manifest);
      check("S1-VK: thE migrates to admitted (S2 unknown single-void)",
          manifest.contains("\"name\":\"thE\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info thLink = new Linker(jarFiles).link("FVoidKeep", "thE", 1, List.of("lifted"), List.of("lifted"));
      check("S1-VK: thE links", thLink != null, "");
    } catch (Throwable t) {
      check("S1-VK: void-arity compiler proofs", false, t.toString());
    }
  }

  /**
   * CS1-10 (ADR 0018 section 8, R-6): every emitted FUNCTION {@link Info}
   * carries its explicit formal arity — never the silent {@code Info.block}
   * lanes-sum default. {@code FCallee.f2} and {@code FVoidKeep.k} each declare
   * a void formal, so formal (2) differs from the lanes sum (1): the CS1-1
   * defect shape (sharded {@code initInfos} via {@code Info.block}) emits 1
   * and goes red here. Closed world over both fixture modules, so the check
   * holds regardless of the emitter shape (sharded or not).
   */
  private static void cs10FormalArityGate() {
    // name -> [formalArity, wordArgs + refArgs]; fixture facts from
    // fixtures/failclosed/{FCallee,FVoidKeep}.jstg.json.
    Map<String, int[]> expected = new LinkedHashMap<>();
    expected.put("FCallee.f", new int[] {1, 1});
    expected.put("FCallee.fi", new int[] {1, 1});
    expected.put("FCallee.f2", new int[] {2, 1});
    expected.put("FVoidKeep.k", new int[] {2, 1});
    expected.put("FVoidKeep.ek", new int[] {1, 1});
    expected.put("FVoidKeep.puE", new int[] {1, 1});
    expected.put("FVoidKeep.guE", new int[] {1, 1});
    expected.put("FVoidKeep.thE", new int[] {1, 1});
    expected.put("FVoidKeep.mvE", new int[] {1, 1});
    expected.put("FVoidKeep.rrvE", new int[] {3, 3});
    try {
      Map<String, byte[]> jarFiles =
          compileJarMulti(List.of("FCallee.jstg.json", "FVoidKeep.jstg.json"), "cs1-10-");
      // Direct instantiation, not Linker.link: the artifact check must read
      // the emitted infos even on a defect-shaped tree the linker refuses.
      List<Code> codes = List.of(
          loadModuleCode(jarFiles, "hs/main/FCallee.class"),
          loadModuleCode(jarFiles, "hs/main/FVoidKeep.class"));
      // Defect-shape control: the Info.block lanes-sum default under-counts
      // f2/k (1, not 2), so the equality checks below discriminate.
      Info defect = Info.block(codes.get(0), 0, Abi.FUNCTION, "FCallee.f2", 0, 1, 0, 0);
      check("CS1-10: Info.block default under-counts the void formal (control)",
          defect.formalArity == 1, "formal=" + defect.formalArity);
      Map<String, Info> seen = new LinkedHashMap<>();
      for (Code code : codes) {
        Field infosField = code.getClass().getDeclaredField("infos");
        infosField.setAccessible(true);
        for (Info i : (Info[]) infosField.get(code)) {
          if (i.kind != Abi.FUNCTION) {
            continue;
          }
          check("CS1-10: FUNCTION " + i.name + " is an expected top-level block",
              expected.containsKey(i.name) && !seen.containsKey(i.name), "name=" + i.name);
          seen.put(i.name, i);
        }
      }
      check("CS1-10: every expected FUNCTION block emitted",
          seen.keySet().equals(expected.keySet()),
          "seen=" + seen.keySet() + " expected=" + expected.keySet());
      for (Map.Entry<String, int[]> e : expected.entrySet()) {
        Info i = seen.get(e.getKey());
        if (i == null) {
          continue;
        }
        int lanes = i.wordArgs + i.refArgs;
        check("CS1-10: " + e.getKey() + " lanes sum pins the discrimination",
            lanes == e.getValue()[1], "lanes=" + lanes);
        check("CS1-10: " + e.getKey() + " formal arity is explicit",
            i.formalArity == e.getValue()[0],
            "formal=" + i.formalArity + " expected=" + e.getValue()[0]);
      }
    } catch (Throwable t) {
      check("CS1-10: formal-arity gate", false, t.toString());
    }
  }

  /** Defines one class from raw bytes (CS1-10 artifact harvest). */
  private static final class ByteLoader extends ClassLoader {
    ByteLoader(ClassLoader parent) {
      super(parent);
    }

    Class<?> define(String name, byte[] bytes) {
      return defineClass(name, bytes, 0, bytes.length);
    }
  }

  /**
   * Instantiates an emitted module class straight from the jar bytes. The
   * CS1-10 fixtures declare no CAFs, so empty link arrays suffice; the
   * constructor still builds the full {@code infos} table under test.
   */
  private static Code loadModuleCode(Map<String, byte[]> jarFiles, String resource) throws Exception {
    byte[] bytes = jarFiles.get(resource);
    if (bytes == null) {
      throw new IllegalStateException("missing " + resource + " in " + jarFiles.keySet());
    }
    String name = resource.substring(0, resource.length() - ".class".length()).replace('/', '.');
    Class<?> cls =
        new ByteLoader(CompilerAbiCheck.class.getClassLoader()).define(name, bytes);
    Constructor<?> ctor = cls.getConstructor(Info[].class, Object[].class, Info[].class);
    return (Code) ctor.newInstance(new Info[0], new Object[0], new Info[0]);
  }

  /**
   * Fail-closed codegen for zero-width globals and refused function values
   * (HELLO compile census, 2026-09-28): an oversaturated call whose surplus
   * argument is a descriptor-less zero-width token ({@code void#},
   * {@code realWorld#}) fataled with {@code constructor ... has no descriptor}
   * instead of omitting the valueless argument; a use of a refused own-module
   * function as a value NPE'd in {@code functionVal}. Fixtures under
   * {@code fixtures/failclosed/}: shrunk two-document combined programs (every
   * member compiles alone) plus the single-document own-oversaturation case.
   */
  private static void failClosedZeroWidth() {
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("FCallee.jstg.json", "FCallerV.jstg.json"), "fc-void-");
      String manifest =
          new String(jarFiles.get("hs/main/FCallerV.link.json"), StandardCharsets.UTF_8);
      check("FC-1: void surplus jar emits the caller class",
          jarFiles.containsKey("hs/main/FCallerV.class"), jarFiles.keySet().toString());
      check("FC-1: void surplus migrates g to admitted",
          manifest.contains("\"name\":\"g\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info gLink = new Linker(jarFiles).link("FCallerV", "g", 1, List.of("lifted"), List.of("lifted"));
      check("FC-1: void surplus links g", gLink != null, "");
      check("FC-1: void surplus refuses entry with the void-arity reason",
          manifest.contains("\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"refused\"")
              && manifest.contains("is not lowered (void arity, ADR pending)"),
          manifest);
      check("FC-1: void surplus records no fatal", !manifest.contains("has no descriptor")
          && !manifest.contains("not found"), manifest);
      check("FC-1: void surplus interns nothing",
          !manifest.contains("void#"), manifest);
      checkLinkRefused(jarFiles, "FCallerV", "entry", 1,
          List.of("int"), List.of("int"),
          "is not lowered (void arity, ADR pending)", "FC-1: void surplus refuses the entry link");
    } catch (Throwable t) {
      check("FC-1: void surplus oversaturation", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("FCallee.jstg.json", "FAct.jstg.json"), "fc-act-");
      String manifest =
          new String(jarFiles.get("hs/main/FAct.link.json"), StandardCharsets.UTF_8);
      check("CF-1 probe: jar emits the act module class",
          jarFiles.containsKey("hs/main/FAct.class"), jarFiles.keySet().toString());
      check("CF-1 probe: actuated entry migrates to admitted",
          manifest.contains("\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info migratedEntry = new Linker(jarFiles).link("FAct", "entry", 1, List.of("int"), List.of("int"));
      check("CF-1 probe: migrated entry links", migratedEntry != null, "");
      check("CF-1 probe: control stays admitted",
          manifest.contains("\"name\":\"control\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info control = new Linker(jarFiles).link("FAct", "control", 1, List.of("int"), List.of("int"));
      Fiber f = runIntEntry(control, 5, "CF-1 probe control");
      check("CF-1 probe: control runs act void# to 42", f.w[0] == 42, "w0=" + f.w[0]);
      check("CF-1 probe: mixed void generic apply migrates u to admitted (S6 exact REF+VOID)",
          manifest.contains("\"name\":\"u\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info uLink = new Linker(jarFiles).link("FAct", "u", 2, List.of("lifted", "lifted"), List.of("lifted"));
      check("CF-1 probe: u links", uLink != null, "");
    } catch (Throwable t) {
      check("CF-1 probe: typed void-application probe", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("FCallee.jstg.json", "FCallerR.jstg.json"), "fc-rw-");
      String manifest =
          new String(jarFiles.get("hs/main/FCallerR.link.json"), StandardCharsets.UTF_8);
      check("FC-2: realWorld surplus jar emits the caller class",
          jarFiles.containsKey("hs/main/FCallerR.class"), jarFiles.keySet().toString());
      check("FC-2: realWorld surplus migrates h to admitted",
          manifest.contains("\"name\":\"h\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info hLink = new Linker(jarFiles).link("FCallerR", "h", 1, List.of("lifted"), List.of("lifted"));
      check("FC-2: realWorld surplus links h", hLink != null, "");
      check("FC-2: realWorld surplus records no fatal", !manifest.contains("has no descriptor")
          && !manifest.contains("not found"), manifest);
      check("FC-2: realWorld surplus interns nothing",
          !manifest.contains("realWorld#"), manifest);
    } catch (Throwable t) {
      check("FC-2: realWorld surplus oversaturation", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("FCallee.jstg.json", "FCallerP.jstg.json"), "fc-pap-");
      String manifest =
          new String(jarFiles.get("hs/main/FCallerP.link.json"), StandardCharsets.UTF_8);
      check("FC-3: undersaturated void formal admits p",
          manifest.contains("\"name\":\"p\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      check("FC-3: undersaturated void formal records no fatal",
          !manifest.contains("has no descriptor"), manifest);
    } catch (Throwable t) {
      check("FC-3: undersaturated void formal", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("FHelper.jstg.json", "FNpe.jstg.json"), "fc-npe-");
      String manifest =
          new String(jarFiles.get("hs/main/FNpe.link.json"), StandardCharsets.UTF_8);
      check("FC-4: refused fun-value jar emits the caller class",
          jarFiles.containsKey("hs/main/FNpe.class"), jarFiles.keySet().toString());
      check("FC-4: refused fun-value refuses bad for its thunk call",
          manifest.contains("call of thunk"), manifest);
      check("FC-4: refused fun-value refuses user with a reason",
          manifest.contains("\"name\":\"user\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"refused\"")
              && manifest.contains("use of refused binding")
              && manifest.contains("FNpe.bad"), manifest);
      boolean refused = false;
      String msg = "";
      try {
        new Linker(jarFiles).link("FNpe", "user", 1, List.of("lifted"), List.of("lifted"));
      } catch (Linker.Refused r) {
        refused = true;
        msg = r.getMessage();
      }
      check("FC-4: refused fun-value refuses the user link",
          refused && msg.contains("use of refused binding"), msg);
    } catch (Throwable t) {
      check("FC-4: refused function used as a value", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("ZUser.jstg.json"), "fc-zalone-");
      String manifest =
          new String(jarFiles.get("hs/main/ZUser.link.json"), StandardCharsets.UTF_8);
      check("FC-5: single-doc own oversaturation migrates g to admitted",
          manifest.contains("\"name\":\"g\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info zLink = new Linker(jarFiles).link("ZUser", "g", 1, List.of("lifted"), List.of("lifted"));
      check("FC-5: single-doc own oversaturation links g", zLink != null, "");
      check("FC-5: single-doc own oversaturation records no fatal",
          !manifest.contains("has no descriptor"), manifest);
    } catch (Throwable t) {
      check("FC-5: single-doc own oversaturation with void", false, t.toString());
    }
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("ZPrim.jstg.json", "ZUser.jstg.json"), "fc-zcomb-");
      String manifest =
          new String(jarFiles.get("hs/main/ZUser.link.json"), StandardCharsets.UTF_8);
      check("FC-6: empty token module migrates g to admitted",
          manifest.contains("\"name\":\"g\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info zcLink = new Linker(jarFiles).link("ZUser", "g", 1, List.of("lifted"), List.of("lifted"));
      check("FC-6: empty token module links g", zcLink != null, "");
      check("FC-6: empty token module records no not-found",
          !manifest.contains("not found"), manifest);
    } catch (Throwable t) {
      check("FC-6: token module present but not binding", false, t.toString());
    }
  }

  /**
   * S6 extension (Hello void-arity surplus Option A), generalized (Hello205
   * {@code $witerFrames [W,R,V]}): unknown applications with nonzero lanes
   * of any kind plus exactly one trailing VOID — {@code [R,R,V]}, {@code
   * [R,R,R,V]}, {@code [W,V]} — lower through the marker-only void frame
   * under the lane APPLY frames (rightmost first) with the head {@code
   * applyRef}/{@code applyWord} immediate by head lane kind. Run legs
   * bottom the void step at a Pap and record positional lanes, pinning
   * both void-last order and lane order (the word leg pins word-lane
   * delivery plus void-last). The {@code [W,V]} scope pin (S6X {@code w1})
   * migrates to admitted: the frame structure and left-to-right order
   * argument are lane-kind agnostic, and Hello205 production requires the
   * uniform rule. The Goal 0024 revision migrates {@code v2} (unknown REF
   * applied to exactly two global voids) to admitted through the shared VV
   * shape. Every other mixed shape (VOID-first/middle, extra/lone VOID,
   * three-or-more all-VOID) keeps its owned refusal.
   */
  private static void s6ExtendedMultiRefVoid() {
    try {
      Map<String, byte[]> jarFiles = compileJarMulti(List.of("FCallee.jstg.json", "FMultiVoid.jstg.json"), "fc-multivoid-");
      String manifest =
          new String(jarFiles.get("hs/main/FMultiVoid.link.json"), StandardCharsets.UTF_8);
      for (String b : List.of("m2", "m3", "w1")) {
        check("S6X: " + b + " migrates to admitted",
            manifest.contains("\"name\":\"" + b + "\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
            manifest);
      }
      Info m2 = new Linker(jarFiles).link("FMultiVoid", "m2", 3,
          List.of("lifted", "lifted", "lifted"), List.of("lifted"));
      check("S6X: m2 links", m2 != null, "");
      Info m3 = new Linker(jarFiles).link("FMultiVoid", "m3", 4,
          List.of("lifted", "lifted", "lifted", "lifted"), List.of("lifted"));
      check("S6X: m3 links", m3 != null, "");
      Info w1 = new Linker(jarFiles).link("FMultiVoid", "w1", 2,
          List.of("lifted", "word"), List.of("lifted"));
      check("S6X: w1 links", w1 != null, "");
      runM2Order(m2);
      runM3Order(m3);
      runW1Order(w1);
      for (String b : List.of("v1", "rvv")) {
        check("S6X: " + b + " keeps the void-arity refusal",
            manifest.contains("\"name\":\"" + b + "\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"refused\"")
                && manifest.contains("is not lowered (void arity, ADR pending)"),
            manifest);
      }
      check("S6X: v2 migrates to admitted under VV",
          manifest.contains("\"name\":\"v2\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
          manifest);
      Info v2 = new Linker(jarFiles).link("FMultiVoid", "v2", 1,
          List.of("lifted"), List.of("lifted"));
      check("S6X: v2 links", v2 != null, "");
      checkLinkRefused(jarFiles, "FMultiVoid", "v1", 2, List.of("lifted", "lifted"),
          List.of("lifted"), "is not lowered (void arity, ADR pending)", "S6X: v1 link refused");
      checkLinkRefused(jarFiles, "FMultiVoid", "rvv", 2, List.of("lifted", "lifted"),
          List.of("lifted"), "is not lowered (void arity, ADR pending)", "S6X: rvv link refused");
    } catch (Throwable t) {
      check("S6X: multi-ref void applications", false, t.toString());
    }
  }

  /** Nullary bottom for the void step: answers 42, touches no lane. */
  private static final class S6XK3 extends Code {
    final int answer;
    final Info self;
    S6XK3(int answer) {
      this.answer = answer;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s6x-k3", 0, 1, 1, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      f.w[0] = answer;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  /** Records positional refs on saturation, then bottoms the void at a Pap. */
  private static final class S6XK2 extends Code {
    final Object[] seen;
    final Info bottom;
    final Info self;
    S6XK2(int arity, Info bottom) {
      this.seen = new Object[arity];
      this.bottom = bottom;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s6x-k2", 0, arity, arity, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      for (int i = 0; i < seen.length; i++) {
        seen[i] = f.r[i];
      }
      f.r[0] = Pap.ofFunction(bottom);
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  private static void runM2Order(Info m2) {
    S6XK3 k3 = new S6XK3(42);
    S6XK2 k2 = new S6XK2(2, k3.self);
    Object a = new Object();
    Object b = new Object();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check("S6X: m2 reserve", false, f.faultMessage());
      return;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = Pap.ofFunction(k2.self);
    f.r[1] = a;
    f.r[2] = b;
    f.next = m2;
    int status = Dispatcher.run(f);
    check("S6X: m2 DONE", status == Abi.DONE,
        "status=" + status + " fault=" + f.faultMessage());
    check("S6X: m2 answers 42", f.w[0] == 42, "w0=" + f.w[0]);
    check("S6X: m2 lane order", k2.seen[0] == a && k2.seen[1] == b, "misordered saturation");
  }

  private static void runM3Order(Info m3) {
    S6XK3 k3 = new S6XK3(43);
    S6XK2 k2 = new S6XK2(3, k3.self);
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check("S6X: m3 reserve", false, f.faultMessage());
      return;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = Pap.ofFunction(k2.self);
    f.r[1] = a;
    f.r[2] = b;
    f.r[3] = c;
    f.next = m3;
    int status = Dispatcher.run(f);
    check("S6X: m3 DONE", status == Abi.DONE,
        "status=" + status + " fault=" + f.faultMessage());
    check("S6X: m3 answers 43", f.w[0] == 43, "w0=" + f.w[0]);
    check("S6X: m3 lane order", k2.seen[0] == a && k2.seen[1] == b && k2.seen[2] == c,
        "misordered saturation");
  }

  /** Records the word lane on saturation, then bottoms the void at a Pap. */
  private static final class S6XK2W extends Code {
    long seenW = 0xDEADL;
    final Info bottom;
    final Info self;
    S6XK2W(Info bottom) {
      this.bottom = bottom;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "s6xw-k2", 1, 0, 1, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      seenW = f.w[0];
      f.r[0] = Pap.ofFunction(bottom);
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  private static void runW1Order(Info w1) {
    S6XK3 k3 = new S6XK3(44);
    S6XK2W k2 = new S6XK2W(k3.self);
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check("S6X: w1 reserve", false, f.faultMessage());
      return;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = Pap.ofFunction(k2.self);
    f.w[0] = 0x12345678L;
    f.next = w1;
    int status = Dispatcher.run(f);
    check("S6X: w1 DONE", status == Abi.DONE,
        "status=" + status + " fault=" + f.faultMessage());
    check("S6X: w1 answers 44", f.w[0] == 44, "w0=" + f.w[0]);
    check("S6X: w1 word lane", k2.seenW == 0x12345678L, "seenW=" + k2.seenW);
  }

  private static void runRrvOrder(Info rrv) {
    S6XK3 k3 = new S6XK3(45);
    S6XK2 k2 = new S6XK2(2, k3.self);
    Object a = new Object();
    Object b = new Object();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check("S1-VK: rrvE reserve", false, f.faultMessage());
      return;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = Pap.ofFunction(k2.self);
    f.r[1] = a;
    f.r[2] = b;
    f.next = rrv;
    int status = Dispatcher.run(f);
    check("S1-VK: rrvE DONE", status == Abi.DONE,
        "status=" + status + " fault=" + f.faultMessage());
    check("S1-VK: rrvE answers 45", f.w[0] == 45, "w0=" + f.w[0]);
    check("S1-VK: rrvE lane order", k2.seen[0] == a && k2.seen[1] == b,
        "misordered saturation");
  }

  private static void checkLinkRefused(Map<String, byte[]> jarFiles, String module, String name,
      int nargs, List<String> argReps, List<String> resReps, String needle, String label) {
    boolean refused = false;
    String msg = "";
    try {
      new Linker(jarFiles).link(module, name, nargs, argReps, resReps);
    } catch (Linker.Refused r) {
      refused = true;
      msg = r.getMessage();
    } catch (Throwable t) {
      check(label, false, "unexpected " + t);
      return;
    }
    check(label, refused && msg.contains(needle), msg);
  }

  private static void refuseLink(String fixture, String module, String needle, String label) {
    try {
      Path src = anyFixture(fixture);
      if (src == null) {
        check(label + " fixture", false, fixture);
        return;
      }
      Map<String, byte[]> jarFiles = compileJar(src, label + "-");
      String manifest = "";
      for (Map.Entry<String, byte[]> e : jarFiles.entrySet()) {
        if (e.getKey().endsWith(".link.json")) {
          manifest = new String(e.getValue(), StandardCharsets.UTF_8);
        }
      }
      check(label + " recorded", manifest.contains(needle), manifest);
      boolean refused = false;
      String msg = "";
      try {
        new Linker(jarFiles).link(module, "entry", 1, List.of("int"), List.of("int"));
      } catch (Linker.Refused r) {
        refused = true;
        msg = r.getMessage();
      }
      check(label + " refuses the link", refused && msg.contains(needle), msg);
    } catch (Throwable t) {
      check(label, false, t.toString());
    }
  }

  /**
   * SHOW-A1 F3: {@code case <saturated call> of <binder> { alts: [] }} lowers
   * to the scrutinee in the case's own continuation — enter, never return, no
   * return frame, no saved locals (GHC CoreToStg Note [Empty case
   * alternatives]). Each lane builds the empty-alts shape and its bare-call
   * twin directly as documents (below Reader file intake), compiles both,
   * links (Loader.verify + defineClass, so the verifier accepts), and requires
   * class bytes identical to the bare twin.
   *
   * <p>No lane runs a callee under empty alts: the committed fixtures carry
   * genuinely diverging callees, and asserting values from a returning callee
   * there would pin target-defined undefined behaviour (SDA-7).
   *
   * <p>A1-TODO(SDR) SDR-2/SDA-3: the committed {@code empty-alts} fixtures are
   * {@code 2.2-draft} with {@code dead_end: true}. The current Reader refuses
   * both (version gate, V6.1 key check), so these tests pin the fixture facts
   * ({@code emptyAltsFixtureFacts}) and drive the lowering below Reader
   * intake. The SDR slice implements the 2.2 intake + V6.4'b re-check and
   * switches these lanes to compile the files.
   */
  private static void emptyAltsTailLowering() {
    emptyAltsFixtureFacts();
    emptyAltsPrim();
    emptyAltsPoly();
    emptyAltsMulti();
  }

  private static Path eaFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/empty-alts/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/empty-alts/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  /**
   * Pin the committed 2.2 fixture facts without Reader intake (which SDR-owns
   * the 2.2 version + {@code dead_end} key): every twin is {@code 2.2-draft},
   * every Case twin carries an empty-alts entry, and every callee carries
   * {@code dead_end: true} with a genuinely diverging (self-loop) body.
   * A1-TODO(SDR) SDA-4: the SDR slice compiles these files once intake lands.
   */
  private static void emptyAltsFixtureFacts() {
    String[] names = {"EACase.jstg.json", "EABare.jstg.json", "EAPolyCase.jstg.json",
        "EAPolyBare.jstg.json", "EAMultiCase.jstg.json", "EAMultiBare.jstg.json"};
    for (String name : names) {
      try {
        Path src = eaFixture(name);
        if (src == null) {
          check("EA fixtures: " + name + " present", false, name);
          continue;
        }
        Map<String, Object> doc = Json.obj(Json.parse(Files.readAllBytes(src)), name);
        check("EA fixtures: " + name + " is 2.2-draft",
            "2.2-draft".equals(doc.get("version"))
                && "jstg-2.2-draft".equals(Json.obj(doc.get("profile"), "profile").get("jstg_abi")),
            String.valueOf(doc.get("version")));
        boolean calleeOk = false;
        boolean entryOk = false;
        for (Object item : Json.arr(doc.get("bindings"), "bindings")) {
          Map<String, Object> group = Json.obj(item, "bind");
          for (Object b : Json.arr(group.get("binds"), "binds")) {
            Map<String, Object> bind = Json.obj(b, "bind");
            Map<String, Object> id =
                Json.obj(Json.obj(bind.get("binder"), "binder").get("id"), "id");
            Map<String, Object> rhs = Json.obj(bind.get("rhs"), "rhs");
            Map<String, Object> body = Json.obj(rhs.get("body"), "body");
            if ("g".equals(id.get("name")) || "h".equals(id.get("name")) || "m".equals(id.get("name"))) {
              Map<String, Object> fun = Json.obj(body.get("fun"), "fun");
              calleeOk = Boolean.TRUE.equals(rhs.get("dead_end"))
                  && "app".equals(body.get("e"))
                  && id.get("name").equals(fun.get("name"))
                  && Boolean.TRUE.equals(group.get("rec"));
            } else if ("entry".equals(id.get("name"))) {
              entryOk = name.contains("Case")
                  ? "case".equals(body.get("e"))
                      && Json.arr(body.get("alts"), "alts").isEmpty()
                  : "app".equals(body.get("e"));
            }
          }
        }
        check("EA fixtures: " + name + " callee dead_end + diverging", calleeOk, name);
        check("EA fixtures: " + name + " entry shape", entryOk, name);
      } catch (Throwable t) {
        check("EA fixtures: " + name + " facts", false, t.toString());
      }
    }
  }

  private static Ident eaGlobal(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "main");
    return new Ident(Json.render(m), "binding", "main", module, "v", name, null, -1);
  }

  private static Ident eaLocal(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  /** A diverging callee {@code f = \x -> f x} with the given reps (mirrors the 2.2 fixtures). */
  private static Bind eaDivergingCallee(String module, String name, List<Rep> argReps, List<Rep> resReps) {
    Ident f = eaGlobal(module, name);
    Ident x = eaLocal("x", 0);
    Binder xb = new Binder(x, argReps, false);
    Expr body = new App(f, List.of(new VarArg(x)));
    Closure cl = new Closure("reentrant", "dont-care", List.of(), List.of(xb), body, resReps, true);
    return new Bind(new Binder(f, List.of(Rep.LIFTED), true), cl);
  }

  /**
   * One empty-alts document (or its bare-call twin): a diverging callee plus
   * an entry whose body is either {@code case (f n) of b { alts: [] }} or the
   * bare {@code f n}. Mirrors the committed 2.2 fixtures below Reader intake.
   */
  private static Doc eaDoc(
      String module, String callee, List<Rep> argReps, List<Rep> resReps, AltType altType, boolean bare) {
    Bind calleeBind = eaDivergingCallee(module, callee, argReps, resReps);
    Ident entry = eaGlobal(module, "entry");
    Ident n = eaLocal("n", 0);
    Binder nb = new Binder(n, argReps, false);
    Expr call = new App(calleeBind.binder().id(), List.of(new VarArg(n)));
    Expr body = bare ? call
        : new CaseE(
            call, new Binder(eaLocal("$jvm_empty_case", 0), resReps, false), altType, List.of());
    Closure entryCl =
        new Closure("reentrant", "dont-care", List.of(), List.of(nb), body, resReps, false);
    Bind entryBind = new Bind(new Binder(entry, List.of(Rep.LIFTED), true), entryCl);
    return new Doc("main", module, List.of(),
        List.of(new BindGroup(true, List.of(calleeBind)), new BindGroup(false, List.of(entryBind))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Admit + compile one programmatic document below Reader intake (no version
   * or key checks involved): mirrors {@code Main.compileModule} admission plus
   * the {@code compileJar} jar round-trip. Null (with a check) on any refusal
   * or failure.
   */
  private static Map<String, byte[]> eaCompileDoc(Doc doc, String label) {
    try {
      Admission admission = new Admission(Map.of(doc.module(), doc));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Verdict v = admission.admitBind(doc, b);
            if (v.refusal() != null) {
              check(label + " admitted: " + v.id().pretty(), false, v.refusal());
              return null;
            }
            verdicts.put(v.id().key(), v);
            order.add(v);
          }
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      byte[] cls = cg.compile();
      Map<String, byte[]> entries = new LinkedHashMap<>();
      entries.put(cg.className + ".class", cls);
      entries.put(cg.className + ".link.json", cg.manifest(order).getBytes(StandardCharsets.UTF_8));
      Path dir = Files.createTempDirectory("ea-");
      Path jar = dir.resolve("out.jar");
      Main.writeJar(jar, entries);
      Map<String, byte[]> jarFiles = new LinkedHashMap<>();
      try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
        java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
        while (en.hasMoreElements()) {
          java.util.jar.JarEntry e = en.nextElement();
          if (!e.isDirectory()) {
            try (InputStream in = jf.getInputStream(e)) {
              jarFiles.put(e.getName(), in.readAllBytes());
            }
          }
        }
      }
      return jarFiles;
    } catch (Throwable t) {
      check(label + " compiles", false, t.toString());
      return null;
    }
  }

  private static void emptyAltsPrim() {
    AltType altType = new AltType("prim", 0, null, Rep.INT);
    Map<String, byte[]> jarFiles = eaCompileDoc(
        eaDoc("EAWord", "g", List.of(Rep.INT), List.of(Rep.INT), altType, false), "EA prim");
    if (jarFiles == null) {
      return;
    }
    check("EA prim: compiles", true, "");
    check("EA prim: jar emits the module class",
        jarFiles.containsKey("hs/main/EAWord.class"), jarFiles.keySet().toString());
    String manifest =
        new String(jarFiles.get("hs/main/EAWord.link.json"), StandardCharsets.UTF_8);
    check("EA prim: entry stays admitted",
        manifest.contains("\"name\":\"entry\",\"ns\":\"v\",\"unit\":\"main\"},\"kind\":\"function\""),
        manifest);
    try {
      new Linker(jarFiles).link("EAWord", "entry", 1, List.of("int"), List.of("int"));
      check("EA prim: links (verifier accepts)", true, "");
    } catch (Throwable t) {
      check("EA prim: link", false, t.toString());
    }
    // No frame, no saved locals, no fault: the case emits exactly the scrutinee.
    // No run: the callee diverges, and a returning value here would be UB (SDA-7).
    Map<String, byte[]> bare = eaCompileDoc(
        eaDoc("EAWord", "g", List.of(Rep.INT), List.of(Rep.INT), altType, true), "EA prim twin");
    if (bare != null) {
      check("EA prim: case class bytes equal the bare-call twin",
          Arrays.equals(jarFiles.get("hs/main/EAWord.class"), bare.get("hs/main/EAWord.class")),
          "lengths " + jarFiles.get("hs/main/EAWord.class").length
              + " vs " + bare.get("hs/main/EAWord.class").length);
    }
  }

  private static void emptyAltsPoly() {
    AltType altType = new AltType("poly", 0, null, null);
    Map<String, byte[]> jarFiles = eaCompileDoc(
        eaDoc("EAPoly", "h", List.of(Rep.LIFTED), List.of(Rep.LIFTED), altType, false), "EA poly");
    if (jarFiles == null) {
      return;
    }
    check("EA poly: compiles", true, "");
    check("EA poly: jar emits the module class",
        jarFiles.containsKey("hs/main/EAPoly.class"), jarFiles.keySet().toString());
    try {
      new Linker(jarFiles).link("EAPoly", "entry", 1, List.of("lifted"), List.of("lifted"));
      check("EA poly: links (verifier accepts)", true, "");
    } catch (Throwable t) {
      check("EA poly: link", false, t.toString());
    }
    Map<String, byte[]> bare = eaCompileDoc(
        eaDoc("EAPoly", "h", List.of(Rep.LIFTED), List.of(Rep.LIFTED), altType, true), "EA poly twin");
    if (bare != null) {
      check("EA poly: case class bytes equal the bare-call twin",
          Arrays.equals(jarFiles.get("hs/main/EAPoly.class"), bare.get("hs/main/EAPoly.class")),
          "lengths " + jarFiles.get("hs/main/EAPoly.class").length
              + " vs " + bare.get("hs/main/EAPoly.class").length);
    }
  }

  private static void emptyAltsMulti() {
    AltType altType = new AltType("multi", 2, null, null);
    Map<String, byte[]> jarFiles = eaCompileDoc(
        eaDoc("EAMulti", "m", List.of(Rep.INT), List.of(Rep.INT, Rep.INT), altType, false),
        "EA multi");
    if (jarFiles == null) {
      return;
    }
    check("EA multi: compiles", true, "");
    check("EA multi: jar emits the module class",
        jarFiles.containsKey("hs/main/EAMulti.class"), jarFiles.keySet().toString());
    try {
      new Linker(jarFiles).link("EAMulti", "entry", 1, List.of("int"), List.of("int", "int"));
      check("EA multi: links (verifier accepts)", true, "");
    } catch (Throwable t) {
      check("EA multi: link", false, t.toString());
    }
    // No run: the callee diverges, and a returning value here would be UB (SDA-7).
    Map<String, byte[]> bare = eaCompileDoc(
        eaDoc("EAMulti", "m", List.of(Rep.INT), List.of(Rep.INT, Rep.INT), altType, true),
        "EA multi twin");
    if (bare != null) {
      check("EA multi: case class bytes equal the bare-call twin",
          Arrays.equals(jarFiles.get("hs/main/EAMulti.class"), bare.get("hs/main/EAMulti.class")),
          "lengths " + jarFiles.get("hs/main/EAMulti.class").length
              + " vs " + bare.get("hs/main/EAMulti.class").length);
    }
  }

  /**
   * SHOW-A1 SAC-1: {@code alts: []} is refused at Reader intake on every
   * accepted version until the SDR slice delivers the 2.2 {@code dead_end}
   * gate. Six negatives (prim/poly/multi + an under-saturated PAP wrap +
   * a multi arity mismatch + prim at 2.0-draft) fail first: each compiled
   * with its entry admitted before the refusal. The bare twin and the
   * non-empty-alts twin stay accepted, and the refusal surfaces end to end
   * through {@code Main.compile}.
   * A1-TODO(SDR) SDR-2/SDA-3: the SDR slice accepts 2.2 dead-end shapes
   * and narrows these negatives to the still-refused remainder.
   */
  private static void emptyAltsReaderRefusal() {
    String[] negatives = {"EARefusePrim21.jstg.json", "EARefusePoly21.jstg.json",
        "EARefuseMulti21.jstg.json", "EARefusePap21.jstg.json",
        "EARefuseArity21.jstg.json", "EARefusePrim20.jstg.json"};
    for (String name : negatives) {
      try {
        Path src = eaFixture(name);
        if (src == null) {
          check("EA refuse: " + name + " present", false, name);
          continue;
        }
        boolean refused = false;
        String msg = "";
        try {
          Reader.read(Files.readAllBytes(src));
        } catch (Json.Refused r) {
          refused = true;
          msg = r.getMessage();
        }
        check("EA refuse: " + name + " refused at Reader intake",
            refused && msg.contains("alts"), msg);
      } catch (Throwable t) {
        check("EA refuse: " + name + " refused at Reader intake", false, t.toString());
      }
    }
    // The refusal surfaces end to end: Main.compile refuses the file.
    try {
      Path src = eaFixture("EARefusePrim21.jstg.json");
      if (src == null) {
        check("EA refuse: end-to-end fixture present", false, "EARefusePrim21.jstg.json");
      } else {
        boolean refused = false;
        String msg = "";
        try {
          Main.compile(List.of(src));
        } catch (Json.Refused r) {
          refused = true;
          msg = r.getMessage();
        }
        check("EA refuse: Main.compile refuses the empty-alts file",
            refused && msg.contains("alts"), msg);
      }
    } catch (Throwable t) {
      check("EA refuse: Main.compile refuses the empty-alts file", false, t.toString());
    }
    // Positive controls: the bare twin and a non-empty case still read
    // and the bare twin still compiles end to end.
    for (String name : new String[] {"EARefuseBare21.jstg.json", "EARefusePrimNonEmpty21.jstg.json"}) {
      try {
        Path src = eaFixture(name);
        if (src == null) {
          check("EA refuse control: " + name + " present", false, name);
          continue;
        }
        Doc doc = Reader.read(Files.readAllBytes(src));
        check("EA refuse control: " + name + " still accepted",
            "EAWord".equals(doc.module()), doc.module());
      } catch (Throwable t) {
        check("EA refuse control: " + name + " still accepted", false, t.toString());
      }
    }
    try {
      Path src = eaFixture("EARefuseBare21.jstg.json");
      if (src == null) {
        check("EA refuse control: bare twin compiles", false, "missing fixture");
      } else {
        Map<String, byte[]> entries = Main.compile(List.of(src));
        check("EA refuse control: bare twin still compiles",
            entries.containsKey("hs/main/EAWord.class"), entries.keySet().toString());
      }
    } catch (Throwable t) {
      check("EA refuse control: bare twin still compiles", false, t.toString());
    }
  }

  /**
   * SHOW-A1 SAC-7: direct unit probes for the two D5 hardening guards
   * (multi dispatch in {@code bindAndDispatch}, {@code Scrut} in
   * {@code valueReps}). The F3 interception in {@code expr} never presents
   * an empty case to dispatch, so the guards are unreachable below intake
   * and are driven directly via reflection. {@code bindAndDispatch} must
   * refuse a multi empty-alts case with a clean {@code Failure};
   * {@code valueReps} must answer the binder reps. Without the guards both
   * index {@code alts} at -1 (AIOOBE).
   */
  private static void emptyAltsDispatchGuards() {
    Doc doc = eaDoc("EAGuard", "m", List.of(Rep.INT), List.of(Rep.INT, Rep.INT),
        new AltType("multi", 2, null, null), false);
    CaseE multiEmpty = null;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl
              && cl.body() instanceof CaseE c
              && c.alts().isEmpty()) {
            multiEmpty = c;
          }
        }
      }
    }
    check("EA guards: multi empty-alts shape built", multiEmpty != null, "missing");
    if (multiEmpty == null) {
      return;
    }
    Codegen cg = new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
    try {
      java.lang.reflect.Method dm = Codegen.class.getDeclaredMethod("bindAndDispatch",
          CaseE.class, List.class, Codegen.Cont.class, Codegen.Method.class, boolean.class);
      dm.setAccessible(true);
      Codegen.Method m = cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
      try {
        dm.invoke(cg, multiEmpty, List.of(), new Codegen.Tail(), m, false);
        check("EA guards: bindAndDispatch refuses multi empty alts", false, "admitted");
      } catch (java.lang.reflect.InvocationTargetException e) {
        Throwable cause = e.getCause();
        check("EA guards: bindAndDispatch refuses multi empty alts",
            cause instanceof Codegen.Failure,
            String.valueOf(cause));
        check("EA guards: refusal names the empty case",
            cause instanceof Codegen.Failure
                && cause.getMessage() != null
                && cause.getMessage().contains("empty case"),
            String.valueOf(cause));
      }
    } catch (Throwable t) {
      check("EA guards: bindAndDispatch refuses multi empty alts", false, t.toString());
    }
    try {
      java.lang.reflect.Method vm =
          Codegen.class.getDeclaredMethod("valueReps", Codegen.Cont.class);
      vm.setAccessible(true);
      Object reps = vm.invoke(cg, new Codegen.Scrut(multiEmpty, new Codegen.Tail()));
      check("EA guards: valueReps answers the binder reps",
          List.of(Rep.INT, Rep.INT).equals(reps), String.valueOf(reps));
    } catch (java.lang.reflect.InvocationTargetException e) {
      check("EA guards: valueReps answers the binder reps", false,
          String.valueOf(e.getCause()));
    } catch (Throwable t) {
      check("EA guards: valueReps answers the binder reps", false, t.toString());
    }
  }

  private static Fiber runIntEntry(Info entry, long n, String label) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      check(label + " reserve", false, f.faultMessage());
      return f;
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = n;
    f.next = entry;
    int status = Dispatcher.run(f);
    check(label + " DONE", status == Abi.DONE, "status=" + status + " fault=" + f.faultMessage());
    return f;
  }

  private static List<byte[]> staticPayloads(Info entry) throws Exception {
    Field st = entry.code.getClass().getDeclaredField("statics");
    st.setAccessible(true);
    Object[] statics = (Object[]) st.get(entry.code);
    List<byte[]> payloads = new ArrayList<>();
    for (Object o : statics) {
      if (o instanceof Addr a && a.profile() == Addr.Profile.STATIC) {
        payloads.add(a.staticPayload());
      }
    }
    return payloads;
  }

  private static Path h1Fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/h1-expr-write/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/h1-expr-write/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path md5Fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/md5-foreign/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/md5-foreign/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path ipeFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/ipe-foreign/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/ipe-foreign/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path libdwFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/libdw-disabled/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/libdw-disabled/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path anyFixture(String name) {
    Path p = h1Fixture(name);
    if (p != null) {
      return p;
    }
    p = md5Fixture(name);
    if (p != null) {
      return p;
    }
    p = libdwFixture(name);
    if (p != null) {
      return p;
    }
    p = ipeFixture(name);
    if (p != null) {
      return p;
    }
    p = cloneFixture(name);
    return p != null ? p : decodeFixture(name);
  }

  private static Path cloneFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/clone/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/clone/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path decodeFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/decode/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/decode/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path h0Fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/h0-string-addr/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/h0-string-addr/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path fcFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/failclosed/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/failclosed/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Map<String, byte[]> compileJarMulti(List<String> names, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    List<Path> docs = new ArrayList<>();
    for (String name : names) {
      Path src = fcFixture(name);
      if (src == null) {
        throw new IllegalStateException("missing failclosed fixture " + name);
      }
      Path jstg = dir.resolve(src.getFileName());
      Files.copy(src, jstg);
      docs.add(jstg);
    }
    Map<String, byte[]> entries = Main.compile(docs);
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  private static Map<String, byte[]> compileJar(Path src, String prefix) throws Exception {
    Path dir = Files.createTempDirectory(prefix);
    Path jstg = dir.resolve(src.getFileName());
    Files.copy(src, jstg);
    Map<String, byte[]> entries = Main.compile(List.of(jstg));
    Path jar = dir.resolve("out.jar");
    Main.writeJar(jar, entries);
    Map<String, byte[]> jarFiles = new LinkedHashMap<>();
    try (java.util.jar.JarFile jf = new java.util.jar.JarFile(jar.toFile())) {
      java.util.Enumeration<java.util.jar.JarEntry> en = jf.entries();
      while (en.hasMoreElements()) {
        java.util.jar.JarEntry e = en.nextElement();
        if (!e.isDirectory()) {
          try (InputStream in = jf.getInputStream(e)) {
            jarFiles.put(e.getName(), in.readAllBytes());
          }
        }
      }
    }
    return jarFiles;
  }

  private static boolean containsBytes(List<byte[]> payloads, byte[] want) {
    for (byte[] p : payloads) {
      if (Arrays.equals(p, want)) {
        return true;
      }
    }
    return false;
  }

  private static String describe(List<byte[]> payloads) {
    StringBuilder b = new StringBuilder();
    for (byte[] p : payloads) {
      b.append(p.length).append(':');
      for (byte x : p) {
        b.append(String.format("%02x", x));
      }
      b.append(' ');
    }
    return b.toString();
  }

  // ------------------------------------------------------------------
  // SHOW-A1-SDR: 2.2-draft Reader intake (SDA-6 records + V6.4'c gate).
  // ------------------------------------------------------------------

  private static Path sdrFixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/sdr/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/sdr/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Path sdrCorpusFixture(String name) {
    Path src = Path.of("jstg2/fixtures/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("../jstg2/fixtures/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Closure sdrTopClosure(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure c) {
            return c;
          }
        }
      }
    }
    return null;
  }

  private static void sdrExpectCorpusRefused(String fixture, String needle, String label) {
    try {
      Path src = sdrCorpusFixture(fixture);
      if (src == null) {
        check(label + " fixture", false, fixture);
        return;
      }
      try {
        Reader.read(Files.readAllBytes(src));
        check(label, false, "accepted");
      } catch (Json.Refused r) {
        check(label, r.getMessage().contains(needle), r.getMessage());
      }
    } catch (Throwable t) {
      check(label, false, t.toString());
    }
  }

  /**
   * SHOW-A1-SDR deliverable 2 (Reader half): 2.2-draft intake. The 2.2
   * corpus positives parse with the dead_end flags set; 2.0/2.1 empty-alts
   * and pre-2.2 dead_end refuse with V6.4; dead_end:false refuses with the
   * jstg2-matching owner (V5.3 closure, V9.4 external).
   */
  private static void sdrReaderIntake() {
    // (+) 2.2 prim positive: parses; pickSum carries dead_end, swapTup does not.
    try {
      Path src = sdrCorpusFixture("V6.4.pos.synthetic-empty-alts-prim.json");
      if (src == null) {
        check("SDR reader: prim fixture present", false, "missing file");
      } else {
        Doc doc = Reader.read(Files.readAllBytes(src));
        Closure pickSum = sdrTopClosure(doc, "pickSum");
        Closure swapTup = sdrTopClosure(doc, "swapTup");
        check("SDR reader: 2.2 prim parses with dead_end on pickSum",
            pickSum != null && pickSum.deadEnd(), String.valueOf(pickSum));
        check("SDR reader: 2.2 prim swapTup has no dead_end",
            swapTup != null && !swapTup.deadEnd(), String.valueOf(swapTup));
        boolean emptyAlts =
            swapTup != null && swapTup.body() instanceof CaseE c && c.alts().isEmpty();
        check("SDR reader: 2.2 prim site reads alts:[]", emptyAlts,
            swapTup == null ? "no swapTup" : swapTup.body().toString());
      }
    } catch (Throwable t) {
      check("SDR reader: 2.2 prim parses", false, t.toString());
    }
    // (+) 2.2 multi and two-bindings positives parse.
    for (String fixture : List.of("V6.4.pos.synthetic-empty-alts-multi.json",
        "V6.4.pos.synthetic-empty-alts-two-bindings.json")) {
      try {
        Path src = sdrCorpusFixture(fixture);
        if (src == null) {
          check("SDR reader: " + fixture + " present", false, "missing file");
        } else {
          Reader.read(Files.readAllBytes(src));
          check("SDR reader: " + fixture + " parses", true, "");
        }
      } catch (Throwable t) {
        check("SDR reader: " + fixture + " parses", false, t.toString());
      }
    }
    // (+) 2.0 bare control (no empty alts, no dead_end) still parses.
    try {
      Path src = sdrCorpusFixture("pos.C5Unar-O1.json");
      if (src == null) {
        check("SDR reader: bare control present", false, "missing file");
      } else {
        Reader.read(Files.readAllBytes(src));
        check("SDR reader: 2.0 bare control parses", true, "");
      }
    } catch (Throwable t) {
      check("SDR reader: 2.0 bare control parses", false, t.toString());
    }
    // (-) version gate: 2.0/2.1 empty-alts and 2.1 dead_end refuse with V6.4.
    sdrExpectCorpusRefused("V6.4.neg.empty-alternatives-2-1.json", "V6.4",
        "SDR reader: 2.1 empty-alts refused");
    sdrExpectCorpusRefused("V6.4.neg.empty-alternatives.json", "V6.4", "SDR reader: 2.0 empty-alts refused");
    sdrExpectCorpusRefused(
        "V6.4.neg.dead-end-on-2-1.json", "V6.4", "SDR reader: 2.1 dead_end refused");
    // (+) externals dead_end:true parses into the record.
    try {
      Path src = sdrFixture("SDRExtDeadEnd.jstg.json");
      if (src == null) {
        check("SDR reader: SDRExtDeadEnd fixture present", false, "missing file");
      } else {
        Doc doc = Reader.read(Files.readAllBytes(src));
        External g = null;
        for (External e : doc.externals().values()) {
          if ("g".equals(e.id().name())) {
            g = e;
          }
        }
        check("SDR reader: external dead_end:true parses", g != null && g.deadEnd(),
            String.valueOf(g));
      }
    } catch (Throwable t) {
      check("SDR reader: external dead_end:true parses", false, t.toString());
    }
    // (-) dead_end:false refuses with the jstg2-matching owner.
    try {
      Path src = sdrFixture("SDRExtDeadEndFalse.jstg.json");
      if (src == null) {
        check("SDR reader: SDRExtDeadEndFalse fixture present", false, "missing file");
      } else {
        try {
          Reader.read(Files.readAllBytes(src));
          check("SDR reader: external dead_end:false refused", false, "accepted");
        } catch (Json.Refused r) {
          check("SDR reader: external dead_end:false refused",
              r.getMessage().contains("V9.4"), r.getMessage());
        }
      }
    } catch (Throwable t) {
      check("SDR reader: external dead_end:false refused", false, t.toString());
    }
    try {
      Path src = sdrFixture("SDRClosureDeadEndFalse.jstg.json");
      if (src == null) {
        check("SDR reader: SDRClosureDeadEndFalse fixture present", false, "missing file");
      } else {
        try {
          Reader.read(Files.readAllBytes(src));
          check("SDR reader: closure dead_end:false refused", false, "accepted");
        } catch (Json.Refused r) {
          check("SDR reader: closure dead_end:false refused",
              r.getMessage().contains("V5.3"), r.getMessage());
        }
      }
    } catch (Throwable t) {
      check("SDR reader: closure dead_end:false refused", false, t.toString());
    }
  }

  // ------------------------------------------------------------------
  // SHOW-A1-SDR: Admission V6.4'b per-binding re-check (SDA-5).
  // ------------------------------------------------------------------

  /** A diverging global callee {@code name} of the given shape (self-call body). */
  private static Bind sdrCallee(String name, int arity, List<Rep> resReps, boolean deadEnd) {
    Ident f = top(name);
    List<Binder> params = new ArrayList<>();
    List<Arg> sargs = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      Binder p = new Binder(local(name + "_a" + i), List.of(Rep.INT), false);
      params.add(p);
      sargs.add(new VarArg(p.id()));
    }
    Closure cl = new Closure(
        "reentrant", "none", List.of(), List.copyOf(params), new App(f, List.copyOf(sargs)), resReps, deadEnd);
    return new Bind(new Binder(f, List.of(Rep.LIFTED), true), cl);
  }

  /** An entry whose body is {@code case (call) of b { alts: [] }}. */
  private static Bind sdrEntry(Expr scrut, List<Rep> binderReps, AltType altType) {
    CaseE body = new CaseE(scrut, new Binder(local("$jvm_empty_case"), binderReps, false), altType, List.of());
    List<Binder> params =
        List.of(new Binder(local("n0"), List.of(Rep.INT), false), new Binder(local("n1"), List.of(Rep.INT), false));
    Closure cl = new Closure("reentrant", "none", List.of(), params, body, binderReps, false);
    return new Bind(new Binder(top("entry"), List.of(Rep.LIFTED), true), cl);
  }

  private static Verdict sdrAdmit(Bind callee, Bind entry) {
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(callee, entry))), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, entry);
  }

  private static Verdict sdrAdmitCallee(Bind callee, Bind entry) {
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(callee, entry))), Map.of(),
        Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, callee);
  }

  /**
   * SHOW-A1-SDR deliverable 2 (Admission half): the V6.4'b per-binding
   * re-check. The saturated dead-end shape admits (prim and multi); every
   * other empty-alts shape refuses exactly one binding — never an
   * {@link Admission.Inconsistent} abort.
   */
  private static void sdrAdmissionGate() {
    App callG1 = new App(top("g"), List.of(new VarArg(local("n0"))));
    // (+) saturated dead-end call, prim lane.
    Verdict vPrim = sdrAdmit(sdrCallee("g", 1, List.of(Rep.INT), true),
        sdrEntry(callG1, List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: prim dead-end shape admitted",
        vPrim.refusal() == null, String.valueOf(vPrim.refusal()));
    // (+) saturated dead-end call, multi lane (V6.4'b closes the want.isEmpty() skip).
    Verdict vMulti = sdrAdmit(sdrCallee("g", 1, List.of(Rep.INT, Rep.INT), true),
        sdrEntry(callG1, List.of(Rep.INT, Rep.INT), new AltType("multi", 2, null, null)));
    check("SDR admit: multi dead-end shape admitted",
        vMulti.refusal() == null, String.valueOf(vMulti.refusal()));
    // (-) missing dead_end fact.
    Verdict vNoFact = sdrAdmit(sdrCallee("g", 1, List.of(Rep.INT), false),
        sdrEntry(callG1, List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: missing dead_end refused", vNoFact.refusal() != null
        && vNoFact.refusal().contains("dead_end"), String.valueOf(vNoFact.refusal()));
    // The refused binding does not taint its callee: the callee still admits.
    Bind plainCallee = sdrCallee("g", 1, List.of(Rep.INT), false);
    Verdict vCallee = sdrAdmitCallee(plainCallee,
        sdrEntry(callG1, List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: refusal is per-binding (callee admitted)",
        vCallee.refusal() == null, String.valueOf(vCallee.refusal()));
    // (-) under-saturated scrutinee (wrapped PAP).
    Verdict vPap = sdrAdmit(sdrCallee("g", 2, List.of(Rep.INT), true),
        sdrEntry(callG1, List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: wrapped PAP refused",
        vPap.refusal() != null && vPap.refusal().contains("arity"), String.valueOf(vPap.refusal()));
    // (-) non-FUNCTION callee (thunk shape).
    Bind thunk = new Bind(new Binder(top("g"), List.of(Rep.LIFTED), true),
        new Closure("updatable", "none", List.of(), List.of(), new LitE(numberLit("int", "0")), null, false));
    Verdict vThunk = sdrAdmit(thunk,
        sdrEntry(new App(top("g"), List.of()), List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: thunk callee refused", vThunk.refusal() != null
        && vThunk.refusal().contains("not a function"), String.valueOf(vThunk.refusal()));
    // (-) absent and non-concrete callee type_reps.
    Verdict vAbsent = sdrAdmit(sdrCallee("g", 1, null, true),
        sdrEntry(callG1, List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: absent type_reps refused", vAbsent.refusal() != null
        && vAbsent.refusal().contains("concrete"), String.valueOf(vAbsent.refusal()));
    Verdict vBoxed = sdrAdmit(sdrCallee("g", 1, List.of(Rep.BOXED), true),
        sdrEntry(callG1, List.of(Rep.BOXED), new AltType("prim", 0, null, Rep.BOXED)));
    check("SDR admit: boxed type_reps refused", vBoxed.refusal() != null
        && vBoxed.refusal().contains("concrete"), String.valueOf(vBoxed.refusal()));
    // (-) binder-vs-callee mismatch refuses per-binding (never Inconsistent).
    sdrExpectRefusalNotInconsistent(sdrCallee("g", 1, List.of(Rep.INT), true),
        sdrEntry(callG1, List.of(Rep.DOUBLE), new AltType("prim", 0, null, Rep.DOUBLE)),
        "binds representations", "SDR admit: prim binder mismatch refused per-binding");
    sdrExpectRefusalNotInconsistent(sdrCallee("g", 1, List.of(Rep.INT, Rep.INT), true),
        sdrEntry(callG1, List.of(Rep.INT), new AltType("multi", 1, null, null)),
        "binds representations", "SDR admit: multi binder mismatch refused per-binding");
    // (-) unresolvable callee refuses one binding (per-doc run, no defining doc).
    sdrExpectRefusalNotInconsistent(sdrCallee("g", 1, List.of(Rep.INT), true),
        sdrEntry(new App(top("ghost"), List.of(new VarArg(local("n0")))), List.of(Rep.INT),
            new AltType("prim", 0, null, Rep.INT)),
        "not in the program", "SDR admit: unknown callee refused per-binding");
    // (-) non-call scrutinee and local-fun call.
    Verdict vLit = sdrAdmit(sdrCallee("g", 1, List.of(Rep.INT), true),
        sdrEntry(new LitE(numberLit("int", "0")), List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: non-call scrutinee refused",
        vLit.refusal() != null && vLit.refusal().contains("not a call"), String.valueOf(vLit.refusal()));
    Verdict vLocal = sdrAdmit(sdrCallee("g", 1, List.of(Rep.INT), true),
        sdrEntry(new App(local("h"), List.of()), List.of(Rep.INT), new AltType("prim", 0, null, Rep.INT)));
    check("SDR admit: local-fun call refused", vLocal.refusal() != null
        && vLocal.refusal().contains("local identity"), String.valueOf(vLocal.refusal()));
  }

  /** The shape refuses with the needle and never throws Inconsistent (SDA-5). */
  private static void sdrExpectRefusalNotInconsistent(Bind callee, Bind entry, String needle, String label) {
    Verdict verdict = null;
    Throwable thrown = null;
    try {
      verdict = sdrAdmit(callee, entry);
    } catch (Throwable t) {
      thrown = t;
    }
    check(label,
        thrown == null && verdict != null && verdict.refusal() != null && verdict.refusal().contains(needle),
        thrown == null ? String.valueOf(verdict == null ? null : verdict.refusal()) : thrown.toString());
  }
}
