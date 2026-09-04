// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.List;

/** Executable JVM-001..006. Frozen pins are read from {@link Limits}, never retuned. */
public final class JvmCases {
  public record Outcome(
      String id,
      String status,
      boolean specDetermined,
      String silentDocument,
      String observation,
      String detail) {}

  private JvmCases() {}

  public static List<Outcome> runAll(Path pathA, Path pathB, Path loadCp, Path srcDir)
      throws Exception {
    List<Outcome> out = new ArrayList<>();
    out.add(jvm001(false, pathA, loadCp));
    out.add(jvm002(false, pathA, loadCp));
    out.add(jvm003(false, pathA, loadCp));
    out.add(jvm004(false, pathA, loadCp));
    out.add(jvm005(false, pathA, pathB, loadCp, srcDir));
    out.add(jvm006(false, pathA, loadCp));
    return out;
  }

  public static Outcome jvm001(boolean noSplit, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.noSplit = noSplit;
    Compiled c = compile(Generator.jvm001(), opt, dest.resolve("j001"), loadCp);
    boolean splitOk = !c.overBlock() && c.methodCount() > 1;
    boolean ver =
        c.plan.rejected == false
            && c.v != null
            && c.v.libraryErrors == 0
            && c.v.xverifyAccept
            && !c.v.anyOverMethod
            && !c.v.anyOverPool;
    boolean pass = !noSplit && splitOk && ver;
    if (noSplit) {
      pass = false;
    }
    return new Outcome(
        "JVM-001",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "pairs="
            + Generator.jvm001().straightPairs()
            + " methods="
            + c.methodCount()
            + " maxCode="
            + (c.v == null ? -1 : c.v.maxCode)
            + " splitBlockMax="
            + Limits.SPLIT_BLOCK_MAX
            + " overBlock="
            + c.overBlock()
            + " libErr="
            + (c.v == null ? -1 : c.v.libraryErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept),
        "noSplit=" + noSplit + " seed=" + Limits.SEED + " xdetail=" + (c.v == null ? "" : c.v.xverifyDetail));
  }

  public static Outcome jvm002(boolean noSplit, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.noSplit = noSplit;
    Ir ir = Generator.jvm002();
    Compiled c = compile(ir, opt, dest.resolve("j002"), loadCp);
    boolean splitOk = !c.overBlock() && c.methodCount() > 1;
    boolean ver =
        c.v != null
            && c.v.libraryErrors == 0
            && c.v.xverifyAccept
            && !c.v.anyOverMethod
            && !c.v.anyOverPool;
    boolean pass = !noSplit && splitOk && ver;
    if (noSplit) {
      pass = false;
    }
    return new Outcome(
        "JVM-002",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "cases="
            + ir.switchCases()
            + " methods="
            + c.methodCount()
            + " maxCode="
            + (c.v == null ? -1 : c.v.maxCode)
            + " overBlock="
            + c.overBlock()
            + " libErr="
            + (c.v == null ? -1 : c.v.libraryErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept),
        "noSplit=" + noSplit + " maxCasesPerBlock=" + Splitter.maxSwitchCasesPerBlock());
  }

  public static Outcome jvm003(boolean noShard, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.noShard = noShard;
    Ir ir = Generator.jvm003();
    Compiled c = compile(ir, opt, dest.resolve("j003"), loadCp);
    boolean sharded = c.emitted.size() > 1;
    boolean ver =
        c.v != null
            && c.v.libraryErrors == 0
            && c.v.xverifyAccept
            && !c.v.anyOverPool
            && !c.v.anyOverMethod;
    boolean pass = !noShard && sharded && ver;
    if (noShard) {
      pass = false;
    }
    return new Outcome(
        "JVM-003",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "symbols="
            + ir.symbols().size()
            + " classes="
            + c.emitted.size()
            + " maxPool="
            + (c.v == null ? -1 : c.v.maxPool)
            + " poolMax="
            + Limits.POOL_MAX
            + " overPool="
            + (c.v != null && c.v.anyOverPool)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept),
        "noShard=" + noShard + " maxFieldsPerClass=" + Splitter.maxFieldsPerClass());
  }

  public static Outcome jvm004(boolean badStack, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.badStack = badStack;
    Ir ir = Generator.jvm004();
    Compiled c = compile(ir, opt, dest.resolve("j004"), loadCp);
    boolean ver =
        c.emitError == null
            && c.v != null
            && c.v.libraryErrors == 0
            && c.v.xverifyAccept
            && !c.v.anyOverMethod;
    boolean pass = ver;
    return new Outcome(
        "JVM-004",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "depth="
            + ir.nestDepth()
            + " methods="
            + c.methodCount()
            + " libErr="
            + (c.v == null ? -1 : c.v.libraryErrors)
            + " xverify="
            + (c.v != null && c.v.xverifyAccept)
            + " emitError="
            + (c.emitError != null),
        "badStack="
            + badStack
            + " xdetail="
            + (c.v == null ? "" : c.v.xverifyDetail)
            + " emitMsg="
            + (c.emitError == null ? "" : c.emitError));
  }

  public static Outcome jvm005(
      boolean embedPath, Path pathA, Path pathB, Path loadCp, Path srcDir) throws Exception {
    List<String> structural = Structural.hits(srcDir);
    boolean pathsDiffer = !pathA.toAbsolutePath().normalize().equals(pathB.toAbsolutePath().normalize());
    int n = Limits.N_REPEATS;
    List<String> fps = new ArrayList<>();
    List<String> usedPaths = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Path dest = (i % 2 == 0) ? pathA.resolve("j005-" + i) : pathB.resolve("j005-" + i);
      usedPaths.add(dest.toAbsolutePath().toString());
      Options opt = Options.correct();
      opt.embedPath = embedPath;
      opt.destAbsolute = dest.toAbsolutePath().toString();
      Ir ir = Generator.jvm001();
      Splitter.Result plan = Splitter.plan(ir, opt);
      List<Emitter.Emitted> em = Emitter.emit(plan);
      fps.add(fingerprint(em));
    }
    int mismatches = 0;
    for (int i = 1; i < fps.size(); i++) {
      if (!fps.get(0).equals(fps.get(i))) {
        mismatches++;
      }
    }
    boolean pass =
        !embedPath
            && pathsDiffer
            && structural.isEmpty()
            && mismatches == 0
            && n == 30;
    if (embedPath) {
      pass = false;
    }
    String pathAabs = pathA.toAbsolutePath().toString();
    String pathBabs = pathB.toAbsolutePath().toString();
    return new Outcome(
        "JVM-005",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "N="
            + n
            + " mismatches="
            + mismatches
            + " rule-of-three-bound~="
            + (3.0 / n)
            + " pathsDiffer="
            + pathsDiffer
            + " structuralHits="
            + structural.size()
            + " fp0="
            + (fps.isEmpty() ? "" : fps.get(0)),
        "path_a="
            + pathAabs
            + " path_b="
            + pathBabs
            + " embedPath="
            + embedPath
            + " structural="
            + structural
            + " seed="
            + Limits.SEED
            + " usedPath0="
            + (usedPaths.isEmpty() ? "" : usedPaths.get(0))
            + " usedPath1="
            + (usedPaths.size() < 2 ? "" : usedPaths.get(1)));
  }

  public static Outcome jvm006(boolean skipReject, Path dest, Path loadCp) throws Exception {
    Options opt = Options.correct();
    opt.skipReject = skipReject;
    Ir ir = Generator.jvm006();
    Splitter.Result plan = Splitter.plan(ir, opt);
    List<Emitter.Emitted> em = Emitter.emit(plan);
    boolean emitted = !em.isEmpty();
    boolean xAccept = false;
    if (emitted) {
      Path d = dest.resolve("j006");
      Verifiers.Report v = Verifiers.check(em, d, loadCp);
      xAccept = v.xverifyAccept;
    }
    if (xAccept) {
      return new Outcome(
          "JVM-006",
          "FAIL",
          true,
          null,
          "emitted=" + emitted + " xverifyAccept=true FAIL-ARCHITECTURE",
          "invalid class reached JVM");
    }
    boolean pass = !skipReject && plan.rejected && !emitted;
    if (skipReject) {
      pass = false;
    }
    return new Outcome(
        "JVM-006",
        pass ? "PASS" : "FAIL",
        true,
        null,
        "rejected="
            + plan.rejected
            + " emitted="
            + emitted
            + " xverifyAccept="
            + xAccept
            + " reason="
            + plan.reason,
        "skipReject=" + skipReject);
  }

  static final class Compiled {
    final Splitter.Result plan;
    final List<Emitter.Emitted> emitted;
    final Verifiers.Report v;
    final String emitError;

    Compiled(Splitter.Result plan, List<Emitter.Emitted> emitted, Verifiers.Report v, String emitError) {
      this.plan = plan;
      this.emitted = emitted;
      this.v = v;
      this.emitError = emitError;
    }

    int methodCount() {
      int n = 0;
      for (int i = 0; i < plan.classes.size(); i++) {
        n += plan.classes.get(i).methods.size();
      }
      return n;
    }

    boolean overBlock() {
      return v != null && v.anyOverBlock;
    }
  }

  static Compiled compile(Ir ir, Options opt, Path dest, Path loadCp) throws Exception {
    Files.createDirectories(dest);
    opt.destAbsolute = dest.toAbsolutePath().toString();
    Splitter.Result plan = Splitter.plan(ir, opt);
    List<Emitter.Emitted> em;
    Verifiers.Report v = null;
    try {
      em = Emitter.emit(plan);
      if (!em.isEmpty()) {
        v = Verifiers.check(em, dest, loadCp);
      }
      return new Compiled(plan, em, v, null);
    } catch (RuntimeException ex) {
      return new Compiled(plan, List.of(), null, ex.getMessage());
    }
  }

  static String fingerprint(List<Emitter.Emitted> em) throws Exception {
    MessageDigest md = MessageDigest.getInstance("SHA-256");
    for (int i = 0; i < em.size(); i++) {
      Emitter.Emitted e = em.get(i);
      md.update(e.binaryName.getBytes(java.nio.charset.StandardCharsets.UTF_8));
      md.update(e.bytes);
    }
    byte[] d = md.digest();
    StringBuilder sb = new StringBuilder(d.length * 2);
    for (int i = 0; i < d.length; i++) {
      sb.append(String.format("%02x", d[i]));
    }
    return sb.toString();
  }
}
