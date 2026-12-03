// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * P0 lane {@code perf(bytestring-json-opt)} compiler verification: firing
 * floors for the string/bytestring/builder/JSON passes over the real
 * {@code -O1} workloads.
 *
 * <p>Gate 1 pins the current {@code char-builder-sink} rewrite floors on
 * the real {@code bytestring-builder-binary} and {@code json-parse-render}
 * frontend output ({@code Main.jstg.json} / {@code Jstg.Json.jstg.json}),
 * plus the {@code stream-fold} bytestring-pack rewrites, with {@link
 * JstgVerify} and byte-identical {@link Writer} round-trips on every
 * rewritten document. These floors guard the P0 string/builder/JSON gains
 * against silent pass regressions: any drop fails here first.
 *
 * <p>Gate 2 pins the closed {@code counted-array-loop} gap: the hot
 * bytestring {@code Addr} gather loops step an affine-derived index
 * ({@code case +#(inv, idx) of v}) under a double bound, which the
 * affine head parser ({@code Note [Affine counted index]} in {@code
 * CountedArrayLoopPass}) now covers, so the bytestring {@code Main}
 * document must fire at least the three gather loops (matched and
 * rewritten strictly above the floor, rewritten == matched). The JSON
 * workloads contain no counted byte loops at all and stay at zero.
 *
 * <p>Gate 3 pins the lane's flag discipline (INV-QUAL-006): none of the
 * seven lane-owned files may read a {@code ghcjvm.*} system property
 * beyond the pre-existing allowlist, so no new {@code -Dghcjvm.*} flag
 * can sneak in through this lane.
 *
 * <p>Runs green under default flags and under {@code -Xint
 * -Dghcjvm.allowUserFfi=true -Dghcjvm.rts.counters=true}.
 */
public final class PerfBytestringJsonOptCheck {
  private PerfBytestringJsonOptCheck() {}

  private static final Path BYTESTring_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json");
  private static final Path JSON_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json");
  private static final Path JSON_LIB = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1FiringFloors();
      gate2CountedLoopResidual();
      gate3NoNewFlags();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println("PerfBytestringJsonOptCheck: " + passed + "/" + total
          + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** Structural document equality (byte[] by value, records by component). */
  private static boolean docsEqual(Doc a, Doc b) {
    return deepEqual(a, b);
  }

  private static boolean deepEqual(Object a, Object b) {
    if (a == b) {
      return true;
    }
    if (a == null || b == null) {
      return false;
    }
    if (a instanceof byte[] xa && b instanceof byte[] yb) {
      return Arrays.equals(xa, yb);
    }
    if (a instanceof List<?> xl && b instanceof List<?> yl) {
      if (xl.size() != yl.size()) {
        return false;
      }
      for (int i = 0; i < xl.size(); i++) {
        if (!deepEqual(xl.get(i), yl.get(i))) {
          return false;
        }
      }
      return true;
    }
    if (a instanceof Map<?, ?> xm && b instanceof Map<?, ?> ym) {
      if (!xm.keySet().equals(ym.keySet())) {
        return false;
      }
      for (Object k : xm.keySet()) {
        if (!deepEqual(xm.get(k), ym.get(k))) {
          return false;
        }
      }
      return true;
    }
    Class<?> ca = a.getClass();
    if (!ca.equals(b.getClass())) {
      return false;
    }
    if (ca.isRecord()) {
      for (var comp : ca.getRecordComponents()) {
        try {
          if (!deepEqual(comp.getAccessor().invoke(a), comp.getAccessor().invoke(b))) {
            return false;
          }
        } catch (ReflectiveOperationException e) {
          throw new IllegalStateException(e);
        }
      }
      return true;
    }
    return a.equals(b);
  }

  private record Fired(Doc out, OptCtx ctx) {}

  private static Fired runDefault(Path path) throws Exception {
    check(Files.isRegularFile(path), "p0.present-" + path.getFileName());
    Doc doc = Reader.read(Files.readAllBytes(path));
    check(doc.bindings() != null && !doc.bindings().isEmpty(),
        "p0.parse-" + path.getFileName());
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.run(doc, "default", ctx);
    try {
      JstgVerify.verify(out);
      check(true, "p0.verify-" + path.getFileName());
    } catch (Exception e) {
      check(false, "p0.verify-" + path.getFileName(), String.valueOf(e.getMessage()));
    }
    try {
      String text = Writer.write(out);
      Doc back = Reader.read(text.getBytes(StandardCharsets.UTF_8));
      check(docsEqual(back, out), "p0.roundtrip-" + path.getFileName());
      check(Writer.write(back).equals(text), "p0.roundtrip-idempotent-" + path.getFileName());
    } catch (Exception e) {
      check(false, "p0.roundtrip-" + path.getFileName(), String.valueOf(e));
    }
    return new Fired(out, ctx);
  }

  private static long counter(OptCtx ctx, String pass, String rule) {
    return ctx.statsFor(pass).counters().getOrDefault(rule, 0L);
  }

  /** Gate 1: firing floors on the real bytestring/JSON workloads. */
  private static void gate1FiringFloors() throws Exception {
    Fired bs = runDefault(BYTESTring_MAIN);
    check(counter(bs.ctx(), "stream-fold", "rewrote/bytestring-pack-builder-sink") >= 1,
        "p0.bs-pack-builder-sink-floor");
    check(counter(bs.ctx(), "stream-fold", "rewrote/bytestring-pack-counted") >= 2,
        "p0.bs-pack-counted-floor");
    check(counter(bs.ctx(), "stream-fold", "rewrote/bytestring-pack-eq-sink") >= 1,
        "p0.bs-pack-eq-sink-floor");
    // The 11 builder-sink matches on bytestring refuse for principled
    // reasons (external GHC.Internal.Show builders with no available body,
    // non-append uses); pin the match count so newly missed shapes also fail.
    check(counter(bs.ctx(), "char-builder-sink", "matched/builder-sink") >= 11,
        "p0.bs-builder-sink-matches");

    Fired jm = runDefault(JSON_MAIN);
    check(jm.ctx().statsFor("char-builder-sink").rewrittenSites() >= 44,
        "p0.json-main-cbs-floor",
        "rewrote=" + jm.ctx().statsFor("char-builder-sink").rewrittenSites());
    check(counter(jm.ctx(), "char-builder-sink", "rewrote/builder-sink") >= 6,
        "p0.json-main-builder-sink-floor");
    check(counter(jm.ctx(), "char-builder-sink", "rewrote/unpack-append") >= 14,
        "p0.json-main-unpack-append-floor");
    check(counter(jm.ctx(), "char-builder-sink", "rewrote/unpack-cstring") >= 11,
        "p0.json-main-unpack-cstring-floor");
    check(counter(jm.ctx(), "char-builder-sink", "rewrote/take-eq-prefix") >= 2,
        "p0.json-main-take-eq-prefix-floor");
    check(counter(jm.ctx(), "char-builder-sink", "rewrote/eq-take-prefix") >= 2,
        "p0.json-main-eq-take-prefix-floor");
    check(counter(jm.ctx(), "char-builder-sink", "rewrote/intercalate-map-sink") >= 2,
        "p0.json-main-intercalate-map-sink-floor");

    Fired jl = runDefault(JSON_LIB);
    check(jl.ctx().statsFor("char-builder-sink").rewrittenSites() >= 77,
        "p0.json-lib-cbs-floor",
        "rewrote=" + jl.ctx().statsFor("char-builder-sink").rewrittenSites());
    check(counter(jl.ctx(), "char-builder-sink", "rewrote/span-strict") >= 2,
        "p0.json-lib-span-strict-floor");
    check(counter(jl.ctx(), "char-builder-sink", "rewrote/dropwhile-elem-static") >= 20,
        "p0.json-lib-dropwhile-elem-static-floor");
    check(counter(jl.ctx(), "char-builder-sink", "rewrote/unpack-append") >= 22,
        "p0.json-lib-unpack-append-floor");
  }

  /**
   * Gate 2: the closed {@code counted-array-loop} gap. The affine head
   * parser ({@code Note [Affine counted index]} in {@code
   * CountedArrayLoopPass}) covers the bytestring {@code Addr} gather
   * loops, so the bytestring {@code Main} document must fire at least
   * the three gather loops (matched and rewritten above the floor,
   * rewritten == matched). The JSON workloads contain no counted byte
   * loops at all and stay at zero.
   */
  private static void gate2CountedLoopResidual() throws Exception {
    Doc bs = Reader.read(Files.readAllBytes(BYTESTring_MAIN));
    OptCtx bsCtx = new OptCtx(true, 4);
    JstgOpt.run(bs, "default", bsCtx);
    long bsMatched = bsCtx.statsFor("counted-array-loop").matchedSites();
    long bsRewrote = bsCtx.statsFor("counted-array-loop").rewrittenSites();
    check(bsMatched >= 3, "p0.counted-loop-affine-fire-match-bytestring-Main",
        "matched=" + bsMatched);
    check(bsRewrote == bsMatched && bsRewrote >= 3,
        "p0.counted-loop-affine-fire-rewrite-bytestring-Main",
        "rewrote=" + bsRewrote + " matched=" + bsMatched);
    for (Path p : List.of(JSON_MAIN, JSON_LIB)) {
      Doc doc = Reader.read(Files.readAllBytes(p));
      OptCtx ctx = new OptCtx(true, 4);
      JstgOpt.run(doc, "default", ctx);
      check(ctx.statsFor("counted-array-loop").matchedSites() == 0,
          "p0.counted-loop-zero-match-" + p.getFileName(),
          "matched=" + ctx.statsFor("counted-array-loop").matchedSites());
      check(ctx.statsFor("counted-array-loop").rewrittenSites() == 0,
          "p0.counted-loop-zero-rewrite-" + p.getFileName(),
          "rewrote=" + ctx.statsFor("counted-array-loop").rewrittenSites());
    }
  }

  /**
   * Gate 3: no new {@code -Dghcjvm.*} flags through this lane. Only the
   * pre-existing property reads below may appear in the seven lane-owned
   * files (all other property reads are a violation).
   */
  private static void gate3NoNewFlags() throws Exception {
    List<String> allowlisted = List.of(
        "ghcjvm.allowUserFfi",
        "ghcjvm.checkPrimBounds",
        "ghcjvm.w34q.disable");
    List<Path> owned = List.of(
        Paths.get("jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java"),
        Paths.get("jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"),
        Paths.get("jvm/rts/src/ghcjvm/rts/ByteArray.java"),
        Paths.get("jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"),
        Paths.get("jvm/rts/src/ghcjvm/rts/ByteArrayAddrCopyOps.java"),
        Paths.get("jvm/rts/src/ghcjvm/rts/ByteArrayPointerOps.java"),
        Paths.get("jvm/rts/src/ghcjvm/rts/ListOps.java"));
    for (Path p : owned) {
      String src = Files.readString(p);
      List<String> hits = new ArrayList<>();
      for (String reader : List.of("getBoolean(\"ghcjvm.", "getProperty(\"ghcjvm.")) {
        int i = 0;
        while ((i = src.indexOf(reader, i)) >= 0) {
          int j = i + reader.length();
          StringBuilder prop = new StringBuilder("ghcjvm.");
          while (j < src.length()
              && (Character.isLetterOrDigit(src.charAt(j))
                  || src.charAt(j) == '.' || src.charAt(j) == '_')) {
            prop.append(src.charAt(j));
            j++;
          }
          if (!allowlisted.contains(prop.toString()) && !hits.contains(prop.toString())) {
            hits.add(prop.toString());
          }
          i = j;
        }
      }
      check(hits.isEmpty(), "p0.no-new-flags-" + p.getFileName(), String.valueOf(hits));
    }
  }
}
