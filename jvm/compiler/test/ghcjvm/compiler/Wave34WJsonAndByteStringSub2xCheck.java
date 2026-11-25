// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Reader;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 34W json-parse-render / bytestring-builder-binary regression gate.
 *
 * <p>Pins the owned-paths optimizations that carry the two benchmarks on
 * in-process JSTG fixtures (fast, deterministic) while wall-clock proof
 * lives in {@code Wave34QJsonAndByteStringSub2xCheck}:
 *
 * <ul>
 *   <li>json-parse-render {@code Main}: the two static take-eq sites stay
 *       inlined ({@code take-eq-prefix == 2}), the shared worker lane stays
 *       ({@code eq-take-prefix == 2}), the template scan stays lifted
 *       ({@code prefix-replace-lift == 1}), and both render intercalations
 *       stay sunk ({@code intercalate-map-sink == 2}). A computed take length
 *       with no static bound takes the dynamic worker path by design; no
 *       guarded inline exists because every benchmark take site resolves
 *       statically.</li>
 *   <li>json-parse-render {@code Jstg.Json}: the parse loop lanes stay fused
 *       ({@code dropwhile-elem-static == 20}, {@code elem-static == 1},
 *       {@code span-strict == 2}, {@code either-pair-span-strict == 2}) and
 *       the surviving materialized site keeps its slab path
 *       ({@code either-right-tuple-tmc == 1}, genuine {@code Con.R2} output
 *       covered exhaustively by {@code Wave34TTmcSlabJsonSub2xCheck}).</li>
 *   <li>bytestring-builder-binary {@code Main}: the stream-fold pack lanes
 *       stay firing ({@code bytestring-pack-counted == 2},
 *       {@code bytestring-pack-eq-sink == 1},
 *       {@code bytestring-pack-builder-sink == 1}), so short-chunk packing
 *       never regresses to spine materialization.</li>
 * </ul>
 */
public final class Wave34WJsonAndByteStringSub2xCheck {
  private Wave34WJsonAndByteStringSub2xCheck() {}

  private static final String JSON_MAIN =
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Main.jstg.json";
  private static final String JSON_JSON =
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/json-parse-render/Jstg.Json.jstg.json";
  private static final String BS_MAIN =
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytestring-builder-binary/Main.jstg.json";

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      failures.add(name + ": " + detail);
    }
  }

  private static long rewrote(OptCtx ctx, String pass, String rule) {
    return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private record Fixture(OptCtx ctx) {}

  private static Fixture runDefault(String path) throws Exception {
    Doc pre = Reader.read(Files.readAllBytes(Paths.get(path)));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(out);
    return new Fixture(ctx);
  }

  private static void jsonRenderLanes() {
    try {
      Fixture f = runDefault(JSON_MAIN);
      check(true, "w34w-json-main-verify", "");
      check(rewrote(f.ctx(), "char-builder-sink", "take-eq-prefix") == 2,
          "w34w-json-takeeq-static",
          "take-eq-prefix=" + rewrote(f.ctx(), "char-builder-sink", "take-eq-prefix"));
      check(rewrote(f.ctx(), "char-builder-sink", "eq-take-prefix") == 2,
          "w34w-json-takeeq-worker-intact",
          "eq-take-prefix=" + rewrote(f.ctx(), "char-builder-sink", "eq-take-prefix"));
      check(rewrote(f.ctx(), "char-builder-sink", "prefix-replace-lift") == 1,
          "w34w-json-replace-lift",
          "prefix-replace-lift=" + rewrote(f.ctx(), "char-builder-sink", "prefix-replace-lift"));
      check(rewrote(f.ctx(), "char-builder-sink", "intercalate-map-sink") == 2,
          "w34w-json-intercalate-sink",
          "intercalate-map-sink="
              + rewrote(f.ctx(), "char-builder-sink", "intercalate-map-sink"));
    } catch (Exception e) {
      check(false, "w34w-json-render-lanes", String.valueOf(e));
    }
  }

  private static void jsonParseLanes() {
    try {
      Fixture f = runDefault(JSON_JSON);
      check(true, "w34w-json-parse-verify", "");
      check(rewrote(f.ctx(), "char-builder-sink", "dropwhile-elem-static") == 20,
          "w34w-json-dropwhile",
          "dropwhile-elem-static="
              + rewrote(f.ctx(), "char-builder-sink", "dropwhile-elem-static"));
      check(rewrote(f.ctx(), "char-builder-sink", "elem-static") == 1,
          "w34w-json-elem", "elem-static=" + rewrote(f.ctx(), "char-builder-sink", "elem-static"));
      check(rewrote(f.ctx(), "char-builder-sink", "span-strict") == 2,
          "w34w-json-span",
          "span-strict=" + rewrote(f.ctx(), "char-builder-sink", "span-strict"));
      check(rewrote(f.ctx(), "char-builder-sink", "either-pair-span-strict") == 2,
          "w34w-json-either-pair",
          "either-pair-span-strict="
              + rewrote(f.ctx(), "char-builder-sink", "either-pair-span-strict"));
      check(rewrote(f.ctx(), "result-wrapped-tmc", "either-right-tuple-tmc") == 1,
          "w34w-json-tmc-survivor",
          "either-right-tuple-tmc="
              + rewrote(f.ctx(), "result-wrapped-tmc", "either-right-tuple-tmc"));
    } catch (Exception e) {
      check(false, "w34w-json-parse-lanes", String.valueOf(e));
    }
  }

  private static void bsPackLanes() {
    try {
      Fixture f = runDefault(BS_MAIN);
      check(true, "w34w-bs-pack-verify", "");
      check(rewrote(f.ctx(), "stream-fold", "bytestring-pack-counted") == 2,
          "w34w-bs-pack-counted",
          "bytestring-pack-counted=" + rewrote(f.ctx(), "stream-fold", "bytestring-pack-counted"));
      check(rewrote(f.ctx(), "stream-fold", "bytestring-pack-eq-sink") == 1,
          "w34w-bs-pack-eq-sink",
          "bytestring-pack-eq-sink=" + rewrote(f.ctx(), "stream-fold", "bytestring-pack-eq-sink"));
      check(rewrote(f.ctx(), "stream-fold", "bytestring-pack-builder-sink") == 1,
          "w34w-bs-pack-builder-sink",
          "bytestring-pack-builder-sink="
              + rewrote(f.ctx(), "stream-fold", "bytestring-pack-builder-sink"));
    } catch (Exception e) {
      check(false, "w34w-bs-pack-lanes", String.valueOf(e));
    }
  }

  public static void main(String[] args) {
    jsonRenderLanes();
    jsonParseLanes();
    bsPackLanes();
    System.out.println("wave34w-checks " + passed + "/" + total + " passed");
    if (!failures.isEmpty()) {
      System.out.println("FAILURES:");
      for (String fl : failures) {
        System.out.println("  - " + fl);
      }
      System.exit(1);
    }
  }
}
