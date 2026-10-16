// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecStructHaskellBridge;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Model-backed lane qualification for the retained STRUCT corpus.
 *
 * <p>Drives the retained {@code VecStructLaneEntry} O0/O1 documents through
 * the real {@link Main#compile} and {@link Linker}, then runs selectors
 * arm-by-arm through the owned {@link VecStructHaskellBridge}, comparing each
 * observed {@code Int#} result against the independent scalar closed forms in
 * {@link VecStructLaneCheck#model} (called, never copied). This check reads
 * no oracle file and writes none: it qualifies the compile/link/bridge legs
 * while the native capture stays queued behind the heavy lease. The
 * native-diff legs ({@code VecStructLaneCheck}, {@code
 * VecStructHaskellCheck}) remain the acceptance gates once captures land.
 *
 * <p>Selector groups: {@code all} (dense 0-1847 plus the default probe 1848),
 * {@code pack} (every pack-variant lane of every shape plus the default
 * probe: the STRUCT pack arms), {@code smoke} (lane 0 of each variant per
 * shape plus the default probe). Explicit lists use {@code sel:1,2,5-9}.
 * Lane counts per shape come from the retained {@code concrete-shapes.json}
 * widths (16,8,4,2,32,16,8,4,64,32,16,8 / words / 4,2,8,4,16,8).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.VecStructLaneModelQualCheck --qual O0.jstg.json
 * O1.jstg.json [all|pack|smoke|sel:...]}.
 */
public final class VecStructLaneModelQualCheck {
  private VecStructLaneModelQualCheck() {}

  private static final int[] LANES = {16, 8, 4, 2, 32, 16, 8, 4, 64, 32, 16, 8, 16, 8, 4, 2,
      32, 16, 8, 4, 64, 32, 16, 8, 4, 2, 8, 4, 16, 8};
  private static final int VALID_ROWS = 1848;
  private static final int DEFAULT_SEL = 1848;

  private static int[] bases() {
    int[] out = new int[30];
    int acc = 0;
    for (int i = 0; i < 30; i++) {
      out[i] = acc;
      acc += 4 * LANES[i];
    }
    if (acc != VALID_ROWS) {
      throw new AssertionError("lane bases total " + acc);
    }
    return out;
  }

  private static List<Long> selectors(String group) {
    int[] bases = bases();
    List<Long> out = new ArrayList<>();
    switch (group) {
      case "all" -> {
        for (long s = 0; s <= DEFAULT_SEL; s++) {
          out.add(s);
        }
      }
      case "pack" -> {
        for (int i = 0; i < 30; i++) {
          for (int lane = 0; lane < LANES[i]; lane++) {
            out.add((long) bases[i] + 2L * LANES[i] + lane);
          }
        }
        out.add((long) DEFAULT_SEL);
      }
      case "smoke" -> {
        for (int i = 0; i < 30; i++) {
          for (int variant = 0; variant < 4; variant++) {
            out.add((long) bases[i] + (long) variant * LANES[i]);
          }
        }
        out.add((long) DEFAULT_SEL);
      }
      default -> {
        if (!group.startsWith("sel:")) {
          throw new IllegalArgumentException("unknown selector group: " + group);
        }
        for (String part : group.substring(4).split(",")) {
          if (part.contains("-")) {
            String[] ends = part.split("-", 2);
            long lo = Long.parseLong(ends[0].trim());
            long hi = Long.parseLong(ends[1].trim());
            for (long s = lo; s <= hi; s++) {
              out.add(s);
            }
          } else if (!part.isBlank()) {
            out.add(Long.parseLong(part.trim()));
          }
        }
        if (out.isEmpty()) {
          throw new IllegalArgumentException("empty selector group: " + group);
        }
      }
    }
    return List.copyOf(out);
  }

  private static void sweep(Path document, String tag, List<Long> sels) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(document));
    Info entry;
    try {
      entry = new Linker(files).link("VecStructLaneEntry", "entry", 1,
          List.of("int"), List.of("int"));
    } catch (Linker.Refused | ghcjvm.rts.Loader.Rejected | ghcjvm.rts.Json.Refused e) {
      throw new AssertionError(
          "FAIL " + tag + ": lane entry refused at link: " + e.getMessage(), e);
    }
    int verified = 0;
    try (VecStructHaskellBridge bridge = new VecStructHaskellBridge()) {
      for (long sel : sels) {
        long want = VecStructLaneCheck.model(sel);
        long actual = bridge.run(entry, sel);
        if (actual != want) {
          throw new AssertionError(tag + ": model/JVM mismatch: selector " + sel
              + " model " + want + " got " + actual);
        }
        verified++;
        System.out.println(tag + " sel " + sel + " model " + want + " jvm " + actual + " OK");
      }
    }
    if (verified != sels.size()) {
      throw new AssertionError(tag + ": verified " + verified + " != " + sels.size());
    }
    System.out.println(tag + " QUALIFIED " + verified + "/" + sels.size());
  }

  public static void main(String[] args) throws Exception {
    if ((args.length != 3 && args.length != 4) || !args[0].equals("--qual")) {
      throw new IllegalArgumentException("usage: VecStructLaneModelQualCheck "
          + "--qual O0.jstg.json O1.jstg.json [all|pack|smoke|sel:...]");
    }
    List<Long> sels = selectors(args.length == 4 ? args[3] : "all");
    String[] tags = {"O0", "O1"};
    for (int i = 0; i < 2; i++) {
      sweep(Path.of(args[1 + i]), tags[i], sels);
    }
    System.out.println("vecstruct-lane-model PASS " + sels.size() + "x2");
  }
}
