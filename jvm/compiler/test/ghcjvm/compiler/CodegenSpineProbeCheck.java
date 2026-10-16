// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.StringItem;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Failing-first discrimination probe for codegen-compile {@link
 * StackOverflowError} on deep strict single-alt Case/Op spines (Goal 0024
 * STRUCT-CODEGEN-SEAM-ADOPTED).
 *
 * <p>Drives the real program path exactly as {@code Main.compileProgram} /
 * {@code Main.compileModule} do: every argument document is read into ONE
 * program map (preserving actual cross-module admission/call metadata),
 * admitted once via {@code Admission.forFrozenProgram}, then each document
 * is verdicted, constructed, and compiled in argument order. Like
 * production, the run stops at the first overflow; each overflow prints the
 * throwing phase and document, the top frames, a frame histogram, and a
 * one-line verdict attributing the lead frame set: {@code SPINE}
 * (expr/deliver/bindAndDispatch), {@code CONT-CHAIN}
 * (freeCont/freeExpr), {@code SCAN} (LocalFunctions), or {@code OTHER}.
 * Attribution runs iteratively after the catch, so reporting itself cannot
 * re-overflow.
 *
 * <p>Exit 0 when every document compiles clean, 1 when any overflows (the
 * current VecStructSlice RED state), 2 on usage/IO errors. Run with the
 * DEFAULT JVM stack: pass no {@code -Xss}, matching production. Intended
 * invocation order: the retained VecStructEntry doc (control, must
 * compile) then the retained VecStructSlice doc (RED until the
 * iterative-scheduling fix, green after). No thresholds are touched.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.compiler.CodegenSpineProbeCheck ENTRY.jstg.json SLICE.jstg.json}.
 */
public final class CodegenSpineProbeCheck {
  private CodegenSpineProbeCheck() {}

  public static void main(String[] args) {
    if (args.length == 0) {
      System.err.println("usage: CodegenSpineProbeCheck DOC.jstg.json...");
      System.exit(2);
    }
    try {
      Map<String, Doc> program = new LinkedHashMap<>();
      List<Doc> docs = new ArrayList<>();
      try {
        for (String arg : args) {
          byte[] bytes = Files.readAllBytes(Path.of(arg));
          Doc d = Reader.read(bytes);
          if (program.put(d.module(), d) != null) {
            System.err.println("probe: module " + d.module() + " given twice");
            System.exit(2);
          }
          docs.add(d);
        }
      } catch (StackOverflowError e) {
        System.out.println("OVERFLOW phase=read");
        attribute(e);
        System.exit(1);
        throw e;
      }
      Admission admission;
      try {
        admission = Admission.forFrozenProgram(program);
      } catch (StackOverflowError e) {
        System.out.println("OVERFLOW phase=admission");
        attribute(e);
        System.exit(1);
        throw e;
      }
      boolean failed = false;
      for (Doc d : docs) {
        if (!compileDoc(admission, d)) {
          failed = true;
          break;
        }
      }
      if (failed) {
        System.exit(1);
      }
      System.out.println("spine-probe: all documents compiled clean");
    } catch (Exception e) {
      System.err.println("probe setup failure: " + e);
      System.exit(2);
    }
  }

  private static boolean compileDoc(Admission admission, Doc d) throws Exception {
    Map<String, Verdict> verdicts = new HashMap<>();
    String phase = "binding-admission";
    try {
      for (Item item : d.bindings()) {
        switch (item) {
          case BindGroup g -> {
            for (Bind b : g.binds()) {
              Verdict v = admission.admitBind(d, b);
              verdicts.put(v.id().key(), v);
            }
          }
          case StringItem s -> {
            Verdict v = admission.admit(d, s);
            verdicts.put(v.id().key(), v);
          }
        }
      }
      phase = "codegen-construct";
      Codegen cg = new Codegen(admission, d, verdicts);
      phase = "codegen-compile";
      byte[] cls = cg.compile();
      System.out.println("ok " + d.module() + ": compiled " + cls.length + " bytes");
      return true;
    } catch (StackOverflowError e) {
      System.out.println("OVERFLOW " + d.module() + " phase=" + phase);
      attribute(e);
      return false;
    }
  }

  private static void attribute(StackOverflowError e) {
    StackTraceElement[] trace = e.getStackTrace();
    System.out.println("  frames=" + trace.length);
    int show = Math.min(trace.length, 30);
    for (int i = 0; i < show; i++) {
      StackTraceElement f = trace[i];
      System.out.println("  at " + shortName(f));
    }
    Map<String, Integer> counts = new HashMap<>();
    for (StackTraceElement f : trace) {
      String key = shortName(f);
      counts.put(key, counts.getOrDefault(key, 0) + 1);
    }
    List<Map.Entry<String, Integer>> ranked = new ArrayList<>(counts.entrySet());
    ranked.sort((a, b) -> Integer.compare(b.getValue(), a.getValue()));
    int top = Math.min(ranked.size(), 12);
    for (int i = 0; i < top; i++) {
      System.out.println("  hist " + ranked.get(i).getValue() + " " + ranked.get(i).getKey());
    }
    String lead = ranked.isEmpty() ? "(empty)" : ranked.get(0).getKey();
    String verdict;
    if (lead.contains(".expr") || lead.contains(".deliver") || lead.contains("bindAndDispatch")) {
      verdict = "SPINE";
    } else if (lead.contains("freeCont") || lead.contains("freeExpr") || lead.contains("FreeExpr")) {
      verdict = "CONT-CHAIN";
    } else if (lead.contains("Scan.") || lead.contains("LocalFunctions")) {
      verdict = "SCAN";
    } else {
      verdict = "OTHER";
    }
    System.out.println("  verdict=" + verdict + " lead=" + lead);
  }

  private static String shortName(StackTraceElement f) {
    String cls = f.getClassName();
    int dot = cls.lastIndexOf('.');
    return (dot < 0 ? cls : cls.substring(dot + 1)) + "." + f.getMethodName();
  }
}
