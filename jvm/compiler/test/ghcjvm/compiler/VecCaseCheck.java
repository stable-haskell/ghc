// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeSet;

/**
 * F-VEC-REF-001 case-dispatch discriminators: prim/alg case over a vector
 * scrutinee refuses per binding in every shape Admission can know (direct
 * primop result, VEC-typed local or callee, VEC case binder, tick/let/case
 * wrappers); poly/multi over vectors and scalar prim dispatch stay
 * admitted. Fixtures live under {@code tests/primops/fixtures/vec-case}
 * (outside the s2b fixture scan); file names pin the verdict.
 */
public final class VecCaseCheck {
  static int passed;
  static int failed;

  static void check(String name, boolean cond, String detail) {
    if (cond) {
      passed++;
    } else {
      failed++;
      System.out.println("FAIL " + name + (detail == null ? "" : ": " + detail));
    }
  }

  public static void main(String[] args) throws Exception {
    Path dir = Path.of(args.length > 0 ? args[0] : "tests/primops/fixtures/vec-case");
    List<String> names = new ArrayList<>(new TreeSet<>(Files.list(dir)
        .filter(p -> p.getFileName().toString().endsWith(".jstg.json"))
        .map(p -> p.getFileName().toString())
        .toList()));
    check("count", names.size() == 19, "found " + names.size());
    for (String name : names) {
      Jstg.Doc doc;
      try {
        doc = Reader.read(Files.readAllBytes(dir.resolve(name)));
      } catch (ghcjvm.rts.Json.Refused refused) {
        check(name, false, "READ refused: " + refused.getMessage());
        continue;
      }
      Admission admission = new Admission(Map.of(doc.module(), doc));
      Map<String, String> verdicts = new java.util.LinkedHashMap<>();
      for (Jstg.Item item : doc.bindings()) {
        if (item instanceof Jstg.BindGroup group) {
          for (Jstg.Bind bind : group.binds()) {
            Admission.Verdict verdict = admission.admitBind(doc, bind);
            verdicts.put(bind.binder().id().name(), verdict.refusal());
          }
        }
      }
      // Verdicts are asserted per exact binding: an unrelated bind must
      // never satisfy a case that targets another (no aggregate pass).
      if (name.contains("Callee")) {
        check(name + ":mkVec-admits",
            verdicts.containsKey("mkVec") && verdicts.get("mkVec") == null,
            "verdicts=" + verdicts);
      }
      String vc = verdicts.get("vc");
      if (name.contains("Tick")) {
        // Ticks are unsupported today, so the tick-wrapped vector case
        // refuses at the ticks gate before the VEC guard. The TickE
        // recursion in knownVecScrutinee is forward defense: if ticks
        // ever wire, this leg flips to the vector diagnostic and must
        // be re-pinned there (fail-loud, not silent).
        boolean hit = vc != null && vc.contains("tick prof");
        check(name, hit, "verdicts=" + verdicts);
        if (hit) {
          System.out.println("ok " + name);
        }
      } else if (name.startsWith("VcRefuse")) {
        boolean hit = vc != null && vc.contains("alternatives over a vector scrutinee");
        check(name, hit, "verdicts=" + verdicts);
        if (hit) {
          System.out.println("ok " + name);
        }
      } else if (name.startsWith("VcAdmit")) {
        boolean clean = verdicts.values().stream().allMatch(v -> v == null);
        check(name, clean, "verdicts=" + verdicts);
        if (clean) {
          System.out.println("ok " + name);
        }
      } else {
        check(name, false, "name pins no verdict");
      }
    }
    System.out.println("VecCaseCheck: " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      System.exit(1);
    }
  }
}
