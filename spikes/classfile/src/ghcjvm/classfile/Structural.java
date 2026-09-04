// SPDX-License-Identifier: Apache-2.0
package ghcjvm.classfile;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Mechanical scan of shipped splitter/emitter/generator source for forbidden
 * determinism holes. Matches code forms, not the words in the argument.
 */
public final class Structural {
  private static final String[] FILES = {
    "Splitter.java", "Emitter.java", "Generator.java", "Ir.java", "Limits.java"
  };

  /** Code-shaped needles: constructors, imports, method calls, literals. */
  private static final String[] FORBIDDEN = {
    "new HashMap",
    "new HashSet",
    "new IdentityHashMap",
    "new WeakHashMap",
    "new Hashtable",
    "import java.util.HashMap",
    "import java.util.HashSet",
    "import java.util.IdentityHashMap",
    "System.identityHashCode",
    "System.currentTimeMillis",
    "System.nanoTime",
    "UUID.",
    "getAbsolutePath(",
    "\"user.dir\"",
    "System.getenv("
  };

  private Structural() {}

  public static List<String> hits(Path srcDir) throws Exception {
    List<String> found = new ArrayList<>();
    for (int f = 0; f < FILES.length; f++) {
      Path p = srcDir.resolve(FILES[f]);
      if (!Files.isRegularFile(p)) {
        found.add("missing:" + FILES[f]);
        continue;
      }
      String text = Files.readString(p, StandardCharsets.UTF_8);
      for (int i = 0; i < FORBIDDEN.length; i++) {
        String needle = FORBIDDEN[i];
        if (text.contains(needle)) {
          found.add(FILES[f] + ":" + needle);
        }
      }
    }
    return found;
  }
}
