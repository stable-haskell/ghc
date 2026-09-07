// SPDX-License-Identifier: Apache-2.0
package ghcjvm.plant;

import ghcjvm.emit.Emit;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

/**
 * Probe: parse a block encoding and print Emit.terminates on its body.
 * Does not change Emit's logic. Reflection is the access; the method
 * stays private.
 *
 * Args: BLOCK.TXT
 */
public final class PlantTerminates {
  private PlantTerminates() {}

  public static void main(String[] args) throws Exception {
    String text = Files.readString(Path.of(args[0]));
    Method parse = Emit.class.getDeclaredMethod("parseAll", String.class);
    parse.setAccessible(true);
    List<?> models = (List<?>) parse.invoke(null, text);
    Object model = models.get(0);
    Field bodyF = model.getClass().getDeclaredField("body");
    bodyF.setAccessible(true);
    Object body = bodyF.get(model);
    Method term = Emit.class.getDeclaredMethod("terminates", List.class);
    term.setAccessible(true);
    boolean v = (Boolean) term.invoke(null, body);
    System.out.println("terminates=" + v);
  }
}
