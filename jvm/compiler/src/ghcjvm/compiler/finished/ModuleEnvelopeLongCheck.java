// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/** Full envelope transport regression for signed int64 opcode literals. */
public final class ModuleEnvelopeLongCheck {
  private static int checks;

  public static void main(String[] args) throws Exception {
    if (args.length != 1) throw new IllegalArgumentException("usage: ModuleEnvelopeLongCheck actual-float-envelope.json");
    String original = Files.readString(Path.of(args[0]));
    String needle = "\"value\":4294967295";
    require(original.contains(needle), "source-produced Float envelope carries the uint32 mask");
    for (long value : new long[] {4294967295L, -1L, Long.MIN_VALUE, Long.MAX_VALUE}) {
      String text = original.replace(needle, "\"value\":" + value);
      require(!ModuleEnvelopeMain.buildEntries(text.getBytes(StandardCharsets.UTF_8)).isEmpty(),
          "complete envelope accepts exact long " + value);
      Map<String, Object> root = ModuleEnvelopeMain.EnvelopeJson.obj(
          ModuleEnvelopeMain.EnvelopeJson.parse(text), "envelope");
      var decode = ModuleEnvelopeMain.class.getDeclaredMethod("decodeMethods", Object.class, String.class, String.class);
      decode.setAccessible(true);
      @SuppressWarnings("unchecked")
      List<FinishedModuleReplay.FinishedMethod> methods = (List<FinishedModuleReplay.FinishedMethod>)
          decode.invoke(null, root.get("methods"), root.get("doc_sha256"), root.get("source_sha256"));
      require(methods.stream().flatMap(m -> m.code().stream()).anyMatch(op ->
          op instanceof FinishedModuleReplay.LdcLongOp literal && literal.value() == value),
          "decoded literal retains all 64 bits " + value);
    }
    for (String invalid : new String[] {"9223372036854775808", "-9223372036854775809", "1.5", "\"4294967295\""}) {
      refuses("invalid method long " + invalid, () -> ModuleEnvelopeMain.buildEntries(
          original.replace(needle, "\"value\":" + invalid).getBytes(StandardCharsets.UTF_8)));
    }
    String locals = "\"max_locals\":4";
    require(original.contains(locals), "actual method has the expected local bound");
    for (String invalid : new String[] {"4294967295", "-1"}) {
      refuses("method metadata range remains closed " + invalid, () -> ModuleEnvelopeMain.buildEntries(
          original.replace(locals, "\"max_locals\":" + invalid).getBytes(StandardCharsets.UTF_8)));
    }
    refuses("RTS metadata still refuses Long", () -> Json.render(4294967295L));
    refuses("RTS metadata still refuses negative Integer", () -> Json.render(-1));
    System.out.println("ModuleEnvelopeLongCheck: " + checks + " signed-long envelope/metadata controls passed");
  }

  private static void require(boolean condition, String label) {
    if (!condition) throw new AssertionError(label);
    checks++;
  }

  private static void refuses(String label, Runnable action) {
    try {
      action.run();
    } catch (IllegalArgumentException expected) {
      checks++;
      return;
    }
    throw new AssertionError(label + " unexpectedly accepted");
  }
}
