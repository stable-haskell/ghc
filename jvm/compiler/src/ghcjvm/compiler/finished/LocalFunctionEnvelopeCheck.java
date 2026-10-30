// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

/** Exercise the production envelope collector and Loader on a native local-function module. */
public final class LocalFunctionEnvelopeCheck {
  private LocalFunctionEnvelopeCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length != 1) throw new IllegalArgumentException("usage: LocalFunctionEnvelopeCheck ENVELOPE.json");
    byte[] source = Files.readAllBytes(Path.of(args[0]));
    Map<String, Object> envelope = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(new String(source, StandardCharsets.UTF_8)), "envelope");
    List<Object> functions = ModuleEnvelopeMain.EnvelopeJson.arr(
        envelope.get("local_function_infos"), "local_function_infos");
    List<Object> methods = ModuleEnvelopeMain.EnvelopeJson.arr(envelope.get("methods"), "methods");
    if (functions.isEmpty()) throw new AssertionError("input does not exercise local functions");
    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(source);
    if (!entries.containsKey(ModuleEnvelopeMain.ENTRY_RESOURCE)) {
      throw new AssertionError("native executable entry metadata is missing");
    }
    Map<String, byte[]> classes = new TreeMap<>();
    for (Map.Entry<String, byte[]> entry : entries.entrySet()) {
      if (entry.getKey().endsWith(".class")) {
        String name = entry.getKey().substring(0, entry.getKey().length() - 6);
        classes.put(name, entry.getValue());
      }
    }
    if (classes.isEmpty()) throw new AssertionError("collector emitted no class");
    Loader loader = new Loader(classes);
    for (String name : classes.keySet()) loader.load(name, name);
    System.out.println("PASS native local-function envelope: " + methods.size() + " methods, "
        + functions.size() + " local functions; production collector and Loader accepted "
        + classes.size() + " classes (no Haskell execution claim)");
  }
}
