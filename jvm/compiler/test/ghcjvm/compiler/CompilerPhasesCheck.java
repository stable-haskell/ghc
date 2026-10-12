// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Json;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** Focused tracing checks against an independently loaded parent compiler. */
public final class CompilerPhasesCheck {
  private CompilerPhasesCheck() {}
  private static int checks;

  private record Result(int status, String diagnostics, List<Map<String, Object>> events, byte[] jar) {}

  public static void main(String[] args) throws Exception {
    if (args.length != 4) {
      throw new IllegalArgumentException("parent compiler jar, RTS jar, success doc, retry doc required");
    }
    Path success = Path.of(args[2]); Path retry = Path.of(args[3]);
    Path work = Files.createTempDirectory("compiler-phases-check-");
    URL[] jars = {Path.of(args[0]).toUri().toURL(), Path.of(args[1]).toUri().toURL()};
    try (URLClassLoader parent = new URLClassLoader(jars, ClassLoader.getPlatformClassLoader())) {
      Method baseline = Class.forName("ghcjvm.compiler.Main", true, parent).getDeclaredMethod("run", String[].class);
      baseline.setAccessible(true);
      Result unsupported = invoke(baseline, new String[] {"--trace-phases"}, work.resolve("unused.jar"));
      check("parent refuses new trace flag", unsupported.status == 2 && unsupported.diagnostics.contains("unknown option --trace-phases"));

      Result good = compare("success", baseline, work.resolve("success.jar"), List.of(success), 0);
      check("success covers requested phases", phases(good).containsAll(List.of("total", "compile", "read", "parse",
          "admission", "module", "binding-admission", "codegen-construct", "codegen-compile", "manifest", "entry-merge", "agree", "write-jar")));
      check("successful codegen starts attempt one", attempts(good, "codegen-compile").equals(List.of(1L)));

      Path escaped = work.resolve("quote\"slash\\line\n.jstg.json");
      Files.copy(success, escaped);
      Result escapedResult = compare("escaped identity", baseline, work.resolve("escaped.jar"), List.of(escaped), 0);
      check("JSON identity round trips escaped filename", escapedResult.events.stream().anyMatch(e ->
          e.get("phase").equals("read") && e.get("identity").equals(escaped.getFileName().toString())));

      Path malformed = work.resolve("malformed.json"); Files.writeString(malformed, "{");
      Result bad = compare("malformed", baseline, work.resolve("bad.jar"), List.of(malformed), 3);
      check("malformed parse closes without admission", phases(bad).contains("parse") && !phases(bad).contains("admission"));
      Result missing = compare("read IO failure", baseline, work.resolve("missing.jar"), List.of(work.resolve("absent.json")), 4);
      check("failed read closes without parse", phases(missing).contains("read") && !phases(missing).contains("parse"));
      Path blocked = work.resolve("blocked"); Files.writeString(blocked, "not a directory");
      Result write = compare("write IO failure", baseline, blocked.resolve("out.jar"), List.of(success), 4);
      check("failed jar write closes", phases(write).contains("write-jar"));

      Result usage = compare("usage", baseline, work.resolve("usage.jar"), List.of(), 2);
      check("traced usage contains only total", phases(usage).equals(List.of("total")));
      Result retried = compare("owned codegen retry", baseline, work.resolve("retry.jar"), List.of(retry), 0);
      check("retry constructs attempts one then two", attempts(retried, "codegen-construct").equals(List.of(1L, 2L)));
      check("retry compiles attempts one then two", attempts(retried, "codegen-compile").equals(List.of(1L, 2L)));
      check("retry manifest identifies successful attempt", attempts(retried, "manifest").equals(List.of(2L)));

      ByteArrayOutputStream captured = new ByteArrayOutputStream(); PrintStream before = System.err;
      byte[] apiJar;
      try (PrintStream sink = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
        System.setErr(sink);
        Map<String, byte[]> entries = Main.compile(List.of(success));
        Path jar = work.resolve("api.jar"); Main.writeJar(jar, entries); apiJar = Files.readAllBytes(jar);
      } finally { System.setErr(before); }
      check("existing compile/writeJar API is untraced", captured.size() == 0);
      check("existing API jar remains byte identical", Arrays.equals(good.jar, apiJar));
    }
    System.out.println("CompilerPhasesCheck: " + checks + " checks passed");
  }

  private static Result compare(String name, Method baseline, Path jar, List<Path> docs, int expected) throws Exception {
    List<String> argv = new ArrayList<>(List.of("--jar", jar.toString()));
    for (Path doc : docs) { argv.add(doc.toString()); }
    Result old = invoke(baseline, argv.toArray(String[]::new), jar);
    Result off = invoke(null, argv.toArray(String[]::new), jar);
    argv.addFirst("--trace-phases");
    Result on = invoke(null, argv.toArray(String[]::new), jar);
    check(name + " parent/off/on status unchanged", old.status == expected && off.status == expected && on.status == expected);
    check(name + " untraced emits no trace", old.events.isEmpty() && off.events.isEmpty());
    check(name + " diagnostics unchanged", old.diagnostics.equals(off.diagnostics) && old.diagnostics.equals(on.diagnostics));
    check(name + " jar bytes unchanged", Arrays.equals(old.jar, off.jar) && Arrays.equals(old.jar, on.jar));
    closure(name, on.events);
    return on;
  }

  private static Result invoke(Method baseline, String[] argv, Path jar) throws Exception {
    PrintStream before = System.err; ByteArrayOutputStream captured = new ByteArrayOutputStream(); int status;
    try (PrintStream sink = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
      System.setErr(sink);
      status = baseline == null ? Main.run(argv) : (int) baseline.invoke(null, (Object) argv);
    } finally { System.setErr(before); }
    StringBuilder diagnostic = new StringBuilder(); List<Map<String, Object>> events = new ArrayList<>();
    for (String line : captured.toString(StandardCharsets.UTF_8).lines().toList()) {
      if (line.startsWith("{") && line.contains("\"compiler_phase\":")) { events.add(traceObject(line)); }
      else { diagnostic.append(line).append('\n'); }
    }
    byte[] bytes = status == 0 ? Files.readAllBytes(jar) : new byte[0];
    return new Result(status, diagnostic.toString(), events, bytes);
  }

  /** Preserve JSON string syntax while accepting 64-bit numeric diagnostics. */
  private static Map<String, Object> traceObject(String line) throws Json.Refused {
    StringBuilder normalized = new StringBuilder(); boolean quoted = false; boolean escaped = false;
    for (int i = 0; i < line.length(); i++) {
      char c = line.charAt(i);
      if (!quoted && c >= '0' && c <= '9') {
        int end = i + 1;
        while (end < line.length() && Character.isDigit(line.charAt(end))) { end++; }
        String number = line.substring(i, end);
        if (!number.matches("0|[1-9][0-9]*")) { throw new AssertionError("invalid JSON integer"); }
        Long.parseLong(number);
        normalized.append('"').append(number).append('"'); i = end - 1; continue;
      }
      normalized.append(c);
      if (quoted && escaped) { escaped = false; }
      else if (quoted && c == '\\') { escaped = true; }
      else if (c == '"') { quoted = !quoted; }
    }
    return Json.obj(Json.parse(normalized.toString().getBytes(StandardCharsets.UTF_8)), "trace event");
  }

  private static long number(Map<String, Object> event, String key) {
    return Long.parseLong((String) event.get(key));
  }

  private static void closure(String name, List<Map<String, Object>> events) {
    ArrayDeque<String> active = new ArrayDeque<>(); Map<String, Integer> total = new HashMap<>();
    long previous = -1; boolean valid = true;
    for (Map<String, Object> event : events) {
      String key = event.get("phase") + "|" + event.get("identity") + "|" + event.get("attempt");
      long elapsed = number(event, "elapsed_ns");
      valid &= elapsed >= previous && number(event, "duration_ns") >= 0;
      valid &= event.get("duration_kind").equals("inclusive_nonadditive");
      valid &= number(event, "heap_used_bytes") >= 0
          && number(event, "heap_committed_bytes") > 0
          && number(event, "heap_max_bytes") == Runtime.getRuntime().maxMemory();
      previous = elapsed;
      if (event.get("compiler_phase").equals("begin")) { active.push(key); }
      else {
        valid &= event.get("compiler_phase").equals("end") && !active.isEmpty() && active.pop().equals(key);
      }
      if (event.get("phase").equals("total")) { total.merge((String) event.get("compiler_phase"), 1, Integer::sum); }
    }
    check(name + " complete nested trace and heap snapshots", valid && active.isEmpty()
        && total.equals(Map.of("begin", 1, "end", 1)));
  }

  private static List<String> phases(Result result) {
    return result.events.stream().filter(e -> e.get("compiler_phase").equals("begin"))
        .map(e -> (String) e.get("phase")).toList();
  }
  private static List<Long> attempts(Result result, String phase) {
    return result.events.stream().filter(e -> e.get("compiler_phase").equals("begin") && e.get("phase").equals(phase))
        .map(e -> number(e, "attempt")).toList();
  }
  private static void check(String name, boolean ok) {
    if (!ok) { throw new AssertionError(name); }
    checks++; System.out.println("PASS " + name);
  }
}
