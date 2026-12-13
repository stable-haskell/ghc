// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
/** forkProcess archive-consumption triad (slot linker65): the Java Linker
 * refuses a precompiled archive whose production-lowerer manifest carries
 * LM.KindRefused rows for ccall safe forkProcess (exact text and identities
 * per JvmProductionForkfix64Check / JvmProductionLower.forkProcessRefusal),
 * while independent function siblings in the same manifest pass reachability
 * and fail only at the absent-class plan stage. Refusal fires in reach()
 * before plan/instance: no class is defined and native fork is never called.
 * Malformed manifests (wrong RTS ABI, truncated JSON, a lying function row)
 * fail closed at ingestion/plan, never as a fork refusal or a silent link. */
public final class ForkLinker65Check {
  private ForkLinker65Check() {}
  private static int passed, failed;
  private interface Case { void run() throws Throwable; }
  private static final String MOD = "Forkfix64Lib";
  private static final String ENTRY = "hs/main/Forkfix64Lib.link.json";
  private static final String FORK_REFUSAL =
      "unsupported foreign call forkProcess: exact POSIX forkProcess semantics unsupported"
      + " on JVM target (pinned ccall safe static forkProcess [StablePtr, State] -> [int32]);"
      + " a JVM heap/process image cannot be forked and no stub is emitted";
  private static String id(String name) {
    return "{\"entity\":\"binding\",\"module\":\"" + MOD + "\",\"name\":\"" + name
        + "\",\"ns\":\"v\",\"unit\":\"main\"}";
  }
  // Canonical V1.1 JSON: keys code-point sorted at every object (Json
  // refuses unsorted keys), field sets exactly as LinkMetadata encodeManifest
  // / the Codegen writer emit (top: bindings,class,constructors,format,
  // imports,module,rts_abi,static_defs,statics,unit,version; function:
  // arg_reps,arity,id,kind,label,refs,result_reps; refused: id,kind,refs,
  // refusal; identity: entity,module,name,ns,unit).
  private static String manifest(String abi, boolean forkRefused) {
    String fork = forkRefused
        ? "{\"id\":" + id("forkit") + ",\"kind\":\"refused\",\"refs\":[],\"refusal\":\""
            + FORK_REFUSAL + "\"}"
        : "{\"arg_reps\":[\"addr\"],\"arity\":1,\"id\":" + id("forkit")
            + ",\"kind\":\"function\",\"label\":2,\"refs\":[],"
            + "\"result_reps\":[\"int32\"]}";
    String user = "{\"id\":" + id("userit") + ",\"kind\":\"refused\",\"refs\":[" + id("forkit")
        + "],\"refusal\":\"use of refused binding " + MOD + ".forkit: " + FORK_REFUSAL + "\"}";
    String sib = "{\"arg_reps\":[\"int\"],\"arity\":1,\"id\":" + id("sib")
        + ",\"kind\":\"function\",\"label\":0,\"refs\":[],\"result_reps\":[\"int\"]}";
    String entry = "{\"arg_reps\":[\"int\"],\"arity\":1,\"id\":" + id("entry")
        + ",\"kind\":\"function\",\"label\":1,\"refs\":[],\"result_reps\":[\"int\"]}";
    return "{\"bindings\":[" + fork + "," + user + "," + sib + "," + entry
        + "],\"class\":\"hs/main/" + MOD + "\",\"constructors\":[],"
        + "\"format\":\"ghc-jvm-link\",\"imports\":[],\"module\":\"" + MOD
        + "\",\"rts_abi\":\"" + abi
        + "\",\"static_defs\":[],\"statics\":[],\"unit\":\"main\",\"version\":3}";
  }
  private static Linker linker(String json) throws Throwable {
    Map<String, byte[]> files = new HashMap<>();
    files.put(ENTRY, json.getBytes(StandardCharsets.UTF_8));
    return new Linker(files);
  }
  private static String linkRefused(Linker lk, String name, int arity,
      List<String> args, List<String> results) throws Throwable {
    try {
      lk.link(MOD, name, arity, args, results);
    } catch (Linker.Refused r) {
      return r.getMessage();
    }
    throw new AssertionError("link of " + name + " unexpectedly succeeded");
  }
  private static String linkRejected(Linker lk, String name, int arity,
      List<String> args, List<String> results) throws Throwable {
    try {
      lk.link(MOD, name, arity, args, results);
    } catch (Loader.Rejected r) {
      return r.getMessage();
    }
    throw new AssertionError("link of " + name + " unexpectedly succeeded");
  }
  private static void regressionForkRefused() throws Throwable {
    Linker lk = linker(manifest(Abi.RTS_ABI, true));
    String direct = linkRefused(lk, "forkit", 1, List.of("addr"), List.of("int32"));
    req(direct.contains("is refused:") && direct.contains("unsupported foreign call forkProcess"),
        "direct forkProcess entry not refused: " + direct);
    String transitive = linkRefused(lk, "userit", 1, List.of("lifted"), List.of("int32"));
    req(transitive.contains("is refused:") && transitive.contains("forkProcess"),
        "transitive forkProcess user not refused: " + transitive);
  }
  private static void positiveSiblings() throws Throwable {
    for (String name : new String[] {"sib", "entry"}) {
      Linker lk = linker(manifest(Abi.RTS_ABI, true));
      String msg = linkRejected(lk, name, 1, List.of("int"), List.of("int"));
      req(msg.contains("no class hs/main/Forkfix64Lib") && !msg.contains("forkProcess"),
          "sibling " + name + " blocked by fork refusal or wrong stage: " + msg);
    }
  }
  private static void negativeMalformed() throws Throwable {
    boolean abiRefused = false;
    try {
      linker(manifest("ghc-jvm-rts-0.0-bogus", true));
    } catch (Linker.Refused r) {
      abiRefused = r.getMessage() != null && r.getMessage().contains("built for RTS ABI");
    }
    req(abiRefused, "wrong-ABI manifest not refused at ingestion");
    boolean truncatedRefused = false;
    try {
      String good = manifest(Abi.RTS_ABI, true);
      linker(good.substring(0, good.length() / 2));
    } catch (Throwable t) {
      truncatedRefused = t instanceof Json.Refused || t instanceof Linker.Refused;
    }
    req(truncatedRefused, "truncated manifest not refused at ingestion");
    Linker lying = linker(manifest(Abi.RTS_ABI, false));
    String msg = linkRejected(lying, "forkit", 1, List.of("addr"), List.of("int32"));
    req(!msg.contains("forkProcess"), "function-kind forkProcess row fork-refused: " + msg);
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  public static void main(String[] args) {
    run("regression.forkprocess-refused-at-link", ForkLinker65Check::regressionForkRefused);
    run("positive.independent-siblings-reach-plan", ForkLinker65Check::positiveSiblings);
    run("negative.malformed-manifests-fail-closed", ForkLinker65Check::negativeMalformed);
    System.out.println("linker65 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
}
