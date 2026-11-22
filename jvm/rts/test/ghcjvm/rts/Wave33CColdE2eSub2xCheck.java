// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.SimpleFileVisitor;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.List;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * Wave 33C cold-e2e sub-2x structural check: packaged bind selection, lazy
 * jar probe parity, the RTS warmup turn, and a fresh condy apply turn.
 *
 * <p>Legs: (1) {@code JarMain.selectBindJar} path selection (equal paths
 * {@code ->} appJar; appHasIndex true {@code ->} appJar; false + distinct
 * {@code ->} selfJar), plus the side-effect-free predicates behind it
 * ({@code ENTRY_RESOURCE} identity, {@code LazyJar.scan} +
 * {@code contains(INDEX_ENTRY)} on an index-free jar); (2) {@code
 * Main.LazyJar} probe parity: a temp jar
 * without the native index scans with {@code contains(INDEX_ENTRY) ==
 * false}, a temp jar with an empty {@code META-INF/ghcjvm/native.json}
 * scans with contains true and fetches zero bytes, and a closed view
 * refuses fetch; (3) {@code AotWarmupMain.trainRts() == 1};
 * (4) a fresh condy apply turn: a local DONE-returning
 * {@link Code} with an arity-0 FUNCTION {@link Info} through
 * {@link Apply#applyVoid} on a fresh Stop-framed fiber returns
 * {@code CONTINUE}, then {@link Dispatcher#run} returns {@code DONE}.
 *
 * <p>No timing assertions, no network, temp dirs only. Reflection guards
 * keep the select/train legs loud (not silently green) if the production
 * API shape ever regresses.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave33CColdE2eSub2xCheck}. Exits nonzero on any failure.
 */
public final class Wave33CColdE2eSub2xCheck {
  private Wave33CColdE2eSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Path scratch;

  public static void main(String[] args) throws Exception {
    scratch = Files.createTempDirectory("wave33c-cold-sub2x-");
    try {
      selectBindLeg();
      lazyJarParityLeg();
      trainRtsLeg();
      postTrainCondyTurn();
    } finally {
      ApplyBootstrap.resetRetargetsForTests();
      CafBootstrap.resetForTest();
      deleteTree(scratch);
    }
    System.out.println(
        "Wave33CColdE2eSub2xCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  // ---- leg 1: packaged bind selection ----

  private static void selectBindLeg() throws Exception {
    check("select/entry-resource",
        "META-INF/ghcjvm/entry.json".equals(JarMain.ENTRY_RESOURCE),
        "ENTRY_RESOURCE=" + JarMain.ENTRY_RESOURCE);
    Path bare = scratch.resolve("bare.jar");
    zipJar(bare, false);
    Main.LazyJar bareView = Main.LazyJar.scan(bare.toString());
    try {
      check("select/index-absent", !bareView.contains(NativeAssets.INDEX_ENTRY),
          "index-free jar reported an index");
    } finally {
      bareView.close();
    }
    Method select;
    try {
      select = JarMain.class.getDeclaredMethod(
          "selectBindJar", Path.class, Path.class, boolean.class);
    } catch (NoSuchMethodException e) {
      check("select/selectBindJar-present", false,
          "absent (production API regressed)");
      return;
    }
    check("select/selectBindJar-present",
        Modifier.isStatic(select.getModifiers()) && select.getReturnType() == Path.class,
        "unexpected shape: " + select);
    select.setAccessible(true);
    Path selfJar = Files.createTempFile(scratch, "self", ".jar");
    Path appJar = Files.createTempFile(scratch, "app", ".jar");
    check("select/equal-paths-appJar",
        selfJar.equals(select.invoke(null, selfJar, selfJar, false)),
        "equal paths did not select the app jar");
    check("select/hasIndex-appJar",
        appJar.equals(select.invoke(null, selfJar, appJar, true)),
        "appHasIndex=true did not select the app jar");
    check("select/noIndex-distinct-selfJar",
        selfJar.equals(select.invoke(null, selfJar, appJar, false)),
        "appHasIndex=false with distinct jars did not select the self jar");
  }

  // ---- leg 2: LazyJar probe parity ----

  private static void lazyJarParityLeg() throws Exception {
    Path bare = scratch.resolve("probe-bare.jar");
    zipJar(bare, false);
    Main.LazyJar lazy = Main.LazyJar.scan(bare.toString());
    try {
      check("lazy/bare-no-index", !lazy.contains(NativeAssets.INDEX_ENTRY),
          "index-free jar claims " + NativeAssets.INDEX_ENTRY);
    } finally {
      lazy.close();
    }
    Path indexed = scratch.resolve("probe-indexed.jar");
    zipJar(indexed, true);
    Main.LazyJar lazy2 = Main.LazyJar.scan(indexed.toString());
    try {
      check("lazy/indexed-has-index", lazy2.contains(NativeAssets.INDEX_ENTRY),
          "indexed jar misses " + NativeAssets.INDEX_ENTRY);
      byte[] raw = lazy2.fetch(NativeAssets.INDEX_ENTRY);
      check("lazy/indexed-fetch-empty", raw != null && raw.length == 0,
          "empty index fetched " + (raw == null ? "null" : raw.length + " bytes"));
    } finally {
      lazy2.close();
    }
    boolean refused = false;
    try {
      lazy2.fetch(NativeAssets.INDEX_ENTRY);
    } catch (IOException expected) {
      refused = true;
    }
    check("lazy/closed-refuses", refused, "closed view still fetched");
    Files.deleteIfExists(bare);
    Files.deleteIfExists(indexed);
  }

  private static void zipJar(Path jar, boolean withIndex) throws IOException {
    try (JarOutputStream out = new JarOutputStream(Files.newOutputStream(jar))) {
      JarEntry dummy = new JarEntry("dummy.txt");
      out.putNextEntry(dummy);
      out.write(new byte[] {'o', 'k'});
      out.closeEntry();
      if (withIndex) {
        JarEntry index = new JarEntry(NativeAssets.INDEX_ENTRY);
        out.putNextEntry(index);
        out.closeEntry();
      }
    }
  }

  // ---- leg 3: full RTS warmup turn ----

  private static void trainRtsLeg() throws Exception {
    int turns = AotWarmupMain.trainRts();
    check("warmup/trainRts-one", turns == 1, "trainRts()=" + turns);
  }

  // ---- leg 4: fresh condy apply turn ----

  /** Local DONE-returning code for the post-train apply turn. */
  private static final class DoneCode extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void postTrainCondyTurn() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.remove(f);
      }
      f.yieldToScheduler = false;
      DoneCode code = new DoneCode();
      Info fn = Info.blockWithFormal(
          code, 0, Abi.FUNCTION, "Wave33Sub2.done", 0, 0, 0, 0, 0);
      code.self = fn;
      int st = Apply.applyVoid(f, fn);
      check("condy/applyVoid-continue", st == Abi.CONTINUE, "st=" + st);
      if (st != Abi.CONTINUE) {
        return;
      }
      int end = Dispatcher.run(f);
      check("condy/dispatcher-done", end == Abi.DONE, "end=" + end);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void deleteTree(Path root) throws IOException {
    if (root == null || !Files.exists(root)) {
      return;
    }
    Files.walkFileTree(root, new SimpleFileVisitor<>() {
      @Override
      public FileVisitResult visitFile(Path file, BasicFileAttributes attrs)
          throws IOException {
        Files.deleteIfExists(file);
        return FileVisitResult.CONTINUE;
      }

      @Override
      public FileVisitResult postVisitDirectory(Path dir, IOException exc)
          throws IOException {
        Files.deleteIfExists(dir);
        return FileVisitResult.CONTINUE;
      }
    });
  }
}
