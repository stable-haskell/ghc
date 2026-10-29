// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.io.PrintStream;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/** Focused production-loader gate and prepublication regressions for assembly. */
public final class AssembleExecutableLoaderCheck {
  private static final String MODULE = "hs/main/Main";
  private static final ClassDesc CODE = ClassDesc.ofInternalName("ghcjvm/rts/Code");

  private AssembleExecutableLoaderCheck() {}

  public static void main(String[] args) throws Exception {
    Path root = Files.createTempDirectory("assemble-loader-check");
    try {
      Path rts = root.resolve("rts");
      Path program = root.resolve("program.jar");
      Files.createDirectories(rts.resolve("ghcjvm/rts"));
      try (InputStream code = Code.class.getResourceAsStream("/ghcjvm/rts/Code.class")) {
        if (code == null) {
          throw new AssertionError("runtime Code.class is absent from the check classpath");
        }
        Files.write(rts.resolve("ghcjvm/rts/Code.class"), code.readAllBytes());
      }

      Path accepted = root.resolve("accepted.jar");
      writeProgram(program, generated(MODULE, "Lghcjvm/rts/CaptureFrame;", false), Map.of());
      Result good = assemble(program, rts, accepted);
      require(good.status() == 0, "valid capture reference must assemble: " + good.stderr());
      require(Files.isRegularFile(accepted), "successful assembly must publish the JAR");
      try (ZipFile zip = new ZipFile(accepted.toFile())) {
        require(zip.getEntry(MODULE + ".class") != null, "assembled JAR must include the module class");
        require(zip.getEntry("ghcjvm/rts/Code.class") != null, "RTS Code class must be packaged");
        require(zip.getEntry(JarAsm.MANIFEST_PATH) != null, "assembled JAR must include its manifest");
      }
      byte[] acceptedBytes = Files.readAllBytes(accepted);

      Path nestedStage = root.resolve("nested-stage");
      Files.createDirectories(nestedStage.resolve("hs/main/Main"));
      Files.write(nestedStage.resolve("hs/main/Main/Sub.class"),
          generated("hs/main/Main/Sub", null, false));
      Files.write(nestedStage.resolve("hs/main/Main/Sub.link.json"), ghcjvm.rts.Json.render(Map.of(
          "class", "hs/main/Main/Sub", "format", "ghc-jvm-link", "module", "Main.Sub",
          "rts_abi", Abi.RTS_ABI, "unit", "main", "version", 2))
          .getBytes(java.nio.charset.StandardCharsets.UTF_8));
      AssembleExecutable.validateGeneratedClasses(nestedStage);

      Path validShard = root.resolve("valid-shard.jar");
      writeProgram(program, generated(MODULE, null, false),
          Map.of(MODULE + "$Shard", generated(MODULE + "$Shard", null, false)));
      Result acceptedShard = assemble(program, rts, validShard);
      require(acceptedShard.status() == 0, "valid generated shard must assemble: " + acceptedShard.stderr());
      try (ZipFile zip = new ZipFile(validShard.toFile())) {
        require(zip.getEntry(MODULE + "$Shard.class") != null, "assembled JAR must include valid shard");
      }

      Path freshArrays = root.resolve("fresh-arrays.jar");
      writeProgram(program, generated(MODULE, "Ljava/util/Arrays;", false), Map.of());
      Result arrays = assemble(program, rts, freshArrays);
      require(arrays.status() == 1, "java/util/Arrays reference must refuse assembly");
      require(arrays.stderr().contains("java/util/Arrays"), "Arrays refusal must name the forbidden class");
      require(!Files.exists(freshArrays), "failed fresh assembly must not publish a JAR");

      Path freshClinit = root.resolve("fresh-clinit.jar");
      writeProgram(program, generated(MODULE, null, true), Map.of());
      Result clinit = assemble(program, rts, freshClinit);
      require(clinit.status() == 1, "generated <clinit> must refuse assembly");
      require(clinit.stderr().contains("<clinit>"), "initializer refusal must name <clinit>");
      require(!Files.exists(freshClinit), "failed initializer assembly must not publish a JAR");

      Path freshForeign = root.resolve("fresh-foreign.jar");
      writeProgram(program, generated(MODULE, "Lhs/other/Foreign;", false), Map.of());
      Result foreign = assemble(program, rts, freshForeign);
      require(foreign.status() == 1, "foreign module reference must refuse assembly");
      require(foreign.stderr().contains("hs/other/Foreign"), "foreign-prefix refusal must name its class");
      require(!Files.exists(freshForeign), "failed foreign-prefix assembly must not publish a JAR");

      Path freshShard = root.resolve("fresh-shard.jar");
      writeProgram(program, generated(MODULE, null, false),
          Map.of(MODULE + "$Shard", generated(MODULE + "$Shard", "Ljava/util/Arrays;", false)));
      Result shard = assemble(program, rts, freshShard);
      require(shard.status() == 1, "invalid generated shard must refuse assembly");
      require(shard.stderr().contains(MODULE + "$Shard"), "shard refusal must identify the shard");
      require(!Files.exists(freshShard), "failed shard assembly must not publish a JAR");

      String[][] invalidIdentities = {
        {"../escape", "Main", "hs/../escape/Main"},
        {"main", "Main/../../outside", "hs/main/Main/../../outside"},
        {"main", "Main", "/tmp/escape"},
        {"main", "Main", "hs//main/Main"},
        {"main", "Main", "hs/main//Main"}
      };
      for (int i = 0; i < invalidIdentities.length; i++) {
        String[] identity = invalidIdentities[i];
        Path invalid = root.resolve("invalid-identity-" + i + ".jar");
        writeProgram(program, generated(MODULE, null, false), Map.of(),
            identity[0], identity[1], identity[2]);
        Result refused = assemble(program, rts, invalid);
        require(refused.status() == 1, "invalid identity must refuse assembly: " + identity[2]);
        require(!Files.exists(invalid), "invalid identity must not publish a JAR: " + identity[2]);
      }

      writeProgram(program, generated(MODULE, "Ljava/util/Arrays;", false), Map.of());
      Result rebuild = assemble(program, rts, accepted);
      require(rebuild.status() == 1, "invalid rebuild must fail");
      require(rebuild.stderr().contains("java/util/Arrays"), "rebuild must retain the loader diagnostic");
      require(java.util.Arrays.equals(acceptedBytes, Files.readAllBytes(accepted)),
          "failed rebuild must preserve the previous executable byte-for-byte");
      System.out.println("AssembleExecutableLoaderCheck PASS");
    } finally {
      deleteTree(root);
    }
  }

  private static byte[] generated(String internalName, String fieldDescriptor, boolean clinit) {
    return ClassFile.of().build(ClassDesc.ofInternalName(internalName), builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER);
      builder.withSuperclass(CODE);
      if (fieldDescriptor != null) {
        ClassDesc referenced = ClassDesc.ofDescriptor(fieldDescriptor);
        builder.withMethod("probe", MethodTypeDesc.ofDescriptor("()V"),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, method -> method.withCode(code -> {
              if (referenced.equals(ClassDesc.of("java.util.Arrays"))) {
                code.aconst_null();
                code.invokestatic(referenced, "toString", MethodTypeDesc.of(
                    ClassDesc.of("java.lang.String"), ClassDesc.ofDescriptor("[I")));
                code.pop();
              } else {
                code.invokestatic(referenced, "probe", MethodTypeDesc.ofDescriptor("()V"));
              }
              code.return_();
            }));
      }
      if (clinit) {
        builder.withMethod("<clinit>", MethodTypeDesc.ofDescriptor("()V"), ClassFile.ACC_STATIC,
            method -> method.withCode(code -> code.return_()));
      }
    });
  }

  private static void writeProgram(Path program, byte[] mainClass, Map<String, byte[]> shards)
      throws Exception {
    writeProgram(program, mainClass, shards, "main", "Main", MODULE);
  }

  private static void writeProgram(Path program, byte[] mainClass, Map<String, byte[]> shards,
      String unit, String module, String className) throws Exception {
    try (ZipOutputStream zip = new ZipOutputStream(Files.newOutputStream(program))) {
      put(zip, MODULE + ".class", mainClass);
      for (Map.Entry<String, byte[]> shard : shards.entrySet()) {
        put(zip, shard.getKey() + ".class", shard.getValue());
      }
      put(zip, MODULE + ".link.json", ghcjvm.rts.Json.render(Map.of(
          "class", className,
          "format", "ghc-jvm-link",
          "module", module,
          "rts_abi", Abi.RTS_ABI,
          "unit", unit,
          "version", 2)).getBytes(java.nio.charset.StandardCharsets.UTF_8));
      put(zip, EntryRecord.ENTRY_PATH, EntryRecord.forMain("Main", true).toJsonBytes());
    }
  }

  private static void put(ZipOutputStream zip, String name, byte[] bytes) throws Exception {
    zip.putNextEntry(new ZipEntry(name));
    zip.write(bytes);
    zip.closeEntry();
  }

  private static Result assemble(Path program, Path rts, Path output) {
    PrintStream originalOut = System.out;
    PrintStream originalErr = System.err;
    ByteArrayOutputStream stdout = new ByteArrayOutputStream();
    ByteArrayOutputStream stderr = new ByteArrayOutputStream();
    try (PrintStream capturedOut = new PrintStream(stdout);
        PrintStream capturedErr = new PrintStream(stderr)) {
      System.setOut(capturedOut);
      System.setErr(capturedErr);
      int status = AssembleExecutable.run(new String[] {
        "--program", program.toString(), "--rts", rts.toString(), "--out", output.toString()
      });
      return new Result(status, stdout.toString(java.nio.charset.StandardCharsets.UTF_8),
          stderr.toString(java.nio.charset.StandardCharsets.UTF_8));
    } finally {
      System.setOut(originalOut);
      System.setErr(originalErr);
    }
  }

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError(message);
    }
  }

  private static void deleteTree(Path root) throws Exception {
    try (var paths = Files.walk(root)) {
      for (Path path : paths.sorted(java.util.Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(path);
      }
    }
  }

  private record Result(int status, String stdout, String stderr) {}
}
