// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.Map;

/** Inherited and explicit child environments in the native spawn path. */
public final class SpawnEnvironment60Check {
  private SpawnEnvironment60Check() {}

  private static void check(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  private static void change(String text, boolean remove) {
    byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
    try (NativeSegment buf = new NativeSegment(bytes.length + 1L)) {
      for (int i = 0; i < bytes.length; i++) {
        buf.setByte(i, bytes[i]);
      }
      buf.setByte(bytes.length, (byte) 0);
      check((remove ? EnvOps.unsetenv(buf.addr(0)) : EnvOps.putenv(buf.addr(0))) == 0,
          "guest environment update failed");
    }
  }

  private static void run(String script, Map<String,String> env, String label) {
    long handle = DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/sh", "-c", script},
        null, env);
    check(handle > 0, label + " spawn failed");
    int code = DirectoryAndProcessOps.waitForProcess(handle);
    check(code == 0, label + " child returned " + code);
  }

  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    // The Linux-9 process wait test failed with 127 because /bin/sh
    // could not find sleep on the inherited Nix PATH.
    run("sleep 1", null, "inherited PATH");
    change("GHCJVM_SPAWN_TEST=value with spaces", false);
    try {
      run("test \"$GHCJVM_SPAWN_TEST\" = 'value with spaces'", null, "guest overlay");
      run("test \"$GHCJVM_SPAWN_TEST\" = explicit", Map.of("GHCJVM_SPAWN_TEST", "explicit"),
          "replacement");
      run("test -z \"$GHCJVM_SPAWN_TEST\"", Map.of(), "empty replacement");
      check(DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/sh", "-c", "exit 0"},
          null, Map.of("bad=key", "value")) == DirectoryAndProcessOps.INVALID_HANDLE
          && DeviceErrno.get() == DeviceErrno.EINVAL, "malformed entry was not refused");
    } finally {
      change("GHCJVM_SPAWN_TEST", true);
    }
    run("test -z \"$GHCJVM_SPAWN_TEST\"", null, "removed guest variable");
    System.out.println("SpawnEnvironment60Check: ok");
  }
}
