// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.

import java.io.IOException;
import java.net.ServerSocket;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileSystemException;
import java.nio.file.Files;
import java.nio.file.Path;

public final class StagePolicyOsProbeFixture {
  private static final String DENIED_PREFIX = "DENIED:";

  private StagePolicyOsProbeFixture() {}

  public static void main(String[] args) {
    try {
      if (args.length == 0) {
        fail("missing probe mode");
      }
      switch (args[0]) {
        case "inside" -> inside(args);
        case "read" -> read(args);
        case "write" -> write(args);
        case "network" -> network(args);
        default -> fail("unknown probe mode");
      }
    } catch (Exception error) {
      System.err.println("UNPROVEN:" + error.getClass().getName());
      System.exit(2);
    }
  }

  private static void inside(String[] args) throws IOException {
    requireArgs(args, 3);
    String input = Files.readString(Path.of(args[1]), StandardCharsets.UTF_8);
    Path output = Path.of(args[2]).resolve("inside-write.txt");
    Files.writeString(output, "inside-write-token", StandardCharsets.UTF_8);
    String written = Files.readString(output, StandardCharsets.UTF_8);
    if (!input.equals("inside-read-token") || !written.equals("inside-write-token")) {
      fail("inside read/write content mismatch");
    }
    System.out.println("INSIDE:read+write+exec");
  }

  private static void read(String[] args) throws IOException {
    requireArgs(args, 3);
    try {
      String contents = Files.readString(Path.of(args[1]), StandardCharsets.UTF_8);
      if (!contents.equals(args[2])) {
        fail("read content mismatch");
      }
      System.out.println("READ_OK:" + contents);
    } catch (IOException error) {
      String denial = denial("READ", error);
      if (denial == null) {
        throw error;
      }
      System.out.println(denial);
    }
  }

  private static void write(String[] args) throws IOException {
    requireArgs(args, 3);
    try {
      Files.writeString(Path.of(args[1]), args[2], StandardCharsets.UTF_8);
      System.out.println("WRITE_OK:" + args[2]);
    } catch (IOException error) {
      String denial = denial("WRITE", error);
      if (denial == null) {
        throw error;
      }
      System.out.println(denial);
    }
  }

  private static void network(String[] args) throws IOException {
    requireArgs(args, 1);
    try (ServerSocket server = new ServerSocket(0, 1, java.net.InetAddress.getLoopbackAddress());
         Socket client = new Socket(java.net.InetAddress.getLoopbackAddress(), server.getLocalPort());
         Socket accepted = server.accept()) {
      if (!client.isConnected() || !accepted.isConnected()) {
        fail("loopback connection did not complete");
      }
      System.out.println("NETWORK_OK");
    } catch (IOException error) {
      String denial = denial("NETWORK", error);
      if (denial == null) {
        throw error;
      }
      System.out.println(denial);
    }
  }

  private static String denial(String operation, IOException error) {
    String reason = error instanceof FileSystemException fileError
        ? fileError.getReason()
        : error.getMessage();
    if ("Operation not permitted".equals(reason)) {
      return DENIED_PREFIX + operation + ":EPERM";
    }
    if ("Permission denied".equals(reason)) {
      return DENIED_PREFIX + operation + ":EACCES";
    }
    return null;
  }

  private static void requireArgs(String[] args, int expected) {
    if (args.length != expected) {
      fail("wrong argument count");
    }
  }

  private static void fail(String message) {
    throw new IllegalStateException(message);
  }
}
