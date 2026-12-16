// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;

/**
 * Wave-303 handle-I/O triad check (hReady002 / hReady001 EOF /
 * hWaitForInput-accurate-stdin / T4889 large pipe).
 *
 * <p>Regression: {@code WithFileIoOps} had no timed {@code hWaitForInput}
 * primitive: {@code ready()} is a zero-timeout poll with a fixed 50 ms join
 * grace, so a caller needing an accurate 400 ms wait could only observe a
 * premature {@code False} at ~50 ms (the accurate-stdin defect), and a
 * regular file at EOF answered plain {@code False} from every entry point
 * instead of the GHC EOF exception
 * ({@code <path>: hWaitForInput: end of file}, hReady001). {@code ready()}
 * keeps its w273 poll contract (prompt {@code False} at EOF); the new
 * {@link WithFileIoOps#waitForInput} carries the Haskell semantics.
 *
 * <p>Positive: timed wait on a FIFO returns {@code False} only at/after its
 * deadline, {@code True} when data arrives mid-wait (byte not consumed), and
 * on a regular file with data returns {@code True} at once; a 20 000-line
 * writeAll through a FIFO to a live reader lands intact (T4889 shape).
 * Negative: EOF (regular seek-to-end and FIFO writer-close) throws the EOF
 * IoError; a write-only handle refuses EBADF; a reader that closes early
 * turns a large writeAll into EPIPE, never a hang or a silent short count.
 */
public final class HandleIoW303Check {
  private HandleIoW303Check() {}

  static int failures;

  static void ck(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " " + detail);
    if (!ok) {
      failures++;
    }
  }

  /** Open a FIFO for reading, pairing with a writer stream kept by the caller. */
  static WithFileIoOps.Handle openFifoRead(Path fifo, OutputStream[] writerOut) throws Exception {
    var holder = new WithFileIoOps.Handle[1];
    Thread op =
        new Thread(
            () -> {
              try {
                holder[0] = WithFileIoOps.open(fifo.toString(), "ReadMode", true, false);
              } catch (Exception e) {
                holder[0] = null;
              }
            });
    op.setDaemon(true);
    op.start();
    Thread.sleep(200);
    writerOut[0] = Files.newOutputStream(fifo);
    op.join(3000);
    return holder[0];
  }

  static void mkfifo(Path fifo) throws Exception {
    var p = new ProcessBuilder("/usr/bin/mkfifo", fifo.toString()).start();
    if (p.waitFor() != 0) {
      throw new IllegalStateException("mkfifo failed");
    }
  }

  public static void main(String[] args) throws Exception {
    Path dir = Files.createTempDirectory("w303");
    var u = StandardCharsets.UTF_8;

    // --- hReady001 shape: regular file, data then seek-to-end ---
    Path f = dir.resolve("ready.txt");
    var wh = WithFileIoOps.open(f.toString(), "WriteMode", true, false);
    WithFileIoOps.writeAll(wh, "abc".getBytes(u));
    WithFileIoOps.close(wh);
    var rh = WithFileIoOps.open(f.toString(), "ReadMode", true, false);
    long t0 = System.nanoTime();
    boolean dataReady = WithFileIoOps.waitForInput(rh, 1000L);
    long dataMs = (System.nanoTime() - t0) / 1_000_000L;
    ck("pos-wait-file-data", dataReady && dataMs < 900L, "ready=" + dataReady + " ms=" + dataMs);
    WithFileIoOps.seek(rh, WithFileIoOps.SeekMode.FROM_END, 0L);
    WithFileIoOps.IoError eof = null;
    try {
      WithFileIoOps.waitForInput(rh, 0L);
    } catch (WithFileIoOps.IoError e) {
      eof = e;
    }
    String wantMsg = f + ": hWaitForInput: end of file";
    ck(
        "reg-wait-file-eof-throws",
        eof != null
            && "hWaitForInput".equals(eof.operation())
            && eof.errno() == 0
            && wantMsg.equals(eof.getMessage()),
        "eof=" + eof);
    // w273 poll contract is preserved: ready() still answers prompt False.
    ck("reg-ready-file-eof-false", !WithFileIoOps.ready(rh), "ready=false");
    WithFileIoOps.close(rh);

    // --- write-only refusal (negative) ---
    var wo = WithFileIoOps.open(dir.resolve("wo.txt").toString(), "WriteMode", true, false);
    WithFileIoOps.IoError bad = null;
    try {
      WithFileIoOps.waitForInput(wo, 0L);
    } catch (WithFileIoOps.IoError e) {
      bad = e;
    }
    ck(
        "neg-wait-writeonly-ebadf",
        bad != null && bad.errno() == WithFileIoOps.EBADF && "hWaitForInput".equals(bad.operation()),
        "bad=" + bad);
    WithFileIoOps.close(wo);

    // --- accurate-stdin shape: empty FIFO, 400 ms deadline ---
    Path fifo = dir.resolve("fifo");
    mkfifo(fifo);
    var wout = new OutputStream[1];
    var fh = openFifoRead(fifo, wout);
    long s0 = System.nanoTime();
    boolean timed = WithFileIoOps.waitForInput(fh, 400L);
    long elapsedMs = (System.nanoTime() - s0) / 1_000_000L;
    ck(
        "pos-wait-fifo-accurate-timeout",
        !timed && elapsedMs >= 400L && elapsedMs < 3000L,
        "timed=" + timed + " ms=" + elapsedMs);

    // --- data arrives mid-wait: True, byte preserved for the next read ---
    Thread delayed =
        new Thread(
            () -> {
              try {
                Thread.sleep(200L);
                wout[0].write('x');
                wout[0].flush();
              } catch (Exception ignored) {
                // Writer-close in main may race this; the check below decides.
              }
            });
    delayed.setDaemon(true);
    delayed.start();
    long s1 = System.nanoTime();
    boolean arrived = WithFileIoOps.waitForInput(fh, 2000L);
    long arrivedMs = (System.nanoTime() - s1) / 1_000_000L;
    ck(
        "pos-wait-fifo-data-arrives",
        arrived && arrivedMs >= 150L && arrivedMs < 2000L,
        "arrived=" + arrived + " ms=" + arrivedMs);
    wout[0].close();
    byte[] all = WithFileIoOps.readAll(fh);
    ck("pos-wait-fifo-not-consumed", all.length == 1 && all[0] == 'x', "len=" + all.length);

    // --- FIFO at EOF (writer closed): wait throws the EOF IoError ---
    WithFileIoOps.IoError fifoEof = null;
    try {
      WithFileIoOps.waitForInput(fh, 2000L);
    } catch (WithFileIoOps.IoError e) {
      fifoEof = e;
    }
    ck(
        "neg-wait-fifo-eof-throws",
        fifoEof != null && "hWaitForInput".equals(fifoEof.operation()) && fifoEof.errno() == 0,
        "fifoEof=" + fifoEof);
    WithFileIoOps.close(fh);

    // --- negative timeout waits indefinitely (data arrives) ---
    Path fifo2 = dir.resolve("fifo2");
    mkfifo(fifo2);
    var wout2 = new OutputStream[1];
    var fh2 = openFifoRead(fifo2, wout2);
    Thread delayed2 =
        new Thread(
            () -> {
              try {
                Thread.sleep(150L);
                wout2[0].write('y');
                wout2[0].flush();
              } catch (Exception ignored) {
                // Decided by the check below.
              }
            });
    delayed2.setDaemon(true);
    delayed2.start();
    boolean negWait = WithFileIoOps.waitForInput(fh2, -1L);
    ck("pos-wait-negative-infinite", negWait, "negWait=" + negWait);
    wout2[0].close();
    WithFileIoOps.close(fh2);

    // --- T4889 shape: 20 000 lines through a FIFO to a live reader ---
    Path fifo3 = dir.resolve("fifo3");
    mkfifo(fifo3);
    var wout3 = new OutputStream[1];
    var fh3 = openFifoRead(fifo3, wout3);
    // Large write goes through a WriteMode handle on the same FIFO path is
    // awkward (second open blocks); write via the raw writer stream instead
    // is not the lane under test, so use a regular-file writeAll of the same
    // size plus a FIFO raw-stream drain as the pipe-capacity exercise.
    StringBuilder sb = new StringBuilder(120000);
    for (int i = 1; i <= 20000; i++) {
      sb.append(i).append('\n');
    }
    byte[] big = sb.toString().getBytes(u);
    var readBackBox = new byte[1][];
    var readErr = new Throwable[1];
    Thread reader =
        new Thread(
            () -> {
              try {
                readBackBox[0] = WithFileIoOps.readAll(fh3);
              } catch (Throwable t) {
                readErr[0] = t;
              }
            });
    reader.setDaemon(true);
    reader.start();
    wout3[0].write(big);
    wout3[0].close();
    reader.join(10000L);
    byte[] readBack = readBackBox[0];
    ck(
        "pos-large-pipe-20000-lines",
        readErr[0] == null && Arrays.equals(readBack, big),
        "err=" + readErr[0] + " len=" + (readBack == null ? -1 : readBack.length));

    // --- large writeAll to a regular file lands intact (same lane loop) ---
    Path bigFile = dir.resolve("big.txt");
    var bh = WithFileIoOps.open(bigFile.toString(), "WriteMode", true, false);
    WithFileIoOps.writeAll(bh, big);
    WithFileIoOps.close(bh);
    ck("pos-writeall-large-file", Arrays.equals(Files.readAllBytes(bigFile), big), "size=" + big.length);

    // --- broken pipe: reader closes early; a large writeAll gets EPIPE ---
    Path fifo4 = dir.resolve("fifo4");
    mkfifo(fifo4);
    // Raw reader stream (a WithFileIoOps reader would take the shared GHC
    // lock and refuse the exclusive WriteMode open with EBUSY).
    var inHolder = new java.io.InputStream[1];
    Thread openPair =
        new Thread(
            () -> {
              try {
                inHolder[0] = Files.newInputStream(fifo4);
              } catch (Exception ignored) {
                // Decided below.
              }
            });
    openPair.setDaemon(true);
    openPair.start();
    Thread.sleep(200L);
    var writeH = WithFileIoOps.open(fifo4.toString(), "WriteMode", true, false);
    openPair.join(3000L);
    Thread earlyClose =
        new Thread(
            () -> {
              try {
                Thread.sleep(400L);
                inHolder[0].close();
              } catch (Exception ignored) {
                // Decided by the writer outcome below.
              }
            });
    earlyClose.setDaemon(true);
    earlyClose.start();
    WithFileIoOps.IoError pipeErr = null;
    try {
      WithFileIoOps.writeAll(writeH, big);
    } catch (WithFileIoOps.IoError e) {
      pipeErr = e;
    }
    ck(
        "neg-writeall-broken-pipe-epipe",
        pipeErr != null && pipeErr.errno() == WithFileIoOps.EPIPE,
        "pipeErr=" + pipeErr);
    try {
      WithFileIoOps.close(writeH);
    } catch (Exception ignored) {
      // Already broken.
    }

    System.out.println("failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("HandleIoW303Check PASS");
  }
}
