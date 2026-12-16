// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
/** W306 triad: self-dup2 must not release an OFD hold (kernel no-op);
 * positive dup alias/close-reuse, spawn cwd+explicit env, wait-status
 * signal/exit decoding, WNOHANG waitpid, nonblocking OFD EAGAIN;
 * negative negative/out-of-lane fds refuse/fail EBADF closed. */
public final class PosixFdSpawnW306Check {
  private PosixFdSpawnW306Check() {}
  private static final List<String> FAIL = new ArrayList<>();
  static void ck(String n, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + n);
    if (!ok) FAIL.add(n);
  }
  static final class CS implements AutoCloseable {
    final NativeSegment seg; final Addr addr;
    CS(String s) { byte[] b=(s+"\0").getBytes(StandardCharsets.UTF_8);
      seg=new NativeSegment(b.length); for(int i=0;i<b.length;i++) seg.setByte(i,b[i]); addr=seg.addr(0L); }
    @Override public void close(){ seg.close(); }
  }
  static int open(Path p) { try(CS c=new CS(p.toString())){ return PosixFdOps.open(c.addr, PosixFdOps.oRdwr(),0L);} }
  static NativeSegment flock(int t){ NativeSegment s=new NativeSegment(24L); s.setShort(20L,(short)t); return s; }
  static int lock(long fd,int cmd,NativeSegment s){ return PosixFdOps.fcntlOfdLock(fd,cmd,Addr.nativeAddr(s,0)); }
  static String readAll(int fd){ NativeSegment b=new NativeSegment(64L); StringBuilder sb=new StringBuilder();
    try{ long n; while((n=PosixFdOps.read(fd,b.addr(0L),64L))>0) for(long i=0;i<n;i++) sb.append((char)b.getByte(i)); } finally{b.close();} return sb.toString(); }
  /** Spawn sh -c script with pipes, cwd, explicit env (null=inherit). */
  static String spawnSh(String script, Path cwd, String[] envEntries, int[] exitOut) throws Exception {
    List<CS> keep=new ArrayList<>();
    NativeSegment argvSeg=new NativeSegment(32L), outSeg=new NativeSegment(12L), failSeg=new NativeSegment(8L);
    NativeSegment envSeg=null; CS cwdCs=null;
    try {
      String[] av={"/bin/sh","-c",script};
      for(int i=0;i<3;i++){ CS c=new CS(av[i]); keep.add(c); OffAddrPointerOps.writeAddrOff(argvSeg.addr(0L),i,c.addr); }
      OffAddrPointerOps.writeAddrOff(argvSeg.addr(0L),3,Addr.nullAddr());
      Addr envAddr=Addr.nullAddr();
      if(envEntries!=null){ envSeg=new NativeSegment((envEntries.length+1)*8L);
        for(int i=0;i<envEntries.length;i++){ CS c=new CS(envEntries[i]); keep.add(c);
          OffAddrPointerOps.writeAddrOff(envSeg.addr(0L),i,c.addr); }
        OffAddrPointerOps.writeAddrOff(envSeg.addr(0L),envEntries.length,Addr.nullAddr()); envAddr=envSeg.addr(0L); }
      if(cwd!=null){ cwdCs=new CS(cwd.toString()); }
      int h=PosixSpawnOps.runInteractiveProcess(argvSeg.addr(0L), cwdCs==null?Addr.nullAddr():cwdCs.addr, envAddr,
          -1L,-1L,-1L, outSeg.addr(0L),outSeg.addr(4L),outSeg.addr(8L), Addr.nullAddr(),Addr.nullAddr(),0L,failSeg.addr(0L));
      if(h<=0){ exitOut[0]=-99; return "spawn-failed-"+DeviceErrno.get(); }
      int in=outSeg.getInt(0L), out=outSeg.getInt(4L), err=outSeg.getInt(8L);
      PosixFdOps.close(in);
      String got=readAll(out); readAll(err);
      exitOut[0]=DirectoryAndProcessOps.waitForProcess(h);
      PosixFdOps.close(out); PosixFdOps.close(err);
      return got;
    } finally { argvSeg.close(); outSeg.close(); failSeg.close(); if(envSeg!=null)envSeg.close();
      if(cwdCs!=null)cwdCs.close(); keep.forEach(CS::close); }
  }
  public static void main(String[] args) throws Exception {
    PosixFdOps.selectNativeProfile(); PosixTermOps.selectNativeProfile(); SignalTerminal.selectNativeProfile();
    Path tmp=Files.createTempFile("w306",".bin"); Files.writeString(tmp,"w306-data\n");
    Path tmp2=Files.createTempFile("w306b",".bin"); Files.writeString(tmp2,"second\n");
    int fd1=open(tmp), fd2=open(tmp);
    ck("pos-open-two", fd1>=0 && fd2>=0 && fd1!=fd2);
    NativeSegment wr=flock(3), unl=flock(2);
    ck("pos-ofd-lock-fd1", lock(fd1,90,wr)==0);
    // Regression: dup2(fd,fd) is a kernel no-op (PosixFdTable bumps no
    // epoch, description unchanged); the OFD hold must survive.
    ck("reg-self-dup2-ret", PosixFdOps.dup2(fd1,fd1)==fd1);
    int blocked=lock(fd2,90,wr);
    ck("reg-self-dup2-keeps-ofd", blocked==-1 && DeviceErrno.get()==DeviceErrno.EAGAIN);
    ck("neg-ofd-nonblocking-eagain", blocked==-1);
    // Positive: distinct dup2 replaces target description; dup alias shares.
    int alias=PosixFdOps.dup(fd1);
    ck("pos-dup-alias", alias>=0 && PosixFdTable.describeForTest(alias)==PosixFdTable.describeForTest(fd1));
    ck("pos-dup2-newtarget", PosixFdOps.dup2(fd1,fd2)==fd2 && PosixFdTable.describeForTest(fd2)==PosixFdTable.describeForTest(fd1));
    // Unlock via fd1, then fd2 (now alias of same description) can lock.
    ck("pos-ofd-unlock", lock(fd1,90,unl)==0);
    ck("pos-ofd-relock-alias", lock(fd2,90,wr)==0);
    ck("pos-ofd-unlock2", lock(fd2,90,unl)==0);
    // Negative: negative fds fail EBADF at kernel; out-of-lane refuses.
    ck("neg-dup-negfd", PosixFdOps.dup(-1L)==-1 && DeviceErrno.get()==DeviceErrno.EBADF);
    ck("neg-dup2-negnew", PosixFdOps.dup2(fd1,-1L)==-1 && DeviceErrno.get()==DeviceErrno.EBADF);
    ck("neg-close-negfd", PosixFdOps.close(-1L)==-1 && DeviceErrno.get()==DeviceErrno.EBADF);
    boolean refused=false;
    try{ PosixFdOps.dup2((long)fd1, 1L<<40); } catch(IllegalStateException e){ refused=e.getMessage()!=null&&e.getMessage().startsWith("REFUSED"); }
    ck("neg-dup2-lane-refused", refused);
    // Closed-fd reuse: close alias, reopen file, table reads live state.
    ck("pos-close-alias", PosixFdOps.close(alias)==0 && PosixFdTable.isKnownClosed(alias));
    int reused=open(tmp2);
    ck("pos-reuse-open", reused>=0 && !PosixFdTable.isKnownClosed(reused) && PosixFdTable.describeForTest(reused)>=0);
    if(reused>=0) PosixFdOps.close(reused);
    PosixFdOps.close(fd1); PosixFdOps.close(fd2);
    // Positive: spawn cwd + explicit env reach the child.
    Path dir=Files.createTempDirectory("w306dir").toRealPath();
    int[] ec=new int[1];
    String got=spawnSh("printf %s \"$W306_MARK\"; pwd", dir, new String[]{"W306_MARK=w306-ok"}, ec);
    ck("pos-spawn-cwd-env", ec[0]==0 && got.startsWith("w306-ok") && got.contains(dir.toString()));
    String got2=spawnSh("printf [%s] \"$W306_MARK\"", null, new String[0], ec);
    ck("pos-spawn-empty-env", ec[0]==0 && got2.equals("[]"));
    // Positive/negative: wait-status decoding (signal 9, exit 3).
    ck("pos-wait-exited", WaitStatusOps.wifExited(0x300)==1 && WaitStatusOps.wExitStatus(0x300)==3 && WaitStatusOps.wifSignaled(0x300)==0);
    ck("pos-wait-signaled", WaitStatusOps.wifSignaled(9)==1 && WaitStatusOps.wTermSig(9)==9 && WaitStatusOps.wifExited(9)==0);
    ck("pos-wait-core", WaitStatusOps.wCoreDump(0x89)==128 && WaitStatusOps.wTermSig(0x89)==9);
    // Positive: WNOHANG waitpid on a running child decides 0 inline.
    Scheduler sched=new Scheduler(1);
    try {
      int[] ec2=new int[1];
      // Spawn via spawnSh would wait; use direct spawn for a sleeper.
      NativeSegment argvSeg=new NativeSegment(32L), outSeg=new NativeSegment(12L), failSeg=new NativeSegment(8L);
      List<CS> keep=new ArrayList<>();
      try {
        String[] av={"/bin/sh","-c","sleep 3"};
        for(int i=0;i<3;i++){ CS c=new CS(av[i]); keep.add(c); OffAddrPointerOps.writeAddrOff(argvSeg.addr(0L),i,c.addr); }
        OffAddrPointerOps.writeAddrOff(argvSeg.addr(0L),3,Addr.nullAddr());
        int h=PosixSpawnOps.runInteractiveProcess(argvSeg.addr(0L),Addr.nullAddr(),Addr.nullAddr(),-1L,-1L,-1L,
            outSeg.addr(0L),outSeg.addr(4L),outSeg.addr(8L),Addr.nullAddr(),Addr.nullAddr(),0L,failSeg.addr(0L));
        ck("pos-sleeper-spawn", h>0);
        long pid=DirectoryAndProcessOps.getProcessPid(h);
        Fiber f=sched.newFiber(0); f.next=ContinueResume.frame(); f.w[0]=-999L;
        NativeSegment status=new NativeSegment(4L);
        int rc=ProcessWaitOps.waitpid(f,pid,Addr.nativeAddr(status,0),1L); // WNOHANG
        ck("pos-waitpid-nohang-running", rc==Abi.CONTINUE && f.w[0]==0L);
        ck("neg-waitpid-selector-einval", ProcessWaitOps.waitpid(f,-1L,Addr.nativeAddr(status,0),1L)==Abi.CONTINUE && f.w[0]==-1L && DeviceErrno.get()==DeviceErrno.EINVAL);
        status.close();
        DirectoryAndProcessOps.terminateProcess(h);
        PosixFdOps.close(outSeg.getInt(0L)); PosixFdOps.close(outSeg.getInt(4L)); PosixFdOps.close(outSeg.getInt(8L));
        int code=DirectoryAndProcessOps.waitForProcess(h);
        ck("pos-sleeper-terminated", code<0);
        ec2[0]=code;
      } finally { argvSeg.close(); outSeg.close(); failSeg.close(); keep.forEach(CS::close); }
    } finally { sched.shutdown(); }
    wr.close(); unl.close(); Files.deleteIfExists(tmp); Files.deleteIfExists(tmp2);
    System.out.println("PosixFdSpawnW306Check: "+(FAIL.isEmpty()?"PASS":"FAIL "+FAIL));
    if(!FAIL.isEmpty()) System.exit(1);
  }
}
