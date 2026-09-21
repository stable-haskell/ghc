// SPDX-License-Identifier: Apache-2.0
// Follow-up model. Two questions the first run left open:
//   Q1 Under Option 4 (r2 WD-5: throwTo is a message applied by the owner), what
//      does the owner do when Blocker.cancel returns "lost"? r2 does not say.
//      LOST_KEEP  = do not cancel; leave BLOCKED so the wakeup still lands  (correct)
//      LOST_KILL  = cancel anyway (a plausible reading of "the owner cancels the wait")
//   Q2 Under Option 2, are the double-enqueues of run 1 caused by the woken fiber
//      observing READY outside the guard? RESUME_LOCKED takes the lock to resume.
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.*;
import java.util.concurrent.locks.LockSupport;

public final class Model2 {
  enum V { OPT4_LOST_KEEP, OPT4_LOST_KILL, OPT2_RESUME_FREE, OPT2_RESUME_LOCKED }

  static final int RUNNING = 0, BLOCKED = 1, READY = 2, CANCELLED = 4;

  static final class Fiber {
    final int id, cap; volatile int state = RUNNING; volatile Object reg;
    Object token; volatile Thread carrier;
    Fiber(int id, int cap) { this.id = id; this.cap = cap; }
  }
  static final class Msg { static final int WAKEUP=0, THROWTO=1;
    final int kind; final Fiber t; final Object v; final Object tok;
    Msg(int k, Fiber t, Object v, Object tok){kind=k;this.t=t;this.v=v;this.tok=tok;} }

  final V variant; final int ncaps = 2;
  final Object lock = new Object();
  final ArrayDeque<Fiber> takeQ = new ArrayDeque<>();
  Object cell;
  final List<ConcurrentLinkedQueue<Msg>> inbox = new ArrayList<>();
  final Set<Fiber> onRunq = ConcurrentHashMap.newKeySet();
  final AtomicLong put=new AtomicLong(), taken=new AtomicLong(), lost=new AtomicLong(),
      dblEq=new AtomicLong(), nullD=new AtomicLong(), dupD=new AtomicLong(), strand=new AtomicLong();
  final Set<Long> seen = ConcurrentHashMap.newKeySet();
  volatile boolean stop; Thread[] owners;

  Model2(V v){ variant=v; for(int i=0;i<ncaps;i++) inbox.add(new ConcurrentLinkedQueue<>()); }
  boolean opt4(){ return variant==V.OPT4_LOST_KEEP || variant==V.OPT4_LOST_KILL; }

  void ready(Fiber f){ if(!onRunq.add(f)) dblEq.incrementAndGet(); LockSupport.unpark(f.carrier); }
  void deliver(Fiber f,Object v){ if(v==null){nullD.incrementAndGet();return;}
    if(!seen.add((Long)v)) dupD.incrementAndGet(); taken.incrementAndGet(); }

  void post(Fiber f,Msg m){ inbox.get(f.cap).add(m); if(owners[f.cap]!=null) LockSupport.unpark(owners[f.cap]); }

  void put(Object v){
    Fiber t=null;
    synchronized(lock){
      t = takeQ.pollFirst();
      if(t==null){ if(cell==null){ cell=v; return; } }
      else if(!opt4()){ t.reg=v; deliver(t,v); t.state=READY; ready(t); return; }
      else { /* GHC hand-off: payload under the MVar lock, scheduling by message */
             t.reg=v; deliver(t,v); }
    }
    if(t!=null){ post(t,new Msg(Msg.WAKEUP,t,null,t.token)); return; }
    while(!stop){ synchronized(lock){ if(cell==null){ cell=v; return; } } Thread.onSpinWait(); }
    lost.incrementAndGet();
  }

  Object take(Fiber f){
    synchronized(lock){
      if(cell!=null){ Object v=cell; cell=null; deliver(f,v); return v; }
      f.token=new Object(); f.state=BLOCKED; takeQ.addLast(f);
    }
    while(!stop){
      if(variant==V.OPT2_RESUME_LOCKED){
        synchronized(lock){
          if(f.state==READY){ onRunq.remove(f); Object v=f.reg; f.reg=null; f.state=RUNNING; return v; }
          if(f.state==CANCELLED){ onRunq.remove(f); f.state=RUNNING; return null; }
        }
      } else {
        int s=f.state;
        if(s==READY){ onRunq.remove(f); Object v=f.reg; f.reg=null; f.state=RUNNING; return v; }
        if(s==CANCELLED){ onRunq.remove(f); f.state=RUNNING; return null; }
      }
      LockSupport.parkNanos(100_000L);
    }
    return null;
  }

  void apply(Msg m){
    Fiber f=m.t;
    if(m.kind==Msg.WAKEUP){
      synchronized(lock){
        if(f.state==BLOCKED && f.token==m.tok){ f.state=READY; ready(f); return; }
      }
      // payload was already written into the fiber, but the fiber is no longer
      // waiting: the value has nowhere to go.
      lost.incrementAndGet(); return;
    }
    synchronized(lock){
      if(f.state==READY) return;                     // r2 WD-10 READY rule: queue, do not undo
      if(f.state==BLOCKED){
        boolean removed = takeQ.remove(f);
        if(!removed){                                 // Blocker.cancel -> "lost"
          if(variant==V.OPT4_LOST_KEEP) return;       // do not cancel; the wake is in flight
          // LOST_KILL: cancel anyway
        }
        f.state=CANCELLED; LockSupport.unpark(f.carrier);
      }
    }
  }

  void ownerLoop(int cap){
    ConcurrentLinkedQueue<Msg> q=inbox.get(cap);
    while(!stop){ Msg m=q.poll(); if(m==null){ LockSupport.parkNanos(50_000L); continue; } apply(m); }
    Msg m; while((m=q.poll())!=null) apply(m);
  }

  String run(int rounds) throws Exception {
    owners=new Thread[ncaps];
    List<Fiber> takers=new ArrayList<>();
    for(int i=0;i<4;i++) takers.add(new Fiber(i,i%ncaps));
    List<Thread> all=new ArrayList<>();
    AtomicLong seq=new AtomicLong(1); CountDownLatch go=new CountDownLatch(1);
    if(opt4()) for(int i=0;i<ncaps;i++){ final int c=i; owners[i]=new Thread(()->ownerLoop(c)); owners[i].setDaemon(true); }
    for(int i=0;i<4;i++){ all.add(new Thread(()->{ try{go.await();}catch(Exception e){return;}
      for(int r=0;r<rounds;r++){ put.incrementAndGet(); put(seq.getAndIncrement()); } },"put"+i)); }
    for(Fiber f: takers){ all.add(new Thread(()->{ f.carrier=Thread.currentThread();
      try{go.await();}catch(Exception e){return;}
      for(int r=0;r<rounds+rounds/2 && !stop;r++) take(f); },"take"+f.id)); }
    Thread killer=new Thread(()->{ try{go.await();}catch(Exception e){return;}
      Random rnd=new Random(7);
      while(!stop){ Fiber f=takers.get(rnd.nextInt(takers.size()));
        if(f.state==BLOCKED){ if(opt4()) post(f,new Msg(Msg.THROWTO,f,null,null)); else apply(new Msg(Msg.THROWTO,f,null,null)); }
        LockSupport.parkNanos(20_000L); } },"killer");
    killer.setDaemon(true);
    if(opt4()) for(Thread t:owners) t.start();
    for(Thread t:all) t.start(); killer.start(); go.countDown();
    long dl=System.nanoTime()+20_000_000_000L;
    for(Thread t:all){ t.join(Math.max(1,(dl-System.nanoTime())/1_000_000L)); }
    stop=true; for(Thread t:all){ LockSupport.unpark(t); t.join(400); }
    if(opt4()) for(Thread t:owners){ LockSupport.unpark(t); t.join(400); }
    synchronized(lock){ for(Fiber f:takers) if(f.state==BLOCKED && cell!=null) strand.incrementAndGet(); }
    return String.format("%-18s put=%-6d taken=%-6d lost=%-5d null=%-4d dup=%-4d dblEQ=%-4d strand=%d",
        variant, put.get(), taken.get(), lost.get(), nullD.get(), dupD.get(), dblEq.get(), strand.get());
  }

  public static void main(String[] a) throws Exception {
    int rounds = a.length>0?Integer.parseInt(a[0]):2000;
    System.out.println("rounds="+rounds+" jvm="+System.getProperty("java.version"));
    for(V v: V.values()){ System.out.println(new Model2(v).run(rounds)); System.out.flush(); }
  }
}
