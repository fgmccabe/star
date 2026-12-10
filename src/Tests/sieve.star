test.sieve{
  import star.
  import star.assert.
  import star.mbox.

  gen:(receiver[integer]) => taskFun[integer].
  gen(Chnnl) => (this)=>valof{
    Ix := 1;
    try{
      while .true do{
	Ix := Ix!+2;
	postMsg(Ix!,Chnnl)
      }
    } catch {
      | .canceled do {}
    };
    valis retireTask(this)
  }

  divides(X,Y) => (try X%Y==0 catch {(_:exception) => unreachable}).

  filter:(this:task[integer]) |= (integer,emitter[integer],receiver[integer]) => () throws mboxException.
  filter(Prm,Chnl,Next) => valof{
    while Nxt .= collectMsg(Chnl) do{
      if ~divides(Nxt,Prm) then
	postMsg(Nxt,Next)
    };
    valis ()
  }

  sieve:(task[integer],integer,integer,emitter[integer]) => integer.
  sieve(this,Cnt,Mx,Chnnl) => valof{
    try{
      Nxt = collectMsg(Chnnl);
      if Cnt<Mx then{
	showMsg("Next prime is $(Nxt), $(Cnt) out of $(Mx)");
	(PChnl,NChnl) = newSlot();
	subTask(this,(T)=>sieve(T,Cnt+1,Mx,PChnl));
	filter(Nxt,Chnnl,NChnl)
      } else{
	showMsg("collected $(Mx) primes");
	valis Nxt
      }
    } catch {
      | .canceled do {}
    };
    valis retireTask(this)
  }

  asInt:(string)=>integer.
  asInt(S) => (try S :: integer catch { (_:exception) => unreachable }).

  _main:(cons[string]) => integer.
  _main([C,.._]) where Cnt.=(asInt(C)) => main(Cnt).
  _main(_) => main(100).

  main:(integer)=>integer.
  main(Cnt) => valof{
    (FstCh,IChnnl) = newSlot();
    Gn = gen(IChnnl);
    Sv = (Tsk)=>sieve(Tsk,0,Cnt,FstCh);

    try{
      Eras = taskManager([Gn,Sv]);
      showMsg("final result $(Eras)");
      if Cnt == 100 then {
	assert Eras == 557
      }
    } catch {
      | .deadlock do { showMsg("Sieve got deadlocked"); assert .false }
      | .canceled do { showMsg("Sieve canceled unexpectedly"); assert .false }
    };
    valis 0
  }
}
