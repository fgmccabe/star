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
    } catch { .canceled do {} };
    retire .retired_
  }

  divides(X,Y) => (try X%Y==0 catch {(_:exception) => .false}).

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
    } catch { .canceled do {}};
    retire .retired_
  }

  _main:(cons[string]) => integer.
  _main([C,.._]) where Cnt.=(C:?integer) => main(Cnt).
  _main(_) => main(100).

  main:(integer)=>integer.
  main(Cnt) => valof{
    (FstCh,IChnnl) = newSlot();
    Gn = gen(IChnnl);
    Sv = (Tsk)=>valof{
      sieve(Tsk,0,Cnt,FstCh);
      Tsk retire .retired_
    };

    try{
      Eras = taskManager([Gn,Sv]);
      showMsg("final result $(Eras)");
    } catch {
      .deadlock do showMsg("Sieve got deadlocked")
    };
    valis 0
  }
}
