test.ct1{
  -- Some simple taskManager tests

  import star.
  import star.assert.
  import star.mbox.

  ping:(integer,receiver[boolean]) => (task[()])=>().
  ping(Cnt,Chnnl) => (this) => valof{
    showMsg("starting $(Cnt) pings");
    Count := Cnt;

    try{
      while Count!>=0 do{
	showMsg("posting $(Count!)");
	postMsg(Count!>0,Chnnl);
	Count := Count!-1
      }
    } catch { (_:mboxException) do { showMsg("something went wrong"); assert .false } };
    valis retireTask(this)
  }

  pong:(emitter[boolean]) => (task[()])=>().
  pong(Chnnl) => (this) => valof{
    Count := 0;

    try{
      while collectMsg(Chnnl) do{
	showMsg("received ping");
	Count := Count!+1
      }
    } catch { (_:mboxException) do { showMsg("something went wrong"); assert .false } };

    showMsg("received $(Count!) pings");
    assert Count! == 10;
    valis ()
  }

  main:(){}.
  main(){
    (E,R) = newSlot();
    T1 = ping(10,R);
    T2 = pong(E);

    try{
      Rs = taskManager([T1,T2]);
      showMsg("final result $(Rs)");
    } catch {
      (Ex:mboxException) do showMsg(disp(Ex))
    };
  }
}
