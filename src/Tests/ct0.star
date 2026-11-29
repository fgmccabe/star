test.ct0{
  -- Some simple task manager tests

  import star.
  import star.assert.
  import star.mbox.

  tt:(integer)=>(task[()])=>().
  tt(K) => (this) => valof{
    showMsg("starting $(K)");
    Count := K;
    try{
      while Count!>0 do{
	pause();
	Count := Count! -1;
	if dividesBy(Count!,3) then{
	  Cnt = Count!;
	  showMsg("spawning sub-task");
	  subTask(this,
	    (Tsk)=>valof{
	      try{
		showMsg("We were spawned $(Cnt)");
		case Tsk suspend .yield_ in {
		  | .go_ahead do {}
		  | .shut_down_ do throw .canceled
		};
		showMsg("After 1 pause $(Cnt)");
		case Tsk suspend .yield_ in {
		  | .go_ahead do {}
		  | .shut_down_ do throw .canceled
		};
		showMsg("After 2 pauses $(Cnt)");
		Tsk retire .blocked(()=>.false)
	      } catch {
		| (_:mboxException) do {
		  showMsg("we were canceled");
		  Tsk retire .retired_
		}
	      }
	    });
	};
	showMsg("moving along, $(Count!) rounds left ");
      };
      showMsg("end of try");
    } catch {
      | .canceled do {
	showMsg("$(K) shutting down");
      }
    };
    showMsg("terminating");
    valis ()
  }.

  dividesBy(X,Y) => (try X%Y==0 catch { (_:exception) => .false}).

  main:(){}.
  main(){
    try{
      Rs = taskManager([tt(10),tt(20)]);
      showMsg("final result $(Rs)");
    } catch {
      (E:mboxException) do showMsg(disp(E))
    };
  }
}
