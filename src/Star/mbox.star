star.mbox{
  import star.

  public all e ~~ suspendProtocol[e] ::= .yield_ |
  .blocked(()=>boolean) |
  .result_(e) |
  .requestIO(ioHandle,()=>boolean) |
  .schedule(task[e]) |
  .retired_.

  public resumeProtocol ::= .go_ahead | .shut_down_.

  public mboxException ::= .deadlock | .canceled.

  public all e ~~ task[e] ~> fiber[resumeProtocol,suspendProtocol[e]].

  public all e ~~ taskFun[e] ~> ((task[e])=>e).

  channelState[d] ::= .quiescent
  | .hasData(d).

  public all d ~~ emitter[d] ::=
    .emitter(ref channelState[d]).

  public all d ~~ receiver[d] ::=
    .receiver(ref channelState[d]).

  public all d ~~ slot[d] ~> (emitter[d],receiver[d]).

  public newSlot:all d ~~ ()=>slot[d].
  newSlot() => valof{
    Ch := .quiescent;
    valis (.emitter(Ch),.receiver(Ch))
  }

  public postMsg:all d ~~ async (d,receiver[d])=>() throws mboxException.
  postMsg(D,Ch where .receiver(St).=Ch) => valof{
    case St! in {
      | .hasData(_) do {
	case this suspend .blocked(()=>.hasData(_).=St!) in {
	  | .go_ahead do valis postMsg(D,Ch)
	  | .shut_down_ do throw .canceled
	}
      }
      | .quiescent do {
	St := .hasData(D);
	case this suspend .yield_ in {
	  | .go_ahead do valis ()
	  | .shut_down_ do throw .canceled
	}
      }
    }
  }

  public collectMsg:all d ~~ async (emitter[d]) => d throws mboxException.
  collectMsg(Ch where .emitter(St).=Ch) => valof{
    case St! in {
      | .hasData(D) do {
	St := .quiescent;
	case this suspend .yield_ in {
	  | .go_ahead do valis D
	  | .shut_down_ do throw .canceled
	}
      }
      | .quiescent do {
	case this suspend .blocked(()=> ~.hasData(_).=St!) in {
	  | .go_ahead do valis collectMsg(Ch)
	  | .shut_down_ do throw .canceled
	}
      }
    }
  }

  public implementation display[mboxException] => {
    disp(.canceled) => "canceled".
    disp(.deadlock) => "deadlocked"
  }

  spawnTask:all e ~~ (taskFun[e]) => task[e].
  spawnTask(F) => _fiber((Tsk,_)=> .result_(F(Tsk))).

  public subTask:all e ~~ raises mboxException |= (task[e],taskFun[e])=>().
  subTask(Schd,F) => valof{
    Fn = _fiber((Tsk,_)=>.result_(F(Tsk)));

    case Schd suspend .schedule(Fn) in {
      | .go_ahead do valis ()
      | .shut_down_ do throw .canceled
    }
  }

  public taskManager:all e ~~ raises mboxException |=(cons[taskFun[e]]) => e.
  taskManager(Ts) => runTaskQueue(taskQueue(Ts)).

  public all e ~~ tQ[e] ::= .tQ(qc[task[e]]).

  public taskQueue:all e ~~ (cons[taskFun[e]]) => tQ[e].
  taskQueue(Ts) => .tQ((Ts//spawnTask):?qc[task[e]]).

  public newTask:all e ~~ (tQ[e],taskFun[e])=>tQ[e].
  newTask(.tQ(Q),F) => valof{
    T = _fiber((Tsk,_)=>.result_(F(Tsk)));
    valis .tQ([T,..Q])
  }

  public runTaskQueue:all e ~~ raises mboxException |=(tQ[e]) => e.
  runTaskQueue(.tQ(QQ)) => valof{
    Q := QQ;
    BlockQ := ([]:cons[(()=>boolean,task[e])]);
    IoQ := ([]:cons[(ioHandle,()=>boolean,task[e])]);

    while ~isEmpty(Q!) || ~isEmpty(BlockQ!) || ~isEmpty(IoQ!) do{
      while ~isEmpty(Q!) do{
	if [T,..Rs] .= Q! then{
	  Q := Rs;
	  try{
	    case T resume .go_ahead in {
	      | .yield_ do {
		Q:=Q!++[T];
	      }
	      | .result_(Rslt) do {
		while [C,..Cs] .= Q! do{
		  Q := Cs;
		  C resume .shut_down_;
		};

		valis Rslt
	      }
	      | .retired_ do { }
	      | .schedule(Fb) do {
		Q := Q! ++ [Fb,T]
	      }
	      | .blocked(P) do {
		BlockQ := [(P,T),..BlockQ!]
	      }
	      | .requestIO(Io,Rdy) do {
		IoQ := [(Io,Rdy,T),..IoQ!];
	      }
	    }
	  }
	  catch {
	    | .canceled do {}
	    | .deadlock do {
	      logMsg(.severe,"Deadlock exception");
	      unreachable
	    }
	  }
	}
      };

      if _waitIo(IoQ!,-1) then{
	(IQ,Wts) = testIoQ(IoQ!,[],[]);
	IoQ := IQ;
	Q := Wts++Q!
      };

      if ~isEmpty(BlockQ!) then{ -- Poll the blocked queue
	(BQ,Wts) = testBlocked(BlockQ!,[],[]);
	BlockQ := BQ;
	Q := Wts
      }
    };
    throw .canceled
  }

  testBlocked:all y ~~ (cons[(()=>boolean,y)],cons[(()=>boolean,y)],qc[y])=>
    (cons[(()=>boolean,y)],qc[y]).
  testBlocked([],BQ,Ws) => (BQ,Ws).
  testBlocked([(P,T),..Q],BQ,Ws) where ~P() =>
    testBlocked(Q,BQ,[T,..Ws]).
  testBlocked([(P,T),..Q],BQ,Ws) =>
    testBlocked(Q,[(P,T),..BQ],Ws).

  testIoQ:all y ~~ (cons[(ioHandle,()=>boolean,y)],cons[(ioHandle,()=>boolean,y)],qc[y])=>
    (cons[(ioHandle,(()=>boolean),y)],qc[y]).
  testIoQ([],BQ,Ws) => (BQ,Ws).
  testIoQ([(Io,P,T),..Q],BQ,Ws) where ~P() =>
    testIoQ(Q,BQ,[T,..Ws]).
  testIoQ([(Io,P,T),..Q],BQ,Ws) =>
    testIoQ(Q,[(Io,P,T),..BQ],Ws).

  public pause:all e ~~ (this:task[e]) |= () => () throws mboxException.
  pause() => valof{
    case this suspend .yield_ in {
      | .go_ahead do valis ()
      | .shut_down_ do throw .canceled
    }
  }

  implementation all e ~~ display[suspendProtocol[e]] => {
    disp(.yield_) => "yield".
    disp(.blocked(B)) => "blocked $(B())".
    disp(.result_(e)) => "result #(_stringOf(e,2))".
    disp(.schedule(F)) => "schedule #(_stringOf(F,2))".
    disp(.retired_) => "retired"
  }

  implementation display[resumeProtocol] => {
    disp(.go_ahead) => "go ahead".
    disp(.shut_down_) => "shut down".
  }

  implementation all d ~~ display[d] |= display[channelState[d]] => {
    disp(.quiescent) => "quiescent".
    disp(.hasData(D)) => "hasData($(D))".
  }

  public waitfor:all k,e ~~ async (raises mboxException |= (future[k,e])=>k throws e).
  waitfor(Ft) => valof{
    case this suspend .blocked(()=>~_futureIsResolved(Ft)) in {
      | .go_ahead do {
	if _futureIsResolved(Ft) then{
	  valis _futureVal(Ft)
	} else
	throw .deadlock
      }
      | _ do {
	throw .canceled
      }
    }
  }

  -- Create a future from a user defined function
  public tsk:all k,e,t ~~ (task[t],(async ()=>k throws e)) => future[k,e].
  tsk(sched,TFn) => valof{
    C = ref .neither;

    Fb = _fiber((this,_)=>valof{
	try{
	  try{
	    C := .either(TFn());	-- this marks the future as resolved
	  } catch {
	    (_:mboxException) do {}
	  };
	  valis .retired_
	} catch {
	  (Ex:e) do {
	    C := .other(Ex);
	    valis .retired_
	  }
	}
      });

    sched suspend .schedule(Fb);

    valis _cell_future(C)
  }
}
