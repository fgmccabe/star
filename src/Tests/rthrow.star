test.rthrow{
  stopped ::= .stopped.

  either[e,o] ::= .either(e) | .other(o).

  counter:all m ~~ (fiber[m,m],m) => m.
  counter(F,N) => valof{
    Nx = F suspend N;
    valis counter(F,Nx)
  }

  cancelable ~> fiber[either[integer,(){}],either[integer,(){}]].

  cancelation ::= .cancel.

  cancelable:(integer) => cancelable.
  cancelable(Limit) => _fiber((Tsk,_) => valof{
      try{
	case (Tsk suspend .other((){ throw .cancel })) in {
	  .other(C) do {
	    C()
	  }
	};
	unreachable
      } catch {
	.cancel do {
	  _logmsg("We saw a cancelation");
	  valis .either(Limit)
	}
      }
    }).

  main:(){}.
  main(){
    try{
      F = _fiber(counter);
      V1 = F resume 1;
      _logmsg(_int2str(V1));
      F resume throw .stopped;
      unreachable
    } catch {
      (E:stopped) do {
        _logmsg("thrown resume surfaced in the resumer")
      }
    };
    CC = cancelable(42);
    if .other(C) .= CC resume .either(0) then {
      CC resume .other(C)
    } else{
      _logmsg("Did not get a canceller");
    }
  }
}
