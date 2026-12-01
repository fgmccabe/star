test.dyn1{
  import star.
  import star.assert.
  import star.mbox.

  -- Experiments in throwing

  fa: (_throw:(all e ~~ (integer)=>e)) |= (integer)=>integer.
  fa(X) => valof{
    if X>5 then
      _throw(10);

    valis 3*X
  }

  fe: (_throw:(integer)=>_) |= (integer)=>integer.
  fe(X) => (X>5 ?? _throw(10) || 3*X).

  all e,v ~~ rslt[e,v] ::= .ok(v) | .err(e).

  implementation all e,v ~~ display[e],display[v] |= display[rslt[e,v]] => {
    disp(.ok(V)) => "ok $(V)".
    disp(.err(E)) => "bad $(E)"
  }

  f:(integer) => integer.
  f(X) => valof{
    try{
      case _fiber((TryTsk,_) =>valof{
	  let{
	    _throw(E) => valof{
	      showMsg("retiring...");
	      throw .canceled
	    }
	  } in {
	    showMsg("starting f($(X))");
	    valis .ok(fe(X))
	  }
	}) resume () in {
	| .err(E) do {
	  showMsg("We got exception $(E)");
	  valis -E
	}
	| .ok(V) do
	valis 5*V
	}
    }
    catch {
      .canceled do {}
    }
  }
  main:(){}.
  main(){
    show f(1);
    show f(10);
  }
}

