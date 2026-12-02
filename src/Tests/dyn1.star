test.dyn1{
  import star.
  import star.assert.

  -- Experiments in throwing across a fiber boundary

  errEx ::= .errEx(integer).
  msgEx ::= .msgEx(string).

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
	      throw .errEx(E)
	    }
	  } in {
	    showMsg("starting f($(X))");
	    valis .ok(fe(X))
	  }
	}) resume () in {
	| .ok(V) do
	  valis 5*V
      }
    }
    catch {
      .errEx(E) do {
	showMsg("We got exception $(E)");
	valis -E
      }
    }
  }

  -- Multi-raises test (two distinct raises constraints caught across nested try + fiber).
  fs: raises msgEx, raises errEx |= (integer) => integer.
  fs(X) => valof{
    if X < 0 then
      throw .msgEx("negative arg");
    if X > 100 then
      throw .errEx(10);
    valis X * 4
  }

  fm:(integer) => integer.
  fm(X) => valof{
    try{
      try{
	valis _fiber((_,_) => fs(X)) resume ()
      } catch {
	.msgEx(_) do valis -1
      }
    } catch {
      .errEx(I) do valis I
    }
  }

  main:(){}.
  main(){
    R1 = f(1);
    R2 = f(10);
    show R1;
    show R2;
    assert R1 == 15;
    assert R2 == -10;
    assert fm(-1) == -1;
    assert fm(10) == 40;
    assert fm(200) == 10
  }
}
