test.ac8{
  import star.
  import star.assert.

  -- Experiments in throwing

  all e,v ~~ rslt[e,v] ::= .ok(v) | .err(e).

  implementation all e,v ~~ display[e],display[v] |= display[rslt[e,v]] => {
    disp(.ok(V)) => "ok $(V)".
    disp(.err(E)) => "bad $(E)"
  }

  contract all e ~~ throwable[e] ::= {
    _throw:(e){}
  }

  f:(integer) => integer.
  f(X) => valof{
    try{
      TT = _fiber((TryTsk,())=>valof{
	  let{
	    implementation throwable[integer] => {
	      _throw(E){
		throw .err(E)
	      }
	    }
	  } in {
	    showMsg("p1");
	    if X>5 then {
	      _throw(10);
	      unreachable
	    }
	    else
	    valis .ok(3*X)
	  }
	});
      case TT resume () in {
	| .ok(V) do
	valis 5*V
      }
    }
    catch {
      .err(E) do {
	valis -E
      }
    }
  }

  main:(){}.
  main(){
    R1 = f(1);
    R2 = f(10);
    showMsg("f(1) = $(R1)");
    showMsg("f(10) = $(R2)");
    assert R1 == 15;
    assert R2 == -10
  }
}

