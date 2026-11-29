test.urirep{
  import star.
  import star.assert.

  t1 ::= .t1a | .t1b.
  t2 ::= .t2a | .t2b.
  t3 ::= .t3a | .t3b.

  -- the regression: a dictionary member bound by name to a *constrained*
  -- let-bound function. The resolver eta-expands it to a lambda, which must
  -- still become a theta slot, not a promoted global function.
  public implementation raises exception |= coercion[string,t1] =>
    let{
      cnv:(string) => t1 throws exception.
      cnv(S) => valof{
	if S=="a" then
	  valis .t1a
	else
	  throw .exception("no t1 for [#(S)]")
      }
    } in {
      _coerce = cnv
    }

  -- neighbour: unconstrained implementation, member bound by name
  public implementation coercion[string,t2] =>
    let{
      cnv:(string) => t2.
      cnv(S) => (S=="a" ?? .t2a || .t2b).
    } in {
      _coerce = cnv
    }

  -- neighbour: constrained implementation, unconstrained let-bound function
  public implementation raises exception |= coercion[string,t3] =>
    let{
      cnv:(string) => t3.
      cnv(S) => (S=="a" ?? .t3a || .t3b).
    } in {
      _coerce = cnv
    }

  implementation display[t1] => {
    disp(.t1a) => "t1a".
    disp(.t1b) => "t1b".
  }

  implementation display[t2] => {
    disp(.t2a) => "t2a".
    disp(.t2b) => "t2b".
  }

  implementation display[t3] => {
    disp(.t3a) => "t3a".
    disp(.t3b) => "t3b".
  }

  -- a module-level var def whose value is a lambda still becomes a function
  f:(integer)=>integer.
  f = (X) => X+1.

  main:(){}
  main(){
    assert f(3)==4;
    show "a"::t2;
    try{
      show "a"::t1;
      show "a"::t3;
      show "z"::t1
    } catch {
      (M:exception) do { show "caught $(M)" }
    }
  }
}
