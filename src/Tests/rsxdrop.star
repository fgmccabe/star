test.rsxdrop{
  import star.
  import star.assert.

  -- the escape's result is discarded, so EscapeX is doing nothing but
  -- the exception check. A peephole that sees Ignored as never-read and drops
  -- every instruction writing it would drop EscapeX and lose the check.
  f:(string)=>string.
  f(S) => valof{
    try{
      Ignored = _str2int(S);
      valis "ok"
    } catch {
      (_:errorCode) do { valis "caught" }
    }
  }

  main:(){}
  main(){
    assert f("42")=="ok";
    assert f("not a number")=="caught";
    show f("not a number")
  }
}
