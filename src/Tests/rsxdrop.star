test.rsxdrop{
  import star.
  import star.assert.

  -- the escape's result is discarded, so the RSX after it is doing nothing but
  -- the exception check. A peephole that reads only the RSX's token operand
  -- sees Ignored as never-read, drops every instruction writing it - the RSX
  -- included - and loses the check, leaving RSLT abnormal for a later RSP.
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
