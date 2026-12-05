test.prcraise{
  stopped ::= .stopped.

  -- A procedure lambda whose expected type carries a raises constraint, so the
  -- checker gives the .prc node a constrained type and resolve has to prepend
  -- the token parameter.
  main:(){}.
  main(){
    try{
      p:raises stopped |= (integer){};
      p = (Y){ throw .stopped };
      p(-1);
      _logmsg("NOT REACHED")
    } catch {
      (E:stopped) do { _logmsg("caught from a procedure lambda") }
    }
  }
}
