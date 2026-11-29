test.prcraise{
  stopped ::= .stopped.

  -- A procedure lambda whose expected type carries a raises constraint, so the
  -- checker gives the .prc node a constrained type and resolve.star has to
  -- prepend the token parameter. It tested for a funType, which a procedure
  -- never has, so this reported "not a function type" and dropped the token.
  --
  -- In skip.json's sbc-test list: sbc rejects this shape outright ("cannot
  -- resolve action p = (λ(Y) do throw ...)"), the same lambda-valued
  -- constrained-definition path that makes `f: all x ~~ equality[x] |= ...`
  -- fail there. Self-hosted only until that is fixed.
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
