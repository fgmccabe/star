test.thrwexp{
  stopped ::= .stopped.

  -- throw in *expression* position: the function's whole body is the throw,
  -- so this goes through compExp(thrw(..)) rather than compAction(aThrow(..)).
  boom:raises stopped |= (integer) => integer.
  boom(_) => throw .stopped.

  main:(){}.
  main(){
    try{
      X = boom(3);
      _logmsg("NOT REACHED")
    } catch {
      (E:stopped) do {
        _logmsg("caught an expression-position throw")
      }
    }
  }
}
