test.thrwexp2{
  stopped ::= .stopped.

  -- throw in expression position whose token comes from an enclosing try in
  -- the *same* function (a local), not from a raises parameter.
  main:(){}.
  main(){
    try{
      X = throw .stopped;
      _logmsg("NOT REACHED")
    } catch {
      (E:stopped) do {
        _logmsg("caught expression-position throw with a try-local token")
      }
    }
  }
}
