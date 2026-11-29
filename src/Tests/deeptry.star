test.deeptry{
  stopped ::= .stopped.

  -- Recurse deep enough to force glueOnStack while main's try frame is live,
  -- then throw from the bottom: the unwind has to cross segment boundaries
  -- back to a try whose savedFp/savedArgs/savedSp were captured in an
  -- older segment.
  -- not a tail call, so the frames really pile up; the default stack is 256
  -- words, so a few thousand of them cross several segment boundaries
  deep:raises stopped |= (integer) => integer.
  deep(0) => throw .stopped.
  deep(N) => _int_plus(1,deep(_int_minus(N,1))).

  main:(){}.
  main(){
    try{
      _logmsg(_int2str(deep(5000)));
      _logmsg("NOT REACHED")
    } catch {
      (E:stopped) do {
        _logmsg("unwound across grown stack")
      }
    }
  }
}
