test.rthrowe{
  stopped ::= .stopped.

  -- Counts up, suspending each value, forever. No handler of its own, so a
  -- thrown resume unwinds straight through it.
  counter:(fiber[integer,integer],integer) => integer.
  counter(F,N) => valof{
    Nx = F suspend N;
    valis counter(F,Nx)
  }

  main:(){}.
  main(){
    try{
      F = _fiber(counter);
      V1 = F resume 1;
      _logmsg(_int2str(V1));
      -- `throw V resume F` on the right of a definition goes through the
      -- checker's expression clause, not its action clause
      V2 = throw .stopped resume F;
      _logmsg(_int2str(V2))
    } catch {
      (E:stopped) do {
        _logmsg("expression-position thrown resume surfaced in the resumer")
      }
    }
  }
}
