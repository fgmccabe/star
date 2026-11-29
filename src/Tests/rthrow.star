test.rthrow{
  stopped ::= .stopped.

  -- Counts up, suspending each value, forever. Has no handler of its own,
  -- so a thrown resume unwinds straight through it.
  --
  -- This test does NOT distinguish ResumeThrow from a plain Throw: `throw V
  -- resume F` also parses as `F resume (throw V)`, and a compiler that reads it
  -- that way throws in the resumer before touching the fiber - same output.
  -- Check the SSA (-di) for ResumeThrow. A test that really separates the two
  -- needs the fiber's own handler to get first refusal, which the engine does
  -- not do yet (the resumer's token does not match the fiber's frames).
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
      throw .stopped resume F;
      _logmsg("NOT REACHED")
    } catch {
      (E:stopped) do {
        _logmsg("thrown resume surfaced in the resumer")
      }
    }
  }
}
