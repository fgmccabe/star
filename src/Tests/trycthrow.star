test.trycthrow{
  import star.
  import star.assert.

  stopped ::= .stopped.

  -- A conditional throw. The JIT lowers it as a branch that never falls
  -- through, and the intrinsic call it makes marks frame slots voided and
  -- releases registers on that branch alone, so the generator's view of the
  -- frame has to be rolled back around it.
  --
  -- Note what this test can and cannot catch: analyse.c already makes a Throw
  -- a safe point, so no local is register-resident across it and a wrong
  -- *value* cannot surface. What the rollback protects is the voided map and
  -- freeRegs, which only misbehave under collection - hence the allocation and
  -- the loop below. A smoke test for the shape, not a discriminator.
  g:raises stopped |= (integer) => string.
  g(X) => valof{
    A = "v$(X)";
    B = A++A;
    if X<0 then
      throw .stopped;
    valis B
  }

  f:(integer)=>string.
  f(X) => valof{
    try{
      valis g(X)
    } catch {
      (_:stopped) do { valis "stopped" }
    }
  }

  main:(){}
  main(){
    assert f(1)=="v1v1";
    assert f(-1)=="stopped";
    Tot = ref 0;
    for Ix in 1..<3000 do{
      Tot := Tot! + size(f(Ix)) + size(f(-Ix))
    };
    show Tot!
  }
}
