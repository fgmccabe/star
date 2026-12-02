test.trypop{
  import star.
  import star.assert.

  -- a valis from inside the inner try leaves *two* try scopes at once, so the
  -- one PopTry the compiler emits has to pop both frames, not just the top one
  f:(integer)=>integer.
  f(X) => valof{
    try{
      try{
        if X>0 then
          valis X*2
      } catch {
        (_:exception) do { valis -1 }
      };
      valis 0
    } catch {
      (_:exception) do { valis -2 }
    }
  }

  -- 400 iterations: a leaked frame grows FP linearly and exhausts the stack
  loop:(integer,integer)=>integer.
  loop(0,A) => A.
  loop(N,A) => loop(N-1,A+f(N)+f(0)).

  main:(){}
  main(){
    assert f(3)==6;
    assert f(0)==0;
    assert loop(400,0)==160400;
    show loop(400,0)
  }
}
