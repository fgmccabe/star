test.tryleak{
  import star.
  import star.assert.

  -- a valis inside a try body jumps to the valof's exit label, crossing the
  -- try's own scope and skipping its normal-exit PopTry
  f:(integer)=>integer.
  f(X) => valof{
    try{
      valis X+1
    } catch {
      (_:exception) do { valis 0 }
    }
  }

  loop:(integer,integer)=>integer.
  loop(0,A) => A.
  loop(N,A) => loop(N-1,A+f(1)).

  main:(){}
  main(){
    assert f(1)==2;
    assert loop(500,0)==1000;
    show loop(500,0)
  }
}
