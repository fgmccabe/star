test.jt{
  import star.
  import star.assert.

  inc42:(integer)=>integer.
  inc42(X) => _int_plus(X,42).

  main:(){}.
  main(){
    assert inc42(0)==42;
    assert inc42(3)==45;
  }
}
    
