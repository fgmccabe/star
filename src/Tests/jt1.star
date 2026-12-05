test.jt1{
  import star.
  import star.assert.

  fct:(integer)=>integer.
  fct(0)=>1.
  fct(N)=>_int_times(N,fct(_int_minus(N,1))).

  main:(){}.
  main(){
    assert fct(3)==6;
    assert fct(4)==24;
  }
}
    
