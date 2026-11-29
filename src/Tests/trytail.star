test.trytail{
  import star.
  import star.assert.

  h:(integer)=>integer.
  h(X) => X+1.

  -- the try expression is the whole function body, so the *handler* is in tail
  -- position: gencode.star propagates Last into it (gencode.star:308)
  f:(integer)=>integer.
  f(X) => (try _int_div(100,X) catch { (_:errorCode) => h(X) }).

  main:(){}
  main(){
    assert f(5)==20;
    assert f(0)==1;
    show f(5);
    show f(0)
  }
}
