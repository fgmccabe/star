test.cnstcnst2{
  import star.

  parse: all x ~~ coercion[string,x] |= (string)=>x.
  parse(S) => S::x.

  -- No try, no raises declaration. The coercion[string,float]
  -- implementation's own `raises exception` has nothing to resolve
  -- against here, so this should be a clean error.
  noTry:()=>float.
  noTry() => parse("4.5").

  public _main:(cons[string])=>integer.
  _main(_) => valof{
    showMsg("$(noTry())");
    valis 0
  }
}
