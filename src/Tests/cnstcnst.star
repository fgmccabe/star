test.cnstcnst{
  import star.

  -- What WORKS today with a constrained implementation
  -- (star.coerce has `implementation raises exception |= coercion[string,float]`).

  -- A generic coercer declaring only the leaf constraint.
  parse: all x ~~ coercion[string,x] |= (string)=>x.
  parse(S) => S::x.

  -- 1. x is pinned inside a try, so the implementation's own
  --    `raises exception` resolves against that try's token.
  inTry:()=>string.
  inTry() => valof{
    try{
      valis "in try: $(parse("3.5")+0.0)"
    } catch {
      .exception(M) do valis "in try caught $(M)"
    }
  }

  -- 2. x is pinned in a function that declares raises itself, so the
  --    obligation propagates to its caller instead.
  declared: raises exception |= ()=>float.
  declared() => parse("4.5").

  public _main:(cons[string])=>integer.
  _main(_) => valof{
    showMsg(inTry());
    try{
      showMsg("declared: $(declared())")
    } catch {
      .exception(M) do showMsg("declared caught $(M)")
    };
    valis 0
  }
}
