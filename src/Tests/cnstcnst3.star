test.cnstcnst3{
  import star.
  import star.assert.

  public tryParse: all x ~~ (raises exception |= coercion[string,x]) |= (string)=>option[x].
  tryParse(S) => valof{
    try{
      valis .some(S::x)
    } catch {
      (_:exception) do valis .none
    }
  }

  tryFloat:(string)=>option[float].
  tryFloat(S) => tryParse(S).

  tryStr:(string)=>option[string].
  tryStr(S) => tryParse(S).

  tryFlt:(string)=>option[float].
  tryFlt(S) => valof {
    try{
      valis .some(S::float)
    } catch {
      (_:exception) do valis .none
    }
  }

  public _main:(cons[string])=>integer.
  _main(_) => valof{
    assert tryFloat("not a number") == .none;
    assert tryFloat("3.14") == .some(3.14);
    assert tryFlt("not a number") == .none;
    assert tryFlt("3.14") == .some(3.14);
    assert tryStr("hello") == .some("hello");
    Outer = (try tryFloat("bad") catch { (_:exception) => .some(-1.0) });
    assert Outer == .none;
    showMsg("tryParse bad input: $(tryFloat("not a number"))");
    valis 0
  }
}
