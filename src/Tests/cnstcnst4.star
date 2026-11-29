test.cnstcnst4{
  import star.
  import star.assert.
  import test.cnstcnst3.

  -- Forwarding & cross-module
  forwardParse: all x ~~ (raises exception |= coercion[string,x]) |= (string)=>option[x].
  forwardParse(S) => tryParse(S).

  -- Multiple prerequisites
  contract all x ~~ parseShow[x] ::= {
    pShow:(string,x) => string
  }

  implementation raises exception, display[float] |= parseShow[float] => {
    pShow(S,_) => "flt:$(S::float)"
  }

  implementation display[integer] |= parseShow[integer] => {
    pShow(_,N) => "int:$(N)"
  }

  implementation parseShow[string] => {
    pShow(S,_) => "str:"++S
  }

  runParseShow: all x ~~ display[x], (raises exception, display[x] |= parseShow[x]) |= (string,x) => string.
  runParseShow(S,Fallback) => valof{
    try{
      valis pShow(S,Fallback)
    } catch {
      (_:exception) do valis "err:$(Fallback)"
    }
  }

  -- Outer dictionary capture
  all a ~~ box[a] ::= .box(a).

  implementation all a ~~ equality[a] |= equality[box[a]] => {
    .box(X) == .box(Y) => X == Y
  }

  contract all x ~~ render[x] ::= {
    doRender:(x) => string
  }

  implementation all y ~~ display[y], raises exception |= render[box[y]] => {
    doRender(.box(V)) => valof{
      S = "$(V)";
      if S == "0" then
        throw .exception("zero");
      valis "ok:"++S
    }
  }

  safeRender: all x ~~ (raises exception |= render[x]) |= (x) => string.
  safeRender(V) => valof{
    try{
      valis doRender(V)
    } catch {
      .exception(M) do valis "caught:"++M
    }
  }

  outerRender: all x ~~ display[x] |= (x) => string.
  outerRender(V) => safeRender(.box(V)).

  -- Chained constrained implementations
  contract all x ~~ decode1[x] ::= {
    dec1:(string) => x
  }

  implementation raises exception |= decode1[float] => {
    dec1(S) => S::float
  }

  implementation all a ~~ decode1[a] |= decode1[option[a]] => {
    dec1("") => .none.
    dec1(S) => .some(dec1(S))
  }

  tryDec: all x ~~ (raises exception |= decode1[x]) |= (string) => option[x].
  tryDec(S) => valof{
    try{
      valis .some(dec1(S))
    } catch {
      (_:exception) do valis .none
    }
  }

  -- Right-nested constrained constraint
  runNestedParseShow: all x ~~ display[x], (raises exception |= (display[x] |= parseShow[x])) |= (string,x) => string.
  runNestedParseShow(S,Fallback) => valof{
    try{
      valis pShow(S,Fallback)
    } catch {
      (_:exception) do valis "err:$(Fallback)"
    }
  }

  -- Field-accessor prerequisite
  recA ::= recA{ a:integer. }.

  contract all x ~~ getA[x] ::= {
    fetchA:(x) => integer
  }

  implementation getA[recA] => {
    fetchA(R) => R.a
  }

  useGetA: all x ~~ x <~ {a:integer}, (x <~ {a:integer} |= getA[x]) |= (x) => integer.
  useGetA(R) => fetchA(R).

  -- Double-parenthesized constrained constraint
  dblParenParse: all x ~~ ((raises exception |= coercion[string,x])) |= (string)=>option[x].
  dblParenParse(S) => tryParse(S).

  -- Implementation with a constrained-constraint prerequisite & left-nested form
  contract all x ~~ safeDec[x] ::= {
    sDec:(string) => option[x]
  }

  implementation all a ~~ (raises exception |= decode1[a]) |= safeDec[box[a]] => {
    sDec(S) => valof{
      try{
        valis .some(.box(dec1(S)))
      } catch {
        (_:exception) do valis .none
      }
    }
  }

  runSafeDec: all x ~~ (raises exception |= decode1[x]), ((raises exception |= decode1[x]) |= safeDec[box[x]]) |= (string) => option[box[x]].
  runSafeDec(S) => sDec(S).

  -- Procedure with constrained constraint
  parseInto: all x ~~ (raises exception |= coercion[string,x]) |= (string, ref option[x]){}.
  parseInto(S, Out){
    try{
      Out := .some(S::x)
    } catch {
      (_:exception) do Out := .none
    }
  }

  -- Constrained-constraint dict captured by a nested lambda
  mkParser: all x ~~ (raises exception |= coercion[string,x]) |= () => ((string) => option[x]).
  mkParser() => (S) => valof{
    try{
      valis .some(S::x)
    } catch {
      (_:exception) do valis .none
    }
  }.

  -- Multiple constrained constraints on one function
  twoCon: all x,y ~~ (raises exception |= coercion[string,x]), (raises exception |= decode1[y]) |= (string,string) => (option[x],option[y]).
  twoCon(S1,S2) => valof{
    R1 = (try .some(S1::x) catch { (_:exception) => .none });
    R2 = (try .some(dec1(S2)) catch { (_:exception) => .none });
    valis (R1,R2)
  }

  public _main:(cons[string])=>integer.
  _main(_) => valof{
    -- Cross-module & forwarding tests
    assert (tryParse("2.5"):option[float]) == .some(2.5);
    assert (tryParse("bad"):option[float]) == .none;
    assert (forwardParse("7.5"):option[float]) == .some(7.5);
    assert (forwardParse("bad"):option[float]) == .none;
    assert (forwardParse("hi"):option[string]) == .some("hi");

    -- Multiple prerequisites tests
    assert runParseShow("1.5",0.0) == "flt:$(1.5)";
    assert runParseShow("nope",9.5) == "err:$(9.5)";
    assert runParseShow("ignored",42) == "int:42";
    assert runParseShow("hello","fallback") == "str:hello";

    -- Outer dictionary capture tests
    assert outerRender("hello") == "ok:$("hello")";
    assert outerRender(0) == "caught:zero";
    assert outerRender(123) == "ok:123";

    -- Chained constrained implementation tests
    assert (tryDec("2.5"):option[option[float]]) == .some(.some(2.5));
    assert (tryDec(""):option[option[float]]) == .some(.none);
    assert (tryDec("bad"):option[option[float]]) == .none;

    -- Right-nested constrained constraint tests
    assert runNestedParseShow("1.5",0.0) == "flt:$(1.5)";
    assert runNestedParseShow("nope",9.5) == "err:$(9.5)";

    -- Field-accessor prerequisite test
    assert useGetA(recA{a=77}) == 77;

    -- Double-parenthesized constrained constraint
    assert (dblParenParse("4.5"):option[float]) == .some(4.5);
    assert (dblParenParse("bad"):option[float]) == .none;

    -- Left-nested constrained constraint & constrained implementation
    assert (runSafeDec("2.5"):option[box[float]]) == .some(.box(2.5));
    assert (runSafeDec("bad"):option[box[float]]) == .none;

    -- Procedure with constrained constraint
    Out := (.none : option[float]);
    parseInto("6.25", Out);
    assert Out! == .some(6.25);
    parseInto("bad", Out);
    assert Out! == .none;

    -- Dict captured in nested lambda & first-class ref
    P : (string) => option[float];
    P = mkParser();
    assert P("8.5") == .some(8.5);
    assert P("bad") == .none;

    F : (string) => option[float];
    F = tryParse;
    assert F("9.5") == .some(9.5);
    assert F("bad") == .none;

    -- Multiple constrained constraints on one function
    assert (twoCon("1.25","2.5"):(option[float],option[float])) == (.some(1.25),.some(2.5));
    assert (twoCon("bad","2.5"):(option[float],option[float])) == (.none,.some(2.5));

    valis 0
  }
}
