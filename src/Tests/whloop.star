test.whloop{
  import star.
  import star.assert.

  -- Regression tests for promoted while loops (sLoop/sLoopCont)

  -- 1. Aliased ref parameters must not be independently promoted
  aliasArgs:(ref integer, ref integer) => integer.
  aliasArgs(A, B) => valof{
    while A! < 10 do {
      B := B! + 1;
      A := A! + 1
    };
    valis A!
  }

  -- 2. Aliased local ref cells must observe each other's writes
  aliasLocals:() => integer.
  aliasLocals() => valof{
    X := 0;
    Y = X;
    while X! < 10 do {
      Y := Y! + 1;
      X := X! + 1
    };
    valis X!
  }

  -- 3. Closure capturing a local ref before the loop
  closureEscape:() => integer.
  closureEscape() => valof{
    X := 0;
    I := 0;
    inc = () => valof{ X := X! + 1; valis () };
    while I! < 10 do {
      _ = inc();
      X := X! + 10;
      I := I! + 1
    };
    valis X!
  }

  -- 4. Callee throwing to caller's try after mutating a ref parameter
  maybeBoom:(integer) => integer throws exception.
  maybeBoom(N) where N == 3 => throw .exception("boom").
  maybeBoom(N) default => N.

  mutArgThrow:(ref integer) => () throws exception.
  mutArgThrow(R) => valof{
    while R! < 10 do {
      R := R! + 1;
      _ = maybeBoom(R!)
    };
    valis ()
  }

  -- 5. Nested while breaking to an outer label must flush outer loop cells
  nestedBreakOuter:() => integer.
  nestedBreakOuter() => valof{
    I := 0;
    outer{
      while I! < 10 do {
        I := I! + 1;
        J := 0;
        while J! < 5 do {
          if J! == 2 then break outer;
          J := J! + 1
        }
      }
    };
    valis I!
  }

  -- 6. Nested labeled block breaking to an outer label
  nestedLblBreak:() => integer.
  nestedLblBreak() => valof{
    I := 0;
    outer{
      while I! < 10 do {
        I := I! + 1;
        inner{
          if I! == 4 then break outer
        }
      }
    };
    valis I!
  }

  -- 7. sCase (char/string dispatch) inside a promoted while loop
  caseInLoop:(cons[char]) => integer.
  caseInLoop(Cs) => valof{
    Cur := Cs;
    Acc := 0;
    while .cons(Ch, Rest) .= Cur! do {
      case Ch in {
        | `a` do { Acc := Acc! + 1 }
        | `b` do { Acc := Acc! + 10 }
        | `c` do { Acc := Acc! + 100 }
        | _ default do { Acc := Acc! + 1000 }
      };
      Cur := Rest
    };
    valis Acc!
  }

  -- 8. Diverging case inside a promoted while loop (all arms break/abort)
  divergingCase:(integer) => integer.
  divergingCase(X) => valof{
    I := 0;
    done{
      while I! < 10 do {
        I := I! + 1;
        case X in {
          | 1 do break done
          | _ default do {
            if I! >= 3 then break done
            else break done
          }
        }
      }
    };
    valis I!
  }

  -- 9. Multi-safepoint GC loop (exercises state->voided across back-edges & InitV liveness)
  gcLoop:(integer) => (integer, float).
  gcLoop(N) => valof{
    I := 0;
    Acc := 0;
    FAcc := 0.0;
    Lst := ([]:cons[integer]);
    while I! < N do {
      -- Multiple allocations at different depths in the loop body
      Tmp = [I!, I! + 1, I! + 2]:cons[integer];
      Acc := Acc! + size(Tmp);
      FAcc := FAcc! + 1.5;
      Lst := .cons(I!, Lst!);
      I := I! + 1
    };
    valis (size(Lst!) + Acc!, FAcc!)
  }

  -- 10. High-arity parallel swap cycle (6 promoted vars)
  swap6:(integer) => (integer,integer,integer,integer,integer,integer).
  swap6(N) => valof{
    A := 1; B := 2; C := 3; D := 4; E := 5; F := 6;
    I := 0;
    while I! < N do {
      T = A!;
      A := B!; B := C!; C := D!; D := E!; E := F!; F := T;
      I := I! + 1
    };
    valis (A!, B!, C!, D!, E!, F!)
  }

  main:(){}.
  main(){
    R = ref 0;
    assert aliasArgs(R, R) == 10;
    assert R! == 10;

    assert aliasLocals() == 10;
    assert closureEscape() == 110;

    R2 = ref 0;
    Threw := .false;
    try {
      _ = mutArgThrow(R2);
    } catch {
      (_:exception) do { Threw := .true }
    };
    assert Threw!;
    assert R2! == 3;

    assert nestedBreakOuter() == 1;
    assert nestedLblBreak() == 4;

    assert caseInLoop([`a`, `b`, `c`, `x`, `a`]) == 1112;
    assert divergingCase(1) == 1;
    assert divergingCase(2) == 1;

    (Sz, Ac) = gcLoop(2000);
    assert Sz == 8000;
    assert _flt_eq(Ac, 3000.0);
    assert swap6(6) == (1, 2, 3, 4, 5, 6);
    assert swap6(7) == (2, 3, 4, 5, 6, 1);
  }
}
