test.fmod{
  import star.
  import star.assert.

  /* Regression coverage for JIT sFMod lowering (delegated to the C fltMod helper on
     both ARM64 and X86_64): exercises sign combinations, large quotients where
     |a/b| >= 2^63, Inf/NaN/-0.0, and live-operand register reuse. */

  chk:(float,float,float)=>boolean.
  chk(A,B,Expect) => valof{
    try{
      R = A % B;
      D = R - Expect;
      valis D < 1.0e-9 && D > -1.0e-9
    } catch {
      .exception(_) do valis .false
    }
  }

  /* Exercises readOperandRegister's reuse path for sFMod/sFDiv/sFAbs: X is a live,
     register-resident variable used directly as an operand of three different float
     ops in a row -- must not be corrupted by an earlier op reusing its register (these
     ops are read-only through their operand register, so there is no aliasing hazard
     the way there is for the destructive integer ops, but the reuse path itself needs
     exercising, not just derivation-by-eye). */
  reuseCheck:(float)=>boolean.
  reuseCheck(X) => valof{
    try{
      M = X % 3.0;
      Dv = X / 4.0;
      Ab = _flt_abs(X);
      valis (M - 1.0 < 1.0e-9 && M - 1.0 > -1.0e-9) &&
            (Dv - 2.5 < 1.0e-9 && Dv - 2.5 > -1.0e-9) &&
            (Ab - 10.0 < 1.0e-9 && Ab - 10.0 > -1.0e-9)
    } catch {
      .exception(_) do valis .false
    }
  }

  divZeroMod:(float)=>boolean.
  divZeroMod(X) => valof{
    try{
      _ = X % 0.0;
      valis .false
    } catch {
      .exception(_) do valis .true
    }
  }

  divNegZeroMod:(float)=>boolean.
  divNegZeroMod(X) => valof{
    try{
      _ = X % (-0.0);
      valis .false
    } catch {
      .exception(_) do valis .true
    }
  }

  divZeroDiv:(float)=>boolean.
  divZeroDiv(X) => valof{
    try{
      _ = X / 0.0;
      valis .false
    } catch {
      .exception(_) do valis .true
    }
  }

  divNegZeroDiv:(float)=>boolean.
  divNegZeroDiv(X) => valof{
    try{
      _ = X / (-0.0);
      valis .false
    } catch {
      .exception(_) do valis .true
    }
  }

  nanDivNoThrow:(float,float)=>boolean.
  nanDivNoThrow(X,Nan) => valof{
    try{
      R = X / Nan;
      -- Only NaN fails both >= 0.0 and <= 0.0.
      valis ~_flt_ge(R, 0.0) && ~_flt_ge(0.0, R)
    } catch {
      .exception(_) do valis .false
    }
  }

  nanModNoThrow:(float,float)=>boolean.
  nanModNoThrow(X,Nan) => valof{
    try{
      R = X % Nan;
      valis ~_flt_ge(R, 0.0) && ~_flt_ge(0.0, R)
    } catch {
      .exception(_) do valis .false
    }
  }

  smallModBounds:(float,float)=>boolean.
  smallModBounds(A,B) => valof{
    try{
      R = A % B;
      valis R > 0.0 && R < B
    } catch {
      .exception(_) do valis .false
    }
  }

  main:(){}.
  main(){
    try{
      _jit_compile("#(__pkg__)@chk", 3);
      _jit_compile("#(__pkg__)@reuseCheck", 1);
      _jit_compile("#(__pkg__)@divZeroMod", 1);
      _jit_compile("#(__pkg__)@divNegZeroMod", 1);
      _jit_compile("#(__pkg__)@divZeroDiv", 1);
      _jit_compile("#(__pkg__)@divNegZeroDiv", 1);
      _jit_compile("#(__pkg__)@nanDivNoThrow", 2);
      _jit_compile("#(__pkg__)@nanModNoThrow", 2);
      _jit_compile("#(__pkg__)@smallModBounds", 2)
    } catch {
      (_:errorCode) do { assert .false }
    };

    assert chk(7.0, 2.0, 1.0);
    assert chk(-7.0, 2.0, -1.0);
    assert chk(7.0, -2.0, 1.0);
    assert chk(-7.0, -2.0, -1.0);
    assert chk(5.5, 2.5, 0.5);
    assert chk(1.5, 0.5, 0.0);
    assert chk(10.0, 3.0, 1.0);
    assert chk(0.0, 5.0, 0.0);

    -- Large quotients (|a/b| >= 2^53 and >= 2^63) and Inf/NaN/-0.0 edge cases.
    assert chk(1.0e16, 3.0, 1.0);
    assert chk(1.0e20, 3.0, 1.0);
    assert smallModBounds(1.0, 1.0e-20);

    Inf = 1.0e308 * 10.0;
    Nan = Inf - Inf;
    assert chk(1.0, Inf, 1.0);
    assert nanDivNoThrow(1.0, Nan);
    assert nanModNoThrow(1.0, Nan);

    assert reuseCheck(10.0);

    assert divZeroMod(5.0);
    assert divNegZeroMod(5.0);
    assert divZeroDiv(5.0);
    assert divNegZeroDiv(5.0)
  }
}
