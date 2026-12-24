test.fma{
  import star.
  import star.assert.

  -- Test fma / _flt_fma (single rounding) and strict IEEE-754 unfused a*b+c

  directFma:(float,float,float)=>float.
  directFma(A,B,C) => _flt_fma(A,B,C).

  libFma:(float,float,float)=>float.
  libFma(A,B,C) => fma(A,B,C).

  mulAdd:(float,float,float)=>float.
  mulAdd(A,B,C) => _flt_plus(_flt_times(A,B), C).

  addMul:(float,float,float)=>float.
  addMul(A,B,C) => _flt_plus(C, _flt_times(A,B)).

  mulAddConst:(float,float)=>float.
  mulAddConst(A,B) => _flt_plus(_flt_times(A,B), -1.0).

  bothUsed:(float,float,float)=>(float,float).
  bothUsed(A,B,C) => let{
    P = _flt_times(A,B)
  } in (P, _flt_plus(P, C)).

  fmaLoop:(integer,float,float,float)=>float.
  fmaLoop(0,_,_,Acc) => Acc.
  fmaLoop(N,A,B,Acc) => fmaLoop(N-1,A,B,_flt_fma(A,B,Acc)).

  main:(){}.
  main(){
    assert _flt_eq(directFma(2.0, 3.0, 4.0), 10.0);
    assert _flt_eq(directFma(-2.5, 4.0, 1.5), -8.5);
    assert _flt_eq(_flt_fma(2.0, 3.0, 4.0), 10.0);

    -- Single-rounding check: binary64 0.1 * 10.0 - 1.0 is non-zero under FMA
    F = directFma(0.1, 10.0, -1.0);
    assert ~_flt_eq(F, 0.0);
    assert _flt_eq(_flt_fma(0.1, 10.0, -1.0), F);
    assert _flt_eq(libFma(0.1, 10.0, -1.0), F);
    assert _flt_eq(fma(2.0, 3.0, 4.0), 10.0);

    -- Separate _flt_times + _flt_plus stay strictly unfused (double rounding)
    assert _flt_eq(mulAdd(0.1, 10.0, -1.0), 0.0);
    assert _flt_eq(addMul(0.1, 10.0, -1.0), 0.0);
    assert _flt_eq(mulAddConst(0.1, 10.0), 0.0);

    -- Separate let-bound product stays unfused
    (P, S) = bothUsed(0.1, 10.0, -1.0);
    assert _flt_eq(P, 1.0);
    assert _flt_eq(S, 0.0);

    -- Stress GC safepoints across FMAdd allocations
    Tot = fmaLoop(10000, 1.0, 0.5, 0.0);
    assert _flt_eq(Tot, 5000.0);
  }
}
