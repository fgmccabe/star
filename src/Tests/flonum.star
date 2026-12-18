test.flonum{
  import star.
  import star.assert.
  import star.bits.

  -- Prevent constant folding when exercising runtime arithmetic and JIT paths
  idF:(float) => float.
  idF(X) => X.

  idI:(integer) => integer.
  idI(X) => X.

  -- Exercise sCFlt with both unboxed flonum and boxed float literals
  classify:(float) => string.
  classify(0.0) => "zero".
  classify(1.0) => "one".
  classify(2.0) => "two".
  classify(-3.5) => "negThreeHalf".
  classify(1.0e100) => "bigPos".
  classify(-1.0e100) => "bigNeg".
  classify(1.0e-100) => "tinyPos".
  classify(_) => "other".

  checkBits:(integer){}.
  checkBits(Bits){
    F = idF(_bits_float(Bits));
    assert(_float_bits(F) == Bits);
    -- Adding -0.0 preserves exact bits for non-NaN non-zero values; test identity via tuple roundtrip
    (F2, _) = (F, 1);
    assert(_float_bits(F2) == Bits)
  }

  -- Tight unboxed flonum loop keeping float accumulators in registers (no safepoints)
  sumLoop:(integer, float, float) => float.
  sumLoop(0, Acc, _) => Acc.
  sumLoop(N, Acc, Step) => sumLoop(N - 1, Acc + Step, Step).

  -- GC stress test mixing unboxed flonums, boxed floats, and live heap tuples
  gcStress:(integer, float, float, float, (string, float), (float, float)) => float throws exception.
  gcStress(0, Acc, Big, Small, (Tag, K), (P1, P2)) => valof{
    assert(Tag == "keep");
    assert(K == 3.5);
    assert(P1 == Big);
    assert(P2 == Small);
    valis Acc
  }
  gcStress(N, Acc, Big, Small, Pair1, Pair2) => valof{
    A = Big * 1.0000001;         -- boxed
    B = A / 1.0000001;           -- boxed
    C = B * Small;               -- boxed * boxed -> unboxed (~1.0)
    D = _flt_abs(0.0 - C);       -- unboxed
    E = _flt_fma(D, 2.0, -2.0);  -- unboxed (~0.0)
    assert(D > 0.5 && D < 1.5);
    valis gcStress(N - 1, Acc + (D - E), Big, Small, Pair1, Pair2)
  }

  main:(){}.
  main(){
    MinInt = idI(-9223372036854775807 - 1);

    -- Bit-exact preservation across all flonum and boxed boundaries
    checkBits(0);                         -- +0.0 (flonum tag 3)
    checkBits(MinInt);                    -- -0.0 (flonum tag 11)
    checkBits(0x3ff0000000000000);        -- +1.0
    checkBits(0x3ff0000000000000 .|. MinInt); -- -1.0
    checkBits(0x4000000000000000);        -- +2.0 (top3 == 4 boundary)
    checkBits(0x4000000000000000 .|. MinInt); -- -2.0
    checkBits(0x3000000000000001);        -- smallest positive flonum: 2^-255 * (1 + 2^-52)
    checkBits(0x3000000000000001 .|. MinInt); -- smallest negative flonum
    checkBits(0x3fffffffffffffff);        -- largest top3 == 3 positive flonum
    checkBits(0x3fffffffffffffff .|. MinInt); -- largest top3 == 3 negative flonum
    checkBits(0x4fffffffffffffff);        -- largest positive flonum: (1 - 2^-53) * 2^257
    checkBits(0x4fffffffffffffff .|. MinInt); -- largest negative flonum
    checkBits(0x3000000000000000);        -- +2^-255 (boxed collision guard)
    checkBits(0x3000000000000000 .|. MinInt); -- -2^-255 (boxed collision guard)
    checkBits(0x2fffffffffffffff);        -- just below flonum range (+)
    checkBits(0x5000000000000000);        -- +2^257 (just above flonum range)
    checkBits(0x5000000000000000 .|. MinInt); -- -2^257
    checkBits(1);                         -- smallest positive subnormal (5e-324)
    checkBits(0x7fefffffffffffff);        -- DBL_MAX
    checkBits(0x7ff0000000000000);        -- +Inf
    checkBits(0x7ff0000000000000 .|. MinInt); -- -Inf
    checkBits(0x7ff8000000000000);        -- NaN

    -- Signed zero behavior
    PZero = idF(0.0);
    NZero = idF(_bits_float(MinInt));
    assert(_float_bits(PZero) == 0);
    assert(_float_bits(NZero) == MinInt);
    assert(PZero == NZero);
    assert(~(PZero < NZero));
    assert(PZero >= NZero);
    assert(_float_bits(_flt_abs(NZero)) == 0);
    assert(_float_bits(idF(-1.0) * PZero) == MinInt);
    try {
      assert(_float_bits(PZero / idF(-1.0)) == MinInt)
    } catch {
      | (_:exception) do assert(.false)
    };

    -- Arithmetic crossing unboxed <-> boxed boundaries
    E50 = idF(1.0e50);
    Em50 = idF(1.0e-50);
    E100 = idF(E50 * E50);      -- unboxed * unboxed -> boxed (1e100)
    Em100 = idF(Em50 * Em50);   -- unboxed * unboxed -> boxed (1e-100)
    assert(E100 == 1.0e100);
    assert(Em100 == 1.0e-100);
    try {
      Back50 = E100 / E50;      -- boxed / unboxed -> unboxed (1e50)
      assert(Back50 == 1.0e50);
      BackM50 = Em100 * E50;    -- boxed * unboxed -> unboxed (1e-50)
      assert(BackM50 == 1.0e-50);
      OneFromBig = E100 * Em100; -- boxed * boxed -> unboxed (1.0)
      assert(OneFromBig > 0.999999999999 && OneFromBig < 1.000000000001);

      -- Exact 2^-255 and 2^257 transitions
      PowM255 = idF(_bits_float(0x3000000000000000));
      PowM254 = PowM255 * idF(2.0); -- boxed -> unboxed
      assert(_float_bits(PowM254) == 0x3010000000000000);
      assert(_float_bits(PowM254 / idF(2.0)) == 0x3000000000000000); -- unboxed -> boxed

      Pow257 = idF(_bits_float(0x5000000000000000));
      Pow256 = Pow257 / idF(2.0); -- boxed -> unboxed
      assert(_float_bits(Pow256) == 0x4ff0000000000000);
      assert(_float_bits(Pow256 * idF(2.0)) == 0x5000000000000000); -- unboxed -> boxed

      -- Modulo on unboxed and boxed floats
      assert(idF(7.5) % idF(2.0) == 1.5);
      assert(E100 % E100 == 0.0);
      assert((E100 + E100) % E100 == 0.0);
    } catch {
      | (_:exception) do assert(.false)
    };

    -- FMA and abs across unboxed/boxed
    assert(_flt_fma(idF(2.0), idF(3.0), idF(4.5)) == 10.5);
    assert(_flt_fma(E50, E50, idF(0.0)) == 1.0e100);
    FmaUnbox = _flt_fma(E100, Em100, idF(2.5));
    assert(FmaUnbox > 3.499999999999 && FmaUnbox < 3.500000000001);
    assert(_flt_abs(idF(-3.25)) == 3.25);
    assert(_flt_abs(idF(0.0) - E100) == 1.0e100);
    assert(_flt_abs(idF(_bits_float(0x3000000000000000 .|. MinInt))) == _bits_float(0x3000000000000000));

    -- Comparisons across unboxed, boxed, Inf, and NaN
    PInf = idF(_bits_float(0x7ff0000000000000));
    NInf = idF(_bits_float(0x7ff0000000000000 .|. MinInt));
    Nan = idF(_bits_float(0x7ff8000000000000));
    assert(NInf < (0.0 - E100));
    assert((0.0 - E100) < idF(-2.0));
    assert(idF(-2.0) < NZero);
    assert(PZero < Em100);
    assert(Em100 < idF(1.0));
    assert(idF(1.0) < E100);
    assert(E100 < PInf);
    assert(PInf >= E100);
    assert(E100 >= idF(1.0));
    assert(~(Nan == Nan));
    assert(~(Nan == PZero));
    assert(~(Nan < PZero));
    assert(~(Nan >= PZero));
    assert(~(PZero < Nan));
    assert(~(PZero >= Nan));

    -- Pattern matching (sCFlt) on unboxed and boxed literals
    assert(classify(idF(0.0)) == "zero");
    assert(classify(NZero) == "zero");
    assert(classify(idF(1.0)) == "one");
    assert(classify(idF(2.0)) == "two");
    assert(classify(idF(-3.5)) == "negThreeHalf");
    assert(classify(idF(1.0e100)) == "bigPos");
    assert(classify(idF(0.0) - idF(1.0e100)) == "bigNeg");
    assert(classify(idF(1.0e-100)) == "tinyPos");
    -- Dynamic boxed value (E50 * E50 differs from 1.0e100 by 1 ULP, while 1.0e100 + 0.0 is exact)
    assert(classify(idF(1.0e100) + idF(0.0)) == "bigPos");
    assert(classify(idF(42.0)) == "other");
    assert(classify(Nan) == "other");

    -- Divide and modulo by zero (both +0.0 and -0.0 divisors, unboxed and boxed dividends)
    DivZ1 = valof{
      try {
        _ = idF(1.0) / PZero;
        valis .false
      } catch {
        | (_:exception) do valis .true
      }
    };
    assert(DivZ1);

    DivZ2 = valof{
      try {
        _ = E100 / NZero;
        valis .false
      } catch {
        | (_:exception) do valis .true
      }
    };
    assert(DivZ2);

    ModZ = valof{
      try {
        _ = E100 % PZero;
        valis .false
      } catch {
        | (_:exception) do valis .true
      }
    };
    assert(ModZ);

    -- Formatting, parsing, and hashing
    assert((idF(3.5)::string) == "3.5");
    assert((idF(-2.0)::string) == "-2.0");
    assert((idF(1.0e100)::string) == "1.0E100");
    try {
      assert(("3.5"::float) == 3.5);
      assert(("1e100"::float) == 1.0e100);
      assert(("1e-100"::float) == 1.0e-100);
    } catch {
      | (_:exception) do assert(.false)
    };
    assert(hash(idF(3.5)) == hash(3.5));
    assert(hash(idF(1.0e100) + idF(0.0)) == hash(1.0e100));

    -- Tight unboxed loop (register-resident flonum arithmetic)
    assert(sumLoop(100000, 0.0, 0.25) == 25000.0);

    -- GC stress test mixing unboxed and boxed floats with live heap values
    try {
      Res = gcStress(200000, 0.0, E100, Em100, ("keep", 3.5), (E100, Em100));
      assert(Res > 199999.0 && Res < 200001.0)
    } catch {
      | (_:exception) do assert(.false)
    }
  }
}
