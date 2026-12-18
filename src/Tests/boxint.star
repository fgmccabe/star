test.boxint{
  import star.
  import star.assert.
  import star.bits.

  -- Prevent constant folding when exercising runtime arithmetic and JIT paths
  id:(integer) => integer.
  id(X) => X.

  -- Exercise sCInt and sICase with both small and boxed integer literals
  classify:(integer) => string.
  classify(0) => "zero".
  classify(1) => "one".
  classify(2305843009213693951) => "maxSmall".
  classify(2305843009213693952) => "firstBoxPos".
  classify(-2305843009213693952) => "minSmall".
  classify(-2305843009213693953) => "firstBoxNeg".
  classify(9223372036854775807) => "maxInt".
  classify(-9223372036854775807) => "minIntPlus1".
  classify(_) => "other".

  -- Self-comparison and self-ops on boxed values
  selfEq:(integer) => boolean.
  selfEq(X) => X == X.

  selfLt:(integer) => boolean.
  selfLt(X) => X < X.

  selfGe:(integer) => boolean.
  selfGe(X) => X >= X.

  selfSub:(integer) => integer.
  selfSub(X) => X - X.

  selfXor:(integer) => integer.
  selfXor(X) => X .^. X.

  selfAnd:(integer) => integer.
  selfAnd(X) => X .&. X.

  selfOr:(integer) => integer.
  selfOr(X) => X .|. X.

  -- GC stress test keeping many live locals across boxed-integer allocations
  gcStress:(integer, integer, integer, (string, integer), (integer, integer)) => integer.
  gcStress(0, Acc, Base, (Tag, K), (P1, P2)) => valof{
    assert(Tag == "keep");
    assert(K == 77);
    assert(P1 == Base);
    assert(P2 == Base + 1);
    valis Acc
  }
  gcStress(N, Acc, Base, Pair1, Pair2) => valof{
    A = Base + N;          -- boxed
    B = Base - N;          -- boxed (or unboxed near boundary)
    C = (A - Base) + (Base - B); -- unboxes back to 2*N
    D = A .^. Base;
    E = D .^. Base;        -- equals A (boxed)
    assert(E == A);
    valis gcStress(N - 1, Acc + C, Base, Pair1, Pair2)
  }

  idF:(float) => float.
  idF(X) => X.

  checkFltRoundTrip:(float, integer){}.
  checkFltRoundTrip(F, Expected){
    B = _float_bits(idF(F));
    assert(B == Expected);
    assert(_float_bits(_bits_float(B)) == Expected)
  }

  main:(){}.
  main(){
    MaxSmall = id((1 .<<. 61) - 1);       -- 2305843009213693951 (largest 62-bit signed)
    MinSmall = id(0 - (1 .<<. 61));       -- -2305843009213693952 (smallest 62-bit signed)
    FirstBoxPos = id(MaxSmall + 1);       -- 2305843009213693952 (2^61, boxed)
    FirstBoxNeg = id(MinSmall - 1);       -- -2305843009213693953 (-2^61 - 1, boxed)
    MaxInt = id(9223372036854775807);     -- INT64_MAX (2^63 - 1, boxed)
    MinInt = id(-9223372036854775807 - 1); -- INT64_MIN (-2^63, boxed)

    -- Literals and bigsmall bounds
    assert(MaxSmall == 2305843009213693951);
    assert(MinSmall == -2305843009213693952);
    assert(FirstBoxPos == 2305843009213693952);
    assert(FirstBoxNeg == -2305843009213693953);
    assert((largest:integer) == MaxInt);
    assert((smallest:integer) == MinInt);

    -- Unboxed <-> boxed canonicalization across + and -
    assert(MaxSmall + 1 == FirstBoxPos);
    assert(FirstBoxPos - 1 == MaxSmall);
    assert(MinSmall - 1 == FirstBoxNeg);
    assert(FirstBoxNeg + 1 == MinSmall);
    assert(id(0) - MinSmall == FirstBoxPos);
    assert(id(-1) - MinSmall == MaxSmall);
    assert(MaxSmall + MaxSmall == (1 .<<. 62) - 2);
    assert(MinSmall + MinSmall == -(1 .<<. 62));
    assert(MaxInt + 1 == MinInt);
    assert(MinInt - 1 == MaxInt);
    assert(FirstBoxPos - FirstBoxPos == 0);
    assert(FirstBoxNeg - FirstBoxNeg == 0);
    assert(MaxInt - MaxInt == 0);
    assert(MinInt - MinInt == 0);

    -- Multiplication, division, modulo
    P31 = id(1 .<<. 31);
    P62 = id(P31 * P31);
    assert(P62 == (1 .<<. 62));
    try {
      assert(P62 / 4 == (1 .<<. 60));
      assert(FirstBoxPos / 2 == (1 .<<. 60));
      assert(FirstBoxPos % 3 == 2);
      assert((0 - FirstBoxPos) % 3 == -2);
      assert(MaxInt / 2 == 4611686018427387903);
      assert(MaxInt % 2 == 1);
      assert(MinInt / (-1) == MinInt);
      assert(MinInt % (-1) == 0);
    } catch {
      | (_:exception) do assert(.false)
    };

    -- Divide by zero with boxed dividend
    DivZeroCaught = valof{
      try {
        _ = FirstBoxPos / id(0);
        valis .false
      } catch {
        | (_:exception) do valis .true
      }
    };
    assert(DivZeroCaught);

    -- Absolute value (including -(-2^61) boxing and INT64_MIN wrap)
    assert(_int_abs(MinSmall) == FirstBoxPos);
    assert(_int_abs(MinSmall + 1) == MaxSmall);
    assert(_int_abs(FirstBoxNeg) == FirstBoxPos + 1);
    assert(_int_abs(FirstBoxPos) == FirstBoxPos);
    assert(_int_abs(MaxInt) == MaxInt);
    assert(_int_abs(MinInt) == MinInt);

    -- Bitwise ops across unboxed/boxed boundaries
    assert((FirstBoxPos .|. 5) == FirstBoxPos + 5);
    assert((FirstBoxPos .&. 255) == 0);
    assert((FirstBoxPos .^. FirstBoxPos) == 0);
    assert((FirstBoxPos .^. (FirstBoxPos + 7)) == 7);
    assert((MaxInt .&. FirstBoxPos) == FirstBoxPos);
    assert((.~. MaxSmall) == MinSmall);
    assert((.~. MinSmall) == MaxSmall);
    assert((.~. FirstBoxPos) == 0 - FirstBoxPos - 1);
    assert((.~. (.~. FirstBoxPos)) == FirstBoxPos);
    assert((.~. MaxInt) == MinInt);
    assert((.~. MinInt) == MaxInt);

    -- Shifts across 62/64-bit boundaries
    assert((id(1) .<<. 61) == FirstBoxPos);
    assert((id(1) .<<. 63) == MinInt);
    assert((MinInt .>>. 63) == 1);
    assert((MinInt .>>>. 63) == -1);
    assert((id(-1) .>>. 1) == MaxInt);
    assert((FirstBoxPos .>>. 1) == (1 .<<. 60));

    -- Comparisons: unboxed vs boxed, boxed vs unboxed, boxed vs boxed, self
    assert(MinInt < FirstBoxNeg);
    assert(FirstBoxNeg < MinSmall);
    assert(MinSmall < 0);
    assert(0 < MaxSmall);
    assert(MaxSmall < FirstBoxPos);
    assert(FirstBoxPos < MaxInt);
    assert(MaxInt >= FirstBoxPos);
    assert(FirstBoxPos >= MaxSmall);
    assert(MinSmall >= FirstBoxNeg);
    assert(FirstBoxNeg >= MinInt);
    assert(~(FirstBoxPos < MaxSmall));
    assert(~(MaxSmall >= FirstBoxPos));
    assert(~(FirstBoxNeg >= MinSmall));
    assert(selfEq(FirstBoxPos));
    assert(selfEq(MinInt));
    assert(~selfLt(FirstBoxPos));
    assert(~selfLt(MinInt));
    assert(selfGe(FirstBoxPos));
    assert(selfGe(MinInt));
    assert(selfSub(FirstBoxPos) == 0);
    assert(selfXor(FirstBoxPos) == 0);
    assert(selfAnd(FirstBoxPos) == FirstBoxPos);
    assert(selfOr(FirstBoxPos) == FirstBoxPos);

    -- Pattern matching (sICase + sCInt) on small and boxed integer literals
    assert(classify(id(0)) == "zero");
    assert(classify(id(1)) == "one");
    assert(classify(MaxSmall) == "maxSmall");
    assert(classify(FirstBoxPos) == "firstBoxPos");
    assert(classify(MinSmall) == "minSmall");
    assert(classify(FirstBoxNeg) == "firstBoxNeg");
    assert(classify(MaxInt) == "maxInt");
    assert(classify(MinInt + 1) == "minIntPlus1");
    assert(classify(FirstBoxPos + 42) == "other");
    assert(classify(MinInt) == "other");

    -- String formatting, parsing, and bigint round-trip
    assert(MaxInt::string == "9223372036854775807");
    assert(MinInt::string == "-9223372036854775808");
    assert(FirstBoxPos::string == "2305843009213693952");
    assert(FirstBoxNeg::string == "-2305843009213693953");
    try {
      assert(("9223372036854775807"::integer) == MaxInt);
      assert(("-9223372036854775808"::integer) == MinInt);
      assert(((MaxSmall::bigint)::integer) == MaxSmall);
      assert(((FirstBoxPos::bigint)::integer) == FirstBoxPos);
      assert(((MaxInt::bigint)::integer) == MaxInt);
      assert(((MinSmall::bigint)::integer) == MinSmall);
      assert(((FirstBoxNeg::bigint)::integer) == FirstBoxNeg);
      assert(((MinInt::bigint)::integer) == MinInt);
      -- Canonical 1-limb int<->bigint conversion and -2^(32k-1) bigint multiply
      assert((id(0)::bigint) == 0b0);
      assert((id(-1)::bigint) == -0b1);
      assert((id(-2147483648)::bigint) == -0b2147483648);
      assert(((-0b1)::integer) == -1);
      assert(((-0b2147483648)::integer) == -2147483648);
      assert(((-0b2147483648) * (-0b1)) == 0b2147483648);
      assert(((-0b2147483648) * (-0b2147483648)) == 0b4611686018427387904);
    } catch {
      | (_:exception) do assert(.false)
    };

    -- Lossless 64-bit IEEE-754 float bit round-trip
    checkFltRoundTrip(1.0, 4607182418800017408);
    checkFltRoundTrip(-1.0, -4616189618054758400);
    checkFltRoundTrip(1.0e19, 4891288408196988160);
    checkFltRoundTrip(1.7976931348623157e308, 9218868437227405311);
    checkFltRoundTrip(-1.7976931348623157e308, -4503599627370497);
    checkFltRoundTrip(5.0e-324, 1);
    checkFltRoundTrip(_bits_float(MinInt), MinInt);

    -- Boundary int<->float conversions and intGCD on INT64_MAX / INT64_MIN
    Int2FltMaxOvf = valof{
      try {
        _ = _int2flt(MaxInt);
        valis .false
      } catch {
        | (_:errorCode) do valis .true
      }
    };
    assert(Int2FltMaxOvf);

    try {
      assert(_flt_eq(_int2flt(MinInt), -9223372036854775808.0));
      assert(_flt2int(-9223372036854775808.0) == MinInt);
      assert(_int_gcd(MinInt, 2) == 2);
      assert(_int_gcd(2, MinInt) == 2);
    } catch {
      | (_:errorCode) do assert(.false)
    };

    Flt2Int2p63Ovf = valof{
      try {
        _ = _flt2int(9223372036854775808.0);
        valis .false
      } catch {
        | (_:errorCode) do valis .true
      }
    };
    assert(Flt2Int2p63Ovf);

    GcdMinOvf = valof{
      try {
        _ = _int_gcd(MinInt, MinInt);
        valis .false
      } catch {
        | (_:errorCode) do valis .true
      }
    };
    assert(GcdMinOvf);

    -- GC stress test across 200,000 boxed allocations with live register locals
    N = 200000;
    Total = gcStress(N, 0, FirstBoxPos, ("keep", 77), (FirstBoxPos, FirstBoxPos + 1));
    assert(Total == N * (N + 1))
  }
}
