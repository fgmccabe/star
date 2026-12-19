test.stats{
  import star.
  import star.assert.
  import star.statistics.

  main:(){}.
  main(){
    try {
      assert _flt_eq(mean([42.0]:cons[float]), 42.0);
      assert _flt_eq(mean([1.0, 2.0, 3.0, 4.0]:cons[float]), 2.5);
      assert _flt_eq(mean([0.1, 0.1, 0.1, 0.1, 0.1]:cons[float]), 0.1);

      -- Catastrophic cancellation: naive Welford gives 0.0, compensated gives 4.0/6.0
      M = mean([1.0e16, 1.0, 1.0, 1.0, 1.0, -1.0e16]:cons[float]);
      assert M == (4.0 / 6.0);
      assert ~_flt_eq(M, 0.0);

      -- Large offset with small perturbations
      Base = 1.0e12;
      Xs = [Base+1.0, Base+2.0, Base+3.0, Base+4.0]:cons[float];
      assert _flt_eq(mean(Xs), Base+2.5);

      -- Empty collection throws exception
      Threw := .false;
      try {
        _ = mean([]:cons[float]);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      -- Basic variance and stddev
      Ds = [2.0, 4.0, 4.0, 4.0, 5.0, 5.0, 7.0, 9.0]:cons[float];
      assert _flt_eq(popVariance(Ds), 4.0);
      assert _flt_eq(popStddev(Ds), 2.0);
      assert _flt_eq(variance(Ds), 32.0 / 7.0);
      assert _flt_eq(stddev(Ds), sqrt(32.0 / 7.0));

      -- Constant values have zero variance and stddev
      Cs = [0.1, 0.1, 0.1, 0.1, 0.1]:cons[float];
      assert _flt_eq(variance(Cs), 0.0);
      assert _flt_eq(popVariance(Cs), 0.0);
      assert _flt_eq(stddev(Cs), 0.0);
      assert _flt_eq(popStddev(Cs), 0.0);

      -- Large offset with small perturbations
      assert _flt_eq(variance(Xs), 5.0 / 3.0);
      assert _flt_eq(popVariance(Xs), 1.25);
      assert _flt_eq(stddev(Xs), sqrt(5.0 / 3.0));
      assert _flt_eq(popStddev(Xs), sqrt(1.25));

      -- High-cancellation stream where naive Welford loses precision
      Big := []:cons[float];
      for I in 0..<999 do {
        Big := [Base + ((I % 3)::float),..Big!]
      };
      assert _flt_eq(variance(Big!), 333.0 / 499.0);
      assert _flt_eq(popVariance(Big!), 2.0 / 3.0);
      assert _flt_eq(stddev(Big!), sqrt(333.0 / 499.0));
      assert _flt_eq(popStddev(Big!), sqrt(2.0 / 3.0));

      -- Single element: popVariance/popStddev are 0.0, sample variance/stddev throw
      Single = [42.0]:cons[float];
      assert _flt_eq(popVariance(Single), 0.0);
      assert _flt_eq(popStddev(Single), 0.0);

      Threw := .false;
      try {
        _ = variance(Single);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      Threw := .false;
      try {
        _ = stddev(Single);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      -- Empty collection throws for all variance/stddev functions
      Threw := .false;
      try {
        _ = variance([]:cons[float]);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      Threw := .false;
      try {
        _ = popVariance([]:cons[float]);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      Threw := .false;
      try {
        _ = stddev([]:cons[float]);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      Threw := .false;
      try {
        _ = popStddev([]:cons[float]);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      -- minimum and maximum
      assert _flt_eq(minimum(Ds), 2.0);
      assert _flt_eq(maximum(Ds), 9.0);
      assert minimum([30, 10, 40, 20]:cons[integer]) == 10;
      assert maximum([30, 10, 40, 20]:cons[integer]) == 40;

      -- median (1, 2, odd, even, duplicates, negatives, vector, shuffled stream, extreme, empty)
      assert _flt_eq(median(Single), 42.0);
      assert _flt_eq(median([10.0, 2.0]:cons[float]), 6.0);
      assert _flt_eq(median([2.0, 10.0]:cons[float]), 6.0);
      assert _flt_eq(median([9.0, 1.0, 5.0, 3.0, 7.0]:cons[float]), 5.0);
      assert _flt_eq(median([4.0, 1.0, 3.0, 2.0]:cons[float]), 2.5);
      assert _flt_eq(median(Cs), 0.1);
      assert _flt_eq(median([3.0, 1.0, 3.0, 2.0, 3.0, 2.0]:cons[float]), 2.5);
      assert _flt_eq(median([-5.0, -1.0, -3.0, -2.0]:cons[float]), -2.5);
      assert _flt_eq(median((([4.0, 1.0, 3.0, 2.0]:cons[float])::vect[float])), 2.5);
      assert _flt_eq(median([1.0e308, 1.0e308]:cons[float]), 1.0e308);
      assert _flt_eq(median([-1.0e308, 1.0e308]:cons[float]), 0.0);
      PInf = _bits_float(0x7ff0000000000000);
      NInf = _bits_float(-4503599627370496);
      Nan = _bits_float(0x7ff8000000000000);
      assert _flt_eq(median([PInf, PInf]:cons[float]), PInf);
      assert _flt_eq(median([NInf, NInf]:cons[float]), NInf);
      assert _flt_eq(median([NInf, -1.0]:cons[float]), NInf);
      assert _flt_eq(median([1.0, PInf]:cons[float]), PInf);
      NanMed = median([Nan, 1.0, 2.0]:cons[float]);
      assert ~_flt_eq(NanMed, NanMed);
      NanSingle = median([Nan]:cons[float]);
      assert ~_flt_eq(NanSingle, NanSingle);

      -- Shuffled 200- and 201-element streams (gcd(37, 200) = 1 -> permutation of 0..199)
      Shuf := []:cons[float];
      for I in 0..<200 do {
        Shuf := [(((I * 37) % 200)::float),..Shuf!]
      };
      assert _flt_eq(median(Shuf!), 99.5);
      assert _flt_eq(median([200.0,..Shuf!]), 100.0);

      Threw := .false;
      try {
        _ = median([]:cons[float]);
      } catch {
        (_:exception) do { Threw := .true }
      };
      assert Threw!;

      -- totalizing collections
      V = (([10, 20, 30, 40]:cons[integer])::vect[integer]);
      assert total(V) == 100;
      assert total(1..<5) == 10;
      assert total(([1.5, 2.5, 3.0]:cons[float])) == 7.0;

      -- product (integer and float, empty identity, zero, overflow, NaN)
      assert product([2, 3, 4, 5]:cons[integer]) == 120;
      assert product([]:cons[integer]) == 1;
      assert product(1..<6) == 120;
      assert product(V) == 240000;
      assert product([5, 0, 9]:cons[integer]) == 0;
      assert _flt_eq(product([1.5, 2.0, 4.0]:cons[float]), 12.0);
      assert _flt_eq(product([]:cons[float]), 1.0);
      assert _flt_eq(product([2.0, 0.0, 3.0]:cons[float]), 0.0);
      assert _flt_eq(product([1.0e200, 1.0e200]:cons[float]), PInf);
      NanProd = product([2.0, Nan]:cons[float]);
      assert ~_flt_eq(NanProd, NanProd);

      -- geometricMean (basic, overflow/underflow avoidance, zero, Inf, NaN, errors)
      assert geometricMean([1.0, 4.0]:cons[float]) == 2.0;
      assert geometricMean([2.0, 8.0]:cons[float]) == 4.0;
      assert geometricMean([4.0, 1.0, 1.0 / 32.0]:cons[float]) == 0.5;
      assert geometricMean([27.0, 27.0, 27.0]:cons[float]) == 27.0;
      HugeG := []:cons[float];
      TinyG := []:cons[float];
      for _ in 0..<100 do {
        HugeG := [1.0e200,..HugeG!];
        TinyG := [1.0e-200,..TinyG!]
      };
      assert geometricMean(HugeG!) == 1.0e200;
      assert geometricMean(TinyG!) == 1.0e-200;
      assert _flt_eq(geometricMean([2.0, 0.0, 8.0]:cons[float]), 0.0);
      assert _flt_eq(geometricMean([1.0, PInf]:cons[float]), PInf);
      NanGeo1 = geometricMean([0.0, PInf]:cons[float]);
      assert ~_flt_eq(NanGeo1, NanGeo1);
      NanGeo2 = geometricMean([Nan, 1.0]:cons[float]);
      assert ~_flt_eq(NanGeo2, NanGeo2);

      Threw := .false;
      try { _ = geometricMean([]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = geometricMean([-1.0, 4.0]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = geometricMean([0.0, -1.0]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;

      -- covariance, popCovariance, correlation, linearRegression, forecast
      Line = [(1.0, 5.0), (2.0, 7.0), (3.0, 9.0), (4.0, 11.0)]:cons[(float,float)];
      assert _flt_eq(covariance(Line), 10.0 / 3.0);
      assert _flt_eq(popCovariance(Line), 2.5);
      assert _flt_eq(correlation(Line), 1.0);
      (LSlope, LInt) = linearRegression(Line);
      assert _flt_eq(LSlope, 2.0);
      assert _flt_eq(LInt, 3.0);
      assert _flt_eq(forecast(Line, 10.0), 23.0);

      NegLine = [(1.0, 10.0), (2.0, 8.0), (3.0, 6.0)]:cons[(float,float)];
      assert _flt_eq(covariance(NegLine), -2.0);
      assert _flt_eq(popCovariance(NegLine), -4.0 / 3.0);
      assert _flt_eq(correlation(NegLine), -1.0);

      Orth = [(0.0, 1.0), (1.0, 0.0), (0.0, -1.0), (-1.0, 0.0)]:cons[(float,float)];
      assert _flt_eq(covariance(Orth), 0.0);
      assert _flt_eq(correlation(Orth), 0.0);

      Pts = [(1.0, 2.0), (2.0, 3.0), (3.0, 5.0), (4.0, 4.0), (5.0, 6.0)]:cons[(float,float)];
      assert _flt_eq(covariance(Pts), 2.25);
      assert _flt_eq(popCovariance(Pts), 1.8);
      assert correlation(Pts) == 0.9;
      (PSlope, PInt) = linearRegression(Pts);
      assert PSlope == 0.9;
      assert PInt == 1.3;
      assert forecast(Pts, 6.0) == 6.7;

      -- Large-offset bivariate stability (1e12 offset)
      OffLine = [(Base+1.0, Base+2.0), (Base+2.0, Base+4.0), (Base+3.0, Base+6.0), (Base+4.0, Base+8.0)]:cons[(float,float)];
      assert _flt_eq(covariance(OffLine), 10.0 / 3.0);
      assert _flt_eq(popCovariance(OffLine), 2.5);
      assert _flt_eq(correlation(OffLine), 1.0);
      OffY = [(Base+1.0, 7.0), (Base+2.0, 9.0), (Base+3.0, 11.0), (Base+4.0, 13.0)]:cons[(float,float)];
      assert _flt_eq(forecast(OffY, Base+10.0), 25.0);

      -- Huge- and tiny-scale correlation avoid M2x*M2y overflow/underflow
      BigScale = [(1.0e100, 2.0e100), (2.0e100, 4.0e100), (3.0e100, 6.0e100)]:cons[(float,float)];
      assert correlation(BigScale) == 1.0;
      TinyScale = [(1.0e-100, 2.0e-100), (2.0e-100, 4.0e-100), (3.0e-100, 6.0e-100)]:cons[(float,float)];
      assert correlation(TinyScale) == 1.0;

      -- Singleton & error cases for bivariate functions
      OnePt = [(1.0, 2.0)]:cons[(float,float)];
      ConstX = [(5.0, 1.0), (5.0, 2.0), (5.0, 3.0)]:cons[(float,float)];
      assert _flt_eq(popCovariance(OnePt), 0.0);
      Threw := .false;
      try { _ = covariance(OnePt); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = popCovariance([]:cons[(float,float)]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = correlation(ConstX); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = linearRegression(ConstX); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = forecast(ConstX, 5.0); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;

      -- skewness, popSkewness, kurtosis, popKurtosis
      Sym = [1.0, 2.0, 3.0, 4.0, 5.0]:cons[float];
      assert _flt_eq(popSkewness(Sym), 0.0);
      assert _flt_eq(skewness(Sym), 0.0);
      assert popKurtosis(Sym) == -1.3;
      assert kurtosis(Sym) == -1.2;

      Skw = [1.0, 1.0, 1.0, 10.0]:cons[float];
      assert popSkewness(Skw) == (2.0 / sqrt(3.0));
      assert skewness(Skw) == 2.0;
      assert popKurtosis(Skw) == (-2.0 / 3.0);
      assert kurtosis(Skw) == 4.0;

      assert popSkewness(Ds) == 0.65625;
      assert popKurtosis(Ds) == -0.21875;
      assert kurtosis(Ds) == 0.940625;

      -- Large-offset higher moments stability
      OffSym = [Base+1.0, Base+2.0, Base+3.0, Base+4.0, Base+5.0]:cons[float];
      assert _flt_eq(popSkewness(OffSym), 0.0);
      assert _flt_eq(skewness(OffSym), 0.0);
      assert popKurtosis(OffSym) == -1.3;
      assert kurtosis(OffSym) == -1.2;

      -- NaN propagation in skewness and kurtosis
      NanSk = skewness([Nan, 1.0, 2.0, 3.0]:cons[float]);
      assert ~_flt_eq(NanSk, NanSk);
      NanKt = kurtosis([Nan, 1.0, 2.0, 3.0]:cons[float]);
      assert ~_flt_eq(NanKt, NanKt);

      -- Insufficient elements & constant series throw
      Threw := .false;
      try { _ = popSkewness(Single); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = skewness([1.0, 2.0]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = popKurtosis(Single); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = kurtosis([1.0, 2.0, 3.0]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = skewness(Cs); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = kurtosis(Cs); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = popSkewness(Cs); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = popKurtosis(Cs); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;

      -- Regression tests for NaN/Inf/overflow/subnormal/DD-division/cancellation edge cases
      NanSd1 = stddev([Nan, 1.0]:cons[float]);
      assert ~_flt_eq(NanSd1, NanSd1);
      NanSd2 = popStddev([Nan]:cons[float]);
      assert ~_flt_eq(NanSd2, NanSd2);
      assert _flt_eq(mean([PInf]:cons[float]), PInf);
      assert _flt_eq(mean([PInf, 1.0]:cons[float]), PInf);
      assert _flt_eq(mean([1.0, PInf]:cons[float]), PInf);
      NanMeanInf = mean([PInf, NInf]:cons[float]);
      assert ~_flt_eq(NanMeanInf, NanMeanInf);
      assert _flt_eq(mean([-1.0e308, 1.0e308]:cons[float]), 0.0);
      assert _flt_eq(mean([1.0e308, 1.0e308]:cons[float]), 1.0e308);
      assert _flt_eq(variance([0.0, 1.0e200]:cons[float]), PInf);
      assert _flt_eq(stddev([0.0, 1.0e200]:cons[float]), PInf);

      -- total[float] cancellation & overflow
      assert _flt_eq(total([1.0e16, 1.0, -1.0e16]:cons[float]), 1.0);
      assert _flt_eq(total([1.0e16, 1.0, 1.0, 1.0, -1.0e16]:cons[float]), 3.0);
      assert _flt_eq(total([PInf, 1.0]:cons[float]), PInf);
      assert _flt_eq(total([1.0e308, 1.0e308, 1.0]:cons[float]), PInf);

      -- product near DBL_MAX overflow and signed zero
      NegZero = _bits_float(-9223372036854775808);
      assert _flt_eq(product([1.1, 1.9, 8.601402559149837e+307]:cons[float]), PInf);
      assert _float_bits(product([NegZero]:cons[float])) == _float_bits(NegZero);
      assert _float_bits(product([-1.0, 0.0]:cons[float])) == _float_bits(NegZero);

      -- geometricMean subnormals, -0.0, [PInf, 0.0], [Nan, -1.0]
      assert geometricMean([1.0e-310, 1.0e-310]:cons[float]) == 1.0e-310;
      assert geometricMean([5.0e-324]:cons[float]) == 5.0e-324;
      assert _flt_eq(geometricMean([NegZero]:cons[float]), 0.0);
      NanGeo3 = geometricMean([PInf, 0.0]:cons[float]);
      assert ~_flt_eq(NanGeo3, NanGeo3);
      Threw := .false;
      try { _ = geometricMean([Nan, -1.0]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;

      -- correlation subnormal M2x*M2y, constant Y, empty/singleton/NaN
      assert correlation([(0.0, 0.0), (2.0e-81, 2.0e-81)]:cons[(float,float)]) == 1.0;
      ConstY = [(1.0, 5.0), (2.0, 5.0), (3.0, 5.0)]:cons[(float,float)];
      Threw := .false;
      try { _ = correlation(ConstY); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = correlation(OnePt); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      NanCorr = correlation([(Nan, 1.0), (2.0, 3.0)]:cons[(float,float)]);
      assert ~_flt_eq(NanCorr, NanCorr);

      -- linearRegression & forecast full DD division with non-dyadic M2x = 14/3
      NonDyadic = [(Base+1.0, Base+2.0), (Base+2.0, Base+3.0), (Base+4.0, Base+5.0)]:cons[(float,float)];
      (NdSlope, NdInt) = linearRegression(NonDyadic);
      assert _flt_eq(NdSlope, 1.0);
      assert NdInt == 1.0;
      assert forecast(NonDyadic, 0.0) == 1.0;
      Threw := .false;
      try { _ = linearRegression(OnePt); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = forecast(OnePt, 1.0); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;

      -- momentsStep with |X| >= 1e155 (step 1 must not poison M2/M3/M4)
      assert _flt_eq(popSkewness([1.0e155, 1.0e155 + 1.0e140]:cons[float]), 0.0);
      Threw := .false;
      try { _ = skewness([1.0e155, 1.0e155, 1.0e155]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      Threw := .false;
      try { _ = kurtosis([1.0e155, 1.0e155, 1.0e155, 1.0e155]:cons[float]); } catch { (_:exception) do { Threw := .true } };
      assert Threw!;
      NanPSk = popSkewness([Nan, 1.0]:cons[float]);
      assert ~_flt_eq(NanPSk, NanPSk);
      NanPKt = popKurtosis([Nan, 1.0]:cons[float]);
      assert ~_flt_eq(NanPKt, NanPKt);

      -- Pass-2 review counterexamples: two_sum V overflow, meanStep DHi overflow,
      -- ddFma/varianceStep/bivarStep Inf overflow, ddDiv near DBL_MAX, correlation overflow
      assert _flt_eq(total([-2.9937604643020797e+292, 1.7976931348623157e+308]:cons[float]), 1.7976931348623155e+308);
      assert mean([1.7976931348623157e+308, 2.9937604643020797e+292]:cons[float]) == 8.98846567431158e+307;
      assert mean([-1.7976931348623157e+308, -2.9937604643020797e+292]:cons[float]) == -8.98846567431158e+307;
      assert mean([-1.0e308, -1.0000000000000002e308, 7.976931348623157e307]:cons[float]) == -4.0076895504589484e+307;
      assert _flt_eq(variance([0.0, 0.0, 1.0e200]:cons[float]), PInf);
      assert _flt_eq(variance([1.0e170, 2.0e170, 3.0e170]:cons[float]), PInf);
      assert _flt_eq(stddev([0.0, 0.0, 1.0e200]:cons[float]), PInf);
      assert _flt_eq(variance([-1.0e308, 1.0e308]:cons[float]), PInf);
      assert _flt_eq(popVariance([-1.0e308, 1.0e308]:cons[float]), PInf);
      assert _flt_eq(stddev([-1.0e308, 1.0e308]:cons[float]), PInf);
      assert _flt_eq(covariance([(0.0, 0.0), (0.0, 0.0), (1.0e200, 1.0e200)]:cons[(float,float)]), PInf);
      assert _flt_eq(covariance([(-1.0e308, -1.0e308), (1.0e308, 1.0e308)]:cons[(float,float)]), PInf);
      assert _flt_eq(forecast([(0.0, 0.0), (1.0e-150, 1.0e200)]:cons[(float,float)], 1.0), PInf);
      (BigSlope, BigInt) = linearRegression([(0.0, 0.0), (2.0e100, 1.7976931348623157e+208)]:cons[(float,float)]);
      assert BigSlope == 8.988465674311579e+107;
      assert _flt_lt(_flt_abs(BigInt), 1.0e177);
      assert forecast([(0.0, 0.0), (2.0e100, 1.7976931348623157e+208)]:cons[(float,float)], 2.0e100) == 1.7976931348623157e+208;
      NanCorrOv1 = correlation([(0.0, 0.0), (1.0, 1.0e200)]:cons[(float,float)]);
      assert ~_flt_eq(NanCorrOv1, NanCorrOv1);
      NanCorrOv2 = correlation([(0.0, 0.0), (1.0e200, 1.0)]:cons[(float,float)]);
      assert ~_flt_eq(NanCorrOv2, NanCorrOv2);

      -- Pass-3 review counterexamples: bivarStep symmetry/overflow, skewness/kurtosis/regression overflow
      assert _flt_eq(covariance([(-1.0e308, 1.0), (1.0e308, 1.0)]:cons[(float,float)]), 0.0);
      assert _flt_eq(popCovariance([(-1.0e308, 1.0), (1.0e308, 1.0)]:cons[(float,float)]), 0.0);
      assert _flt_eq(covariance([(1.0, -1.0e308), (1.0, 1.0e308)]:cons[(float,float)]), 0.0);
      assert _flt_eq(covariance([(-1.0e308, 0.0), (1.0e308, 1.0)]:cons[(float,float)]), 1.0e308);
      assert _flt_eq(covariance([(0.0, -1.0e308), (1.0, 1.0e308)]:cons[(float,float)]), 1.0e308);
      assert covariance([(-1.0e308, 0.0), (1.0e308, 1.0e-300)]:cons[(float,float)]) == 1.0e8;
      ConstYBig := [(1.0e308, 1.0)]:cons[(float,float)];
      ConstXBig := [(1.0, 1.0e308)]:cons[(float,float)];
      for _ in 0..<10 do {
        ConstYBig := [(-1.0e308, 1.0),..ConstYBig!];
        ConstXBig := [(1.0, -1.0e308),..ConstXBig!]
      };
      assert _flt_eq(covariance(ConstYBig!), 0.0);
      assert _flt_eq(covariance(ConstXBig!), 0.0);
      NanCovInf1 = covariance([(1.0, 2.0), (PInf, 3.0)]:cons[(float,float)]);
      assert ~_flt_eq(NanCovInf1, NanCovInf1);
      NanCovInf2 = covariance([(PInf, 3.0), (1.0, 2.0)]:cons[(float,float)]);
      assert ~_flt_eq(NanCovInf2, NanCovInf2);

      NanPKtOv = popKurtosis([0.0, 1.0e80]:cons[float]);
      assert ~_flt_eq(NanPKtOv, NanPKtOv);
      NanKtOv = kurtosis([1.0e80, 2.0e80, 3.0e80, 4.0e80]:cons[float]);
      assert ~_flt_eq(NanKtOv, NanKtOv);
      NanPSkOv1 = popSkewness([0.0, 0.0, 1.0e105]:cons[float]);
      assert ~_flt_eq(NanPSkOv1, NanPSkOv1);
      NanSkOv = skewness([0.0, 0.0, 1.0e105]:cons[float]);
      assert ~_flt_eq(NanSkOv, NanSkOv);
      NanPSkOv2 = popSkewness([0.0, 0.0, -1.0e105]:cons[float]);
      assert ~_flt_eq(NanPSkOv2, NanPSkOv2);

      (NanSl1, NanIn1) = linearRegression([(0.0, 0.0), (1.0e200, 1.0e100)]:cons[(float,float)]);
      assert ~_flt_eq(NanSl1, NanSl1) && ~_flt_eq(NanIn1, NanIn1);
      NanFc1 = forecast([(0.0, 0.0), (1.0e200, 1.0e100)]:cons[(float,float)], 1.0e200);
      assert ~_flt_eq(NanFc1, NanFc1);
      (NanSl2, NanIn2) = linearRegression([(0.0, 0.0), (1.0e100, 1.0e250)]:cons[(float,float)]);
      assert ~_flt_eq(NanSl2, NanSl2) && ~_flt_eq(NanIn2, NanIn2);

      -- Pass-4 review counterexamples: symmetric bivarStep scaling with subnormal/MyLo/offset
      SubXY = [(-1.0e308, 0.0), (1.0e308, 5.0e-324)]:cons[(float,float)];
      SubYX = [(0.0, -1.0e308), (5.0e-324, 1.0e308)]:cons[(float,float)];
      assert _flt_eq(covariance(SubXY), covariance(SubYX));
      assert covariance(SubXY) == 4.9406564584124655e-16;

      MloXY = [(-1.0e308, 1.0e16), (-1.0e308, 1.0e16), (-1.0e308, 1.0e16 + 2.0), (1.0e308, 1.0e16)]:cons[(float,float)];
      MloYX = [(1.0e16, -1.0e308), (1.0e16, -1.0e308), (1.0e16 + 2.0, -1.0e308), (1.0e16, 1.0e308)]:cons[(float,float)];
      assert _flt_eq(covariance(MloXY), covariance(MloYX));
      assert covariance(MloXY) == -3.333333333333333e+307;

      CanXY = [(-1.0e308, 1.0e15), (-1.0e308, 1.0e15), (1.0e308, 1.0e15 + 0.125)]:cons[(float,float)];
      CanYX = [(1.0e15, -1.0e308), (1.0e15, -1.0e308), (1.0e15 + 0.125, 1.0e308)]:cons[(float,float)];
      assert _flt_eq(covariance(CanXY), covariance(CanYX));
      assert covariance(CanXY) == 8.333333333333333e+306;

      Sub10XY := [(1.0e308, 1.0e-323)]:cons[(float,float)];
      Sub10YX := [(1.0e-323, 1.0e308)]:cons[(float,float)];
      for _ in 0..<10 do {
        Sub10XY := [(-1.0e308, 0.0),..Sub10XY!];
        Sub10YX := [(0.0, -1.0e308),..Sub10YX!]
      };
      assert _flt_eq(covariance(Sub10XY!), covariance(Sub10YX!));
      assert covariance(Sub10XY!) == 1.796602348513624e-16
    } catch {
      (E:exception) do {
        showMsg("unexpected exception: $(E)");
        assert .false
      }
    }
  }
}
