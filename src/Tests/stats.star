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
      assert total(([1.5, 2.5, 3.0]:cons[float])) == 7.0
    } catch {
      (E:exception) do {
        showMsg("unexpected exception: $(E)");
        assert .false
      }
    }
  }
}
