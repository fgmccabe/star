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
