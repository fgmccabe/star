test.bench.forloop{
  import star.
  import star.vector.
  import star.assert.
  import test.lib.timer.

  -- Tight range sum (no break/valis).
  sumRange:(integer) => integer.
  sumRange(N) => valof{
    Tot := 0;
    for I in 0..<N do {
      Tot := Tot! + I
    };
    valis Tot!
  }

  -- Cons list iteration (no break/valis).
  sumCons:(cons[integer]) => integer.
  sumCons(L) => valof{
    Tot := 0;
    for X in L do {
      Tot := Tot! + X
    };
    valis Tot!
  }

  -- Vector iteration (no break/valis).
  sumVect:(vect[integer]) => integer.
  sumVect(V) => valof{
    Tot := 0;
    for X in V do {
      Tot := Tot! + X
    };
    valis Tot!
  }

  -- Nested range loops with frequent early break.
  nestedBreak:(integer,integer) => integer.
  nestedBreak(Outer, Limit) => valof{
    Hits := 0;
    Target := 0;
    for _ in 0..<Outer do {
      T = Target!;
      found{
        for J in 0..<Limit do {
          if J == T then {
            Hits := Hits! + J;
            break found
          }
        }
      };
      Next = T + 1;
      Target := (Next == Limit ?? 0 || Next)
    };
    valis Hits!
  }

  -- Early valis out of a for loop.
  findFirst:(cons[integer],integer) => integer.
  findFirst(L, Target) => valof{
    for X in L do {
      if X == Target then
        valis X
    };
    valis -1
  }

  repeatFind:(cons[integer],integer,integer) => integer.
  repeatFind(L, Reps, Target) => valof{
    Tot := 0;
    for _ in 0..<Reps do {
      Tot := Tot! + findFirst(L, Target)
    };
    valis Tot!
  }

  -- Refutable pattern filtering inside for loop.
  sumEvens:(cons[integer]) => integer.
  sumEvens(L) => valof{
    Tot := 0;
    for (X where (X .&. 1) == 0) in L do {
      Tot := Tot! + X
    };
    valis Tot!
  }

  minF:(float,float) => float.
  minF(A, B) where A < B => A.
  minF(_, B) => B.

  runCase:(string, (){}) {}.
  runCase(Name, Fn){
    -- Warmup
    Fn();
    T1 = timeOf(Fn);
    T2 = timeOf(Fn);
    T3 = timeOf(Fn);
    Best = minF(T1, minF(T2, T3));
    showMsg("#(Name)\t$(Best) s\t($(T1), $(T2), $(T3))")
  }

  main:(){}.
  main(){
    N = 100000;
    ExpectedSum = 4999950000;

    L : cons[integer];
    L = iota(0, N);
    V : vect[integer];
    V = L::vect[integer];

    ShortL : cons[integer];
    ShortL = iota(0, 200);

    runCase("range_sum_100k", (){
      assert sumRange(N) == ExpectedSum
    });

    runCase("cons_sum_100k", (){
      assert sumCons(L) == ExpectedSum
    });

    runCase("vect_sum_100k", (){
      assert sumVect(V) == ExpectedSum
    });

    runCase("nested_break_5000x50", (){
      -- 5000 = 100 * 50, each cycle sums 0..49 = 1225 -> 122500
      assert nestedBreak(5000, 50) == 122500
    });

    runCase("valis_find_2000x100", (){
      assert repeatFind(ShortL, 2000, 100) == 200000
    });

    runCase("guarded_even_100k", (){
      -- sum of 0, 2, ..., 99998 = 2 * (50000 * 49999 / 2) = 2499950000
      assert sumEvens(L) == 2499950000
    })
  }
}
