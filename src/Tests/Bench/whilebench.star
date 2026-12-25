test.bench.whileloop{
  import star.
  import star.assert.
  import test.lib.timer.

  -- Tight integer while loop (two carried cells).
  sumWhile:(integer) => integer.
  sumWhile(N) => valof{
    I := 0;
    Tot := 0;
    while I! < N do {
      Tot := Tot! + I!;
      I := I! + 1
    };
    valis Tot!
  }

  -- Tail-recursive reference for the same sum.
  sumTail:(integer,integer,integer) => integer.
  sumTail(I,N,Tot) where I < N => sumTail(I+1,N,Tot+I).
  sumTail(_,_,Tot) default => Tot.

  -- Parallel-update swap loop (verifies simultaneous LoopCont writes).
  swapFib:(integer) => integer.
  swapFib(K) => valof{
    A := 0;
    B := 1;
    N := K;
    while N! > 0 do {
      NA = B!;
      NB = A! + B!;
      A := NA;
      B := NB;
      N := N! - 1
    };
    valis A!
  }

  -- Nested while loops with conditional mutation.
  collatzSum:(integer) => integer.
  collatzSum(Limit) => valof{
    Outer := 1;
    Tot := 0;
    while Outer! =< Limit do {
      X := Outer!;
      Steps := 0;
      while X! > 1 do {
        if (X! .&. 1) == 0 then
          X := X! .>>. 1
        else
          X := 3 * X! + 1;
        Steps := Steps! + 1
      };
      Tot := Tot! + Steps!;
      Outer := Outer! + 1
    };
    valis Tot!
  }

  -- Early break out of a while loop; checks carried values after exit.
  breakWhile:(integer,integer) => integer.
  breakWhile(Outer,Limit) => valof{
    I := 0;
    Hits := 0;
    Target := 0;
    while I! < Outer do {
      J := 0;
      T = Target!;
      done{
        while J! < Limit do {
          if J! == T then {
            Hits := Hits! + J!;
            break done
          };
          J := J! + 1
        }
      };
      Next = T + 1;
      Target := (Next == Limit ?? 0 || Next);
      I := I! + 1
    };
    valis Hits!
  }

  -- Float loop stressing allocation/GC safepoints across LoopCont.
  floatAccum:(integer) => float.
  floatAccum(N) => valof{
    I := 0;
    Acc := 0.0;
    while I! < N do {
      Acc := Acc! + 0.5;
      I := I! + 1
    };
    valis Acc!
  }

  -- Exact parallel swap without a temporary (A, B updated simultaneously).
  swapCheck:(integer) => (integer,integer).
  swapCheck(Reps) => valof{
    A := 11;
    B := 29;
    N := Reps;
    while N! > 0 do {
      OldA = A!;
      A := B!;
      B := OldA;
      N := N! - 1
    };
    valis (A!,B!)
  }

  runOne:all t ~~ (string,()=>t,(t)=>boolean){}.
  runOne(Label,Fn,Check){
    assert Check(Fn());
    T1 = timeOf((){ _ = Fn() });
    T2 = timeOf((){ _ = Fn() });
    T3 = timeOf((){ _ = Fn() });
    Best = (T1 < T2 ?? (T1 < T3 ?? T1 || T3) || (T2 < T3 ?? T2 || T3));
    show "$(Label)\t$(Best) s"
  }

  public main:(){}.
  main(){
    N = 100000;
    runOne("sumWhile",()=>valof{
      Acc := 0;
      R := 0;
      while R! < 50 do {
        Acc := Acc! + sumWhile(N);
        R := R! + 1
      };
      valis Acc!
    },(X)=>X == 50 * 4999950000);

    runOne("sumTail",()=>valof{
      Acc := 0;
      R := 0;
      while R! < 50 do {
        Acc := Acc! + sumTail(0,N,0);
        R := R! + 1
      };
      valis Acc!
    },(X)=>X == 50 * 4999950000);

    runOne("swapFib",()=>valof{
      Acc := 0;
      R := 0;
      while R! < 50000 do {
        Acc := Acc! + swapFib(50);
        R := R! + 1
      };
      valis Acc!
    },(X)=>X == 50000 * 12586269025);

    runOne("collatzSum",()=>collatzSum(5000),(X)=>X == 387968);

    runOne("breakWhile",()=>breakWhile(50000,50),(X)=>X == 1000 * 1225);

    runOne("floatAccum",()=>valof{
      Acc := 0.0;
      R := 0;
      while R! < 20 do {
        Acc := Acc! + floatAccum(N);
        R := R! + 1
      };
      valis Acc!
    },(X)=>_flt_eq(X, 20.0 * 50000.0));

    assert swapCheck(1) == (29,11);
    assert swapCheck(2) == (11,29);
    assert swapCheck(999) == (29,11);
  }
}
