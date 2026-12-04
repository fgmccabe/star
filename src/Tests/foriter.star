test.foriter{
  import star.
  import star.assert.
  import star.redblack.
  import star.skew.
  import star.finger.
  import star.heap.
  import star.json.
  import star.statistics.

  -- Nested for loops breaking to both outer and inner labels.
  nestedDualBreak:(integer,integer,integer,integer) => integer.
  nestedDualBreak(Rows, Cols, StopRow, StopCol) => valof{
    Seen := 0;
    outer{
      for R in 0..<Rows do {
        inner{
          for C in 0..<Cols do {
            if R == StopRow && C == StopCol then
              break outer
            else if C == 2 then
              break inner;
            Seen := Seen! + 1
          }
        }
      }
    };
    valis Seen!
  }

  -- Single for loop breaking to two different enclosing labels.
  twoLabels:(cons[integer]) => string.
  twoLabels(L) => valof{
    hitNeg{
      hitTen{
        for X in L do {
          if X < 0 then
            break hitNeg
          else if X == 10 then
            break hitTen
        };
        valis "none"
      };
      valis "ten"
    };
    valis "neg"
  }

  -- Single for loop with both free break and free valis.
  breakAndValis:(cons[integer]) => integer.
  breakAndValis(L) => valof{
    done{
      for X in L do {
        if X == 0 then
          break done
        else if X > 10 then
          valis X * 10
      };
      valis -1
    };
    valis 0
  }

  -- Local bound break and nested valof valis must not trigger loop exit.
  localBreakAndNestedValof:(cons[integer]) => integer.
  localBreakAndNestedValof(L) => valof{
    Tot := 0;
    for X in L do {
      local{
        if X == 3 then
          break local;
        V = valof{
          if X == 2 then
            valis 20;
          valis X
        };
        Tot := Tot! + V
      }
    };
    valis Tot!
  }

  -- User exception inside a for loop that also has break.
  userThrowWithBreak:(cons[integer]) => integer throws string.
  userThrowWithBreak(L) => valof{
    Tot := 0;
    stop{
      for X in L do {
        if X < 0 then
          throw "negative"
        else if X == 0 then
          break stop;
        Tot := Tot! + X
      }
    };
    valis Tot!
  }

  -- Break inside try/catch inside for loop.
  breakInsideTry:(cons[integer]) => integer.
  breakInsideTry(L) => valof{
    Tot := 0;
    done{
      for X in L do {
        try{
          if X == 0 then
            break done
          else if X < 0 then
            throw "bad";
          Tot := Tot! + X
        } catch {
          (_:string) do { Tot := Tot! + 100 }
        }
      }
    };
    valis Tot!
  }

  -- Break from catch handler inside for loop.
  breakFromCatch:(cons[integer]) => integer.
  breakFromCatch(L) => valof{
    Tot := 0;
    done{
      for X in L do {
        try{
          if X < 0 then
            throw "stop";
          Tot := Tot! + X
        } catch {
          (_:string) do break done
        }
      }
    };
    valis Tot!
  }

  -- Polymorphic valis from a for loop.
  findOpt:all a ~~ (cons[a],(a)=>boolean) => option[a].
  findOpt(L, P) => valof{
    for X in L do {
      if P(X) then
        valis .some(X)
    };
    valis .none
  }

  -- Generator iterated via iterate[generator[e]->>e].
  countGen:(integer) => generator[integer].
  countGen(N) => generator{
    I := 0;
    while I! < N do {
      yield I!;
      I := I! + 1
    }
  }

  -- Nested for-comprehension valis () must not hijack outer for loop.
  nestedForCompValis:(cons[integer],cons[integer]) => integer.
  nestedForCompValis(L, M) => valof{
    Seen := 0;
    for X in L do {
      for { Y | Y in M } do {
        if Y == 0 then valis ();
        Seen := Seen! + X + Y
      }
    };
    valis Seen!
  }

  -- Early valis out of a generator via iterate.
  findInGen:(generator[integer],integer) => integer.
  findInGen(G, Target) => valof{
    for X in G do {
      if X == Target then
        valis X * 100
    };
    valis -1
  }

  -- Heap leq dictionary.
  leq:(integer,integer)=>boolean.
  leq(X,Y) => X =< Y.

  -- Collect elements of any iterate collection into a list in traversal order.
  toList:all c,e ~~ iterate[c->>e] |= (c) => cons[e].
  toList(C) => valof{
    Acc := ([]:cons[e]);
    for X in C do {
      Acc := [X,..Acc!]
    };
    valis reverse(Acc!)
  }

  main:(){}.
  main(){
    -- Nested dual break: rows 0,1 contribute 2 each (=4), row 2 stops at col 1 (+1 = 5)
    assert nestedDualBreak(5, 5, 2, 1) == 5;
    -- No outer stop: 4 rows * 2 cols = 8
    assert nestedDualBreak(4, 5, 9, 9) == 8;

    -- Two distinct break targets
    assert twoLabels([1, 2, 3]) == "none";
    assert twoLabels([1, 10, -1]) == "ten";
    assert twoLabels([1, -5, 10]) == "neg";

    -- Break and valis in the same loop
    assert breakAndValis([1, 2, 3]) == -1;
    assert breakAndValis([1, 0, 20]) == 0;
    assert breakAndValis([1, 15, 0]) == 150;

    -- Local bound break & nested valof
    -- 1 -> 1, 2 -> 20, 3 -> skipped, 4 -> 4 => 25
    assert localBreakAndNestedValof([1, 2, 3, 4]) == 25;

    -- Nested for-comprehension valis ()
    -- (1+1)+(1+2)+(2+1)+(2+2) = 12, skipping Y == 0
    assert nestedForCompValis([1, 2], [0, 1, 2]) == 12;

    -- Guarded & outer-bound patterns
    Evens := ([]:cons[integer]);
    for (X where X.&.1 == 0) in 0..<8 do {
      Evens := [X,..Evens!]
    };
    assert reverse(Evens!) == [0, 2, 4, 6];

    Key = 2;
    Matches := ([]:cons[string]);
    for (Key, Val) in ([(1,"a"), (2,"b"), (3,"c"), (2,"d")]:cons[(integer,string)]) do {
      Matches := [Val,..Matches!]
    };
    assert reverse(Matches!) == ["b", "d"];

    -- User exception vs break
    try{
      assert userThrowWithBreak([1, 2, 0, -5]) == 3;
      _ = userThrowWithBreak([1, -2, 0]);
      assert .false
    } catch {
      (E:string) do { assert E == "negative" }
    };

    -- Break inside try & catch
    assert breakInsideTry([1, -1, 2, 0, 50]) == 103;
    assert breakFromCatch([1, 2, -1, 50]) == 3;

    -- Polymorphic valis
    assert findOpt([1, 2, 3, 4], (X) => X > 2) == .some(3);
    assert findOpt(["a", "bb", "ccc"], (S) => size(S) == 4) == .none;

    -- Ranges: ascending, descending, stepped, non-dividing, zero-step, empty, float, bigint
    assert toList(1..<5) == [1, 2, 3, 4];
    assert toList(5..>1) == [5, 4, 3, 2];
    assert toList((0..<5:2)) == [0, 2, 4];
    assert toList(.range(5, 0, -2)) == [5, 3, 1];
    assert toList(.range(0, 5, 0)) == [];
    assert toList(3..<3) == [];
    assert toList(3..>3) == [];
    assert toList(5..<1) == [];
    assert toList(1..>5) == [];
    assert toList(.range(0.0, 2.0, 0.5)) == [0.0, 0.5, 1.0, 1.5];
    assert toList(.range(0b1, 0b4, 0b1)) == [0b1, 0b2, 0b3];

    -- Generator via iterate: full, empty, early break, early valis
    assert toList(countGen(5)) == [0, 1, 2, 3, 4];
    assert toList(countGen(0)) == [];
    GBrk := 0;
    doneG{
      for X in countGen(10) do {
        if X == 4 then break doneG;
        GBrk := GBrk! + X
      }
    };
    assert GBrk! == 6;
    assert findInGen(countGen(10), 3) == 300;
    assert findInGen(countGen(3), 9) == -1;

    -- Cons: empty, single, multi
    assert toList(([]:cons[integer])) == [];
    assert toList(([42]:cons[integer])) == [42];
    assert toList(([1, 2, 3]:cons[integer])) == [1, 2, 3];

    -- String: empty, ASCII, multi-byte UTF-8, wildcard pattern
    assert toList("") == [];
    assert toList("abc") == [`a`, `b`, `c`];
    assert toList("αβ") == [`α`, `β`];
    ChCnt := 0;
    for _ in "hello" do { ChCnt := ChCnt! + 1 };
    assert ChCnt! == 5;

    -- Vector: empty, single, multi (exact order)
    V0 = (([]:cons[integer])::vect[integer]);
    assert toList(V0) == [];
    V1 = (([7]:cons[integer])::vect[integer]);
    assert toList(V1) == [7];
    V = (([10, 20, 30, 40]:cons[integer])::vect[integer]);
    assert toList(V) == [10, 20, 30, 40];

    -- Set: empty, multi
    S0 : set[integer];
    S0 = [];
    assert toList(S0) == [];
    S : set[integer];
    S = [1, 2, 3, 4];
    ST := 0;
    for X in S do { ST := ST! + X };
    assert ST! == 10;

    -- Map (ideal): empty, multi
    M0 : map[string,integer];
    M0 = [];
    assert toList(M0) == [];
    M : map[string,integer];
    M = ["a" -> 1, "b" -> 2, "c" -> 3];
    MT := 0;
    for (_ -> Vv) in M do { MT := MT! + Vv };
    assert MT! == 6;

    -- Red-black tree: empty, in-order traversal, and post-deletion .blf
    RB0 : rbtree[string,integer];
    RB0 = [];
    assert toList(RB0) == [];
    RB : rbtree[string,integer];
    RB = ["c" -> 30, "a" -> 10, "b" -> 20];
    RBKeys := ([]:cons[string]);
    RBT := 0;
    for (K -> Vv) in RB do {
      RBKeys := [K,..RBKeys!];
      RBT := RBT! + Vv
    };
    assert reverse(RBKeys!) == ["a", "b", "c"];
    assert RBT! == 60;
    RBDel : rbtree[string,integer];
    RBDel = ["a" -> 1, "b" -> 2];
    RBEmpty = RBDel[~"b"][~"a"];
    assert toList(RBEmpty) == [];

    -- Skew list: empty, multi (exact order)
    SK0 : sk[integer];
    SK0 = [];
    assert toList(SK0) == [];
    SK : sk[integer];
    SK = [1, 2, 3, 4];
    assert toList(SK) == [1, 2, 3, 4];

    -- Finger tree: empty, multi (exact order)
    FT0 : fingerTree[string];
    FT0 = [];
    assert toList(FT0) == [];
    FT : fingerTree[string];
    FT = ["one", "two", "three", "four"];
    assert toList(FT) == ["one", "two", "three", "four"];

    -- Heap: empty, multi (min-priority order)
    H0 : heap[integer];
    H0 = [];
    assert toList(H0) == [];
    H : heap[integer];
    H = [30, 10, 40, 20];
    assert toList(H) == [10, 20, 30, 40];

    -- JSON: scalar, sequence, object
    assert toList(.jNum(42.0)) == [.jNum(42.0)];
    assert toList(.jSeq([.jNum(1.0), .jTxt("x")])) == [.jNum(1.0), .jTxt("x")];
    JObj = .jColl(["a" -> .jNum(10.0), "b" -> .jSeq([.jNum(20.0), .jNum(30.0)])]);
    JSum := 0.0;
    for .jNum(N) in JObj do { JSum := JSum! + N };
    assert JSum! == 60.0;

    -- Statistics using iterate on cons, vect, range, and float
    try{
      assert average(([2, 4, 6, 8]:cons[integer])) == 5;
      assert total(V) == 100;
      assert total(1..<5) == 10;
      assert total(([1.5, 2.5, 3.0]:cons[float])) == 7.0
    } catch {
      (_:exception) do { assert .false }
    }
  }
}
