test.are{
  -- Test arithmetic that might throw
  import star.
  import star.assert.

  exc ::= .exc(string).

  implementation display[exc] => {
    disp(.exc(M)) => "exc #(M)"
  }

  -- adding contract
  contract all a ~~ adding[a] ::= {
    add:(a,a)=> a
  }

  -- standard contract for arithmetic
  contract all a ~~ four[a] ::= {
    plus:(a,a)=>a.
    minus:(a,a)=>a.
    times:(a,a)=>a.
    div:(a,a)=>a.
    zer:a.
    unum:a.
  }

  contract all e ~~ eqq[e] ::= {
    eqq:(e,e)=>boolean.
  }

  implementation raises exc |= four[integer] => {
    plus(X,Y) => _int_plus(X,Y).
    minus(X,Y) => _int_minus(X,Y).
    times(X,Y) => _int_times(X,Y).
    div(X,Y) => (try _int_div(X,Y) catch
      {(_:errorCode) => throw .exc("divide by zero")}).
    zer = 0.
    unum = 1.
  }.

  implementation raises exc |= adding[integer] => {
    add(X,Y) => _int_plus(X,Y)
  }

  implementation adding[string] => {
    add(X,Y) => _str_concat(X,Y)
  }

  implementation eqq[integer] => {
    eqq(X,Y) => _int_eq(X,Y)
  }

  ff:all x ~~ four[x],eqq[x] |=(x)=>x.
  ff(X) where eqq(X,zer) => unum.
  ff(N) => times(N,ff(minus(N,unum))).

  fi:(integer)=>integer throws exc.
  fi(X) where eqq(X,zer) =>unum.
  fi(N) => times(N,fi(minus(N,unum))).

  public main:(){}.
  main(){
    show add("hello","world");
    try{
      show fi(5);
      show ff(5);

      show 34.56e10;

      start := 123.0e10;
      show start!;

      show add(1,2);

      show div(10,0);

      show (((X,Y)=>add(X,Y)):(string,string)=>string)("hello","again");
    } catch {
      (E:exc) do { show E}
    }
  }
}

