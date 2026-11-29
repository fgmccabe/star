test.trydisplay3{
  contract all t ~~ display[t] ::= {
    disp:(t)=>string.
  }

  divByZero ::= .divByZero(integer).

  implementation display[integer] => {
    disp(X) => _int2str(X).
  }

  implementation display[divByZero] => {
    disp(.divByZero(N)) => "divide $(N) by zero"
  }

  safeDiv(X,Y){
    try{
      if _int_eq(Y,0) then
        throw .divByZero(X)
      else
        _logmsg("no exception");
    } catch {
      (E:divByZero) do {
        _logmsg("caught $(E)");
      }
    }
  }

  main:(){}.
  main(){
    safeDiv(10,0);
    safeDiv(10,2)
  }
}
