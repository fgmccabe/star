test.trydisplay{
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

  div:raises divByZero |= (integer,integer) => integer.
  div(X,Y) => valof{
    if _int_eq(Y,0) then
      throw .divByZero(X)
    else{
      try {
	valis _int_div(X,Y)
      } catch {
	(_:errorCode) do {
	  throw .divByZero(X)
	}
      }
    }
  }

  safeDiv(X,Y){
    try{
      R = div(X,Y);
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
