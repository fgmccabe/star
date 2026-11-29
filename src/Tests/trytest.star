test.trytest{
  divByZero ::= .divByZero(integer).

  div:raises divByZero |= (integer,integer) => integer.
  div(X,Y) => valof{
    if _int_eq(Y,0) then
      throw .divByZero(X)
    else{
      try {
	valis _int_div(X,Y)
      } catch {
	(_:errorCode) do {
	  _logmsg("caught divByZero");
	  throw .divByZero(X)
	}
      }
    }
  }

  safeDiv(X,Y){
    try{
      R = div(X,Y);
      _logmsg("no exception")
    } catch {
      (E:divByZero) do {
	_logmsg("caught exception")
      }
    }
  }

  main:(){}.
  main(){
    safeDiv(10,0);
    safeDiv(10,2)
  }
}
