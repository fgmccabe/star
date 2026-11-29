test.displaytest{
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

  showIt:all t ~~ display[t] |= (t) => ().
  showIt(E) => _logmsg("value is $(E)").

  main:(){}.
  main(){
    showIt(.divByZero(3))
  }
}
