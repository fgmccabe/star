test.calltest{
  helper:(integer,integer,integer)=>integer.
  helper(A,B,C) => valof{
    X = _int_plus(A,B);
    Y = _int_plus(X,C);
    valis Y
  }

  deep:(integer)=>integer.
  deep(N) => valof{
    if _int_eq(N,0) then
      valis 0
    else{
      L1 = N;
      L2 = _int_times(N,2);
      L3 = _int_times(N,3);
      R = deep(_int_minus(N,1));
      valis _int_plus(_int_plus(_int_plus(L1,L2),L3),R)
    }
  }

  mkAdder:(integer) => ((integer)=>integer).
  mkAdder(N) => (X) => _int_plus(X,N).

  main:(){}.
  main(){
    A = helper(1,2,3);
    _logmsg(_int2str(A));
    B = deep(5);
    _logmsg(_int2str(B));
    Add5 = mkAdder(5);
    C = Add5(3);
    _logmsg(_int2str(C))
  }
}
