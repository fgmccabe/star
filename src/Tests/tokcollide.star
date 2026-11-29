test.tokcollide{
  -- TWO typed catches of the SAME type in one scope. Their tokens are both
  -- named by mangling errorCode, so they collide the same way - no wildcards
  -- and no unification walk involved.
  twice:(integer,integer) => integer.
  twice(X,Y) => valof{
    A = (try _int_div(X,Y) catch { (_:errorCode) => -1});
    B = (try _int_div(Y,X) catch { (_:errorCode) => -2});
    valis _int_plus(A,B)
  }

  main:(){}.
  main(){
    _logmsg(_int2str(twice(10,2)))
  }
}
