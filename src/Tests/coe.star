test.coe{
  import star.core.
  import star.coerce.

  public _main(L) =>
    logStrs(L).

  logMsg:(string)=>integer.
  logMsg(M) => valof{
    try{
      _logmsg(M)
    } catch {_ do {unreachable}};
    valis 0
  }

  asInt:(string)=>integer.
  asInt(S) => (try S :: integer catch { (_:exception) => unreachable }).

  logStrs(.nil) => valof{
    logMsg(_stringOf(asInt("10"),0));
--    logMsg(_stringOf(asInt("hello"),0));
    valis 0
  }
  logStrs(.cons(H,T)) =>
    (_ .= logMsg(H) ??
	logStrs(T) ||
	logMsg("something went wrong")).
}
