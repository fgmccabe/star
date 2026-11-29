test.jtokB{
  ex ::= .ex(integer).
  -- raises constraint (hidden token arg); NO call inside the try body
  f:raises ex |= (integer)=>integer.
  f(X) => valof{
    if _int_eq(X,0) then
      throw .ex(X)
    else{
      try{
	valis X
      } catch {
	(_:errorCode) do { throw .ex(X) }
      }
    }
  }
  g:(integer){}
  g(X){
    try{ R=f(X); _logmsg("ok") } catch { (E:ex) do { _logmsg("caught") } }
  }
  main:(){}
  main(){ g(5); g(2) }
}
