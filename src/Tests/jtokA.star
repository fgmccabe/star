test.jtokA{
  -- no raises constraint; escape call inside the try body
  f:(integer)=>integer.
  f(X) => valof{
    try{
      valis _int_div(100,X)
    } catch {
      (_:errorCode) do { valis 0 }
    }
  }
  main:(){}
  main(){ _logmsg("a"); V=f(5); _logmsg("b"); W=f(2); _logmsg("c") }
}
