test.fib{
  import star.
  import star.assert.
  import test.lib.timer.

  public fib:(integer)=>integer.
  fib(0) => 0.
  fib(1) => 1.
  fib(N) => _int_plus(fib(_int_minus(N,1)),fib(_int_minus(N,2))).

  main:(integer){}.
  main(V){
    try{
      timer = ref timer_start((2.0**(V::float))::integer, "fib");
      F = fib(V);
      timer_finish(timer!);
      showMsg("Fib of $(V) is $(F)");

      try{
	_jit_compile("#(__pkg__)@fib",1);
      } catch {
	(X:errorCode) do showMsg("$(X)")
      };

      timer2 = ref timer_start((2.0**(V::float))::integer, "fib");
      fib(V);
      timer_finish(timer2!)
    } catch { (_:exception) do {} }
  }

  public _main:(cons[string]) => integer.
  _main([]) => valof{ main(30); valis 0}
  _main([Count]) => valof{ try {
      main(Count::integer);
      valis 0}
    catch { (_:exception) do { _show("Cannot coerce [#(Count)] to integer"); valis 1}}}
}
  
