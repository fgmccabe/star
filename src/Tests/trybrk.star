test.trybrk{
  import star.
  import star.assert.

  -- `break L` from inside two nested trys leaves both try scopes at once, so
  -- the one PopTry the compiler emits before the iBreak has to close both
  -- frames -- findAndUnwindTry never runs here, this is an ordinary jump
  f:(integer)=>string.
  f(X) => valof{
    L{
      try{
	try{
	  if X>0 then
	    break L
	} catch {
	  (_:exception) do { valis "inner" }
	};
	valis "fell through"
      } catch {
	(_:exception) do { valis "outer" }
      }
    };
    valis "broke out"
  }

  -- 400 iterations: a leaked frame grows FP linearly and exhausts the stack
  main:(){}
  main(){
    for Ix in 1..<400 do{
      assert f(Ix)=="broke out";
      assert f(0)=="fell through"
    };
    show f(3);
    show f(0)
  }
}
