test.rz0{
  import star.
  import star.assert.

  outer() => valof{
    Called = ref .false;
    try{
      raiser:raises exception |= (){};
      raiser = (() do {
	throw .exception("Hi there!")
	});

      ignore(raiser);
      inner(raiser, Called);
      unreachable
    } catch {
      (.exception(M)) do {
	assert Called!;
	valis M
      }
    }
  }
  ignore:((){}){}.
  ignore(_){
  }
  inner:((){}, ref boolean){}.
  inner(Prc, Called){
    Called := .true;
    Prc()
  }

  main:(){}.
  main(){
    Msg = outer();
    assert Msg == "Hi there!"
  }
}
