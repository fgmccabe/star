test.rz0{
  import star.
  import star.assert.

  outer() => valof{
    try{
      raiser:raises exception |= (){};
      raiser = (() do {
	throw .exception("Hi there!")
	});

      inner(raiser);
      unreachable
    } catch {
      (.exception(M)) do {
	valis M
      }
    }
  }
  inner:((){}){}.
  inner(Prc){
    Prc()
  }

  main:(){}.
  main(){
    Msg = outer();
    assert Msg == "Hi there!"
  }
}
