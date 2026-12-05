test.jt9{
  import star.
  import star.assert.

  -- Test jitting of let expressions

  hello:()=>string.
  hello() => "hello".

  there:(string)=>string.
  there(Th) => let{
    H = hello()
  } in _str_concat(H,_str_concat(" ",Th)).

  main:(){}.
  main(){
    show there("world");

    assert there("there")=="hello there";
    assert there("world") == "hello world";
  }
}
