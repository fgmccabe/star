test.jt3{
  import star.
  import star.assert.
  import test.lib.timer.

  conc:(string,string)=>string.
  conc(A,B) => _str_concat(A,B).

  main:(string,string)=>integer.
  main(A,B) => valof{
    showMsg(conc(A,B));
    assert conc("hello","there")=="hellothere";
    valis 0
  }

  public _main:(cons[string])=>integer.
  _main([]) => main("hello ","world").
  _main([A,B]) => main(A,B).
}
    
