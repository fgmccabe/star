test.ctcon{
  import star.

  contract all x ~~ cc[x] ::= {
    mm: all y ~~ display[y] |= (x,y)=>string.
  }

  implementation cc[integer] => {
    mm(_,Y) => disp(Y).
  }

  public _main:(cons[string])=>integer.
  _main(_) => valof{
    showMsg(mm(3,"hello"));
    valis 0
  }
}
