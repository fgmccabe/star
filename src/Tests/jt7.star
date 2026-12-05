test.jt7{
  import star.
  import star.assert.

  -- Test jitting of global variables

  conc:(string,string)=>string.
  conc(A,B) => _str_concat(A,B).

  triggered = ref .false.

  glb:string.
  glb = valof{
    _logmsg("glb triggered");
    triggered := .true.
    valis "world"
  }

  doGlb() => valof{
    _logmsg(conc("hello ",glb));
    valis ()
  }

  main:(){}.
  main(){
    assert ~ triggered!;

    doGlb();

    assert triggered!;

    triggered := .false;

    doGlb();

    assert ~ triggered!;
  }
}
