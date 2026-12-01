test.ts0{
  import star.core.
  import star.arith.
  import star.coerce.

  -- Simple test of generator pattern

  scomm ::= .yild(integer) | .end.
  rcomm ::= .next | .cancel.

  genr:(integer,integer)=> fiber[rcomm,scomm].
  genr(F,T) => _fiber(
    (Gen,_) => valof{
      try{
	Ix = ref F;
	while Ix! < T do{
	  case Gen suspend .yild(Ix!) in {
	    | .next do {}
	    | .cancel do throw .end
	  };

	  Ix := Ix! + 1;
	};
      } catch {
	.end do {}
      };
      valis .end
    }).

  adder:(integer,integer) => integer.
  adder(F,T) => valof{
    TT = genr(F,T);
    Tl = ref 0;

    while .true do {
      case TT resume .next in {
	| .yild(X) do {
--	  _logmsg("add $(X) to $(Tl!)");
	  Tl := Tl! + X
	}
	| .end do valis Tl!
      }
    };
    valis Tl!
  }

  main:(){}.
  main(){
    logM(disp(adder(0,10)));
  }

  logM:(string)=>().
  logM(M) => valof{
    try{
      _logmsg(M)
    } catch {_ do {}};
    valis ()
  }
}
