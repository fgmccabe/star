test.jt11{
  -- Jitting test of fibers

  scomm ::= .yild(integer) | .end.
  rcomm ::= .next | .cancel.

  lt:(integer,integer) => boolean.
  lt(X,Y) => _int_lt(X,Y).

  add:(integer,integer)=>integer.
  add(X,Y) => _int_plus(X,Y).

  genr:(integer,integer)=> fiber[rcomm,scomm].
  genr(F,T) => _fiber(
    (Gen,_) => valof{
      Ix = ref F;
      while lt(Ix!,T) do{
	case Gen suspend .yild(Ix!) in {
	  | .next do {}
	  | .cancel do {
	    valis .end
	  }
	};

	Ix := add(Ix!,1);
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
	  logM(conc("add ",conc(_int2str(X),conc(" to ",_int2str(Tl!)))));
	  Tl := add(Tl!,X)
	}
	| .end do valis Tl!
      }
    };
    valis Tl!
  }

  main:(){}.
  main(){
    logM(_int2str(adder(0,10)));
  }

  conc:(string,string)=>string.
  conc(A,B) => _str_concat(A,B).

  logM:(string)=>().
  logM(M) => valof{
    try{
      _logmsg(M)
    } catch {_ do {}};
    valis ()
  }
  
}
