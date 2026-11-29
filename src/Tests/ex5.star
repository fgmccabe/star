test.ex5{
  -- Multiple try scopes, each catching a different exception shape.

  contract all t ~~ display[t] ::= {
    disp:(t)=>string.
  }

  implementation display[integer] => {
    disp(X) => _int2str(X).
  }

  implementation display[divByZero] => {
    disp(.divByZero(N)) => "divide $(N) by zero"
  }

  -- implementation all x,y ~~ display[x], display[y] |= display[(x,y)] => {
  --   disp((A,B)) => "<$(A),$(B)>"
  -- }

  divByZero ::= .divByZero(integer).
  badIndex ::= .badIndex(integer).
  outOfRange ::= .outOfRange(integer,integer).

  div:raises divByZero |= (integer,integer) => integer.
  div(X,Y) => valof{
    if _int_eq(Y,0) then
      throw .divByZero(X)
    else{
      try {
	valis _int_div(X,Y)
      } catch {
	(_:errorCode) do {
	  _logmsg("caught divByZero");
	  throw .divByZero(X)
	}
      }
    }
  }

  safeDiv(X,Y){
    try{
      R = div(X,Y);
      _logmsg("-- safeDiv($(X),$(Y)): no exception --");
    } catch {
      (E:divByZero) do {
	_logmsg("-- safeDiv($(X),$(Y)): caught $(E) --");
      }
    }
  }

  -- pick:(integer) => integer.
  -- pick(Ix) => valof{
  --   try{
  --     try{
  --       if _int_lt(Ix,0) then
  --         throw .badIndex(Ix)
  --       else if _int_ge(Ix,3) then
  --         throw .outOfRange(Ix,3)
  --       else
  --         valis _int_times(Ix,10)
  --     } catch {
  --       .badIndex(I) do {
  --         _logmsg("caught badIndex, rethrowing as outOfRange");
  --         throw .outOfRange(I,0)
  --       }
  --     }
  --   } catch {
  --     .outOfRange(I,Mx) do {
  --       _logmsg("caught outOfRange");
  --       valis _int_minus(Mx,I)
  --     }
  --   }
  -- }

  -- shw:all x ~~ display[x] |= (x)=>string.
  -- shw(T) => "show $(T)".

  -- showPair:all a,b ~~ display[a],display[b] |= ((a,b))=>string.
  -- showPair((A,B)) => shw((A,B)).

  -- showing(){
  --   _logmsg(showPair((23,.divByZero(23))))
  -- }

  main:(){}.
  main(){
    -- showing();

    safeDiv(10,0);
    safeDiv(10,2);

    -- _logmsg("-- pick(-1): badIndex rethrown as outOfRange --");
    -- R3 = pick(-1);

    -- _logmsg("-- pick(5): outOfRange caught directly --");
    -- R4 = pick(5);

    -- _logmsg("-- pick(1): no exception --");
    -- R5 = pick(1)
  }
}
