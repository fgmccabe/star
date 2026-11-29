star.coerce{
  import star.core.

  public contract all s,d,e ~~ coercion[s,d] ::= {
    _coerce:(s)=>d.
  }

  public implementation coercion[integer,string] => {
    _coerce(Ix) => _int2str(Ix)
  }

  public implementation coercion[float,string] => {
    _coerce(Dx) => _flt2str(Dx,8,`g`,.false)
  }

  public implementation raises exception |= coercion[string,float] => {
    _coerce(Sx) => (try
      _str2flt(Sx)
      catch {
	(_:errorCode) =>
	  throw .exception("failed to parse [#(Sx)] as float")}
    ).
  }

  public implementation raises exception |= coercion[string,integer] => {
    _coerce(Sx) => (try
      _str2int(Sx)
      catch {
	(_:errorCode) =>
	  throw .exception("failed to parse [#(Sx)] as integer")}
    )
  }

  public implementation coercion[integer,integer] => {
    _coerce(X) => X.
  }

  public implementation raises exception |= coercion[integer,float] => {
    _coerce(Ix) => (try
      _int2flt(Ix)
      catch {
	(_:errorCode) =>
	  throw .exception("#(_int2str(Ix)) out of range as float")}
    )
  }

  public implementation raises exception |= coercion[float,integer] => {
    _coerce(Dx) => (try
      _flt2int(Dx)
      catch {
	| .eINVAL => throw .exception("#(_flt2str(Dx,8,`g`,.false)) not integral")
	| .eRANGE => throw .exception("#(_flt2str(Dx,8,`g`,.false)) out of range as integer")
      }
    )
  }

  public implementation coercion[float,float] => {
    _coerce(X) => X
  }

  public implementation coercion[bigint,string] => {
    _coerce(B) => _big2str(B).
  }

  public implementation raises exception |= coercion[string,bigint] => {
    _coerce(S) => ( try _str2big(S)
      catch {
	(_:errorCode) =>
	  throw .exception("failed to parse [#(S)] as bigint")}
    )
  }

  public implementation coercion[integer,bigint] => {
    _coerce(Ix) => _int2big(Ix).
  }

  public implementation raises exception |= coercion[bigint,integer] => {
    _coerce(Bx) => (try _big2int(Bx)
      catch {
	(_:errorCode) =>
	  throw .exception("#(_big2str(Bx)) cannot be coerced to integer")
      })
  }

  public implementation all a,b,e,f ~~ coercion[a,b], coercion[e,f] |= coercion[(a,e),(b,f)] => {
    _coerce((A,B)) => (_coerce(A),_coerce(B)).
  }
}
