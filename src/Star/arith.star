star.arith{
  import star.core.
  import star.bits.

  public contract all x ~~ arith[x] ::= {
    (+): (x,x)=>x.
    (-): (x,x)=>x.
    __minus: (x)=>x.
    zero: x.
    (*): (x,x)=>x.
    (/): (x,x)=>x throws exception.
    (%): (x,x)=>x throws exception.
    one:x.
  }.

  -- implement standard contracts for integers
  public implementation arith[integer] => {
    X+Y => _int_plus(X,Y).
    X-Y => _int_minus(X,Y).
    zero = 0.
    X*Y => _int_times(X,Y).
    X/Y => (try _int_div(X,Y) catch {(_:errorCode) => throw .exception("divide by zero")}).
    X%Y => (try _int_mod(X,Y) catch {(_:errorCode) => throw .exception("divide by zero")}).
    one = 1.
    __minus(Ix) => _int_minus(0,Ix).
  }.

  public implementation equality[integer] => {
    X == Y => _int_eq(X,Y).
  }

  public implementation hashable[integer] => {
    hash(X) => _int_hash(X).
  }

  public implementation comp[integer] => {
    X<Y => _int_lt(X,Y).
    X>=Y => _int_ge(X,Y).
  }

  public implementation measure[integer->>integer] => {
    size(_) => 1.
    isEmpty(_) => .false.
  }

  public implementation display[integer] => {
    disp(X) => _int2str(X).
  }

  public implementation format[integer] => {
    _format(X,F) => (try _int_format(X,F) catch {(_:errorCode) => "bad format"}).
  }

  public implementation arith[bigint] => {
    X+Y => _big_plus(X,Y).
    X-Y => _big_minus(X,Y).
    zero = 0b0.
    X*Y => _big_times(X,Y).
    X/Y => valof{
      try{
	(p,_) = _big_div(X,Y);
	valis p
      } catch {
	.divZero do throw .exception("divide by zero")
      }
    }
    X%Y => valof{
      try{
	(_,q) = _big_div(X,Y);
	valis q
      } catch {
	.divZero do throw .exception("divide by zero")
      }
    }
    one = 0b1.
    __minus(Ix) => _big_minus(0b0,Ix).
  }

  public implementation equality[bigint] => {
    X == Y => _big_eq(X,Y).
  }

  public implementation hashable[bigint] => {
    hash(X) => _big_hash(X).
  }

  public implementation comp[bigint] => {
    X<Y => _big_lt(X,Y).
    X>=Y => _big_ge(X,Y).
  }

  public implementation measure[bigint->>integer] => {
    size(_) => 1.
    isEmpty(_) => .false.
  }

  public implementation display[bigint] => {
    disp(B) => _big2str(B).
  }

  public implementation format[bigint] => {
    _format(X,F) => (try _big_format(X,F) catch { .eINVAL => "bad format"}).
  }

  -- implement standard contracts for floats
  public implementation arith[float] => {
    X+Y => _flt_plus(X,Y).
    X-Y => _flt_minus(X,Y).
    zero = 0.0.

    X*Y => _flt_times(X,Y).
    X/Y => (try _flt_div(X,Y) catch { .divZero => throw .exception("divide by zero")}).
    X%Y => (try _flt_mod(X,Y) catch { .divZero => throw .exception("divide by zero")}).
    one = 1.0.
    __minus(Dx) => _flt_minus(0.0,Dx).
  }

  nearlyEqual:(float,float,float)=>boolean.
  nearlyEqual(X,Y,epsilon) => valof{
    if _flt_eq(X,Y) then
      valis .true;

    absX = _flt_abs(X);
    absY = _flt_abs(Y);
    diff = _flt_abs(X-Y);

    if _flt_lt(diff,_flt_times(epsilon,_flt_plus(absX,absY))) then
      valis .true
    else
    valis .false
  }

  public implementation equality[float] => {
    X == Y => nearlyEqual(X,Y,1.0e-8)
  }

  public implementation hashable[float] => {
    hash(X) => _flt_hash(X).
  }

  public implementation comp[float] => {
    X<Y => _flt_lt(X,Y).
    X>=Y => _flt_ge(X,Y).
  }

  public (>) : all t ~~ comp[t] |= (t,t)=>boolean.
  X > Y => Y<X.

  public (=<): all t ~~ comp[t] |= (t,t)=>boolean.
  X =< Y => Y>=X.

  public min: all t ~~ comp[t] |= (t,t)=>t.
  min(X,Y) => X<Y ?? X || Y.

  public max: all t ~~ comp[t] |= (t,t)=>t.
  max(X,Y) => X>Y ?? X || Y.

  public abs: all t ~~ comp[t],arith[t] |= (t)=>t.
  abs(X) => X<zero ?? __minus(X) || X.

  public implementation display[float] => {
    disp(X) => _flt2str(X,0,`g`,.false).
  }

  public implementation format[float] => {
    _format(X,F) => (try _flt_format(X,F) catch { .eINVAL => "bad format"}).
  }

  public (+=):all e ~~ arith[e] |= (ref e,e){}.
  X += D do {
    X := X! + D
  }

  public (-=):all e ~~ arith[e] |= (ref e,e){}.
  X -= D do {
    X := X! - D
  }

  public contract all e ~~ pwr[e] ::= {
    (**) : (e,e)=>e
  }

  public implementation pwr[float] => {
    X**Y => _flt_pwr(X,Y)
  }

  public fma:(float,float,float)=>float.
  fma(A,B,C) => _flt_fma(A,B,C).

  public sqrt:(float)=>float throws exception.
  sqrt(X) => (try
    _sqrt(X)
    catch { (_:errorCode) => throw .exception("imaginary number")}).

  public ln:(float)=>float.
  ln(X) => _ln(X).

  public lg10:(float)=>float.
  lg10(X) => _lg10(X).

  public irand:(integer)=>integer.
  irand(L) => _irand(L).

  public seed:(integer){}.
  seed(S){
    _seed(S)
  }

  public random:()=>float.
  random() => _random().

  public contract all e ~~ bigsmall[e] ::= {
    smallest : e.
    largest : e.
  }

  public implementation bigsmall[integer] => {
    largest = (-1.<<.1).>>.1.
    smallest = (-1)-(-1.>>.1).
  }

  infinity = _ldexp(1.0,1024).
  neginfinity = _ldexp(-1.0,1024).

  public implementation bigsmall[float] => {
    largest = infinity.
    smallest = neginfinity.
  }

  -- Exact binary exponentiation for float powers of 10 (exact for 0 =< E =< 22)
  fltPow10:(integer)=>float.
  fltPow10(E) => let{.
    pw:(float,integer,float)=>float.
    pw(_,0,Acc) => Acc.
    pw(B,K,Acc) where (K.&.1)==1 => pw(_flt_times(B,B),K.>>.1,_flt_times(Acc,B)).
    pw(B,K,Acc) default => pw(_flt_times(B,B),K.>>.1,Acc).
  .} in pw(10.0,E,1.0).

  -- Binary exponentiation for bigints
  bigPow:(bigint,integer)=>bigint.
  bigPow(Base,Exp) => let{.
    pw:(bigint,integer,bigint)=>bigint.
    pw(_,0,Acc) => Acc.
    pw(B,K,Acc) where (K.&.1)==1 => pw(_big_times(B,B),K.>>.1,_big_times(Acc,B)).
    pw(B,K,Acc) default => pw(_big_times(B,B),K.>>.1,Acc).
  .} in pw(Base,Exp,0b1).

  -- Exact bit length of positive bigint B (2^(k-1) =< B < 2^k)
  bigBitLen:(bigint)=>integer.
  bigBitLen(B) => let{.
    grow:(bigint,integer,cons[(bigint,integer)])=>cons[(bigint,integer)].
    grow(P,Bits,Stk) where ~_big_lt(B,P) => grow(_big_times(P,P),Bits+Bits,.cons((P,Bits),Stk)).
    grow(_,_,Stk) default => Stk.

    shrink:(bigint,integer,cons[(bigint,integer)])=>integer.
    shrink(_,Res,.nil) => Res+1.
    shrink(Prod,Res,.cons((P,Bits),Stk)) => valof{
      Nxt = _big_times(Prod,P);
      if ~_big_lt(B,Nxt) then
        valis shrink(Nxt,Res+Bits,Stk)
      else
        valis shrink(Prod,Res,Stk)
    }.
  .} in shrink(0b1,0,grow(0b2,1,.nil)).

  -- Check whether Num / Den >= 2^E
  cmpPow2:(bigint,bigint,integer)=>boolean.
  cmpPow2(Num,Den,E) where E>=0 => _big_ge(Num,_big_times(Den,bigPow(0b2,E))).
  cmpPow2(Num,Den,E) default => _big_ge(_big_times(Num,bigPow(0b2,-E)),Den).

  -- Extract K bits of A / B (where 0 =< A < 2*B) as (Quot, Rem)
  extractBits:(bigint,bigint,integer,integer)=>(integer,bigint).
  extractBits(A,_,0,Acc) => (Acc,A).
  extractBits(A,B,K,Acc) where _big_ge(A,B) => valof{
    D = _big_minus(A,B);
    valis extractBits(_big_plus(D,D),B,K-1,(Acc.<<.1).|.1)
  }.
  extractBits(A,B,K,Acc) default => extractBits(_big_plus(A,A),B,K-1,Acc.<<.1).

  -- Pure-Star exact IEEE 754 decimal-to-float conversion: M * 10^Q
  public decimalToFloat:(bigint,integer)=>float.
  decimalToFloat(M,Q) => valof{
    if _big_eq(M,0b0) then
      valis 0.0
    else if _big_lt(M,0b0) then
      valis _flt_times(-1.0,decimalToFloat(_big_minus(0b0,M),Q))
    else {
      -- Tier 1: Clinger fast path (single rounding, provably exact)
      if ~_big_lt(0b9007199254740991,M) && Q >= -22 && Q =< 22 then {
        try {
          MF = _int2flt(_big2int(M));
          if Q >= 0 then
            valis _flt_times(MF,fltPow10(Q))
          else
            valis _flt_div(MF,fltPow10(-Q))
        } catch {
          (_:errorCode) do unreachable
        }
      };

      -- Early overflow/underflow bounds before computing 10^|Q|
      if Q > 1000000 then
        valis infinity;
      MBits = bigBitLen(M);
      if Q < -1000000 && MBits < 3000000 then
        valis 0.0;
      if Q > -2000000 && Q < 2000000 then {
        EstExp2 = MBits - 1 + ((Q * 217706) .>>>. 16);
        if EstExp2 > 1030 then
          valis infinity;
        if EstExp2 < -1080 then
          valis 0.0
      };

      -- Tier 2: Exact bigint rational scaling with ties-to-even rounding
      Num = (Q >= 0 ?? _big_times(M,bigPow(0b10,Q)) || M);
      Den = (Q >= 0 ?? 0b1 || bigPow(0b10,-Q));
      E0 = bigBitLen(Num) - bigBitLen(Den);
      Exp2 = (cmpPow2(Num,Den,E0) ?? E0 || E0 - 1);

      if Exp2 > 1023 then
        valis infinity;
      if Exp2 < -1075 then
        valis 0.0;

      A = (Exp2 >= 0 ?? Num || _big_times(Num,bigPow(0b2,-Exp2)));
      B = (Exp2 >= 0 ?? _big_times(Den,bigPow(0b2,Exp2)) || Den);

      if Exp2 == -1075 then {
        if _big_lt(B,A) then
          valis _ldexp(1.0,-1074)
        else
          valis 0.0
      };

      K = (Exp2 >= -1022 ?? 53 || Exp2 + 1075);
      (Mant0,Rem) = extractBits(A,B,K,0);
      RoundUp = _big_lt(B,Rem) || (_big_eq(Rem,B) && (Mant0 .&. 1) == 1);
      Mant = (RoundUp ?? Mant0 + 1 || Mant0);
      LsbExp = (Exp2 >= -1022 ?? Exp2 - 52 || -1074);

      try {
        valis _ldexp(_int2flt(Mant),LsbExp)
      } catch {
        (_:errorCode) do unreachable
      }
    }
  }

  -- public lg2:(integer)=>integer.
  -- lg2(X) => _int_lg2(X).
}
