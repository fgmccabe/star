star.compiler.ltipe{
  import star.
  import star.multi.

  import star.compiler.types.

  public ltipe ::= .int64 |
  .flt64 |
  .uni |
  .bool |
  .ptr |
  .fnTipe(cons[ltipe],ltipe) |
  .prTipe(cons[ltipe]) |
  .tplTipe(cons[ltipe]) |
  .vdTipe.

  public implementation display[ltipe] => let{.
    showTp:(ltipe) => string.
    showTp(Tp) => case Tp in {
      | .int64 => "i64"
      | .flt64 => "f64"
      | .uni => "uni"
      | .bool => "bol"
      | .ptr => "ptr"
      | .fnTipe(As,R) => "#(showTp(.tplTipe(As)))->#(showTp(R))"
      | .prTipe(As) => "#(showTp(.tplTipe(As))){}"
      | .tplTipe(As) => "⟪#(interleave(As//showTp,",")*)⟫"
      | .vdTipe => "v"
    }
  .} in {
    disp = showTp
  }

  public implementation equality[ltipe] => let{.
    eq(Tp1,Tp2) => case Tp1 in {
      | .int64 => .int64.=Tp2
      | .flt64 => .flt64.=Tp2
      | .uni => .uni.=Tp2
      | .bool => .bool.=Tp2
      | .ptr => .ptr.=Tp2
      | .fnTipe(A1,R1) => .fnTipe(A2,R2).=Tp2 && eqs(A1,A2) && eq(R1,R2)
      | .prTipe(A1) => .prTipe(A2).=Tp2 && eqs(A1,A2)
      | .tplTipe(A1) => .tplTipe(A2).=Tp2 && eqs(A1,A2)
      | .vdTipe => .vdTipe.=Tp2
    }

    eqs([],[])=>.true.
    eqs([E1,..T1],[E2,..T2]) => eq(E1,E2) && eqs(T1,T2)
  .} in {
    X==Y => eq(X,Y)
  }

  public implementation hashable[ltipe] => let{.
    hsh(Tp) => case Tp in {
      | .uni => hash("unicode")
      | .int64 => hash("int64")
      | .flt64 => hash("flt64")
      | .bool => hash("bool")
      | .ptr => hash("ptr")
      | .fnTipe(A1,R1)=> hshs(A1,hash("=>"))*37+hsh(R1)
      | .prTipe(A1)=> hshs(A1,hash("{}"))
      | .tplTipe(A1)=>hshs(A1,hash("()"))
      | .vdTipe => hash("v")
    }

    hshs([],H)=>H.
    hshs([E1,..T1],H) => hshs(T1,H*37+hsh(E1)).
  .} in {
    hash(X) => hsh(X)
  }

  public implementation coercion[tipe,ltipe] => {
    _coerce(T) => reduceTp(T)
  }

  public implementation coercion[ltipe,multi[char]] => {
    _coerce(LT) => encTp(LT)
  }

  public implementation coercion[ltipe,string] => {
    _coerce(LT) => (encTp(LT)::cons[char])::string
  }

  public encTp:(ltipe)=>multi[char].
  encTp(Tp) => case Tp in {
    | .uni => [`c`]
    | .int64 => [`i`]
    | .flt64 => [`f`]
    | .bool => [`l`]
    | .ptr => [`p`]
    | .fnTipe(As,R) => [`F`,..encTp(.tplTipe(As))]++encTp(R)
    | .prTipe(As) => [`P`,..encTp(.tplTipe(As))]
    | .tplTipe(As) => [`(`]++.multi(As//encTp)++[`)`]
    | .vdTipe => [`v`]
  }

  public decTp:raises exception |= (cons[char])=>(ltipe,cons[char]).
  decTp([Ch,..Cs]) => case Ch in {
    | `c` => (.uni,Cs)
    | `i` => (.int64,Cs)
    | `f` => (.flt64,Cs)
    | `l` => (.bool,Cs)
    | `p` => (.ptr,Cs)
    | `(` => let{.
      decTps:raises exception |= (cons[char],cons[ltipe])=>
	(ltipe,cons[char]).
      decTps([`)`,..Chs],So) => (.tplTipe(reverse(So)),Chs).
      decTps(Chs,So) where (E,C1).=decTp(Chs) => decTps(C1,[E,..So]).
    .} in decTps(Cs,[])
    | `F` where (.tplTipe(As),C0).=decTp(Cs) && (Rt,Cx) .= decTp(C0) =>
      (.fnTipe(As,Rt),Cx)
    | `P` where (.tplTipe(As),Cx).=decTp(Cs) =>
      (.prTipe(As),Cx)
    | `v` => (.vdTipe,Cs)
    | _ default => throw .exception("invalid ltipe encoding: $(Ch)")
  }

  public reduceTp:(tipe)=>ltipe.
  reduceTp(T) => redTp(deRef(T)).

  redTp(Tp) => case Tp in {
    | .nomnal("char") => .uni
    | .nomnal("integer") => .int64
    | .nomnal("float") => .flt64
    | .nomnal("boolean") => .bool
    | .nomnal(_) => .ptr
    | .funType(As,R) =>
      .fnTipe(As//reduceTp,reduceTp(R))
    | .prcType(As) =>
      .prTipe(As//reduceTp)
    | .tupleType(A) => .tplTipe(A//reduceTp)
    | .voidType => .vdTipe
    | .allType(_,BTp) => redTp(deRef(BTp))
    | .existType(_,BTp) => redTp(deRef(BTp))
    | .constrainedType(BTp,Co) => extendFunTipe(redTp(deRef(BTp)),conArg(Co))
    | _ default => .ptr
  }

  conArg(.conTract(_,_,_)) => .some(.ptr).
  conArg(.hasField(_,_,_)) => .some(.ptr).
  conArg(.implicit(_,_)) => .some(.ptr).
  conArg(.raIses(_)) => .some(.int64).
  conArg(.constrainedCon(C,P)) => .some(reduceTp(typeOf(.constrainedCon(C,P)))).
  conArg(_) default => .none.

  public extendFunTipe:(ltipe,option[ltipe])=>ltipe.
  extendFunTipe(.fnTipe(As,Rs),.some(T)) => .fnTipe([T,..As],Rs).
  extendFunTipe(.prTipe(As),.some(T)) => .prTipe([T,..As]).
  extendFunTipe(.ptr,_) => .ptr.
  extendFunTipe(Tp,.some(T)) => .fnTipe([T],Tp).
  extendFunTipe(Tp,.none) => Tp.

  public implementation measure[ltipe->>integer] => {
    size(.fnTipe(A,_)) => size(A).
    size(.prTipe(A)) => size(A).
    size(.tplTipe(A)) => size(A).
    size(_) default => 0.
    isEmpty(.fnTipe(A,_)) => isEmpty(A).
    isEmpty(.prTipe(A)) => isEmpty(A).
    isEmpty(.tplTipe(A)) => isEmpty(A).
    isEmpty(_) default => .true.
  }

}
