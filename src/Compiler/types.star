star.compiler.types{
  import star.
  import star.iterable.
  import star.sort.

  import star.compiler.location.
  import star.compiler.misc.

  public tipe ::= .voidType
  | .anonType
  | .kVar(string)
  | .kFun(string,integer)
  | .tVar(tv,string)
  | .tFun(tv,integer,string)
  | .nomnal(string)
  | .tpFun(string,integer)
  | .tpExp(tipe,tipe)
  | .tupleType(cons[tipe])
  | .funType(cons[tipe],tipe)
  | .prcType(cons[tipe])
  | .cnsType(cons[tipe],tipe)
  | .structType(tipe,tipe)
  | .allType(tipe,tipe)
  | .existType(tipe,tipe)
  | .faceType(cons[(string,tipe)],cons[(string,typeRule)])
  | .constrainedType(tipe,constraint).

  public typeRule ::= .typeExists(tipe,tipe)
  | .contractExists(string,cons[tipe],cons[tipe],tipe)
  | .typeLambda(tipe,tipe)
  | .allRule(tipe,typeRule).

  public constraint ::=
  | .conTract(string,cons[tipe],cons[tipe])
  | .hasField(tipe,string,tipe)
  | .implicit(string,tipe)
  | .raIses(tipe)
  | .constrainedCon(constraint,constraint).

  tv ::= tv{
    binding : ref option[tipe].
  }

  hasKind:(tipe)=>integer.
  hasKind(Tp) => case Tp in {
    | .anonType => 0
    | .voidType => 0
    | .kVar(_) => 0
    | .kFun(_,Ar) => Ar
    | .tVar(_,_) => 0
    | .tFun(_,Ar,_) => Ar
    | .nomnal(_) => 0
    | .tpFun(_,Ar) => Ar
    | .tpExp(Op,_) => hasKind(Op)-1
    | .tupleType(_) => 0
    | .funType(_,_) => 0
    | .prcType(_) => 0
    | .cnsType(_,_) => 0
    | .structType(_,_) => 0
    | .allType(_,T) => hasKind(T)
    | .existType(_,T) => hasKind(T)
    | .faceType(_,_) => 0
    | .constrainedType(T,_) => hasKind(T)
  }

  public isIdenticalVar:(tipe,tipe) => boolean.
  isIdenticalVar(T1,T2) => isIdent(deRef(T1),deRef(T2)).

  isIdent(.tVar(_,K1),.tVar(_,K2)) => K1==K2.
  isIdent(.tFun(_,A1,K1),.tFun(_,A2,K2)) => K1==K2 && A1==A2.
  isIdent(_,_) default => .false.

  public isUnbound:(tipe) => boolean.
  isUnbound(.tVar(B,_)) => ((T?=B.binding!) ?? isUnbound(T) || .true).
  isUnbound(.tFun(B,_,_)) => ((T?=B.binding!) ?? isUnbound(T) || .true).
  isUnbound(_) default => .false.

  public isUnboundFVar:(tipe) => option[integer].
  isUnboundFVar(.tVar(B,_)) => ((T?=B.binding!) ?? isUnboundFVar(T) || .none).
  isUnboundFVar(.tFun(B,Ar,_)) =>
    ((T?=B.binding!) ?? isUnboundFVar(T) || .some(Ar)).
  isUnboundFVar(.kFun(B,Ar)) => .some(Ar).
  isUnboundFVar(_) default => .none.

  public isBound:(tipe)=>boolean.
  isBound(V) => ~ isUnbound(V).

  public setBinding:(tipe,tipe) => ().
  setBinding(.tVar(B,_),T) where 0==hasKind(T) => bnd(B,T).
  setBinding(.tFun(B,Ar,_),T) where hasKind(T)==Ar => bnd(B,T).
  setBinding(V,T) => valof{
    logMsg(.info,"Cannot bind $(V) to $(T)");
    unreachable
  }

  bnd:(tv,tipe) => ().
  bnd(B,T) where B.binding! == .none => valof {
    B.binding := .some(T);
    valis ()
  }
  bnd(_,_) default => ().

  public resetBinding:(tipe) => ().
  resetBinding(.tVar(B,_)) => valof {
    B.binding := .none;
    valis ()
  }
  resetBinding(.tFun(B,_,_)) => valof{
    B.binding := .none;
    valis ()
  }

  public deRef:(tipe) => tipe.
  deRef(.tVar(B,_)) where T?=B.binding! => deRef(T).
  deRef(.tFun(B,_,_)) where T?=B.binding! => deRef(T).
  deRef(Tp) default => Tp.

  public newTypeVar:(string) => tipe.
  newTypeVar(Pre) => .tVar(tv{ binding = ref .none. },genSym(Pre)).

  public newTypeFun:(string,integer) => tipe.
  newTypeFun(Pre,Ax) => .tFun(tv{ binding = ref .none. },Ax,genSym(Pre)).

  public mkTypeExp:(tipe,cons[tipe])=>tipe.
  mkTypeExp(Tp,[]) => Tp.
  mkTypeExp(Tp,[A,..L]) => mkTypeExp(.tpExp(Tp,A),L).

  public makeTpExp:(string,cons[tipe]) => tipe.
  makeTpExp(Nm,Args) => mkTypeExp(.tpFun(Nm,size(Args)),Args).

  public getTypeArgs:(tipe) => option[(tipe,cons[tipe])].
  getTypeArgs(T) => case deRef(T) in {
    | .tpExp(O,A) where [F,..As] .= unravelTArgs(deRef(O),[A]) => .some((F,As))
    | _ default => .none
  }

  unravelTArgs:(tipe,cons[tipe]) => cons[tipe].
  unravelTArgs(.tpExp(O,A),S) => unravelTArgs(deRef(O),[A,..S]).
  unravelTArgs(T,S) => [T,..S].

  public mkConType:(string,cons[tipe],cons[tipe])=>tipe.
  mkConType(N,T,D) where L .= T++D => mkTypeExp(.tpFun(N,size(L)),L).

  public implementation equality[tipe] => {
    T1==T2 => eqType(T1,T2,[]).
  }

  public implementation equality[typeRule] => {
    T1==T2 => identTypeRule(T1,T2,[]).
  }

  eqType:(tipe,tipe,cons[(tipe,tipe)]) => boolean.
  eqType(T1,T2,L) => identType(deRef(T1),deRef(T2),L).

  identType:(tipe,tipe,cons[(tipe,tipe)]) => boolean.
  identType(.voidType,.voidType,_) => .true.
  identType(.anonType,.anonType,_) => .true.
  identType(.kVar(N1),.kVar(N2),_) => N1==N2.
  identType(.kFun(N1,A1),.kFun(N2,A2),_) => N1==N2 && A1==A2.
  identType(.tVar(_,N1),.tVar(_,N2),_) => N1==N2.
  identType(.tFun(_,A1,N1),.tFun(_,A2,N2),_) => N1==N2 && A1==A2.
  identType(.nomnal(N1),.nomnal(N2),_) => N1==N2.
  identType(.tpFun(N1,A1),.tpFun(N2,A2),_) => N1==N2 && A1==A2.
  identType(.tpExp(O1,A1),.tpExp(O2,A2),Q) =>
    eqType(O1,O2,Q) && eqType(A1,A2,Q).
  identType(.tupleType(E1),.tupleType(E2),Q) where size(E1)==size(E2) => identTypes(E1,E2,Q).
  identType(.funType(A1,R1),.funType(A2,R2),Q) where size(A1)==size(A2) =>
    identTypes(A1,A2,Q) && identType(R1,R2,Q).
  identType(.prcType(A1),.prcType(A2),Q) where size(A1)==size(A2) =>
    identTypes(A1,A2,Q).
  identType(.cnsType(A1,R1),.cnsType(A2,R2),Q) where size(A1)==size(A2) =>
    identTypes(A1,A2,Q) && identType(R1,R2,Q).
  identType(.structType(F1,R1),.structType(F2,R2),Q) => identType(F1,F2,Q) && identType(R1,R2,Q).
  identType(.allType(V1,T1),.allType(V2,T2),Q) =>
    eqType(V1,V2,Q) && eqType(T1,T2,Q).
  identType(.existType(V1,T1),.existType(V2,T2),Q) =>
    eqType(V1,V2,Q) && eqType(T1,T2,Q).
  identType(.faceType(V1,T1),.faceType(V2,T2),Q) =>
    identNmTypes(V1,V2,Q) && identRules(T1,T2,Q).
  identType(.constrainedType(T1,C1),.constrainedType(T2,C2),Q) =>
    eqType(T1,T2,Q) && eqConstraint(C1,C2,Q).
  identType(_,_,_) default => .false.

  identTypes([],[],_) => .true.
  identTypes([E1,..L1],[E2,..L2],Q) =>
    eqType(E1,E2,Q) && identTypes(L1,L2,Q).

  identTypeRule(.typeExists(V1,T1),.typeExists(V2,T2),Q) =>
    eqType(V1,V2,Q) && eqType(T1,T2,Q).
  identTypeRule(.contractExists(N1,A1,D1,T1),.contractExists(N2,A2,D2,T2),Q) =>
    N1==N2 && identTypes(A1,A2,Q) && identTypes(D1,D2,Q) && eqType(T1,T2,Q).
  identTypeRule(.allRule(Q1,R1),.allRule(Q2,R2),Q) =>
    eqType(Q1,Q2,[]) && identTypeRule(R1,R2,Q).
  identTypeRule(.typeLambda(V1,T1),.typeLambda(V2,T2),Q) =>
    eqType(V1,V2,Q) && eqType(T1,T2,Q).

  eqConstraint(.conTract(N1,T1,D1),.conTract(N2,T2,D2),Q) =>
    N1==N2 && identTypes(T1,T2,Q) && identTypes(D1,D2,Q).
  eqConstraint(.hasField(T1,F,R1),.hasField(T2,F,R2),Q) =>
    eqType(T1,T2,Q) && eqType(R1,R2,Q).
  eqConstraint(.implicit(N1,T1),.implicit(N2,T2),Q) =>
    N1==N2 && eqType(T1,T2,Q).
  eqConstraint(.raIses(T1),.raIses(T2),Q) => eqType(T1,T2,Q).
  eqConstraint(.constrainedCon(C1,P1),.constrainedCon(C2,P2),Q) =>
    eqConstraint(C1,C2,Q) && eqConstraint(P1,P2,Q).
  eqConstraint(_,_,_) default => .false.

  identNmTypes(L1,L2,Q) => let{.
    identPrs([],[]) => .true.
    identPrs([(Nm,E1),..l1],[(Nm,E2),..l2]) =>
      eqType(E1,E2,Q) && identPrs(l1,l2).
    identPrs(_,_) => .false.
  .} in identPrs(sortFields(L1),sortFields(L2)).

  identRules(L1,L2,Q) => let{.
    identRls([],[]) => .true.
    identRls([(N,R1),..Rs1],[(N,R2),..Rs2]) =>
      identTypeRule(R1,R2,Q) && identRls(Rs1,Rs2).
    identRls(_,_) default => .false.
  .} in identRls(sortFields(L1),sortFields(L2)).

  public implementation equality[constraint] => {
    .conTract(N1,T1,D1) == .conTract(N2,T2,D2) => N1==N2 && T1==T2 && D1==D2.
    .hasField(V1,N1,T1) == .hasField(V2,N2,T2) => N1==N2 && V1==V2 && T1==T2.
    .implicit(N1,T1) == .implicit(N2,T2) => N1==N2 && T1==T2.
    .raIses(T1) == .raIses(T2) => T1==T2.
    .constrainedCon(C1,P1) == .constrainedCon(C2,P2) => C1==C2 && P1==P2.
    _ == _ default => .false.
  }

  public implementation display[tipe] => {
    disp(T) => showType(T,10000)
  }

  public implementation display[constraint] => {
    disp(C) => showConstraint(C,10000)
  }

  public implementation display[typeRule] => {
    disp(T) => shTipeRule(T,10000)
  }

  public showType:(tipe,integer) => string.
  showType(T,Dp) => shTipe(deRef(T),Dp).

  shTipe:(tipe,integer) => string.
  shTipe(Tp,Dp) => case Tp in {
    | .anonType => "_"
    | .voidType => "void"
    | .kVar(Nm) => "%%#(Nm)"
    | .kFun(Nm,Ar) => "%%#(Nm)/$(Ar)"
    | .tVar(V,Nm) => "%#(Nm)"
    | .tFun(_,Ar,Nm) => "%#(Nm)/$(Ar)"
    | .nomnal(Nm) => Nm
    | .tpFun(Nm,Ar) => "#(Nm)/$(Ar)"
    | .tpExp(O,A) => showTpExp(deRef(O),[A],Dp)
    | .tupleType(A) => "(#(showTypes(A,Dp)*))"
    | .funType(A,R) => "(#(showTypes(A,Dp)*))=>#(showType(R,Dp))"
    | .prcType(A) => "(#(showTypes(A,Dp)*)){}"
    | .cnsType(A,R) => "(#(showTypes(A,Dp)*)) <=> #(showType(R,Dp))"
    | .structType(F,R) => "#(showType(F,Dp)) <=> #(showType(R,Dp))"
    | .allType(A,T) => "all #(showBound(A,Dp))#(showMoreQuantified(T,Dp))"
    | .existType(A,T) => "exists #(showBound(A,Dp))#(showMoreXQuantified(T,Dp))"
    | .faceType(Els,Tps) => "{#(showTypeEls(Els,Tps,Dp))}"
    | .constrainedType(T,C) => "(#(showConstraint(C,Dp))) |= #(showType(T,Dp))"
  }

  shContract(Nm,Tps,[],Dp) => "#(Nm)[#(showTypes(Tps,Dp)*)]".
  shContract(Nm,Tps,Dps,Dp) => "#(Nm)[#(showTypes(Tps,Dp)*)->>#(showTypes(Dps,Dp)*)]".

  showTypes:(cons[tipe],integer) => cons[string].
  showTypes(_,0) => ["..."].
  showTypes(E,Dp) => showEls(E,Dp-1,"").

  shTipeRule(.typeExists(A,T),Dp) =>
    "#(showType(A,Dp)) <~ #(showType(T,Dp))".
  shTipeRule(.contractExists(N,A,D,T),Dp) => "#(shContract(N,A,D,Dp)) ::= #(shTipe(T,Dp))".
  shTipeRule(.allRule(Q,R),Dp) =>
    "all #(showBound(Q,Dp)) #(showMoreQRule(R,Dp))".
  shTipeRule(.typeLambda(A,T),Dp) =>
    "#(showType(A,Dp)) ~> #(showType(T,Dp))".

  showMoreQRule(.allRule(Q,R),Dp) =>
    ", #(showBound(Q,Dp))#(showMoreQRule(R,Dp))".
  showMoreQRule(R,Dp) =>
    " ~~ #(shTipeRule(R,Dp))".

  showEls:(cons[tipe],integer,string) => cons[string].
  showEls([],_,_) => [].
  showEls([T,..Tps],Dp,Sep) => [Sep,showType(T,Dp),..showEls(Tps,Dp,", ")].

  showTypeEls:(cons[(string,tipe)],cons[(string,typeRule)],integer) => string.
  showTypeEls(Els,Tps,Dp) =>
    interleave({"#(Nm)\:#(showType(Tp,Dp))" | (Nm,Tp) in Els} ++
      { shTipeRule(Rl,Dp) | (Nm,Rl) in Tps},".\n")*.

  showTpExp:(tipe,cons[tipe],integer) => string.
  showTpExp(.tpFun("ref",1),[R],Dp) => "ref #(showType(R,Dp-1))".
  showTpExp(.tpFun(Nm,Ar),A,Dp) where size(A)==Ar => "#(Nm)[#(showTypes(A,Dp-1)*)]".
  showTpExp(.tpExp(O,A),R,Dp) => showTpExp(deRef(O),[A,..R],Dp).
  showTpExp(Op,A,Dp) => "#(showType(Op,Dp-1))[#(showTypes(A,Dp-1)*)]".

  shTpExp:(tipe,string,string,integer) => string.
  shTpExp(.tpExp(T,A),Sep,R,Dp) => shTpExp(deRef(T),",","#(showType(A,Dp))#(Sep)#(R)",Dp).
  shTpExp(.tpFun(Nm,_),Sep,R,Dp) => "#(Nm)[#(R)".
  shTpExp(.kVar(Nm),Sep,R,Dp) => "#(Nm)[#(R)".
  shTpExp(.kFun(Nm,_),Sep,R,Dp) => "#(Nm)[#(R)".
  shTpExp(.tFun(_,_,Nm),Sep,R,Dp) => "#(Nm)[#(R)".
  shTpExp(T,Sep,R,Dp) => "#(showType(T,Dp))[#(R)".

  showAllConstraints([],Dp) => "".
  showAllConstraints([C,..Cs],Dp) => "#(showConstraint(C,Dp))#(showMoreConstraints(Cs,Dp))".

  showMoreConstraints:(cons[constraint],integer) => string.
  showMoreConstraints([],_) => "|=".
  showMoreConstraints([C,..Cs],Dp) => ", #(showConstraint(C,Dp))#(showMoreConstraints(Cs,Dp))".

  showMoreQuantified(.allType(V,T),Dp) => ", #(showBound(V,Dp))#(showMoreQuantified(T,Dp))".
  showMoreQuantified(T,Dp) => " ~~ #(showType(T,Dp))".

  showMoreXQuantified(.existType(V,T),Dp) => ", #(showBound(V,Dp))#(showMoreXQuantified(T,Dp))".
  showMoreXQuantified(T,Dp) => " ~~ #(showType(T,Dp))".

  showBound(V,Dp) => showType(V,Dp).

  showConstraint(.conTract(Nm,T,D),Dp) => shContract(Nm,T,D,Dp).
  showConstraint(.hasField(Tp,Fld,Fc),Dp) => "#(showType(Tp,Dp)) <~ {#(Fld):#(showType(Fc,Dp))}".
  showConstraint(.implicit(Fld,Tp),Dp) => "#(Fld) |: #(showType(Tp,Dp))".
  showConstraint(.raIses(Tp),Dp) => "raises #(showType(Tp,Dp))".
  showConstraint(.constrainedCon(C,P),Dp) => "(#(showConstraint(P,Dp)) |= #(showConstraint(C,Dp)))".

  showDeps([],_) => "".
  showDeps(Els,Dp) => "->>#(showTypes(Els,Dp)*)".

  -- validType return .none if the type is valid, otherwise it returns a reason it is not
  public validType:(tipe,boolean) => option[string].
  validType(T,Allow) => validTp(deRef(T),[],Allow).

  validTp:(tipe,cons[tipe],boolean) => option[string].
  validTp(Tp,Q, Allow) => case Tp in {
    | .anonType => .none
    | .voidType => .none
    | .kVar(Nm) => ({? Tp in Q ?} ?? .none || .some("unexpected quantified var $(Tp)"))
    | .kFun(Nm,Ar) => ({? Tp in Q ?} ?? .none || .some("unexpected quantified var $(Tp)"))
    | .tVar(V,Nm) => (Allow ?? .none || .some("unexpected free var $(Tp)"))
    | .tFun(_,Ar,Nm) => (Allow ?? .none || .some("unexpected free var $(Tp)"))
    | .nomnal(Nm) => .none
    | .tpFun(Nm,Ar) => .none
    | .tpExp(O,A) => (Msg ?= validTp(deRef(O),Q,Allow) ?? .some(Msg) || validTp(deRef(A),Q,Allow))
    | .tupleType(A) => validTps(A,Q,Allow)
    | .funType(A,R) => (Msg ?= validTps(A,Q,Allow) ?? .some(Msg) ||
      validTp(deRef(R),Q,Allow))
    | .prcType(A) => validTps(A,Q,Allow)
    | .cnsType(A,R) =>(Msg ?= validTps(A,Q,Allow) ?? .some(Msg) ||
      validTp(deRef(R),Q,Allow))
    | .structType(F,R) => (Msg ?= validTp(deRef(F),Q,Allow) ?? .some(Msg) ||
      validTp(deRef(R),Q,Allow))
    | .allType(A,T) => validTp(deRef(T),[A,..Q],Allow)
    | .existType(A,T) => validTp(deRef(T),[A,..Q],Allow)
    | .faceType(Els,Tps) => validFldTps(Els,Q,Allow)
    | .constrainedType(T,C) => (Msg ?= validTp(deRef(T),Q,Allow) ?? .some(Msg) || validCon(C,Q,Allow))
  }

  validTps([],_,_) => .none.
  validTps([Tp,..Tps],Q,Allow) =>
    (Msg ?= validTp(deRef(Tp),Q,Allow) ?? .some(Msg) || validTps(Tps,Q,Allow)).

  validFldTps([],_,_) => .none.
  validFldTps([(_,Tp),..Tps],Q,Allow) =>
    (Msg ?= validTp(deRef(Tp),Q,Allow) ?? .some(Msg) || validFldTps(Tps,Q,Allow)).

  validCon(.conTract(_,T,D),Q,Allow) =>
    (Msg ?= validTps(T,Q,Allow) ?? .some(Msg) || validTps(D,Q,Allow)).
  validCon(.hasField(T,_,FT),Q,Allow) =>
    (Msg ?= validTp(T,Q,Allow) ?? .some(Msg) || validTp(FT,Q,Allow)).
  validCon(.implicit(_,T),Q,Allow) => validTp(T,Q,Allow).
  validCon(.raIses(T),Q,Allow) => validTp(T,Q,Allow).
  validCon(.constrainedCon(C,P),Q,Allow) =>
    (Msg ?= validCon(C,Q,Allow) ?? .some(Msg) || validCon(P,Q,Allow)).

  -- in general, hashing types is not reliable because of unification
  public implementation hashable[tipe] => let{.
    hsh(Tp) => case Tp in {
      | .voidType => 0
      | .anonType => -1
      | .kVar(Nm) => hash(Nm)
      | .kFun(Nm,Ar) => Ar*37+hash(Nm)
      | .tVar(_,Nm) => hash("V")+hash(Nm)
      | .tFun(_,Ar,Nm) => (hash("F")+Ar)*37+hash(Nm)
      | .nomnal(Nm) => hash(Nm)
      | .tpFun(Nm,Ar) => Ar*37+hash(Nm)
      | .tpExp(O,A) => hsh(deRef(O))*37+hsh(deRef(A))
      | .tupleType(Els) => hshEls((hash("()")*37+size(Els))*37,Els)
      | .funType(A,R) => ((hshEls(size(A),A)*37)+hsh(R))*37+hash("=>")
      | .prcType(A) => (hshEls(size(A),A)*37)*37+hash("{}")
      | .cnsType(A,R) => ((hshEls(size(A),A)*37)+hsh(R))*37+hash("<=>")
      | .structType(F,R) => ((hsh(F)*37)+hsh(R))*37+hash("<=>")
      | .faceType(Els,Tps) =>
	hshRules(hshFields(hash("{}")*37+size(Els)+size(Tps),Els),Tps)
      | .allType(V,T) => (hash("all")*37+hsh(deRef(V)))*37+hsh(deRef(T))
      | .existType(V,T) => (hash("exist")*37+hsh(deRef(V)))*37+hsh(deRef(T))
      | .constrainedType(T,C) => (hash("|=")*37+hsh(deRef(T)))*37+hshCon(C)
    }

    hshCon(.conTract(N,T,D)) => hshEls(hshEls(hash(N)*37,T),D).
    hshCon(.implicit(N,T)) => hash(N)*37+hash(T).
    hshCon(.hasField(V,F,T)) =>
      ((hash("<~")*37+hash(F))*37+hsh(deRef(V)))*37+hsh(deRef(T)).
    hshCon(.raIses(T)) => hash("raises")*37+hsh(deRef(T)).
    hshCon(.constrainedCon(C,P)) => (hash("|=")*37+hshCon(C))*37+hshCon(P).

    hshEls(H,Els) => foldLeft((El,Hx)=>Hx*37+hsh(deRef(El)),H,Els).

    hshFields(H,Els) => foldLeft(((Nm,Tp),Hx)=>(Hx*37+hash(Nm))*37+hsh(deRef(Tp)),H,Els).
    hshRules(H,Rls) => foldLeft((Rl,Hx)=>hash(Rl),H,Rls).
  .} in {
    hash(Tp) => hsh(deRef(Tp)).
  }

  public implementation hashable[typeRule] => let{.
    hashEls(Els) => foldLeft((El,Hx)=>Hx*37+hash(deRef(El)),0,Els).

    hshRl(Rle) => case Rle in {
      | .typeExists(L,R) => (hash("<~")*37+hash(deRef(L)))*37+hash(deRef(R))
      | .contractExists(N,Ts,Ds,R) =>
	(((hash("contract")*37+hash(N))*37+hashEls(Ts))*37+hashEls(Ds))*37+
	hash(deRef(R))
      | .typeLambda(L,R) => (hash("~>")*37+hash(deRef(L)))*37+hash(deRef(R))
      | .allRule(V,Rl) => (hash("all")*37+hash(deRef(V)))*37+hshRl(Rl)
    }.
  .} in {
    hash(Rl) => hshRl(Rl)
  }

  public contract all c,t ~~ hasType[c->>t] ::= {
    typeOf:(c)=>t.
  }

  public tpName:(tipe)=>string.
  tpName(Tp) => let{.
    tName(.anonType) => "_".
    tName(.voidType) => "void".
    tName(.nomnal(Nm)) => Nm.
    tName(.tpExp(O,A)) => tName(deRef(O)).
    tName(.kVar(Nm)) => Nm.
    tName(.kFun(Nm,_)) => Nm.
    tName(.tpFun(Nm,_)) => Nm.
    tName(.tVar(_,_)) => "_".
    tName(.tFun(_,_,_)) => "!_".
    tName(.allType(_,T)) => tName(deRef(T)).
    tName(.existType(_,T)) => tName(deRef(T)).
    tName(.constrainedType(T,_)) => tName(deRef(T)).
    tName(.tupleType(A)) => "!()$(size(A))".
    tName(.funType(_,_)) => "=>".
    tName(.prcType(_)) => "{}".
    tName(.cnsType(_,_)) => "<=>".
    tName(.structType(_,_)) => "<=>".
    tName(.faceType(Flds,_)) => "{}$(hash(interleave(sort(Flds,cmpFlds)//fst,"|")*))".
  .} in tName(deRef(Tp)).

  public conTractName:(constraint)=>string.
  conTractName(.conTract(Nm,_,_)) => Nm.

  public implementationName:(constraint) => string.
  implementationName(.conTract(Nm,Tps,_)) =>
    interleave([Nm,..(Tps//(T)=>typeSurfaceNm(deRef(T)))],"!")*.
  implementationName(.raIses(Tp)) =>
    interleave(["raises",typeSurfaceNm(deRef(Tp))],"!")*.
  implementationName(.constrainedCon(C,_)) => implementationName(C).

  public typeSurfaceNm:(tipe)=>string.
  typeSurfaceNm(Tp) => let{.
    tpSfNm(.anonType) => "_".
    tpSfNm(.voidType) => "void".
    tpSfNm(.nomnal(Nm)) => Nm.
    tpSfNm(.tpExp(O,A)) => tpSfNm(deRef(O)).
    tpSfNm(.kVar(Nm)) => Nm.
    tpSfNm(.kFun(Nm,_)) => Nm.
    tpSfNm(.tpFun(Nm,_)) => Nm.
    tpSfNm(.tVar(_,_)) => "_".
    tpSfNm(.tFun(_,_,_)) => "_".
    tpSfNm(.allType(_,T)) => tpSfNm(deRef(T)).
    tpSfNm(.existType(_,T)) => tpSfNm(deRef(T)).
    tpSfNm(.constrainedType(T,_)) => tpSfNm(deRef(T)).
    tpSfNm(.tupleType(A)) => "()$(size(A))".
    tpSfNm(.prcType(A)) => "()$(size(A)){}".
    tpSfNm(.funType(A,R)) => "()$(size(A))=>#(tpSfNm(R))".
    tpSfNm(.cnsType(A,R)) => "()$(size(A))<=>#(tpSfNm(R))".
    tpSfNm(.structType(F,R)) => "#(tpSfNm(F))<=>#(tpSfNm(R))".
    tpSfNm(.faceType(Flds,_)) =>
      "{}$(hash(interleave(sort(Flds,cmpFlds)//fst,"|")*))".
  .} in tpSfNm(deRef(Tp)).

  public tpRuleName:(typeRule) => string.
  tpRuleName(.typeExists(L,_)) => tpName(deRef(L)).
  tpRuleName(.contractExists(Nm,_,_,_)) => Nm.
  tpRuleName(.typeLambda(L,_)) => tpName(deRef(L)).
  tpRuleName(.allRule(_,Rl)) => tpRuleName(Rl).

  cmpFlds:all x ~~ ((string,x),(string,x))=>boolean.
  cmpFlds((N1,_),(N2,_))=>N1<N2.

  public implementation hasType[tipe->>tipe] => {
    typeOf = id
  }

  public implementation hasType[constraint->>tipe] => {
    typeOf(.conTract(Nm,T,D)) => mkConType(Nm,T,D).
    typeOf(.hasField(Tp,_,FTp)) => .funType([Tp],FTp).
    typeOf(.implicit(_,Tp)) => Tp.
    typeOf(.raIses(_)) => .nomnal("integer").
    typeOf(.constrainedCon(C,P)) where (Pres,Base) .= deConstrainCon(.constrainedCon(C,P)) =>
      .funType(Pres//typeOf,typeOf(Base)).
  }

  public implementation all e ~~ hasType[e->>tipe] |= hasType[cons[e]->>tipe] => {
    typeOf(L) => .tupleType(L//typeOf)
  }

  public fieldTypes:(tipe)=>option[cons[(string,tipe)]].
  fieldTypes(Tp) where .faceType(Fs,_) .= deRef(Tp) => .some(sortFields(Fs)).
  fieldTypes(_) default => .none.

  public fieldInFace:(tipe,string)=>option[tipe].
  fieldInFace(Tp,Fld) where .faceType(Fs,_) .= deRef(Tp) => {! FTp | (Fld,FTp) in Fs !}.

  public sortFields:all x ~~ (cons[(string,x)])=>cons[(string,x)].
  sortFields(Tps) => sort(Tps,cmpFlds).

  public arity:(tipe)=>integer.
  arity(Tp) => ar(deRef(Tp)).
  ar(Tp) where .constrainedType(T,_).=Tp => arity(T)+1.
  ar(Tp) where .funType(A,_).=Tp => size(A).
  ar(Tp) where .prcType(A).=Tp => size(A).
  ar(Tp) where .cnsType(A,_).=Tp => size(A).
  ar(Tp) where .structType(Face,_).=Tp => arity(Face).
  ar(Tp) where .tupleType(A).=Tp => size(A).
  ar(Tp) where .faceType(A,_).=Tp => size(A).
  ar(Tp) where .allType(_,I) .= Tp => arity(I).
  ar(Tp) where .existType(_,I) .= Tp => arity(I).
  ar(_) default => 0.

  public emptyFace = .faceType([],[]).

  public funcType(A,B) => .funType(A,B).
  public procType(A) => .prcType(A).
  public consType(A,B) => .cnsType(A,B).
  public enumType(A) => .cnsType([],A).
  public lstType(Tp) => .tpExp(.tpFun("cons",1),Tp).
  public refType(Tp) => .tpExp(.tpFun("ref",1),Tp).
  public tagType(Tp) => .tpExp(.tpFun("tag",1),Tp).
  public optType(Tp) => .tpExp(.tpFun("option",1),Tp).
  public fiberType(R,S) => .tpExp(.tpExp(.tpFun("fiber",2),R),S).
  public singleType(A) => .tpExp(.tpFun("star.core*single",1),A).
  public futureType(A,B) => .tpExp(.tpExp(.tpFun("future",2),A),B).

  public funTypeArg:(tipe) => option[cons[tipe]].
  funTypeArg(.allType(_,T)) => funTypeArg(deRef(T)).
  funTypeArg(.constrainedType(T,C)) where FTp ?= funTypeArg(deRef(T)) =>
    .some(extendArgType(FTp,.some(C))).
  funTypeArg(Tp) where .funType(A,_) .= deRef(Tp) => .some(A).
  funTypeArg(Tp) where .prcType(A) .= deRef(Tp) => .some(A).
  funTypeArg(Tp) where .cnsType(A,_) .= deRef(Tp) => .some(A).
  funTypeArg(_) default => .none.

  public funTypeRes(Tp) => funRes(deRef(Tp)).

  funRes(.funType(_,R)) => R.
  funRes(.cnsType(O,R)) => R.
  funRes(.structType(_,R)) => R.
  funRes(.allType(_,Tp)) => funTypeRes(Tp).
  funRes(.existType(_,Tp)) => funTypeRes(Tp).
  funRes(.constrainedType(T,_))=>funTypeRes(T).

  extendArgType:all x ~~ hasType[x->>tipe] |= (cons[tipe],option[x])=>cons[tipe].
  extendArgType(Args,.none) => Args.
  extendArgType(Args,.some(C)) => [typeOf(C),..Args].

  -- Does this type carry a raises constraint, and if so of what error type?
  public raisesType:(tipe) => option[tipe].
  raisesType(Tp) => let{.
    rTp(.allType(_,T)) => rTp(deRef(T)).
    rTp(.existType(_,T)) => rTp(deRef(T)).
    rTp(.constrainedType(_,.raIses(E))) => .some(deRef(E)).
    rTp(.constrainedType(T,_)) => rTp(deRef(T)).
    rTp(_) default => .none.
  .} in rTp(deRef(Tp)).

  public extendFunTp:(tipe,option[tipe])=>tipe.
  extendFunTp(Tp,.none) => Tp.
  extendFunTp(Tp,Vs) => case deRef(Tp) in {
    | .allType(V,B) => .allType(V,extendFunTp(B,Vs))
    | .existType(V,B) => .existType(V,extendFunTp(B,Vs))
    | .constrainedType(T,C) => .constrainedType(extendFunTp(T,Vs),C)
    | .funType(A,R) => .funType(extendTplType(A,Vs),R)
    | .prcType(A) => .prcType(extendTplType(A,Vs))
    | .cnsType(A,R) => .cnsType(extendTplType(A,Vs),R)
    | .structType(_,_) => Tp
  }

  extendTplType:(cons[tipe],option[tipe])=>cons[tipe].
  extendTplType(Es,.none) => Es.
  extendTplType(Es,.some(T)) => [T,..Es].

  public isFunType:(tipe) => option[(cons[tipe],tipe)].
  isFunType(.allType(_,Tp)) => isFunType(deRef(Tp)).
  isFunType(.existType(_,Tp)) => isFunType(deRef(Tp)).
  isFunType(.constrainedType(T,_))=>isFunType(T).
  isFunType(.funType(A,R)) => .some((A,R)).
  isFunType(_) default => .none.

  public isPrType:(tipe) => option[cons[tipe]].
  isPrType(Tp) => case deRef(Tp) in {
    | .allType(_,T) => isPrType(T)
    | .existType(_,T) => isPrType(T)
    | .constrainedType(T,_) => isPrType(T)
    | .prcType(A) => .some(A)
    | _ default => .none
  }

  public isConsType:(tipe) => option[(cons[tipe],tipe)].
  isConsType(Tp) => isCnType(deRef(Tp)).

  isCnType:(tipe) => option[(cons[tipe],tipe)].
  isCnType(.cnsType(A,R)) => .some((A,R)).
  isCnType(_) default => .none.

  public isStructType:(tipe) => option[(tipe,tipe)].
  isStructType(Tp) => isStrType(deRef(Tp)).

  isStrType:(tipe) => option[(tipe,tipe)].
  isStrType(.structType(F,R)) => .some((F,R)).
  isStrType(_) default => .none.

  public isConstrainedType:(tipe) => boolean.
  isConstrainedType(Tp) => isConstrained(deRef(Tp)).

  isConstrained(.allType(_,T)) => isConstrainedType(T).
  isConstrained(.existType(_,T)) => isConstrainedType(T).
  isConstrained(.constrainedType(_,T)) => .true.
  isConstrained(_) default => .false.

  public isTupleType:(tipe) => option[(integer,cons[tipe])].
  isTupleType(Tp) =>
    (.tupleType(A) .= deRef(Tp) ?? .some((size(A),A)) || .none).

  public isEnumType:(tipe)=>option[tipe].
  isEnumType(Tp) where (A,T)?=isConsType(Tp) && [] .= A => .some(T).
  isEnumType(_) default => .none.

  public netEnumType:(tipe)=>tipe.
  netEnumType(T)=>ntEnumTp(deRef(T)).

  ntEnumTp(.allType(V,T))=>.allType(V,netEnumType(T)).
  ntEnumTp(.existType(V,T))=>.existType(V,netEnumType(T)).
  ntEnumTp(.constrainedType(T,C))=>.constrainedType(netEnumType(T),C).
  ntEnumTp(T) where ET ?= isEnumType(T) => ET.

  public unitTp = .tupleType([]).
  public chrType = .nomnal("char").
  public intType = .nomnal("integer").
  public bigintType = .nomnal("bigint").
  public fltType = .nomnal("float").
  public strType = .nomnal("string").
  public boolType = .nomnal("boolean").
  public thunkType(T) => makeTpExp("thunk",[T]).
  public savType(T) => makeTpExp("sav",[T]).
  public ioType = .nomnal("ioHandle").
  public errorCodeType = .nomnal("errorCode").

  public isThunkType(Tp) =>
    (.tpExp(Op,E) .= deRef(Tp) && .tpFun("thunk",1).=deRef(Op) ?? .some(E) || .none).

  public isRefType(Tp) => .tpExp(Op,_) .= deRef(Tp) &&
      .tpFun("ref",1).=deRef(Op).

  public isLambdaRule(.typeLambda(_,_)) => .true.
  isLambdaRule(.allRule(_,T)) => isLambdaRule(T).
  isLambdaRule(_) default => .false.

  public deQuant:(tipe) => (cons[tipe],tipe).
  deQuant(T) => let{.
    deQ(.allType(V,I),Qs) => deQ(I,[V,..Qs]).
    deQ(Tp,Qs) => (reverse(Qs),Tp).
  .} in deQ(T,[]).

  public deQuantRule:(typeRule) => (cons[tipe],typeRule).
  deQuantRule(Rl) => let{.
    deQ(.allRule(V,R),Q) => deQ(R,[V,..Q]).
    deQ(R,Q) => (reverse(Q),R)
  .} in deQ(Rl,[]).

  public contract all t ~~ reQuant[t] ::= {
    reQuant:(cons[tipe],t)=>t.
    reQuantX:(cons[tipe],t)=>t.
  }

  public implementation reQuant[tipe] => let{.
    reQ([],Tp)=>Tp.
    reQ([Q,..Qs],Tp) where occursIn(Q,Tp) => .allType(Q,reQ(Qs,Tp)).
    reQ([Q,..Qs],Tp) => reQ(Qs,Tp).

    reX(Q,Tp) where (L,R) ?= isStructType(Tp) && ~occursIn(Q,R) =>
      .structType(reX(Q,L),R).
    reX(Q,Tp) where (L,R) ?= isConsType(Tp) && ~occursIn(Q,R) =>
      .cnsType(L//(T)=>reX(Q,T),R).
    reX(Q,Tp) where occursIn(Q,Tp) => .existType(Q,Tp).
    reX(_,Tp) default => Tp.

    reXs(Qs,Tp) => foldRight(reX,Tp,Qs).
  .} in {
    reQuant = reQ.
    reQuantX = reXs.
  }

  public implementation reQuant[typeRule] => let {.
    reQ([],Rl) => Rl.
    reQ([Q,..Qs],Rl) => .allRule(Q,reQ(Qs,Rl)).
    reX([],Rl) => Rl.
    reX([Q,..Qs],Rl) => .allRule(Q,reX(Qs,Rl)). -- fix me
  .} in {
    reQuant(Qs,Rl) => reQ(Qs,Rl).
    reQuantX(Qs,Rl) => reX(Qs,Rl)
  }

  public deQuantX:(tipe) => (cons[tipe],tipe).
  deQuantX(T) => let{.
    deQ(.existType(V,I),Qs) => deQ(I,[V,..Qs]).
    deQ(Tp,Qs) => (reverse(Qs),Tp).
  .} in deQ(T,[]).

  public deConstrain:(tipe) => (cons[constraint],tipe).
  deConstrain(T) => let{.
    deC(.constrainedType(I,V),Qs) => deC(deRef(I),[V,..Qs]).
    deC(Tp,Qs) => (reverse(Qs),Tp).
  .} in deC(deRef(T),[]).

  public reConstrainType:(cons[constraint],tipe) => tipe.
  reConstrainType([],Tp) => Tp.
  reConstrainType([Q,..Qs],Tp) => .constrainedType(reConstrainType(Qs,Tp),Q).

  public deConstrainCon:(constraint) => (cons[constraint],constraint).
  deConstrainCon(C) => let{.
    deC(.constrainedCon(I,P),Qs) => deC(I,[P,..Qs]).
    deC(Cn,Qs) => (reverse(Qs),Cn).
  .} in deC(C,[]).

  public reConstrainCon:(cons[constraint],constraint) => constraint.
  reConstrainCon([],Cn) => Cn.
  reConstrainCon([Q,..Qs],Cn) => .constrainedCon(reConstrainCon(Qs,Cn),Q).

  public isMapType:(tipe)=>boolean.
  isMapType(Tp) => tpName(deRef(Tp))=="map".

  public typeKey:(tipe) => tipe.
  typeKey(Tp) => case Tp in {
    | .allType(_K,T) => typeKey(T)
    | .existType(_K,T) => typeKey(T)
    | .constrainedType(T,_C) => typeKey(T)
    | .tpExp(O,_) => typeKey(deRef(O))
    | T default => T
  }

  public ruleType:(typeRule) => tipe.
  ruleType(.typeExists(L,_)) => L.
  ruleType(.contractExists(Nm,Tps,Dps,_)) =>
    mkTypeExp(.tpFun(Nm,size(Tps)+size(Dps)),Tps++Dps).
  ruleType(.typeLambda(L,_)) => L.
  ruleType(.allRule(V,Rl)) => .allType(V,ruleType(Rl)).

  public contractType:(typeRule) => tipe.
  contractType(.allRule(Q,R)) => .allType(Q,contractType(R)).
  contractType(.contractExists(Nm,Tps,Dps,_)) =>
    mkTypeExp(.tpFun(Nm,size(Tps)+size(Dps)),Tps++Dps).

  public contractTypeRule:(typeRule) => typeRule.
  contractTypeRule(.allRule(Q,R)) => .allRule(Q,contractTypeRule(R)).
  contractTypeRule(.contractExists(Nm,Tps,Dps,Face)) =>
    .typeExists(mkTypeExp(.tpFun(Nm,size(Tps)+size(Dps)),Tps++Dps),Face).

  public occursIn(TV,Tp) where DV .= deRef(TV) =>
    (~isIdenticalVar(DV,Tp) ?? occIn(vrNm(DV),deRef(Tp)) || .false).

  occIn(Id,.tVar(_,Nm)) => Id==Nm.
  occIn(Id,.tFun(_,_,Nm)) => Id==Nm.
  occIn(Id,.nomnal(Nm)) => Id==Nm.
  occIn(Id,.kVar(Nm)) => Id==Nm.
  occIn(Id,.kFun(Nm,_)) => Id==Nm.
  occIn(Id,.tpExp(O,A)) => occIn(Id,deRef(O)) || occIn(Id,deRef(A)).
  occIn(Id,.funType(A,R)) => occInTps(Id,A) || occIn(Id,deRef(R)).
  occIn(Id,.prcType(A)) => occInTps(Id,A).
  occIn(Id,.cnsType(A,R)) => occInTps(Id,A) || occIn(Id,deRef(R)).
  occIn(Id,.structType(F,R)) => occIn(Id,deRef(F)) || occIn(Id,deRef(R)).
  occIn(Id,.tupleType(Els)) => occInTps(Id,Els).
  occIn(Id,.allType(.nomnal(Id),_)) => .false.
  occIn(Id,.allType(_,B)) => occIn(Id,deRef(B)).
  occIn(Id,.existType(.nomnal(Id),_)) => .false.
  occIn(Id,.existType(_,B)) => occIn(Id,deRef(B)).
  occIn(Id,.faceType(Flds,Tps)) => occInPrs(Id,Flds) || occInRules(Id,Tps).
  occIn(Id,.constrainedType(T,C)) => occIn(Id,deRef(T)) || occInCon(Id,C).
  occIn(_,_) default => .false.

  occInCon(Id,.conTract(_,Els,Dps)) => {? El in Els && occIn(Id,deRef(El)) ?} ||
  {? El in Dps && occIn(Id,deRef(El)) ?}.
  occInCon(Id,.hasField(T,_,F)) => occIn(Id,deRef(T)) || occIn(Id,deRef(F)).
  occInCon(Id,.implicit(_,T)) => occIn(Id,deRef(T)).
  occInCon(Id,.raIses(T)) => occIn(Id,deRef(T)).
  occInCon(Id,.constrainedCon(C,P)) => occInCon(Id,C) || occInCon(Id,P).

  occInTps(Id,Tps) => {? El in Tps && occIn(Id,deRef(El)) ?}.

  occInPrs(Id,Tps) => {? (_,El) in Tps && occIn(Id,deRef(El)) ?}.

  occInRules(Id,Rls) => {? (_,Rl) in Rls && occInRule(Id,Rl) ?}.

  occInRule(Id,.typeExists(L,R)) => occIn(Id,deRef(L)) || occIn(Id,deRef(R)).
  occInRule(Id,.contractExists(_,LTs,DTs,T)) =>
    occInTps(Id,LTs) || occInTps(Id,DTs) || occIn(Id,deRef(T)).
  occInRule(Id,.typeLambda(L,R)) => occIn(Id,deRef(L)) || occIn(Id,deRef(R)).
  occInRule(Id,.allRule(_,Rl)) => occInRule(Id,Rl).

  vrNm(.tVar(_,Nm)) => Nm.
  vrNm(.tFun(_,_,Nm)) => Nm.
  vrNm(.kVar(Nm)) => Nm.
  vrNm(.kFun(Nm,_)) => Nm.
  vrNm(.nomnal(Nm)) => Nm.

  public unboundVars:(tipe) => cons[tipe].
  unboundVars(Tp) => unbVrs(deRef(Tp),[]).

  unbVrs:(tipe,cons[tipe]) => cons[tipe].
  unbVrs(V,Vrs) where isUnbound(V) =>
    Vrs\+V.
  unbVrs(.tpExp(O,A),Vrs) => unbVrs(deRef(O),unbVrs(deRef(A),Vrs)).
  unbVrs(.funType(A,R),Vrs) =>
    unbVrsTps(A,unbVrs(deRef(R),Vrs)).
  unbVrs(.prcType(A),Vrs) => unbVrsTps(A,Vrs).
  unbVrs(.cnsType(A,R),Vrs) => unbVrsTps(A,unbVrs(deRef(R),Vrs)).
  unbVrs(.structType(F,R),Vrs) => unbVrs(deRef(F),unbVrs(deRef(R),Vrs)).
  unbVrs(.tupleType(Els),Vrs) => unbVrsTps(Els,Vrs).
  unbVrs(.allType(_,B),Vrs) => unbVrs(deRef(B),Vrs).
  unbVrs(.existType(_,B),Vrs) => unbVrs(deRef(B),Vrs).
  unbVrs(.faceType(Flds,Tps),Vrs) => unbVrsPrs(Flds,unbVrsRules(Tps,Vrs)).
  unbVrs(.constrainedType(T,C),Vrs) => unbVrs(deRef(T),unbVrsCon(C,Vrs)).
  unbVrs(_,Vrs) default => Vrs.

  unbVrsCon(.conTract(_,Els,Dps),Vrs) => unbVrsTps(Els,unbVrsTps(Dps,Vrs)).
  unbVrsCon(.hasField(T,_,F),Vrs) => unbVrs(deRef(T),unbVrs(deRef(F),Vrs)).
  unbVrsCon(.implicit(_,T),Vrs) => unbVrs(deRef(T),Vrs).
  unbVrsCon(.raIses(T),Vrs) => unbVrs(deRef(T),Vrs).
  unbVrsCon(.constrainedCon(C,P),Vrs) => unbVrsCon(C,unbVrsCon(P,Vrs)).

  unbVrsTps(Tps,Vrs) => foldLeft((T,Vs)=>unbVrs(T,Vs),Vrs,Tps).

  unbVrsPrs(Prs,Vrs) => foldLeft(((_,T),Vs)=>unbVrs(T,Vs),Vrs,Prs).

  unbVrsRules(Rls,Vrs) => foldLeft(((_,R),Vs) => unbVrsRule(R,Vs),Vrs,Rls).

  unbVrsRule(.typeExists(L,R),Vrs) => unbVrs(deRef(L),unbVrs(deRef(R),Vrs)).
  unbVrsRule(.contractExists(_,LTs,DTs,T),Vrs) =>
    unbVrsTps(LTs,unbVrsTps(DTs,unbVrs(deRef(T),Vrs))).
  unbVrsRule(.typeLambda(L,R),Vrs) => unbVrs(deRef(L),unbVrs(deRef(R),Vrs)).
  unbVrsRule(.allRule(_,Rl),Vrs) => unbVrsRule(Rl,Vrs).

  -- Collects the free type variables of a type -- named (kVar/kFun) and
  -- tVar/tFun) alike.
  public freeTypeVars:(tipe) => set[tipe].
  freeTypeVars(Tp) => catv(deRef(Tp),[],[]).

  catvNm(.kVar(Nm)) => Nm.
  catvNm(.kFun(Nm,_)) => Nm.

  catv:(tipe,cons[string],set[tipe]) => set[tipe].
  catv(V,Ign,Vrs) where isUnbound(V) => let{
    Nm = vrNm(V).
  } in ({? Nm in Ign ?} ?? Vrs || Vrs\+V).
  catv(.kVar(Nm),Ign,Vrs) =>
    ({? Nm in Ign ?} ?? Vrs || Vrs\+.kVar(Nm)).
  catv(.kFun(Nm,Ar),Ign,Vrs) =>
    ({? Nm in Ign ?} ?? Vrs || Vrs\+.kFun(Nm,Ar)).
  catv(.tpExp(O,A),Ign,Vrs) => catv(deRef(O),Ign,catv(deRef(A),Ign,Vrs)).
  catv(.funType(A,R),Ign,Vrs) =>
    catvTps(A,Ign,catv(deRef(R),Ign,Vrs)).
  catv(.prcType(A),Ign,Vrs) => catvTps(A,Ign,Vrs).
  catv(.cnsType(A,R),Ign,Vrs) => catvTps(A,Ign,catv(deRef(R),Ign,Vrs)).
  catv(.structType(F,R),Ign,Vrs) => catv(deRef(F),Ign,catv(deRef(R),Ign,Vrs)).
  catv(.tupleType(Els),Ign,Vrs) => catvTps(Els,Ign,Vrs).
  catv(.allType(V,B),Ign,Vrs) => catv(deRef(B),Ign\+catvNm(V),Vrs).
  catv(.existType(V,B),Ign,Vrs) => catv(deRef(B),Ign\+catvNm(V),Vrs).
  catv(.faceType(Flds,Tps),Ign,Vrs) => catvPrs(Flds,Ign,catvRules(Tps,Ign,Vrs)).
  catv(.constrainedType(T,C),Ign,Vrs) => catv(deRef(T),Ign,catvCon(C,Ign,Vrs)).
  catv(_,_,Vrs) default => Vrs.

  catvCon(.conTract(_,Els,Dps),Ign,Vrs) => catvTps(Els,Ign,catvTps(Dps,Ign,Vrs)).
  catvCon(.hasField(T,_,F),Ign,Vrs) => catv(deRef(T),Ign,catv(deRef(F),Ign,Vrs)).
  catvCon(.implicit(_,T),Ign,Vrs) => catv(deRef(T),Ign,Vrs).
  catvCon(.raIses(T),Ign,Vrs) => catv(deRef(T),Ign,Vrs).
  catvCon(.constrainedCon(C,P),Ign,Vrs) => catvCon(C,Ign,catvCon(P,Ign,Vrs)).

  catvTps(Tps,Ign,Vrs) => foldLeft((T,Vs)=>catv(deRef(T),Ign,Vs),Vrs,Tps).

  catvPrs(Prs,Ign,Vrs) => foldLeft(((_,T),Vs)=>catv(deRef(T),Ign,Vs),Vrs,Prs).

  catvRules(Rls,Ign,Vrs) => foldLeft(((_,R),Vs) => catvRule(R,Ign,Vs),Vrs,Rls).

  catvRule(.typeExists(L,R),Ign,Vrs) => catv(deRef(L),Ign,catv(deRef(R),Ign,Vrs)).
  catvRule(.contractExists(_,LTs,DTs,T),Ign,Vrs) =>
    catvTps(LTs,Ign,catvTps(DTs,Ign,catv(deRef(T),Ign,Vrs))).
  catvRule(.typeLambda(L,R),Ign,Vrs) => catv(deRef(L),Ign,catv(deRef(R),Ign,Vrs)).
  catvRule(.allRule(_,Rl),Ign,Vrs) => catvRule(Rl,Ign,Vrs).

  public generalizeType(Tp) => valof{
    (Quants,Subst) = skolemizeFreeVars(freeTypeVars(Tp));
    valis reQuant(Quants,skolSubstTp(Tp,Subst));
  }

  public skolemizeFreeVars:(set[tipe]) => (cons[tipe],cons[(string,tipe)]).
  skolemizeFreeVars(Vs) => valof{
    Quants := ([]:cons[tipe]);
    Subst := ([]:cons[(string,tipe)]);
    for V in Vs do{
      if isUnbound(V) then{
	New = skolemFresh(V);
	Subst := [(varId(V),New),..Subst!];
	Quants := [New,..Quants!]
      } else{
	Quants := [V,..Quants!]
      }
    };
    valis (Quants!,Subst!)
  }

  skolemFresh(.tVar(_,Nm)) => .kVar(genSym(Nm)).
  skolemFresh(.tFun(_,Ar,Nm)) => .kFun(genSym(Nm),Ar).

  public skolSubstTp:(tipe,cons[(string,tipe)]) => tipe.
  skolSubstTp(Tp,Subst) => sst(deRef(Tp),Subst).

  sst(T,Subst) where isUnbound(T) => (New?=lookupSubst(varId(T),Subst) ?? New || T).
  sst(.kVar(Nm),Subst) => (New?=lookupSubst(Nm,Subst) ?? New || .kVar(Nm)).
  sst(.kFun(Nm,Ar),Subst) => (New?=lookupSubst(Nm,Subst) ?? New || .kFun(Nm,Ar)).
  sst(.tpExp(O,A),Subst) => .tpExp(skolSubstTp(O,Subst),skolSubstTp(A,Subst)).
  sst(.tupleType(Es),Subst) => .tupleType(skolSubstTs(Es,Subst)).
  sst(.funType(A,R),Subst) => .funType(skolSubstTs(A,Subst),skolSubstTp(R,Subst)).
  sst(.prcType(A),Subst) => .prcType(skolSubstTs(A,Subst)).
  sst(.cnsType(A,R),Subst) => .cnsType(skolSubstTs(A,Subst),skolSubstTp(R,Subst)).
  sst(.structType(F,R),Subst) => .structType(skolSubstTp(F,Subst),skolSubstTp(R,Subst)).
  sst(.faceType(Es,Rls),Subst) => .faceType(skolTpEls(Es,Subst),skolTpRls(Rls,Subst)).
  sst(.allType(V,T),Subst) => .allType(V,skolSubstTp(T,Subst)).
  sst(.existType(V,T),Subst) => .existType(V,skolSubstTp(T,Subst)).
  sst(.constrainedType(T,C),Subst) => .constrainedType(skolSubstTp(T,Subst),skolSubstCon(C,Subst)).
  sst(T,_) default => T.

  skolSubstCon(.conTract(N,T,D),Subst) =>
    .conTract(N,skolSubstTs(T,Subst),skolSubstTs(D,Subst)).
  skolSubstCon(.hasField(V,F,T),Subst) =>
    .hasField(skolSubstTp(V,Subst),F,skolSubstTp(T,Subst)).
  skolSubstCon(.implicit(N,T),Subst) =>
    .implicit(N,skolSubstTp(T,Subst)).
  skolSubstCon(.raIses(T),Subst) =>
    .raIses(skolSubstTp(T,Subst)).
  skolSubstCon(.constrainedCon(C,P),Subst) =>
    .constrainedCon(skolSubstCon(C,Subst),skolSubstCon(P,Subst)).

  skolSubstTs(Ts,Subst) => (Ts//(E)=>skolSubstTp(E,Subst)).

  skolTpEls(Els,Subst) => (Els//((F,T))=>(F,skolSubstTp(T,Subst))).

  skolTpRls(Rls,Subst) => (Rls//((F,Rl))=>(F,skolTpRl(Rl,Subst))).

  skolTpRl(.typeExists(P,R),Subst) =>
    .typeExists(skolSubstTp(P,Subst),skolSubstTp(R,Subst)).
  skolTpRl(.typeLambda(P,R),Subst) =>
    .typeLambda(skolSubstTp(P,Subst),skolSubstTp(R,Subst)).
  skolTpRl(.contractExists(C,As,Ds,R),Subst) =>
    .contractExists(C,skolSubstTs(As,Subst),skolSubstTs(Ds,Subst),
    skolSubstTp(R,Subst)).
  skolTpRl(.allRule(V,R),Subst) =>
    .allRule(V,skolTpRl(R,Subst)).

  varId(.kVar(Nm)) => Nm.
  varId(.kFun(Nm,_)) => Nm.
  varId(.tVar(_,Nm)) => Nm.
  varId(.tFun(_,_,Nm)) => Nm.

  lookupSubst(_,[]) => .none.
  lookupSubst(Nm,[(N2,Tp),..Rest]) => (Nm==N2 ?? .some(Tp) || lookupSubst(Nm,Rest)).
}
