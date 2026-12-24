star.compiler.inline{
  import star.
  import star.sort.

  import star.compiler.data.
  import star.compiler.dependencies.
  import star.compiler.dict.
  import star.compiler.errors.
  import star.compiler.term.
  import star.compiler.escapes.
  import star.compiler.freevars.
  import star.compiler.meta.
  import star.compiler.misc.
  import star.compiler.opts.
  import star.compiler.ltipe.
  import star.compiler.rewrite.
  import star.compiler.types.
  import star.compiler.unify.

  import star.compiler.location.

  -- Process definitions in a way that avoids recursion,
  -- by first of all topogical sorting

  public simplifyDefs:(cons[cDefn],cons[cDefn]) => cons[cDefn].
  simplifyDefs(Imported,Dfs) => simplifyGroups(sortDefs(Dfs),foldLeft(pickupDefn,[],Imported))*.

  -- Simplify imported definitions (notably dict glDefs wrapped in valof) for cross-package inlining.
  public simplifyImported:(cons[cDefn]) => cons[cDefn].
  simplifyImported(Imported) => valof{
    GlDefs = (Imported ^/ ((D)=> .glDef(_,_,_,_).=D));
    OtherDefs = (Imported ^/ ((D)=> ~(.glDef(_,_,_,_).=D)));
    OptGls = simplifyGroups(sortDefs(GlDefs),foldLeft(pickupDefn,[],OtherDefs))*;
    valis OptGls ++ OtherDefs
  }

  simplifyGroups:(cons[cons[cDefn]],map[defnSp,cDefn]) => cons[cons[cDefn]].
  simplifyGroups([],_) => [].
  simplifyGroups([Gp,..Gps],Map) => valof{
    SGp = Gp//(D)=>valof{
      if traceInline! then showMsg("Simplify defn $(D)");
      SD = simplifyDefn(D,Map);
      if traceInline! then showMsg("Simplified defn $(SD)");
      valis SD};

    valis [SGp,..simplifyGroups(Gps,foldLeft(pickupDefn,Map,SGp))]
  }

  pickupDefn:(cDefn,map[defnSp,cDefn])=>map[defnSp,cDefn].
  pickupDefn(Df,Map) => case Df in {
    | .fnDef(_,Nm,_,_,_) => Map[.varSp(Nm)->Df]
    | .prDef(_,Nm,_,_,_) => Map[.varSp(Nm)->Df]
    | .glDef(_,Nm,_,_) => Map[.varSp(Nm)->Df]
    | .tpDef(_,Tp,_,_) => Map[.tpSp(tpName(Tp))->Df]
    | .lblDef(_,_,_,_) => Map
    }.

  simplifyDefn:(cDefn,map[defnSp,cDefn])=>cDefn.
  simplifyDefn(Def,Map) => case uniqify(Def) in {
    | .fnDef(Lc,Nm,Tp,Args,FnBody) =>
      .fnDef(Lc,Nm,Tp,Args,simplifyExp(FnBody,Map[~.varSp(Nm)],10))
    | .prDef(Lc,Nm,Tp,Args,Act) =>
      .prDef(Lc,Nm,Tp,Args,simplifyAct(Act,Map[~.varSp(Nm)],10))
    | .glDef(Lc,Nm,Tp,GVal) =>
      .glDef(Lc,Nm,Tp,simplifyExp(GVal,Map[~.varSp(Nm)],4))
    | D default => D
  }.

  -- Capture-avoiding variable substitution for both expressions and actions.
  contract all e ~~ freshen[e] ::= {
    freshen:(e,map[termLbl,cExp]) => e.
  }

  implementation freshen[cExp] => {
    freshen(E,Mp) => freshenE(E,Mp)
  }

  implementation freshen[aAction] => {
    freshen(A,Mp) => freshenA(A,Mp)
  }

  -- Purity and simplicity predicates.
  isPureExp:(cExp) => boolean.
  isPureExp(E) => case E in {
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cVar(_,_) => .true
    | .cAnon(_,_) => .true
    | .cSv(_,_) => .true
    | .cTerm(_,_,_,Els) => allPure(Els)
    | .cClos(_,_,_,Fr,_) => isPureExp(Fr)
    | _ default => .false
  }

  allPure:(cons[cExp]) => boolean.
  allPure([]) => .true.
  allPure([E,..Es]) => isPureExp(E) && allPure(Es).

  otherPure:(cons[cExp],integer) => boolean.
  otherPure([],_) => .true.
  otherPure([_,..Es],0) => allPure(Es).
  otherPure([E,..Es],Ix) => isPureExp(E) && otherPure(Es,Ix-1).

  isSimple:(cExp) => boolean.
  isSimple(E) => case E in {
    | .cVar(_,_) => .true
    | _ default => isGround(E)
  }

  isKnownVal:(cExp) => boolean.
  isKnownVal(E) => case E in {
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cTerm(_,_,_,_) => .true
    | _ default => .false
  }

  isKnownShape:(cExp) => boolean.
  isKnownShape(E) => case E in {
    | .cTerm(_,_,_,Els) => {? A in Els *> isSimple(A) ?}
    | .cClos(_,_,_,Fr,_) => isSimple(Fr)
    | _ default => .false
  }

  -- Resolve a variable through known copy/ground/shape bindings in Map.
  resolveShape:(cExp,map[defnSp,cDefn],integer) => cExp.
  resolveShape(E,Map,Depth) where Depth > 0 => case E in {
    | .cVar(_,.cV(Id,_)) where .glDef(_,_,_,Vl) ?= Map[.varSp(Id)] =>
      resolveShape(Vl,Map[~.varSp(Id)],Depth-1)
    | _ default => E
  }
  resolveShape(E,_,_) default => E.

  dropBound:(map[defnSp,cDefn],cExp) => map[defnSp,cDefn].
  dropBound(Map,Ptn) => foldLeft((.cV(Nm,_),Mp)=>Mp[~.varSp(Nm)],Map,ptnVrs(Ptn,[])).

  recordLocal:(option[locn],string,cExp,map[defnSp,cDefn]) => map[defnSp,cDefn].
  recordLocal(Lc,VNm,EE,Map) =>
    ((isGround(EE) || isSimple(EE) || isKnownShape(EE))
      ?? Map[.varSp(VNm)->.glDef(Lc,VNm,typeOf(EE),EE)]
      || Map[~.varSp(VNm)]).

  -- There are three possibilities of a match ...
  match[e] ::= .noMatch | .insufficient | .matching(e).

  implementation all e ~~ display[e] |= display[match[e]] => {
    disp(.noMatch) => "noMatch".
    disp(.insufficient) => "insufficient".
    disp(.matching(X)) => "matching $(X)"
  }

  -- ptnMatch tries to match an actual value with a pattern.
  -- Returns .insufficient whenever the scrutinee is not statically known.
  ptnMatch:(cExp,cExp,map[termLbl,cExp]) => match[map[termLbl,cExp]].
  ptnMatch(.cAnon(_,_),E,Map) => .matching(Map).
  ptnMatch(.cVar(_,V),E,Map) => .matching(Map[lName(V)->E]).
  ptnMatch(.cInt(_,Ix),.cInt(_,Ix),Map) => .matching(Map).
  ptnMatch(.cBig(_,Bx),.cBig(_,Bx),Map) => .matching(Map).
  ptnMatch(.cFlt(_,D1),.cFlt(_,D2),Map) =>
    (D1 == D2 ?? .matching(Map) || .noMatch).
  ptnMatch(.cChar(_,Cx),.cChar(_,Cx),Map) => .matching(Map).
  ptnMatch(.cString(_,Sx),.cString(_,Sx),Map) => .matching(Map).
  ptnMatch(.cTerm(_,N1,Ix1,A1),.cTerm(_,N2,Ix2,A2),Map) =>
    ((N1 == N2 && Ix1 == Ix2) ?? ptnMatchArgs(A1,A2,Map) || .noMatch).
  ptnMatch(P,E,_) where isKnownVal(P) && isKnownVal(E) => .noMatch.
  ptnMatch(_,_,_) default => .insufficient.

  ptnMatchArgs:(cons[cExp],cons[cExp],map[termLbl,cExp]) => match[map[termLbl,cExp]].
  ptnMatchArgs([],[],Map) => .matching(Map).
  ptnMatchArgs([E1,..L1],[E2,..L2],Map) => case ptnMatch(E1,E2,Map) in {
    | .noMatch => .noMatch
    | .insufficient => .insufficient
    | .matching(Ev) => ptnMatchArgs(L1,L2,Ev)
  }
  ptnMatchArgs(_,_,_) default => .noMatch.

  contract all e ~~ simplify[e] ::= {
    simplify:(e,map[defnSp,cDefn],integer) => e.
  }

  implementation simplify[cExp] => {
    simplify(E,Map,Dp) => simplifyExp(E,Map,Dp)
  }

  simplifyExp:(cExp,map[defnSp,cDefn],integer) => cExp.
  simplifyExp(E,P,D) where D>=0 => simExp(E,P,D).
  simplifyExp(E,_,_) => E.

  simExp(Exp,Map,Depth) => case Exp in {
    | .cVoid(_) => Exp
    | .cAnon(_,_) => Exp
    | .cUnrch(_,_) => Exp
    | .cVar(Lc,V) => inlineVar(Lc,V,Map,Depth)
    | .cInt(Lc,Ix) => .cInt(Lc,Ix)
    | .cBig(Lc,Bx) => .cBig(Lc,Bx)
    | .cChar(Lc,Ix) => .cChar(Lc,Ix)
    | .cFlt(Lc,Dx) => .cFlt(Lc,Dx)
    | .cString(Lc,Sx) => .cString(Lc,Sx)
    | .cTerm(Lc,Fn,Ix,Args) => .cTerm(Lc,Fn,Ix,Args//(A)=>simplifyExp(A,Map,Depth))
    | .cECall(Lc,Nm,Args,Tp) =>
      inlineECall(Lc,Nm,Args//(A)=>simplifyExp(A,Map,Depth),Tp,Depth)
    | .cXECall(Lc,Nm,Args,Tp,Tk) =>
      .cXECall(Lc,Nm,Args//(A)=>simplifyExp(A,Map,Depth),Tp,simplifyExp(Tk,Map,Depth))
    | .cCall(Lc,Fn,Args,Tp) => inlineCall(Lc,Fn,Args,Tp,Map,Depth)
    | .cOCall(Lc,Op,Args,Tp) => inlineOCall(Lc,simplifyExp(Op,Map,Depth),Args,Tp,Map,Depth)
    | .cNth(Lc,T,Ix,Tp) => inlineTplOff(Lc,simplifyExp(T,Map,Depth),Ix,Tp,Map,Depth)
    | .cSetNth(Lc,T,Ix,Vl) => applyTplUpdate(Lc,simplifyExp(T,Map,Depth),Ix,simplifyExp(Vl,Map,Depth))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,simplifyExp(Fr,Map,Depth),Tp)
    | .cCel(Lc,E,Tp) => .cCel(Lc,simplifyExp(E,Map,Depth),Tp)
    | .cGet(Lc,E,Tp) => .cGet(Lc,simplifyExp(E,Map,Depth),Tp)
    | .cSv(_,_) => Exp
    | .cSvDrf(Lc,Th,Tp) => .cSvDrf(Lc,simplifyExp(Th,Map,Depth),Tp)
    | .cSvSet(Lc,T,V) => .cSvSet(Lc,simplifyExp(T,Map,Depth),simplifyExp(V,Map,Depth))
    | .cSeq(Lc,L,R) => valof{
      SL = simplifyExp(L,Map,Depth);
      SR = simplifyExp(R,dropMutatedExp(Map,L),Depth);
      valis isPureExp(SL) ?? SR || .cSeq(Lc,SL,SR)
    }
    | .cCnj(_,_,_) => simCond(Exp,Map,Depth)
    | .cDsj(_,_,_) => simCond(Exp,Map,Depth.>>.1)
    | .cNeg(_,_) => simCond(Exp,Map,Depth)
    | .cCnd(_,_,_,_) => simCond(Exp,Map,Depth)
    | .cLtt(Lc,Vr,Bnd,Inn) => valof{
      NE = genVar(vName(Vr),typeOf(Vr));
      valis inlineLtt(Lc,NE,simplifyExp(Bnd,Map,Depth),
	freshenE(Inn,{lName(Vr)->.cVar(Lc,NE)}),Map,Depth)
    }
    | .cCase(Lc,Gov,Cases,Deflt,Tp) =>
      inlineCase(Lc,simplifyExp(Gov,Map,Depth),Cases//(C)=>simplify(C,Map,Depth),simplifyExp(Deflt,Map,Depth),Map,Depth)
    | .cIxCase(Lc,Gov,Cases,Deflt,Tp) =>
      inlineIndex(Lc,simplifyExp(Gov,Map,Depth),Cases//(C)=>simplify(C,Map,Depth),simplifyExp(Deflt,Map,Depth),Map,Depth)
    | .cMatch(Lc,Ptn,Val) =>
      applyMatch(Lc,simplifyExp(Ptn,Map,Depth),simplifyExp(Val,Map,Depth),Map,Depth)
    | .cAbort(Lc,Txt) => .cAbort(Lc,Txt)
    | .cThrw(Lc,Tk,E,Tp) => .cThrw(Lc,simplifyExp(Tk,Map,Depth),simplifyExp(E,Map,Depth),Tp)
    | .cTry(Lc,Inn,Tk,E,H,Tp) where .cVar(VLc,EV) .= E && .cVar(TLc,TV) .= Tk => valof{
      NE = genVar(vName(EV),typeOf(EV));
      NT = genVar(vName(TV),typeOf(TV));
      NInn = simplifyExp(freshenE(Inn,{lName(TV)->.cVar(TLc,NT)}),Map,Depth);
      NH = simplifyExp(freshenE(H,{lName(EV)->.cVar(VLc,NE)}),Map,Depth);
      valis .cTry(Lc,NInn,.cVar(TLc,NT),.cVar(VLc,NE),NH,Tp)
    }
    | .cTry(Lc,Inn,Tk,E,H,Tp) =>
      .cTry(Lc,simplifyExp(Inn,dropBound(Map,Tk),Depth),Tk,E,
        simplifyExp(H,dropBound(dropBound(Map,Tk),E),Depth),Tp)
    | .cSusp(Lc,T,M,Tp) =>
      .cSusp(Lc,simplifyExp(T,Map,Depth),simplifyExp(M,Map,Depth),Tp)
    | .cResum(Lc,T,M,Tp) =>
      .cResum(Lc,simplifyExp(T,Map,Depth),simplifyExp(M,Map,Depth),Tp)
    | .cValof(Lc,Act,Tp) => valofAct(Lc,simplifyAct(Act,Map,Depth),Tp)
    | .cVarNme(Lc,Nm,V,E) where .cVar(_,_).=V =>
      .cVarNme(Lc,Nm,simplifyExp(V,Map,Depth),simplifyExp(E,Map,Depth))
    | .cVarNme(Lc,_,_,E) => simplifyExp(E,Map,Depth)
  }

  simCond:(cExp,map[defnSp,cDefn],integer) => cExp.
  simCond(.cCnj(Lc,L,R),Map,Depth) =>
    applyCnj(Lc,simCond(L,Map,Depth),simCond(R,Map,Depth)).
  simCond(.cDsj(Lc,L,R),Map,Depth) => applyDsj(Lc,simCond(L,Map,Depth),simCond(R,Map,Depth)).
  simCond(.cNeg(Lc,R),Map,Depth) => applyNeg(Lc,simplifyExp(R,Map,Depth)).
  simCond(.cCnd(Lc,T,L,R),Map,Depth) =>
    applyCnd(Lc,simCond(T,Map,Depth),simCond(L,Map,Depth),simCond(R,Map,Depth),Map,Depth).
  simCond(.cMatch(Lc,Ptn,Exp),Map,Depth) =>
    applyMatch(Lc,simplifyExp(Ptn,Map,Depth),simplifyExp(Exp,Map,Depth),Map,Depth).
  simCond(C,Map,Depth) => simplifyExp(C,Map,Depth).

  valofAct(_,.aValis(_Lc,E),_) => E.
  valofAct(Lc,.aSeq(_,.aDefn(DLc,.cVar(_,V),B),R),Tp) =>
    .cLtt(DLc,V,B,valofAct(Lc,R,Tp)).
  valofAct(Lc,.aLtt(LLc,V,B,R),Tp) =>
    .cLtt(LLc,V,B,valofAct(Lc,R,Tp)).
  valofAct(Lc,A,Tp) => .cValof(Lc,A,Tp).

  implementation simplify[aAction] => {
    simplify(A,Map,Dp) => simplifyAct(A,Map,Dp)
  }

  simplifyAct:(aAction,map[defnSp,cDefn],integer) => aAction.
  simplifyAct(A,P,D) where D>=0 => simAct(A,P,D).
  simplifyAct(A,_,_) => A.

  dropMutatedExp:(map[defnSp,cDefn],cExp) => map[defnSp,cDefn].
  dropMutatedExp(Map,E) => case E in {
    | .cSetNth(_,R,_,V) => valof{
      M1 = dropMutatedExp(Map,R);
      M2 = dropMutatedExp(M1,V);
      valis (.cVar(_,.cV(Nm,_)).=R ?? M2[~.varSp(Nm)] || M2)
    }
    | .cValof(_,A,_) => dropMutatedAct(Map,A)
    | .cTerm(_,_,_,Args) => foldLeft((A,M)=>dropMutatedExp(M,A),Map,Args)
    | .cNth(_,R,_,_) => dropMutatedExp(Map,R)
    | .cClos(_,_,_,Fr,_) => dropMutatedExp(Map,Fr)
    | .cCel(_,X,_) => dropMutatedExp(Map,X)
    | .cGet(_,X,_) => dropMutatedExp(Map,X)
    | .cSvDrf(_,X,_) => dropMutatedExp(Map,X)
    | .cSvSet(_,L,R) => dropMutatedExp(dropMutatedExp(Map,L),R)
    | .cCall(_,_,Args,_) => foldLeft((A,M)=>dropMutatedExp(M,A),Map,Args)
    | .cOCall(_,Op,Args,_) => foldLeft((A,M)=>dropMutatedExp(M,A),dropMutatedExp(Map,Op),Args)
    | .cECall(_,_,Args,_) => foldLeft((A,M)=>dropMutatedExp(M,A),Map,Args)
    | .cXECall(_,_,Args,_,Tk) => dropMutatedExp(foldLeft((A,M)=>dropMutatedExp(M,A),Map,Args),Tk)
    | .cSeq(_,L,R) => dropMutatedExp(dropMutatedExp(Map,L),R)
    | .cCnj(_,L,R) => dropMutatedExp(dropMutatedExp(Map,L),R)
    | .cDsj(_,L,R) => dropMutatedExp(dropMutatedExp(Map,L),R)
    | .cNeg(_,R) => dropMutatedExp(Map,R)
    | .cCnd(_,G,L,R) => dropMutatedExp(dropMutatedExp(dropMutatedExp(Map,G),L),R)
    | .cLtt(_,_,B,Inn) => dropMutatedExp(dropMutatedExp(Map,B),Inn)
    | .cCase(_,G,Cs,D,_) =>
      dropMutatedExp(foldLeft(((_,_,R),M)=>dropMutatedExp(M,R),dropMutatedExp(Map,G),Cs),D)
    | .cIxCase(_,G,Cs,D,_) =>
      dropMutatedExp(foldLeft(((_,_,R),M)=>dropMutatedExp(M,R),dropMutatedExp(Map,G),Cs),D)
    | .cMatch(_,_,X) => dropMutatedExp(Map,X)
    | .cResum(_,L,R,_) => dropMutatedExp(dropMutatedExp(Map,L),R)
    | .cSusp(_,L,R,_) => dropMutatedExp(dropMutatedExp(Map,L),R)
    | .cVarNme(_,_,V,X) => dropMutatedExp(dropMutatedExp(Map,V),X)
    | .cTry(_,B,_,_,H,_) => dropMutatedExp(dropMutatedExp(Map,B),H)
    | .cThrw(_,Tk,X,_) => dropMutatedExp(dropMutatedExp(Map,Tk),X)
    | _ default => Map
  }

  dropMutatedAct:(map[defnSp,cDefn],aAction) => map[defnSp,cDefn].
  dropMutatedAct(Map,A) => case A in {
    | .aSetNth(_,R,_,V) => valof{
      M1 = dropMutatedExp(Map,R);
      M2 = dropMutatedExp(M1,V);
      valis (.cVar(_,.cV(Nm,_)).=R ?? M2[~.varSp(Nm)] || M2)
    }
    | .aAsgn(_,L,R) => valof{
      M1 = dropMutatedExp(Map,L);
      M2 = dropMutatedExp(M1,R);
      valis (.cVar(_,.cV(Nm,_)).=L ?? M2[~.varSp(Nm)] || M2)
    }
    | .aSeq(_,L,R) => dropMutatedAct(dropMutatedAct(Map,L),R)
    | .aLbld(_,_,Inn) => dropMutatedAct(Map,Inn)
    | .aValis(_,E) => dropMutatedExp(Map,E)
    | .aDo(_,E) => dropMutatedExp(Map,E)
    | .aDefn(_,_,E) => dropMutatedExp(Map,E)
    | .aMatch(_,_,E) => dropMutatedExp(Map,E)
    | .aCase(_,G,Cs,D) =>
      dropMutatedAct(foldLeft(((_,_,R),M)=>dropMutatedAct(M,R),dropMutatedExp(Map,G),Cs),D)
    | .aIxCase(_,G,Cs,D) =>
      dropMutatedAct(foldLeft(((_,_,R),M)=>dropMutatedAct(M,R),dropMutatedExp(Map,G),Cs),D)
    | .aIftte(_,G,T,E) => dropMutatedAct(dropMutatedAct(dropMutatedExp(Map,G),T),E)
    | .aWhile(_,G,B) => dropMutatedAct(dropMutatedExp(Map,G),B)
    | .aTry(_,B,_,_,H) => dropMutatedAct(dropMutatedAct(Map,B),H)
    | .aThrw(_,Tk,E) => dropMutatedExp(dropMutatedExp(Map,Tk),E)
    | .aLtt(_,_,B,Inn) => dropMutatedAct(dropMutatedExp(Map,B),Inn)
    | .aVarNme(_,_,V,Inn) => dropMutatedAct(dropMutatedExp(Map,V),Inn)
    | _ default => Map
  }

  inlineDoOCallArgs:(option[locn],option[locn],cExp,cons[cExp],ltipe,map[defnSp,cDefn],integer) => aAction.
  inlineDoOCallArgs(Lc,CLc,.cLtt(LLc,V,B,Inn),SArgs,Tp,Map,Depth) where Depth > 0 => valof{
    NV = genVar(vName(V),typeOf(V));
    NInn = freshenE(Inn,{lName(V)->.cVar(LLc,NV)});
    M1 = recordLocal(LLc,vName(NV),B,dropMutatedExp(Map,B));
    valis .aLtt(LLc,NV,B,inlineDoOCallArgs(Lc,CLc,NInn,SArgs,Tp,M1,Depth-1))
  }
  inlineDoOCallArgs(Lc,CLc,SOp,SArgs,Tp,Map,Depth) => case resolveShape(SOp,Map,4) in {
    | .cTerm(_,Nm,_,_) => inlineProcCallArgs(CLc,Nm,[SOp,..SArgs],Tp,Map,Depth)
    | .cClos(_,Nm,_,Fr,_) => inlineProcCallArgs(CLc,Nm,[Fr,..SArgs],Tp,Map,Depth)
    | _ default => .aDo(Lc,.cOCall(CLc,SOp,SArgs,Tp))
  }

  simAct(.aNop(Lc),_,_) => .aNop(Lc).
  simAct(.aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(VNm,VTp)),E),A2),Map,Depth) => valof{
    if traceInline! then{
      showMsg("inline var definition for #(VNm)\:$(VTp) = $(E)\:$(typeOf(E))");
    };
    EE = simplifyExp(E,Map,Depth);

    AA = simplifyAct(A2,recordLocal(VLc,VNm,EE,Map),Depth);
    if traceInline! then{
      showMsg("trying to eliminate #(VNm) in $(AA)");
    };

    if ~present(AA,(Exp)=>(.cVar(_,.cV(VNm,_)).=Exp)) then{
      if traceInline! then{
	showMsg("drop var #(VNm) = $(EE)");
      };
      if ~ isPureExp(EE) then{
	if traceInline! then{
	  showMsg("leave eval of $(EE)");
	};
	valis .aSeq(Lc,.aDo(DLc,EE),AA)
      }
      else
      valis AA
    }
    else
    valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(VNm,VTp)),EE),AA)
  }
  simAct(.aSeq(Lc,.aDefn(DLc,P,E),A2),Map,Depth) =>
    dropNops(Lc,.aDefn(DLc,P,simplifyExp(E,Map,Depth)),simplifyAct(A2,dropBound(Map,P),Depth)).
  simAct(.aSeq(Lc,.aMatch(MLc,P,E),A2),Map,Depth) =>
    dropNops(Lc,.aMatch(MLc,P,simplifyExp(E,Map,Depth)),simplifyAct(A2,dropBound(Map,P),Depth)).
  simAct(.aSeq(Lc,.aAsgn(ALc,.cVar(VLc,.cV(VNm,VTp)),E),A2),Map,Depth) =>
    dropNops(Lc,.aAsgn(ALc,.cVar(VLc,.cV(VNm,VTp)),simplifyExp(E,Map,Depth)),simplifyAct(A2,Map[~.varSp(VNm)],Depth)).
  simAct(.aSeq(Lc,.aSetNth(SLc,.cVar(VLc,.cV(VNm,VTp)),Ix,E),A2),Map,Depth) =>
    dropNops(Lc,.aSetNth(SLc,.cVar(VLc,.cV(VNm,VTp)),Ix,simplifyExp(E,Map,Depth)),simplifyAct(A2,Map[~.varSp(VNm)],Depth)).
  simAct(.aSeq(Lc,A1,A2),Map,Depth) =>
    dropNops(Lc,simplifyAct(A1,Map,Depth),simplifyAct(A2,dropMutatedAct(Map,A1),Depth)).
  simAct(.aLbld(Lc,Lb,A),Map,Depth) => valof{
    AA = simplifyAct(A,Map,Depth);
    if lblUsed(AA,Lb) then
      valis .aLbld(Lc,Lb,AA)
    else
    valis AA
  }
  simAct(.aBreak(Lc,Lb),_,_) => .aBreak(Lc,Lb).
  simAct(.aValis(Lc,E),Map,Depth) => getValis(Lc,simplifyExp(E,Map,Depth)).
  simAct(.aDo(_,.cCall(CLc,Nm,Args,Tp)),Map,Depth) =>
    inlineProcCall(CLc,Nm,Args,Tp,Map,Depth).
  simAct(.aDo(Lc,.cOCall(CLc,Op,Args,Tp)),Map,Depth) => valof{
    SOp = simplifyExp(Op,Map,Depth);
    SArgs = Args//(A)=>simplifyExp(A,Map,Depth);
    valis inlineDoOCallArgs(Lc,CLc,SOp,SArgs,Tp,Map,Depth)
  }
  simAct(.aDo(Lc,E),Map,Depth) => .aDo(Lc,simplifyExp(E,Map,Depth)).
  simAct(.aDefn(Lc,V,E),Map,Depth) => .aDefn(Lc,V,simplifyExp(E,Map,Depth)).
  simAct(.aMatch(Lc,V,E),Map,Depth) =>
    .aMatch(Lc,simplifyExp(V,Map,Depth),simplifyExp(E,Map,Depth)).
  simAct(.aAsgn(Lc,V,E),Map,Depth) =>
    .aAsgn(Lc,simplifyExp(V,Map,Depth),simplifyExp(E,Map,Depth)).
  simAct(.aSetNth(Lc,T,Ix,E),Map,Depth) =>
    .aSetNth(Lc,simplifyExp(T,Map,Depth),Ix,simplifyExp(E,Map,Depth)).
  simAct(.aCase(Lc,Gov,Cases,Deflt),Map,Depth) =>
    inlineCase(Lc,simplifyExp(Gov,Map,Depth),Cases//(C)=>simplify(C,Map,Depth),simplifyAct(Deflt,Map,Depth),Map,Depth).
  simAct(.aIxCase(Lc,Gov,Cases,Deflt),Map,Depth) =>
    inlineIndex(Lc,simplifyExp(Gov,Map,Depth),Cases//(C)=>simplify(C,Map,Depth),simplifyAct(Deflt,Map,Depth),Map,Depth).
  simAct(.aIftte(Lc,T,L,R),Map,Depth) =>
    applyCnd(Lc,simplifyExp(T,Map,Depth),
      simplifyAct(L,Map,Depth-1),simplifyAct(R,Map,Depth-1),Map,Depth).
  simAct(.aWhile(Lc,T,A),Map,Depth) =>
    .aWhile(Lc,simplifyExp(T,Map,Depth),
      simplifyAct(A,Map,Depth)).
  simAct(.aTry(Lc,B,Tk,E,H),Map,Depth) where .cVar(VLc,EV) .= E && .cVar(TLc,TV) .= Tk => valof{
    NE = genVar(vName(EV),typeOf(EV));
    NT = genVar(vName(TV),typeOf(TV));
    NB = simplifyAct(freshenA(B,{lName(TV)->.cVar(TLc,NT)}),Map,Depth);
    NH = simplifyAct(freshenA(H,{lName(EV)->.cVar(VLc,NE)}),Map,Depth);
    valis .aTry(Lc,NB,.cVar(TLc,NT),.cVar(VLc,NE),NH)
  }
  simAct(.aTry(Lc,B,Tk,E,H),Map,Depth) =>
    .aTry(Lc,simplifyAct(B,dropBound(Map,Tk),Depth),Tk,E,
      simplifyAct(H,dropBound(dropBound(Map,Tk),E),Depth)).
  simAct(.aThrw(Lc,Tk,E),Map,Depth) => .aThrw(Lc,simplifyExp(Tk,Map,Depth),simplifyExp(E,Map,Depth)).
  simAct(.aLtt(Lc,Vr,Bnd,A),Map,Depth) => valof{
    NE = genVar(vName(Vr),typeOf(Vr));
    valis inlineLtt(Lc,NE,simplifyExp(Bnd,Map,Depth),
      freshenA(A,{lName(Vr)->.cVar(Lc,NE)}), Map,Depth)
  }
  simAct(.aVarNme(Lc,Nm,Vr,X),Map,Depth) =>
    .aVarNme(Lc,Nm,simplifyExp(Vr,Map,Depth),simplifyAct(X,Map,Depth)).
  simAct(.aAbort(Lc,Txt),_,_) => .aAbort(Lc,Txt).

  dropNops(_,.aNop(_),A) => A.
  dropNops(_,A,.aNop(_)) => A.
  dropNops(Lc,L,R) => .aSeq(Lc,L,R).

  getValis(Lc,.cValof(_,A,_)) => A.
  getValis(Lc,E) => .aValis(Lc,E).

  inlineVar(Lc,.cV("_",Tp),_Map,_Depth) => .cAnon(Lc,Tp).
  inlineVar(Lc,.cV(Id,Tp),Map,Depth) where
      .glDef(_,_,GlTp,Vl) ?= Map[.varSp(Id)] && (isGround(Vl) || .cVar(_,_).=Vl) => valof{
    if traceInline! then{
      showMsg("Inlining var #(Id)\:$(Tp) with $(Vl)\:$(GlTp) @ $(Lc)");
    };
    valis simplifyExp(Vl,Map[~.varSp(Id)],Depth-1)
      }.
  inlineVar(Lc,V,_,_) => .cVar(Lc,V).

  applyCnj(_,Tr where isTrue(Tr),R) => R.
  applyCnj(_,Fl where isFalse(Fl),_) => Fl.
  applyCnj(_,L,Tr where isTrue(Tr)) => L.
  applyCnj(_,_,Fl where isFalse(Fl)) => Fl.
  applyCnj(Lc,L,R) => .cCnj(Lc,L,R).

  applyDsj(_,Fl where isFalse(Fl),R) => R.
  applyDsj(_,Tr where isTrue(Tr),_) => Tr.
  applyDsj(_,L,Fl where isFalse(Fl)) => L.
  applyDsj(_,_,Tr where isTrue(Tr)) => Tr.
  applyDsj(Lc,L,R) => .cDsj(Lc,L,R).

  applyNeg(Lc,Fl where isFalse(Fl)) => trueEn(Lc).
  applyNeg(Lc,Tr where isTrue(Tr)) => falseEn(Lc).
  applyNeg(_,.cNeg(_,Inner)) => Inner.
  applyNeg(Lc,Inner) => .cNeg(Lc,Inner).

  applyCnd:all e ~~ equality[e], rewrite[e], reform[e], freshen[e], simplify[e], present[e] |=
    (option[locn],cExp,e,e,map[defnSp,cDefn],integer) => e.
  applyCnd(_,Fl where isFalse(Fl),_L,R,_,_) => R.
  applyCnd(_,Tr where isTrue(Tr),L,_R,_,_) => L.
  applyCnd(Lc,.cNeg(_,C),L,R,Map,Dep) => applyCnd(Lc,C,R,L,Map,Dep).
  applyCnd(_,T,L,R,_,_) where isPureExp(T) && L==R && ~hasFltZero(L) => L.
  applyCnd(Lc,.cMatch(_,V,E),L,_,Map,Dep) where .cVar(_,Vr) .= V =>
    (isSimple(E)
      ?? simplify(freshen(L,{lName(Vr)->E}),Map,Dep-1)
      || mkLtt(Lc,Vr,E,L)).
  applyCnd(Lc,.cCnj(_,.cMatch(_,V,E),BB),L,R,Map,Dep) where .cVar(_,Vr) .= V &&
      isGround(E) && ~varUsed(BB,Vr) =>
    applyCnd(Lc,BB,simplify(freshen(L,{lName(Vr)->E}),Map,Dep-1),R,Map,Dep-1).
  applyCnd(Lc,T,L,R,_,_) => mkCond(Lc,T,L,R).

  inlineTplOff(Lc,.cLtt(LLc,V,B,Inn),Ix,Tp,Map,Depth) where Depth > 0 => valof{
    NV = genVar(vName(V),typeOf(V));
    NInn = freshenE(Inn,{lName(V)->.cVar(LLc,NV)});
    M1 = recordLocal(LLc,vName(NV),B,dropMutatedExp(Map,B));
    Res = inlineTplOff(Lc,NInn,Ix,Tp,M1,Depth-1);
    valis (~varUsed(Res,NV) && isPureExp(B)) ?? Res || .cLtt(LLc,NV,B,Res)
  }
  inlineTplOff(Lc,T,Ix,Tp,Map,_) => case resolveShape(T,Map,4) in {
    | .cTerm(_,_,_,Els) where E ?= Els[Ix] && otherPure(Els,Ix) => E
    | _ default => .cNth(Lc,T,Ix,Tp)
  }.

  applyTplUpdate(_,.cTerm(Lc,Nm,CtorIx,Args),Ix,E) =>
    .cTerm(Lc,Nm,CtorIx,Args[Ix->E]).
  applyTplUpdate(Lc,T,Ix,E) =>
    .cSetNth(Lc,T,Ix,E).

  hasFltZero:all e ~~ present[e] |= (e) => boolean.
  hasFltZero(X) => present(X,(E)=>(.cFlt(_,F).=E && F == 0.0)).

  applyMatch(Lc,Ptn,Exp,Map,Depth) => valof{
    RE = resolveShape(Exp,Map,4);
    if isGround(Ptn) && isGround(RE) then
      valis (.matching(_) .= ptnMatch(Ptn,RE,[]) ?? trueEn(Lc) || falseEn(Lc))
    else if .cTerm(_,_Lb1,Ix1,A1).=Ptn && .cTerm(_,_Lb2,Ix2,A2).=RE &&
        Ix1 ~= Ix2 && allPure(A1) && allPure(A2) then
      valis falseEn(Lc)
    else if .cTerm(_,Lb,Ix,A1).=Ptn && .cTerm(_,Lb,Ix,A2).=RE &&
        subMatchDisjoint(A1,A2) then
      valis makeSubMatches(Lc,A1,A2,Map,Depth)
    else
      valis .cMatch(Lc,Ptn,Exp)
  }.

  -- Ensure pattern vars bound in earlier args don't collide with free vars of later RHS args.
  subMatchDisjoint:(cons[cExp],cons[cExp]) => boolean.
  subMatchDisjoint([],[]) => .true.
  subMatchDisjoint([_],[_]) => .true.
  subMatchDisjoint([P1,..P1s],[_,..A2s]) => valof{
    Bnds = ptnVrs(P1,[]);
    if isEmpty(Bnds) then
      valis subMatchDisjoint(P1s,A2s)
    else
      valis ~anyUsesVar(A2s,Bnds) && subMatchDisjoint(P1s,A2s)
  }
  subMatchDisjoint(_,_) default => .false.

  anyUsesVar:(cons[cExp],set[cV]) => boolean.
  anyUsesVar([],_) => .false.
  anyUsesVar([A,..As],Bnds) =>
    present(A,(E)=>(.cVar(_,V).=E && V .<. Bnds)) || anyUsesVar(As,Bnds).

  makeSubMatches(Lc,[],[],_,_) => trueEn(Lc).
  makeSubMatches(Lc,[T1],[T2],Map,Depth) => applyMatch(Lc,T1,T2,Map,Depth).
  makeSubMatches(Lc,[P1,..P1s],[T2,..T2s],Map,Depth) =>
    applyCnj(Lc,applyMatch(Lc,P1,T2,Map,Depth),makeSubMatches(Lc,P1s,T2s,Map,Depth)).

  implementation all e ~~ simplify[e],display[e] |= simplify[cCase[e]] => {
    simplify((Lc,Ptn,E),Map,Dp) => (Lc, simplifyExp(Ptn,Map,Dp), simplify(E,dropBound(Map,Ptn),Dp))
  }

  inlineCase:all e ~~ rewrite[e], reform[e], freshen[e], simplify[e] |=
    (option[locn],cExp,cons[cCase[e]],e,map[defnSp,cDefn],integer) => e.
  inlineCase(Lc,Gov,Cases,Deflt,Map,Depth) where
      .matching(Exp) .= matchingCase(resolveShape(Gov,Map,4),Cases,Map,Depth) => Exp.
  inlineCase(Lc,Gov,Cases,Deflt,Map,Depth) =>
    mkCase(Lc,Gov,Cases,Deflt).

  inlineIndex:all e ~~ rewrite[e], reform[e], freshen[e], simplify[e], display[e] |=
    (option[locn],cExp,cons[cCase[e]],e,map[defnSp,cDefn],integer) => e.
  inlineIndex(Lc,Gov,Cases,Deflt,Map,Depth) where
      .matching(Exp) .= matchingCase(resolveShape(Gov,Map,4),Cases,Map,Depth) => Exp.
  inlineIndex(Lc,Gov,Cases,Deflt,Map,Depth) =>
    mkIndex(Lc,Gov,Cases,Deflt).

  matchingCase:all e ~~ rewrite[e], reform[e], freshen[e], simplify[e] |=
    (cExp,cons[cCase[e]],map[defnSp,cDefn],integer) => match[e].
  matchingCase(_,[],_,_) => .noMatch.
  matchingCase(Gov,[C,..Cs],Map,Depth) => case candidate(Gov,C) in {
    | .insufficient => .insufficient
    | .noMatch => matchingCase(Gov,Cs,Map,Depth)
    | .matching(Rep) => .matching(simplify(Rep,Map,Depth))
  }.

  candidate:all e ~~ rewrite[e], freshen[e] |= (cExp,cCase[e]) => match[e].
  candidate(E,(_,Ptn,Rep)) where isPureExp(E) => case ptnMatch(Ptn,E,[]) in {
    | .matching(Theta) => .matching(freshen(Rep,Theta))
    | .noMatch => .noMatch
    | .insufficient => .insufficient
  }
  candidate(_,_) default => .insufficient.

  inlineLtt:all e ~~ simplify[e],reform[e],present[e],rewrite[e],freshen[e] |=
    (option[locn],cV,cExp,e,map[defnSp,cDefn],integer) => e.
  inlineLtt(Lc,Vr,Bnd,Exp,Map,Depth) where (isGround(Bnd) || isSimple(Bnd)) =>
    simplify(freshen(Exp,{lName(Vr)->Bnd}),Map,Depth-1).
  inlineLtt(Lc,Vr,Bnd,Exp,Map,Depth) => valof{
    NExp = simplify(Exp,recordLocal(Lc,vName(Vr),Bnd,Map),Depth);
    if ~varUsed(NExp,Vr) && isPureExp(Bnd) then
      valis NExp
    else
      valis mkLtt(Lc,Vr,Bnd,NExp)
  }.

  wrapLets:(option[locn],cons[(cV,cExp)],cExp) => cExp.
  wrapLets(_,[],Body) => Body.
  wrapLets(Lc,[(V,E),..Rest],Body) => .cLtt(Lc,V,E,wrapLets(Lc,Rest,Body)).

  wrapALets:(option[locn],cons[(cV,cExp)],aAction) => aAction.
  wrapALets(_,[],Act) => Act.
  wrapALets(Lc,[(V,E),..Rest],Act) => .aLtt(Lc,V,E,wrapALets(Lc,Rest,Act)).

  -- Check direct calls as well as closure/term self-references (e.g. .cOCall recursion).
  isSelfRec:(string,cDefn) => boolean.
  isSelfRec(Nm,Def) => valof{
    Found = ref .false;
    case Def in {
      | .fnDef(_,_,_,_,E) do scanSelfRefE(E,Nm,Found)
      | .prDef(_,_,_,_,A) do scanSelfRefA(A,Nm,Found)
      | _ do {}
    };
    valis Found!
  }

  scanSelfRefE:(cExp,string,ref boolean) => ().
  scanSelfRefE(E,Nm,Found) => valof{
    if Found! then valis ();
    case E in {
      | .cCall(_,CNm,Args,_) do {
        if CNm == Nm then Found := .true;
        for A in Args do scanSelfRefE(A,Nm,Found)
      }
      | .cClos(_,CNm,_,Fr,_) do {
        if CNm == Nm then Found := .true;
        scanSelfRefE(Fr,Nm,Found)
      }
      | .cTerm(_,CNm,_,Args) do {
        if CNm == Nm then Found := .true;
        for A in Args do scanSelfRefE(A,Nm,Found)
      }
      | .cNth(_,R,_,_) do scanSelfRefE(R,Nm,Found)
      | .cSetNth(_,R,_,V) do { scanSelfRefE(R,Nm,Found); scanSelfRefE(V,Nm,Found) }
      | .cCel(_,X,_) do scanSelfRefE(X,Nm,Found)
      | .cGet(_,X,_) do scanSelfRefE(X,Nm,Found)
      | .cSvDrf(_,X,_) do scanSelfRefE(X,Nm,Found)
      | .cSvSet(_,L,R) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cResum(_,L,R,_) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cSusp(_,L,R,_) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cVarNme(_,_,V,X) do { scanSelfRefE(V,Nm,Found); scanSelfRefE(X,Nm,Found) }
      | .cOCall(_,Op,Args,_) do { scanSelfRefE(Op,Nm,Found); for A in Args do scanSelfRefE(A,Nm,Found) }
      | .cECall(_,_,Args,_) do for A in Args do scanSelfRefE(A,Nm,Found)
      | .cXECall(_,_,Args,_,Tk) do { for A in Args do scanSelfRefE(A,Nm,Found); scanSelfRefE(Tk,Nm,Found) }
      | .cSeq(_,L,R) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cCnj(_,L,R) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cDsj(_,L,R) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cNeg(_,R) do scanSelfRefE(R,Nm,Found)
      | .cCnd(_,G,L,R) do { scanSelfRefE(G,Nm,Found); scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .cLtt(_,_,B,Inn) do { scanSelfRefE(B,Nm,Found); scanSelfRefE(Inn,Nm,Found) }
      | .cCase(_,G,Cs,D,_) do {
        scanSelfRefE(G,Nm,Found);
        for (_,_,R) in Cs do scanSelfRefE(R,Nm,Found);
        scanSelfRefE(D,Nm,Found)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        scanSelfRefE(G,Nm,Found);
        for (_,_,R) in Cs do scanSelfRefE(R,Nm,Found);
        scanSelfRefE(D,Nm,Found)
      }
      | .cMatch(_,_,X) do scanSelfRefE(X,Nm,Found)
      | .cTry(_,B,_,_,H,_) do { scanSelfRefE(B,Nm,Found); scanSelfRefE(H,Nm,Found) }
      | .cThrw(_,Tk,X,_) do { scanSelfRefE(Tk,Nm,Found); scanSelfRefE(X,Nm,Found) }
      | .cValof(_,A,_) do scanSelfRefA(A,Nm,Found)
      | _ do {}
    };
    valis ()
  }

  scanSelfRefA:(aAction,string,ref boolean) => ().
  scanSelfRefA(A,Nm,Found) => valof{
    if Found! then valis ();
    case A in {
      | .aSeq(_,L,R) do { scanSelfRefA(L,Nm,Found); scanSelfRefA(R,Nm,Found) }
      | .aLbld(_,_,Inn) do scanSelfRefA(Inn,Nm,Found)
      | .aValis(_,E) do scanSelfRefE(E,Nm,Found)
      | .aDo(_,E) do scanSelfRefE(E,Nm,Found)
      | .aSetNth(_,R,_,V) do { scanSelfRefE(R,Nm,Found); scanSelfRefE(V,Nm,Found) }
      | .aDefn(_,_,E) do scanSelfRefE(E,Nm,Found)
      | .aMatch(_,_,E) do scanSelfRefE(E,Nm,Found)
      | .aAsgn(_,L,R) do { scanSelfRefE(L,Nm,Found); scanSelfRefE(R,Nm,Found) }
      | .aCase(_,G,Cs,D) do {
        scanSelfRefE(G,Nm,Found);
        for (_,_,R) in Cs do scanSelfRefA(R,Nm,Found);
        scanSelfRefA(D,Nm,Found)
      }
      | .aIxCase(_,G,Cs,D) do {
        scanSelfRefE(G,Nm,Found);
        for (_,_,R) in Cs do scanSelfRefA(R,Nm,Found);
        scanSelfRefA(D,Nm,Found)
      }
      | .aIftte(_,G,T,E) do { scanSelfRefE(G,Nm,Found); scanSelfRefA(T,Nm,Found); scanSelfRefA(E,Nm,Found) }
      | .aWhile(_,G,B) do { scanSelfRefE(G,Nm,Found); scanSelfRefA(B,Nm,Found) }
      | .aTry(_,B,_,_,H) do { scanSelfRefA(B,Nm,Found); scanSelfRefA(H,Nm,Found) }
      | .aThrw(_,Tk,E) do { scanSelfRefE(Tk,Nm,Found); scanSelfRefE(E,Nm,Found) }
      | .aLtt(_,_,B,Inn) do { scanSelfRefE(B,Nm,Found); scanSelfRefA(Inn,Nm,Found) }
      | .aVarNme(_,_,V,Inn) do { scanSelfRefE(V,Nm,Found); scanSelfRefA(Inn,Nm,Found) }
      | _ do {}
    };
    valis ()
  }

  canInlineDef:(string,cDefn,cons[cExp],integer) => boolean.
  canInlineDef(Nm,Def,ShArgs,Depth) =>
    Depth > 0 && ~isSelfRec(Nm,Def) && isSmall(Def) && (size(Def) =< 12 || haveContent(ShArgs)).

  buildInlineSubst:(option[locn],cons[cV],cons[cExp]) => (cons[(cV,cExp)],map[termLbl,cExp]).
  buildInlineSubst(Lc,Vrs,SArgs) => valof{
    RwMap = ref ([]:map[termLbl,cExp]);
    Binds = ref ([]:cons[(cV,cExp)]);
    for (V,A) in zip(Vrs,SArgs) do {
      if isSimple(A) then {
        RwMap := (RwMap!)[lName(V) -> A];
      } else {
        NV = genVar(vName(V),typeOf(V));
        RwMap := (RwMap!)[lName(V) -> .cVar(Lc,NV)];
        Binds := [(NV,A),..Binds!];
      }
    };
    valis (reverse(Binds!),RwMap!)
  }

  -- Inline small non-recursive procedure calls directly as actions.
  inlineProcCall:(option[locn],string,cons[cExp],ltipe,map[defnSp,cDefn],integer) => aAction.
  inlineProcCall(Lc,Nm,Args,Tp,Map,Depth) =>
    inlineProcCallArgs(Lc,Nm,Args//(A)=>simplifyExp(A,Map,Depth),Tp,Map,Depth).

  inlineProcCallArgs:(option[locn],string,cons[cExp],ltipe,map[defnSp,cDefn],integer) => aAction.
  inlineProcCallArgs(Lc,Nm,SArgs,Tp,Map,Depth) => valof{
    ShArgs = SArgs//(A)=>resolveShape(A,Map,4);
    if Def ?= Map[.varSp(Nm)] && .prDef(_,_,_,Vrs,_).=Def && canInlineDef(Nm,Def,ShArgs,Depth) then{
      if size(SArgs) ~= size(Vrs) then{
        reportError("inlining proc call to #(Nm) has mismatched arguments: $(size(SArgs)) vs $(size(Vrs))",Lc);
        valis .aDo(Lc,.cCall(Lc,Nm,SArgs,Tp))
      };
      if .prDef(_,_,PTp,UVrs,UAct) .= uniqify(Def) then {
        if traceInline! then showMsg("Inlining proc call #(Nm)$(SArgs) @ $(Lc) ($(PTp))");
        (Binds,RwMap) = buildInlineSubst(Lc,UVrs,SArgs);
        Inlined = simplifyAct(wrapALets(Lc,Binds,freshenA(UAct,RwMap)),Map[~.varSp(Nm)],Depth-1);
        if traceInline! then showMsg("Inlined proc call to #(Nm) is $(Inlined)");
        valis Inlined
      }
    };
    valis .aDo(Lc,inlineCallArgs(Lc,Nm,SArgs,Tp,Map,Depth))
  }.

  inlineCall:(option[locn],string,cons[cExp],ltipe,map[defnSp,cDefn],integer) => cExp.
  inlineCall(Lc,Nm,Args,Tp,Map,Depth) =>
    inlineCallArgs(Lc,Nm,Args//(A)=>simplifyExp(A,Map,Depth),Tp,Map,Depth).

  inlineCallArgs:(option[locn],string,cons[cExp],ltipe,map[defnSp,cDefn],integer) => cExp.
  inlineCallArgs(Lc,Nm,SArgs,Tp,Map,Depth) => valof{
    ShArgs = SArgs//(A)=>resolveShape(A,Map,4);
    if Def ?= Map[.varSp(Nm)] && .fnDef(_,_,_,Vrs,_).=Def && canInlineDef(Nm,Def,ShArgs,Depth) then{
      if size(SArgs) ~= size(Vrs) then{
        reportError("inlining call to #(Nm) has mismatched arguments: $(size(SArgs)) vs $(size(Vrs))",Lc);
        valis .cCall(Lc,Nm,SArgs,Tp)
      };
      if .fnDef(_,_,FTp,UVrs,URep) .= uniqify(Def) then {
        if traceInline! then showMsg("Inlining call #(Nm)$(SArgs) @ $(Lc) ($(FTp))");
        (Binds,RwMap) = buildInlineSubst(Lc,UVrs,SArgs);
        Inlined = simplifyExp(wrapLets(Lc,Binds,freshenE(URep,RwMap)),Map[~.varSp(Nm)],Depth-1);
        if traceInline! then showMsg("Inlined call to #(Nm) is $(Inlined)");
        valis Inlined
      }
    };
    valis .cCall(Lc,Nm,SArgs,Tp)
  }.

  inlineECall:(option[locn],string,cons[cExp],ltipe,integer) => cExp.
  inlineECall(Lc,Nm,Args,Tp,Depth) where Depth>0 && {? A in Args *> isGround(A) ?} =>
    rewriteECall(Lc,Nm,Args,Tp).
  inlineECall(Lc,Nm,Args,Tp,Depth) where Depth>0 =>
    algebraicECall(Lc,Nm,Args,Tp).
  inlineECall(Lc,Nm,Args,Tp,_) default => .cECall(Lc,Nm,Args,Tp).

  inlineOCall(Lc,Op,Args,Tp,Map,Depth) =>
    inlineOCallArgs(Lc,Op,Args//(A)=>simplifyExp(A,Map,Depth),Tp,Map,Depth).

  inlineOCallArgs:(option[locn],cExp,cons[cExp],ltipe,map[defnSp,cDefn],integer) => cExp.
  inlineOCallArgs(Lc,.cLtt(LLc,V,B,Inn),SArgs,Tp,Map,Depth) where Depth > 0 => valof{
    NV = genVar(vName(V),typeOf(V));
    NInn = freshenE(Inn,{lName(V)->.cVar(LLc,NV)});
    M1 = recordLocal(LLc,vName(NV),B,dropMutatedExp(Map,B));
    Res = inlineOCallArgs(Lc,NInn,SArgs,Tp,M1,Depth-1);
    valis (~varUsed(Res,NV) && isPureExp(B)) ?? Res || .cLtt(LLc,NV,B,Res)
  }
  inlineOCallArgs(Lc,Op,SArgs,Tp,Map,Depth) => case resolveShape(Op,Map,4) in {
    | .cTerm(_,Nm,_,_) => inlineCallArgs(Lc,Nm,[Op,..SArgs],Tp,Map,Depth)
    | .cClos(_,Nm,_,Fr,_) => inlineCallArgs(Lc,Nm,[Fr,..SArgs],Tp,Map,Depth)
    | _ default => .cOCall(Lc,Op,SArgs,Tp)
  }.

  algebraicECall:(option[locn],string,cons[cExp],ltipe) => cExp.
  algebraicECall(_,"_int_plus",[X,.cInt(_,0)],_) => X.
  algebraicECall(_,"_int_plus",[.cInt(_,0),X],_) => X.
  algebraicECall(_,"_int_minus",[X,.cInt(_,0)],_) => X.
  algebraicECall(Lc,"_int_minus",[X,Y],_) where X==Y && isPureExp(X) => .cInt(Lc,0).
  algebraicECall(_,"_int_times",[X,.cInt(_,1)],_) => X.
  algebraicECall(_,"_int_times",[.cInt(_,1),X],_) => X.
  algebraicECall(Lc,"_int_times",[X,.cInt(_,0)],_) where isPureExp(X) => .cInt(Lc,0).
  algebraicECall(Lc,"_int_times",[.cInt(_,0),X],_) where isPureExp(X) => .cInt(Lc,0).
  algebraicECall(Lc,"_band",[X,.cInt(_,0)],_) where isPureExp(X) => .cInt(Lc,0).
  algebraicECall(Lc,"_band",[.cInt(_,0),X],_) where isPureExp(X) => .cInt(Lc,0).
  algebraicECall(_,"_band",[X,.cInt(_,-1)],_) => X.
  algebraicECall(_,"_band",[.cInt(_,-1),X],_) => X.
  algebraicECall(_,"_band",[X,Y],_) where X==Y && isPureExp(X) => X.
  algebraicECall(_,"_bor",[X,.cInt(_,0)],_) => X.
  algebraicECall(_,"_bor",[.cInt(_,0),X],_) => X.
  algebraicECall(Lc,"_bor",[X,.cInt(_,-1)],_) where isPureExp(X) => .cInt(Lc,-1).
  algebraicECall(Lc,"_bor",[.cInt(_,-1),X],_) where isPureExp(X) => .cInt(Lc,-1).
  algebraicECall(_,"_bor",[X,Y],_) where X==Y && isPureExp(X) => X.
  algebraicECall(_,"_bxor",[X,.cInt(_,0)],_) => X.
  algebraicECall(_,"_bxor",[.cInt(_,0),X],_) => X.
  algebraicECall(Lc,"_bxor",[X,Y],_) where X==Y && isPureExp(X) => .cInt(Lc,0).
  algebraicECall(_,"_blsl",[X,.cInt(_,0)],_) => X.
  algebraicECall(_,"_blsr",[X,.cInt(_,0)],_) => X.
  algebraicECall(_,"_basr",[X,.cInt(_,0)],_) => X.
  algebraicECall(Lc,Op,Args,Tp) default => .cECall(Lc,Op,Args,Tp).

  rewriteECall(Lc,"_int_plus",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,A+B).
  rewriteECall(Lc,"_int_minus",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,A-B).
  rewriteECall(Lc,"_int_times",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,A*B).
  rewriteECall(Lc,"_int_eq",[.cInt(_,A),.cInt(_,B)],_) =>
    ( A == B ?? trueEn(Lc) || falseEn(Lc)).
  rewriteECall(Lc,"_int_lt",[.cInt(_,A),.cInt(_,B)],_) =>
    ( A < B ?? trueEn(Lc) || falseEn(Lc)).
  rewriteECall(Lc,"_int_ge",[.cInt(_,A),.cInt(_,B)],_) =>
    ( A >= B ?? trueEn(Lc) || falseEn(Lc)).
  rewriteECall(Lc,"_band",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,_band(A,B)).
  rewriteECall(Lc,"_bor",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,_bor(A,B)).
  rewriteECall(Lc,"_bxor",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,_bxor(A,B)).
  rewriteECall(Lc,"_blsl",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,_blsl(A,B)).
  rewriteECall(Lc,"_blsr",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,_blsr(A,B)).
  rewriteECall(Lc,"_basr",[.cInt(_,A),.cInt(_,B)],_) => .cInt(Lc,_basr(A,B)).
  rewriteECall(Lc,"_bnot",[.cInt(_,A)],_) => .cInt(Lc,_bnot(A)).

  rewriteECall(Lc,"_flt_plus",[.cFlt(_,A),.cFlt(_,B)],_) => .cFlt(Lc,A+B).
  rewriteECall(Lc,"_flt_minus",[.cFlt(_,A),.cFlt(_,B)],_) => .cFlt(Lc,A-B).
  rewriteECall(Lc,"_flt_times",[.cFlt(_,A),.cFlt(_,B)],_) => .cFlt(Lc,A*B).
  rewriteECall(Lc,"_flt_fma",[.cFlt(_,A),.cFlt(_,B),.cFlt(_,C)],_) => .cFlt(Lc,_flt_fma(A,B,C)).
  rewriteECall(Lc,"_flt_eq",[.cFlt(_,A),.cFlt(_,B)],_) =>
    ( A == B ?? trueEn(Lc) || falseEn(Lc)).
  rewriteECall(Lc,"_flt_lt",[.cFlt(_,A),.cFlt(_,B)],_) =>
    ( A < B ?? trueEn(Lc) || falseEn(Lc)).
  rewriteECall(Lc,"_flt_ge",[.cFlt(_,A),.cFlt(_,B)],_) =>
    ( A >= B ?? trueEn(Lc) || falseEn(Lc)).

  rewriteECall(Lc,"_str_multicat",[As],Tp) where Ss ?= pullStrings(As) =>
    .cString(Lc,Ss*).
  rewriteECall(Lc,Op,Args,Tp) default => .cECall(Lc,Op,Args,Tp).

  pullStrings:(cExp) => option[cons[string]].
  pullStrings(.cTerm(_,"nil",_,[])) => .some([]).
  pullStrings(.cTerm(_,"cons",_,[.cString(_,S),Tl])) where Ss ?= pullStrings(Tl) => .some([S,..Ss]).
  pullStrings(_) default => .none.

  isLeafDef:(cDefn) => boolean.
  isLeafDef(D) => ~present(D,(Cll) =>
      (.cOCall(_,_,_,_).=Cll || .cCall(_,_,_,_).=Cll)).

  isSmall:(cDefn) => boolean.
  isSmall(Df) => (isLeafDef(Df) && size(Df) < 64) || size(Df) < 32.

  haveContent:(cons[cExp])=>boolean.
  haveContent([]) => .false.
  haveContent([V,..Vs]) =>
    (isGround(V) || .cTerm(_,_,_,_) .= V || .cClos(_,_,_,_,_) .= V) || haveContent(Vs).
}
