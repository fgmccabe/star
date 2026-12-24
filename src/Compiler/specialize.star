star.compiler.specialize{
  import star.
  import star.pkg.

  import star.compiler.data.
  import star.compiler.location.
  import star.compiler.ltipe.
  import star.compiler.meta.
  import star.compiler.rewrite.
  import star.compiler.term.
  import star.compiler.types.

  -- Dictionary, higher-order, procedure, constructor-shape, and selective constant specialization,
  -- with dead-parameter elimination on generated clones.
  maxSpecs:integer.
  maxSpecs = 64.
  maxDefSize:integer.
  maxDefSize = 200.
  maxTermArity:integer.
  maxTermArity = 4.

  specEntry ::= specEntry{
    name: string.
    deadIxs: cons[integer].
  }.

  public specializeDefs:(pkg,cons[cDefn],cons[decl],cons[cDefn]) => cons[cDefn].
  specializeDefs(Pkg,Imported,AllDecls,Defns) => valof{
    PNm = pkgName(Pkg);
    DefMap = foldLeft(indexDef,foldLeft(indexDef,([]:map[string,cDefn]),Imported),Defns);
    InScope = buildScopeSet(Defns,AllDecls);
    SpecMap = ref ([]:map[string,specEntry]);
    NewDefs = ref ([]:cons[cDefn]);
    Counter = ref 0;
    OptLocal = (Defns//((D)=>specDef(D,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)));
    AccClones = ref ([]:cons[cDefn]);
    Rounds = ref 0;
    while ~isEmpty(NewDefs!) && Rounds! < 3 && Counter! < maxSpecs do {
      Rounds := Rounds! + 1;
      Batch = reverse(NewDefs!);
      NewDefs := [];
      OptBatch = (Batch//((D)=>specDef(D,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)));
      AccClones := (AccClones!) ++ OptBatch;
    };
    valis OptLocal ++ (AccClones!) ++ reverse(NewDefs!)
  }

  indexDef:(cDefn,map[string,cDefn]) => map[string,cDefn].
  indexDef(D,Mp) => case D in {
    | .fnDef(_,Nm,_,_,_) => Mp[Nm->D]
    | .prDef(_,Nm,_,_,_) => Mp[Nm->D]
    | _ default => Mp
  }

  buildScopeSet:(cons[cDefn],cons[decl]) => set[string].
  buildScopeSet(Defs,Decls) => valof{
    S = ref ([]:set[string]);
    for D in Defs do {
      case D in {
        | .fnDef(_,Nm,_,_,_) do S := (S!) \+ Nm
        | .prDef(_,Nm,_,_,_) do S := (S!) \+ Nm
        | .glDef(_,Nm,_,_) do S := (S!) \+ Nm
        | _ do {}
      }
    };
    for D in Decls do {
      case D in {
        | .funDec(_,_,Nm,_) do S := (S!) \+ Nm
        | .varDec(_,_,Nm,_) do S := (S!) \+ Nm
        | .cnsDec(_,_,Nm,_,_) do S := (S!) \+ Nm
        | .implDec(_,_,Nm,_) do S := (S!) \+ Nm
        | _ do {}
      }
    };
    valis S!
  }

  -- Check that every free variable in E is in Bound or InScope.
  freeVarsOk:(cExp,set[string],set[string]) => boolean.
  freeVarsOk(E,Bound,InScope) => case E in {
    | .cVar(_,.cV(Nm,_)) => (Nm .<. Bound) || (Nm .<. InScope)
    | .cTerm(_,_,_,Args) => allFreeOk(Args,Bound,InScope)
    | .cNth(_,R,_,_) => freeVarsOk(R,Bound,InScope)
    | .cSetNth(_,R,_,V) => freeVarsOk(R,Bound,InScope) && freeVarsOk(V,Bound,InScope)
    | .cClos(_,_,_,Fr,_) => freeVarsOk(Fr,Bound,InScope)
    | .cCel(_,X,_) => freeVarsOk(X,Bound,InScope)
    | .cGet(_,X,_) => freeVarsOk(X,Bound,InScope)
    | .cSvDrf(_,X,_) => freeVarsOk(X,Bound,InScope)
    | .cSvSet(_,L,R) => freeVarsOk(L,Bound,InScope) && freeVarsOk(R,Bound,InScope)
    | .cCall(_,_,Args,_) => allFreeOk(Args,Bound,InScope)
    | .cOCall(_,Op,Args,_) => freeVarsOk(Op,Bound,InScope) && allFreeOk(Args,Bound,InScope)
    | .cECall(_,_,Args,_) => allFreeOk(Args,Bound,InScope)
    | .cXECall(_,_,Args,_,Tk) => allFreeOk(Args,Bound,InScope) && freeVarsOk(Tk,Bound,InScope)
    | .cSeq(_,L,R) => freeVarsOk(L,Bound,InScope) && freeVarsOk(R,Bound,InScope)
    | .cCnj(_,L,R) => valof{
      B1 = addNames(glVars(L,[]),Bound);
      valis freeVarsOk(L,B1,InScope) && freeVarsOk(R,B1,InScope)
    }
    | .cDsj(_,L,R) => freeVarsOk(L,Bound,InScope) && freeVarsOk(R,Bound,InScope)
    | .cNeg(_,R) => freeVarsOk(R,Bound,InScope)
    | .cCnd(_,G,L,R) => valof{
      B1 = addNames(glVars(G,[]),Bound);
      valis freeVarsOk(G,B1,InScope) && freeVarsOk(L,B1,InScope) && freeVarsOk(R,Bound,InScope)
    }
    | .cLtt(_,V,B,Inn) => freeVarsOk(B,Bound,InScope) && freeVarsOk(Inn,Bound \+ vName(V),InScope)
    | .cCase(_,G,Cs,D,_) =>
      freeVarsOk(G,Bound,InScope) && allCasesFreeOkE(Cs,Bound,InScope) && freeVarsOk(D,Bound,InScope)
    | .cIxCase(_,G,Cs,D,_) =>
      freeVarsOk(G,Bound,InScope) && allCasesFreeOkE(Cs,Bound,InScope) && freeVarsOk(D,Bound,InScope)
    | .cMatch(_,_,X) => freeVarsOk(X,Bound,InScope)
    | .cResum(_,L,R,_) => freeVarsOk(L,Bound,InScope) && freeVarsOk(R,Bound,InScope)
    | .cSusp(_,L,R,_) => freeVarsOk(L,Bound,InScope) && freeVarsOk(R,Bound,InScope)
    | .cVarNme(_,_,_,X) => freeVarsOk(X,Bound,InScope)
    | .cTry(_,B,Tk,Ev,H,_) => valof{
      B0 = addNames(ptnVrs(Tk,[]),Bound);
      B1 = addNames(ptnVrs(Ev,[]),B0);
      valis freeVarsOk(B,B0,InScope) && freeVarsOk(H,B1,InScope)
    }
    | .cThrw(_,Tk,X,_) => freeVarsOk(Tk,Bound,InScope) && freeVarsOk(X,Bound,InScope)
    | .cValof(_,A,_) => freeVarsOkAct(A,Bound,InScope)
    | _ default => .true
  }

  allFreeOk:(cons[cExp],set[string],set[string]) => boolean.
  allFreeOk([],_,_) => .true.
  allFreeOk([A,..As],B,S) => freeVarsOk(A,B,S) && allFreeOk(As,B,S).

  allCasesFreeOkE:(cons[cCase[cExp]],set[string],set[string]) => boolean.
  allCasesFreeOkE([],_,_) => .true.
  allCasesFreeOkE([(_,P,R),..Cs],B,S) =>
    freeVarsOk(R,addNames(ptnVrs(P,[]),B),S) && allCasesFreeOkE(Cs,B,S).

  allCasesFreeOkA:(cons[cCase[aAction]],set[string],set[string]) => boolean.
  allCasesFreeOkA([],_,_) => .true.
  allCasesFreeOkA([(_,P,R),..Cs],B,S) =>
    freeVarsOkAct(R,addNames(ptnVrs(P,[]),B),S) && allCasesFreeOkA(Cs,B,S).

  freeVarsOkAct:(aAction,set[string],set[string]) => boolean.
  freeVarsOkAct(A,Bound,InScope) => case A in {
    | .aSeq(_,L,R) => case L in {
      | .aDefn(_,P,E) => freeVarsOk(E,Bound,InScope) && freeVarsOkAct(R,addNames(ptnVrs(P,[]),Bound),InScope)
      | .aMatch(_,P,E) => freeVarsOk(E,Bound,InScope) && freeVarsOkAct(R,addNames(ptnVrs(P,[]),Bound),InScope)
      | _ default => freeVarsOkAct(L,Bound,InScope) && freeVarsOkAct(R,Bound,InScope)
    }
    | .aLbld(_,_,Inn) => freeVarsOkAct(Inn,Bound,InScope)
    | .aValis(_,E) => freeVarsOk(E,Bound,InScope)
    | .aDo(_,E) => freeVarsOk(E,Bound,InScope)
    | .aSetNth(_,R,_,V) => freeVarsOk(R,Bound,InScope) && freeVarsOk(V,Bound,InScope)
    | .aDefn(_,_,E) => freeVarsOk(E,Bound,InScope)
    | .aMatch(_,_,E) => freeVarsOk(E,Bound,InScope)
    | .aAsgn(_,L,R) => freeVarsOk(L,Bound,InScope) && freeVarsOk(R,Bound,InScope)
    | .aCase(_,G,Cs,D) =>
      freeVarsOk(G,Bound,InScope) && allCasesFreeOkA(Cs,Bound,InScope) && freeVarsOkAct(D,Bound,InScope)
    | .aIxCase(_,G,Cs,D) =>
      freeVarsOk(G,Bound,InScope) && allCasesFreeOkA(Cs,Bound,InScope) && freeVarsOkAct(D,Bound,InScope)
    | .aIftte(_,G,T,E) => valof{
      B1 = addNames(glVars(G,[]),Bound);
      valis freeVarsOk(G,B1,InScope) && freeVarsOkAct(T,B1,InScope) && freeVarsOkAct(E,Bound,InScope)
    }
    | .aWhile(_,G,B) => valof{
      B1 = addNames(glVars(G,[]),Bound);
      valis freeVarsOk(G,B1,InScope) && freeVarsOkAct(B,B1,InScope)
    }
    | .aTry(_,B,Tk,Ev,H) => valof{
      B0 = addNames(ptnVrs(Tk,[]),Bound);
      B1 = addNames(ptnVrs(Ev,[]),B0);
      valis freeVarsOkAct(B,B0,InScope) && freeVarsOkAct(H,B1,InScope)
    }
    | .aThrw(_,Tk,E) => freeVarsOk(Tk,Bound,InScope) && freeVarsOk(E,Bound,InScope)
    | .aLtt(_,V,B,Inn) => freeVarsOk(B,Bound,InScope) && freeVarsOkAct(Inn,Bound \+ vName(V),InScope)
    | .aVarNme(_,_,V,Inn) => freeVarsOk(V,Bound,InScope) && freeVarsOkAct(Inn,Bound,InScope)
    | _ default => .true
  }

  addNames:(set[cV],set[string]) => set[string].
  addNames(Vrs,S) => foldLeft((.cV(Nm,_),Acc)=>Acc \+ Nm,S,Vrs).

  specDef:(cDefn,string,map[string,cDefn],set[string],ref map[string,specEntry],ref cons[cDefn],ref integer) => cDefn.
  specDef(D,PNm,DefMap,InScope,SpecMap,NewDefs,Counter) => case D in {
    | .fnDef(Lc,Nm,Tp,Args,Body) =>
      .fnDef(Lc,Nm,Tp,Args,specExp(Body,([]:map[string,cExp]),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .prDef(Lc,Nm,Tp,Args,Act) =>
      .prDef(Lc,Nm,Tp,Args,specAct(Act,([]:map[string,cExp]),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .glDef(Lc,Nm,Tp,Val) =>
      .glDef(Lc,Nm,Tp,specExp(Val,([]:map[string,cExp]),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | _ default => D
  }

  -- How a parameter or constructor field is specialized.
  specKind ::= .keep
    | .groundVal(cExp)
    | .constVal(cExp)
    | .closVal(string,integer,ltipe,ltipe)
    | .termShape(string,integer,cons[specKind],cons[ltipe]).

  specTag:(specKind) => string.
  specTag(.keep) => "_".
  specTag(.groundVal(E)) => "G("++valTag(E)++")".
  specTag(.constVal(E)) => "K("++valTag(E)++")".
  specTag(.closVal(Lb,Ar,FrTp,ClTp)) => "C("++Lb++"/"++disp(Ar)++":"++disp(FrTp)++":"++disp(ClTp)++")".
  specTag(.termShape(Op,Ix,Ks,Tps)) =>
    "T("++Op++"#"++disp(Ix)++":["++interleave(Ks//specTag,",")*++"]:["++interleave(Tps//disp,",")*++"])".

  -- Distinguish -0.0 from +0.0 and NaN payloads via bit pattern.
  valTag:(cExp) => string.
  valTag(.cFlt(_,F)) => "f"++disp(_float_bits(F)).
  valTag(.cTerm(_,Op,Ix,Els)) => Op++"#"++disp(Ix)++"("++interleave(Els//valTag,",")*++")".
  valTag(.cClos(_,Lb,Ar,Fr,_)) => "<"++Lb++"/"++disp(Ar)++":"++valTag(Fr)++">".
  valTag(E) default => disp(E).

  sameSpecVal:(cExp,cExp) => boolean.
  sameSpecVal(.cFlt(_,A),.cFlt(_,B)) => _float_bits(A) == _float_bits(B).
  sameSpecVal(.cInt(_,A),.cInt(_,B)) => A == B.
  sameSpecVal(.cChar(_,A),.cChar(_,B)) => A == B.
  sameSpecVal(.cString(_,A),.cString(_,B)) => A == B.
  sameSpecVal(.cBig(_,A),.cBig(_,B)) => A == B.
  sameSpecVal(.cTerm(_,O1,I1,A1),.cTerm(_,O2,I2,A2)) => O1 == O2 && I1 == I2 && sameSpecVals(A1,A2).
  sameSpecVal(.cClos(_,L1,A1,F1,_),.cClos(_,L2,A2,F2,_)) => L1 == L2 && A1 == A2 && sameSpecVal(F1,F2).
  sameSpecVal(_,_) default => .false.

  sameSpecVals:(cons[cExp],cons[cExp]) => boolean.
  sameSpecVals([],[]) => .true.
  sameSpecVals([A,..As],[B,..Bs]) => sameSpecVal(A,B) && sameSpecVals(As,Bs).
  sameSpecVals(_,_) default => .false.

  isSpecableGround:(cExp) => boolean.
  isSpecableGround(E) => case E in {
    | .cTerm(_,_,_,_) => isGround(E)
    | .cClos(_,_,_,_,_) => isGround(E)
    | _ default => .false
  }

  isScalarConst:(cExp) => boolean.
  isScalarConst(E) => case E in {
    | .cInt(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | _ default => .false
  }

  isPureArg:(cExp) => boolean.
  isPureArg(E) => case E in {
    | .cVar(_,_) => .true
    | .cAnon(_,_) => .true
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cTerm(_,_,_,Els) => allPureArgs(Els)
    | .cClos(_,_,_,Fr,_) => isPureArg(Fr)
    | _ default => .false
  }

  allPureArgs:(cons[cExp]) => boolean.
  allPureArgs([]) => .true.
  allPureArgs([E,..Es]) => isPureArg(E) && allPureArgs(Es).

  isSimpleArg:(cExp) => boolean.
  isSimpleArg(E) => case E in {
    | .cVar(_,_) => .true
    | .cAnon(_,_) => .true
    | _ default => isGround(E)
  }

  allSimpleArgs:(cons[cExp]) => boolean.
  allSimpleArgs([]) => .true.
  allSimpleArgs([E,..Es]) => isSimpleArg(E) && allSimpleArgs(Es).

  resolveArg:(cExp,map[string,cExp],integer) => cExp.
  resolveArg(E,Shapes,Depth) where Depth > 0 => case E in {
    | .cVar(_,.cV(Nm,_)) where V ?= Shapes[Nm] => resolveArg(V,Shapes[~Nm],Depth-1)
    | _ default => E
  }
  resolveArg(E,_,_) default => E.

  recordShape:(string,cExp,map[string,cExp]) => map[string,cExp].
  recordShape(Nm,E,Shapes) => case E in {
    | .cTerm(_,_,_,_) => Shapes[Nm->E]
    | .cClos(_,_,_,Fr,_) where isSimpleArg(Fr) => Shapes[Nm->E]
    | .cVar(_,.cV(_,_)) => Shapes[Nm->E]
    | _ default => Shapes[~Nm]
  }

  dropShapeBound:(map[string,cExp],cExp) => map[string,cExp].
  dropShapeBound(Shapes,Ptn) => foldLeft((.cV(Nm,_),Mp)=>Mp[~Nm],Shapes,ptnVrs(Ptn,[])).

  dropShapeCond:(map[string,cExp],cExp) => map[string,cExp].
  dropShapeCond(Shapes,G) => foldLeft((.cV(Nm,_),Mp)=>Mp[~Nm],Shapes,glVars(G,[])).

  dropShapeMutExp:(map[string,cExp],cExp) => map[string,cExp].
  dropShapeMutExp(Shapes,E) => case E in {
    | .cSetNth(_,R,_,V) => valof{
      S1 = dropShapeMutExp(Shapes,R);
      S2 = dropShapeMutExp(S1,V);
      valis (.cVar(_,.cV(Nm,_)).=R ?? S2[~Nm] || S2)
    }
    | .cValof(_,A,_) => dropShapeMutAct(Shapes,A)
    | .cTerm(_,_,_,Args) => foldLeft((A,S)=>dropShapeMutExp(S,A),Shapes,Args)
    | .cNth(_,R,_,_) => dropShapeMutExp(Shapes,R)
    | .cClos(_,_,_,Fr,_) => dropShapeMutExp(Shapes,Fr)
    | .cCel(_,X,_) => dropShapeMutExp(Shapes,X)
    | .cGet(_,X,_) => dropShapeMutExp(Shapes,X)
    | .cSvDrf(_,X,_) => dropShapeMutExp(Shapes,X)
    | .cSvSet(_,L,R) => dropShapeMutExp(dropShapeMutExp(Shapes,L),R)
    | .cCall(_,_,Args,_) => foldLeft((A,S)=>dropShapeMutExp(S,A),Shapes,Args)
    | .cOCall(_,Op,Args,_) => foldLeft((A,S)=>dropShapeMutExp(S,A),dropShapeMutExp(Shapes,Op),Args)
    | .cECall(_,_,Args,_) => foldLeft((A,S)=>dropShapeMutExp(S,A),Shapes,Args)
    | .cXECall(_,_,Args,_,Tk) => dropShapeMutExp(foldLeft((A,S)=>dropShapeMutExp(S,A),Shapes,Args),Tk)
    | .cSeq(_,L,R) => dropShapeMutExp(dropShapeMutExp(Shapes,L),R)
    | .cCnj(_,L,R) => dropShapeMutExp(dropShapeMutExp(Shapes,L),R)
    | .cDsj(_,L,R) => dropShapeMutExp(dropShapeMutExp(Shapes,L),R)
    | .cNeg(_,R) => dropShapeMutExp(Shapes,R)
    | .cCnd(_,G,L,R) => dropShapeMutExp(dropShapeMutExp(dropShapeMutExp(Shapes,G),L),R)
    | .cLtt(_,_,B,Inn) => dropShapeMutExp(dropShapeMutExp(Shapes,B),Inn)
    | .cCase(_,G,Cs,D,_) =>
      dropShapeMutExp(foldLeft(((_,_,R),S)=>dropShapeMutExp(S,R),dropShapeMutExp(Shapes,G),Cs),D)
    | .cIxCase(_,G,Cs,D,_) =>
      dropShapeMutExp(foldLeft(((_,_,R),S)=>dropShapeMutExp(S,R),dropShapeMutExp(Shapes,G),Cs),D)
    | .cMatch(_,_,X) => dropShapeMutExp(Shapes,X)
    | .cResum(_,L,R,_) => dropShapeMutExp(dropShapeMutExp(Shapes,L),R)
    | .cSusp(_,L,R,_) => dropShapeMutExp(dropShapeMutExp(Shapes,L),R)
    | .cVarNme(_,_,V,X) => dropShapeMutExp(dropShapeMutExp(Shapes,V),X)
    | .cTry(_,B,_,_,H,_) => dropShapeMutExp(dropShapeMutExp(Shapes,B),H)
    | .cThrw(_,Tk,X,_) => dropShapeMutExp(dropShapeMutExp(Shapes,Tk),X)
    | _ default => Shapes
  }

  dropShapeMutAct:(map[string,cExp],aAction) => map[string,cExp].
  dropShapeMutAct(Shapes,A) => case A in {
    | .aSetNth(_,R,_,V) => valof{
      S1 = dropShapeMutExp(Shapes,R);
      S2 = dropShapeMutExp(S1,V);
      valis (.cVar(_,.cV(Nm,_)).=R ?? S2[~Nm] || S2)
    }
    | .aAsgn(_,L,R) => valof{
      S1 = dropShapeMutExp(Shapes,L);
      S2 = dropShapeMutExp(S1,R);
      valis (.cVar(_,.cV(Nm,_)).=L ?? S2[~Nm] || S2)
    }
    | .aSeq(_,L,R) => dropShapeMutAct(dropShapeMutAct(Shapes,L),R)
    | .aLbld(_,_,Inn) => dropShapeMutAct(Shapes,Inn)
    | .aValis(_,E) => dropShapeMutExp(Shapes,E)
    | .aDo(_,E) => dropShapeMutExp(Shapes,E)
    | .aDefn(_,_,E) => dropShapeMutExp(Shapes,E)
    | .aMatch(_,_,E) => dropShapeMutExp(Shapes,E)
    | .aCase(_,G,Cs,D) =>
      dropShapeMutAct(foldLeft(((_,_,R),S)=>dropShapeMutAct(S,R),dropShapeMutExp(Shapes,G),Cs),D)
    | .aIxCase(_,G,Cs,D) =>
      dropShapeMutAct(foldLeft(((_,_,R),S)=>dropShapeMutAct(S,R),dropShapeMutExp(Shapes,G),Cs),D)
    | .aIftte(_,G,T,E) => dropShapeMutAct(dropShapeMutAct(dropShapeMutExp(Shapes,G),T),E)
    | .aWhile(_,G,B) => dropShapeMutAct(dropShapeMutExp(Shapes,G),B)
    | .aTry(_,B,_,_,H) => dropShapeMutAct(dropShapeMutAct(Shapes,B),H)
    | .aThrw(_,Tk,E) => dropShapeMutExp(dropShapeMutExp(Shapes,Tk),E)
    | .aLtt(_,_,B,Inn) => dropShapeMutAct(dropShapeMutExp(Shapes,B),Inn)
    | .aVarNme(_,_,V,Inn) => dropShapeMutAct(dropShapeMutExp(Shapes,V),Inn)
    | _ default => Shapes
  }

  -- Only specialize on a scalar constant when the parameter drives control or arithmetic.
  isControlVar:(cV,cDefn) => boolean.
  isControlVar(V,Def) => valof{
    Found = ref .false;
    Nm = vName(V);
    case Def in {
      | .fnDef(_,_,_,_,B) do scanCtrlExp(B,Nm,Found)
      | .prDef(_,_,_,_,A) do scanCtrlAct(A,Nm,Found)
      | _ do {}
    };
    valis Found!
  }

  isCtrlECall:(string) => boolean.
  isCtrlECall(Op) => case Op in {
    | "_int_eq" => .true | "_int_lt" => .true | "_int_ge" => .true
    | "_int_plus" => .true | "_int_minus" => .true | "_int_times" => .true
    | "_flt_eq" => .true | "_flt_lt" => .true | "_flt_ge" => .true
    | "_flt_plus" => .true | "_flt_minus" => .true | "_flt_times" => .true
    | "_chr_eq" => .true | "_chr_lt" => .true | "_chr_ge" => .true
    | "_band" => .true | "_bor" => .true | "_bxor" => .true
    | "_blsl" => .true | "_blsr" => .true | "_basr" => .true
    | _ default => .false
  }

  mentionsVar:(cExp,string) => boolean.
  mentionsVar(E,Nm) => present(E,(X)=>(.cVar(_,.cV(VN,_)).=X && VN == Nm)).

  scanCtrlExp:(cExp,string,ref boolean) => ().
  scanCtrlExp(E,Nm,Found) => valof{
    if Found! then valis ();
    case E in {
      | .cCase(_,G,Cs,D,_) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found);
        for (_,_,R) in Cs do scanCtrlExp(R,Nm,Found);
        scanCtrlExp(D,Nm,Found)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found);
        for (_,_,R) in Cs do scanCtrlExp(R,Nm,Found);
        scanCtrlExp(D,Nm,Found)
      }
      | .cMatch(_,_,X) do {
        if mentionsVar(X,Nm) then Found := .true;
        scanCtrlExp(X,Nm,Found)
      }
      | .cECall(_,Op,Args,_) do {
        if isCtrlECall(Op) then {
          for A in Args do {
            if .cVar(_,.cV(VN,_)).=A && VN == Nm then Found := .true;
            scanCtrlExp(A,Nm,Found)
          }
        } else
          for A in Args do scanCtrlExp(A,Nm,Found)
      }
      | .cCnd(_,G,L,R) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found); scanCtrlExp(L,Nm,Found); scanCtrlExp(R,Nm,Found)
      }
      | .cCall(_,_,Args,_) do for A in Args do scanCtrlExp(A,Nm,Found)
      | .cOCall(_,Op,Args,_) do { scanCtrlExp(Op,Nm,Found); for A in Args do scanCtrlExp(A,Nm,Found) }
      | .cTerm(_,_,_,Args) do for A in Args do scanCtrlExp(A,Nm,Found)
      | .cNth(_,R,_,_) do scanCtrlExp(R,Nm,Found)
      | .cSeq(_,L,R) do { scanCtrlExp(L,Nm,Found); scanCtrlExp(R,Nm,Found) }
      | .cCnj(_,L,R) do { scanCtrlExp(L,Nm,Found); scanCtrlExp(R,Nm,Found) }
      | .cDsj(_,L,R) do { scanCtrlExp(L,Nm,Found); scanCtrlExp(R,Nm,Found) }
      | .cNeg(_,R) do scanCtrlExp(R,Nm,Found)
      | .cLtt(_,_,B,Inn) do { scanCtrlExp(B,Nm,Found); scanCtrlExp(Inn,Nm,Found) }
      | .cTry(_,B,_,_,H,_) do { scanCtrlExp(B,Nm,Found); scanCtrlExp(H,Nm,Found) }
      | .cValof(_,A,_) do scanCtrlAct(A,Nm,Found)
      | _ do {}
    };
    valis ()
  }

  scanCtrlAct:(aAction,string,ref boolean) => ().
  scanCtrlAct(A,Nm,Found) => valof{
    if Found! then valis ();
    case A in {
      | .aIftte(_,G,T,E) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found); scanCtrlAct(T,Nm,Found); scanCtrlAct(E,Nm,Found)
      }
      | .aWhile(_,G,B) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found); scanCtrlAct(B,Nm,Found)
      }
      | .aCase(_,G,Cs,D) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found);
        for (_,_,R) in Cs do scanCtrlAct(R,Nm,Found);
        scanCtrlAct(D,Nm,Found)
      }
      | .aIxCase(_,G,Cs,D) do {
        if mentionsVar(G,Nm) then Found := .true;
        scanCtrlExp(G,Nm,Found);
        for (_,_,R) in Cs do scanCtrlAct(R,Nm,Found);
        scanCtrlAct(D,Nm,Found)
      }
      | .aSeq(_,L,R) do { scanCtrlAct(L,Nm,Found); scanCtrlAct(R,Nm,Found) }
      | .aLbld(_,_,Inn) do scanCtrlAct(Inn,Nm,Found)
      | .aValis(_,E) do scanCtrlExp(E,Nm,Found)
      | .aDo(_,E) do scanCtrlExp(E,Nm,Found)
      | .aDefn(_,_,E) do scanCtrlExp(E,Nm,Found)
      | .aMatch(_,_,E) do scanCtrlExp(E,Nm,Found)
      | .aAsgn(_,L,R) do { scanCtrlExp(L,Nm,Found); scanCtrlExp(R,Nm,Found) }
      | .aTry(_,B,_,_,H) do { scanCtrlAct(B,Nm,Found); scanCtrlAct(H,Nm,Found) }
      | .aLtt(_,_,B,Inn) do { scanCtrlExp(B,Nm,Found); scanCtrlAct(Inn,Nm,Found) }
      | .aVarNme(_,_,_,Inn) do scanCtrlAct(Inn,Nm,Found)
      | _ do {}
    };
    valis ()
  }

  -- Check whether a parameter is destructured (so lifting constructor fields avoids matching/alloc).
  isDestructuredVar:(cV,cDefn) => boolean.
  isDestructuredVar(V,Def) => valof{
    Found = ref .false;
    Nm = vName(V);
    case Def in {
      | .fnDef(_,_,_,_,B) do scanDstrExp(B,Nm,Found)
      | .prDef(_,_,_,_,A) do scanDstrAct(A,Nm,Found)
      | _ do {}
    };
    valis Found!
  }

  scanDstrExp:(cExp,string,ref boolean) => ().
  scanDstrExp(E,Nm,Found) => valof{
    if Found! then valis ();
    case E in {
      | .cNth(_,.cVar(_,.cV(VN,_)),_,_) where VN == Nm do Found := .true
      | .cCase(_,G,Cs,D,_) do {
        if .cVar(_,.cV(VN,_)).=G && VN == Nm then Found := .true;
        scanDstrExp(G,Nm,Found);
        for (_,_,R) in Cs do scanDstrExp(R,Nm,Found);
        scanDstrExp(D,Nm,Found)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        if .cVar(_,.cV(VN,_)).=G && VN == Nm then Found := .true;
        scanDstrExp(G,Nm,Found);
        for (_,_,R) in Cs do scanDstrExp(R,Nm,Found);
        scanDstrExp(D,Nm,Found)
      }
      | .cMatch(_,P,X) do {
        if .cVar(_,.cV(VN,_)).=X && VN == Nm then Found := .true;
        scanDstrExp(X,Nm,Found)
      }
      | .cTerm(_,_,_,Args) do for A in Args do scanDstrExp(A,Nm,Found)
      | .cNth(_,R,_,_) do scanDstrExp(R,Nm,Found)
      | .cCall(_,_,Args,_) do for A in Args do scanDstrExp(A,Nm,Found)
      | .cOCall(_,Op,Args,_) do { scanDstrExp(Op,Nm,Found); for A in Args do scanDstrExp(A,Nm,Found) }
      | .cSeq(_,L,R) do { scanDstrExp(L,Nm,Found); scanDstrExp(R,Nm,Found) }
      | .cCnj(_,L,R) do { scanDstrExp(L,Nm,Found); scanDstrExp(R,Nm,Found) }
      | .cDsj(_,L,R) do { scanDstrExp(L,Nm,Found); scanDstrExp(R,Nm,Found) }
      | .cNeg(_,R) do scanDstrExp(R,Nm,Found)
      | .cCnd(_,G,L,R) do { scanDstrExp(G,Nm,Found); scanDstrExp(L,Nm,Found); scanDstrExp(R,Nm,Found) }
      | .cLtt(_,_,B,Inn) do { scanDstrExp(B,Nm,Found); scanDstrExp(Inn,Nm,Found) }
      | .cTry(_,B,_,_,H,_) do { scanDstrExp(B,Nm,Found); scanDstrExp(H,Nm,Found) }
      | .cValof(_,A,_) do scanDstrAct(A,Nm,Found)
      | _ do {}
    };
    valis ()
  }

  scanDstrAct:(aAction,string,ref boolean) => ().
  scanDstrAct(A,Nm,Found) => valof{
    if Found! then valis ();
    case A in {
      | .aCase(_,G,Cs,D) do {
        if .cVar(_,.cV(VN,_)).=G && VN == Nm then Found := .true;
        scanDstrExp(G,Nm,Found);
        for (_,_,R) in Cs do scanDstrAct(R,Nm,Found);
        scanDstrAct(D,Nm,Found)
      }
      | .aIxCase(_,G,Cs,D) do {
        if .cVar(_,.cV(VN,_)).=G && VN == Nm then Found := .true;
        scanDstrExp(G,Nm,Found);
        for (_,_,R) in Cs do scanDstrAct(R,Nm,Found);
        scanDstrAct(D,Nm,Found)
      }
      | .aSeq(_,L,R) do { scanDstrAct(L,Nm,Found); scanDstrAct(R,Nm,Found) }
      | .aLbld(_,_,Inn) do scanDstrAct(Inn,Nm,Found)
      | .aValis(_,E) do scanDstrExp(E,Nm,Found)
      | .aDo(_,E) do scanDstrExp(E,Nm,Found)
      | .aDefn(_,_,E) do scanDstrExp(E,Nm,Found)
      | .aMatch(_,_,E) do scanDstrExp(E,Nm,Found)
      | .aAsgn(_,L,R) do { scanDstrExp(L,Nm,Found); scanDstrExp(R,Nm,Found) }
      | .aIftte(_,G,T,E) do { scanDstrExp(G,Nm,Found); scanDstrAct(T,Nm,Found); scanDstrAct(E,Nm,Found) }
      | .aWhile(_,G,B) do { scanDstrExp(G,Nm,Found); scanDstrAct(B,Nm,Found) }
      | .aTry(_,B,_,_,H) do { scanDstrAct(B,Nm,Found); scanDstrAct(H,Nm,Found) }
      | .aLtt(_,_,B,Inn) do { scanDstrExp(B,Nm,Found); scanDstrAct(Inn,Nm,Found) }
      | .aVarNme(_,_,_,Inn) do scanDstrAct(Inn,Nm,Found)
      | _ do {}
    };
    valis ()
  }

  -- Classify a field inside a non-ground .cTerm (depth 1, no nested .termShape).
  classifyField:(cExp) => specKind.
  classifyField(E) =>
    (isSpecableGround(E) ?? .groundVal(E)
      || (isScalarConst(E) ?? .constVal(E)
        || (.cClos(_,Lb,Ar,Fr,ClTp).=E && isSimpleArg(Fr) ?? .closVal(Lb,Ar,typeOf(Fr),ClTp)
          || .keep))).

  -- True if parameter I is passed a different expression in a direct self-recursive call
  -- (so specializing on a scalar constant like X = 0 would only match the entry call).
  isRecVarying:(string,integer,cDefn) => boolean.
  isRecVarying(Nm,Ix,Def) => valof{
    Vary = ref .false;
    case Def in {
      | .fnDef(_,_,_,Ps,B) do if .some(P) .= Ps[Ix] then scanRecVaryExp(B,Nm,Ix,vName(P),Vary)
      | .prDef(_,_,_,Ps,A) do if .some(P) .= Ps[Ix] then scanRecVaryAct(A,Nm,Ix,vName(P),Vary)
      | _ do {}
    };
    valis Vary!
  }

  scanRecVaryExp:(cExp,string,integer,string,ref boolean) => ().
  scanRecVaryExp(E,Nm,Ix,PNm,Vary) => valof{
    if Vary! then valis ();
    case E in {
      | .cCall(_,CNm,Args,_) do {
        if CNm == Nm && .some(Arg) .= Args[Ix] &&
            ~(.cVar(_,.cV(VN,_)).=Arg && VN == PNm) then
          Vary := .true;
        for A in Args do scanRecVaryExp(A,Nm,Ix,PNm,Vary)
      }
      | .cTerm(_,_,_,Args) do for A in Args do scanRecVaryExp(A,Nm,Ix,PNm,Vary)
      | .cNth(_,R,_,_) do scanRecVaryExp(R,Nm,Ix,PNm,Vary)
      | .cOCall(_,Op,Args,_) do { scanRecVaryExp(Op,Nm,Ix,PNm,Vary); for A in Args do scanRecVaryExp(A,Nm,Ix,PNm,Vary) }
      | .cECall(_,_,Args,_) do for A in Args do scanRecVaryExp(A,Nm,Ix,PNm,Vary)
      | .cSeq(_,L,R) do { scanRecVaryExp(L,Nm,Ix,PNm,Vary); scanRecVaryExp(R,Nm,Ix,PNm,Vary) }
      | .cCnj(_,L,R) do { scanRecVaryExp(L,Nm,Ix,PNm,Vary); scanRecVaryExp(R,Nm,Ix,PNm,Vary) }
      | .cDsj(_,L,R) do { scanRecVaryExp(L,Nm,Ix,PNm,Vary); scanRecVaryExp(R,Nm,Ix,PNm,Vary) }
      | .cNeg(_,R) do scanRecVaryExp(R,Nm,Ix,PNm,Vary)
      | .cCnd(_,G,L,R) do { scanRecVaryExp(G,Nm,Ix,PNm,Vary); scanRecVaryExp(L,Nm,Ix,PNm,Vary); scanRecVaryExp(R,Nm,Ix,PNm,Vary) }
      | .cLtt(_,_,B,Inn) do { scanRecVaryExp(B,Nm,Ix,PNm,Vary); scanRecVaryExp(Inn,Nm,Ix,PNm,Vary) }
      | .cCase(_,G,Cs,D,_) do {
        scanRecVaryExp(G,Nm,Ix,PNm,Vary);
        for (_,_,R) in Cs do scanRecVaryExp(R,Nm,Ix,PNm,Vary);
        scanRecVaryExp(D,Nm,Ix,PNm,Vary)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        scanRecVaryExp(G,Nm,Ix,PNm,Vary);
        for (_,_,R) in Cs do scanRecVaryExp(R,Nm,Ix,PNm,Vary);
        scanRecVaryExp(D,Nm,Ix,PNm,Vary)
      }
      | .cTry(_,B,_,_,H,_) do { scanRecVaryExp(B,Nm,Ix,PNm,Vary); scanRecVaryExp(H,Nm,Ix,PNm,Vary) }
      | .cValof(_,A,_) do scanRecVaryAct(A,Nm,Ix,PNm,Vary)
      | _ do {}
    };
    valis ()
  }

  scanRecVaryAct:(aAction,string,integer,string,ref boolean) => ().
  scanRecVaryAct(A,Nm,Ix,PNm,Vary) => valof{
    if Vary! then valis ();
    case A in {
      | .aSeq(_,L,R) do { scanRecVaryAct(L,Nm,Ix,PNm,Vary); scanRecVaryAct(R,Nm,Ix,PNm,Vary) }
      | .aLbld(_,_,Inn) do scanRecVaryAct(Inn,Nm,Ix,PNm,Vary)
      | .aValis(_,E) do scanRecVaryExp(E,Nm,Ix,PNm,Vary)
      | .aDo(_,E) do scanRecVaryExp(E,Nm,Ix,PNm,Vary)
      | .aDefn(_,_,E) do scanRecVaryExp(E,Nm,Ix,PNm,Vary)
      | .aMatch(_,_,E) do scanRecVaryExp(E,Nm,Ix,PNm,Vary)
      | .aAsgn(_,L,R) do { scanRecVaryExp(L,Nm,Ix,PNm,Vary); scanRecVaryExp(R,Nm,Ix,PNm,Vary) }
      | .aCase(_,G,Cs,D) do {
        scanRecVaryExp(G,Nm,Ix,PNm,Vary);
        for (_,_,R) in Cs do scanRecVaryAct(R,Nm,Ix,PNm,Vary);
        scanRecVaryAct(D,Nm,Ix,PNm,Vary)
      }
      | .aIxCase(_,G,Cs,D) do {
        scanRecVaryExp(G,Nm,Ix,PNm,Vary);
        for (_,_,R) in Cs do scanRecVaryAct(R,Nm,Ix,PNm,Vary);
        scanRecVaryAct(D,Nm,Ix,PNm,Vary)
      }
      | .aIftte(_,G,T,E) do { scanRecVaryExp(G,Nm,Ix,PNm,Vary); scanRecVaryAct(T,Nm,Ix,PNm,Vary); scanRecVaryAct(E,Nm,Ix,PNm,Vary) }
      | .aWhile(_,G,B) do { scanRecVaryExp(G,Nm,Ix,PNm,Vary); scanRecVaryAct(B,Nm,Ix,PNm,Vary) }
      | .aTry(_,B,_,_,H) do { scanRecVaryAct(B,Nm,Ix,PNm,Vary); scanRecVaryAct(H,Nm,Ix,PNm,Vary) }
      | .aLtt(_,_,B,Inn) do { scanRecVaryExp(B,Nm,Ix,PNm,Vary); scanRecVaryAct(Inn,Nm,Ix,PNm,Vary) }
      | .aVarNme(_,_,_,Inn) do scanRecVaryAct(Inn,Nm,Ix,PNm,Vary)
      | _ do {}
    };
    valis ()
  }

  defNameOf:(cDefn) => string.
  defNameOf(.fnDef(_,Nm,_,_,_)) => Nm.
  defNameOf(.prDef(_,Nm,_,_,_)) => Nm.
  defNameOf(_) default => "".

  classifyArg:(cExp,cV,integer,cDefn,map[string,cExp]) => specKind.
  classifyArg(A,Param,Ix,Def,Shapes) => valof{
    R = resolveArg(A,Shapes,4);
    isDirect = case A in { | .cTerm(_,_,_,_) => .true | _ default => .false };
    if isSpecableGround(R) then
      valis .groundVal(R)
    else if .cClos(_,Lb,Ar,Fr,ClTp) .= R && isSimpleArg(Fr) then
      valis .closVal(Lb,Ar,typeOf(Fr),ClTp)
    else if .cTerm(_,Op,CIx,Els) .= R && size(Els) >= 1 && size(Els) =< maxTermArity &&
        ((isDirect && allPureArgs(Els)) || allSimpleArgs(Els)) &&
        isDestructuredVar(Param,Def) then
      valis .termShape(Op,CIx,Els//classifyField,Els//typeOf)
    else if isScalarConst(R) && isControlVar(Param,Def) && ~isRecVarying(defNameOf(Def),Ix,Def) then
      valis .constVal(R)
    else
      valis .keep
  }

  classifyArgs:(cons[cExp],cons[cV],integer,cDefn,map[string,cExp]) => cons[specKind].
  classifyArgs([],[],_,_,_) => [].
  classifyArgs([A,..As],[P,..Ps],Ix,Def,Shapes) =>
    [classifyArg(A,P,Ix,Def,Shapes),..classifyArgs(As,Ps,Ix+1,Def,Shapes)].

  hasSpec:(cons[specKind]) => boolean.
  hasSpec([]) => .false.
  hasSpec([.keep,..Ks]) => hasSpec(Ks).
  hasSpec([_,.._]) default => .true.

  freshSpecName:(string,string,set[string],ref integer) => string.
  freshSpecName(PNm,FnNm,InScope,Counter) => valof{
    Loop = ref .true;
    Res = ref "";
    while Loop! do {
      Counter := Counter! + 1;
      Cand = PNm++"@$sp"++disp(Counter!)++"_"++FnNm;
      if ~(Cand .<. InScope) then {
        Res := Cand;
        Loop := .false;
      }
    };
    valis Res!
  }

  -- Drop unused parameters by index from Params and compute matching DeadIxs.
  findDeadParams:(cons[cV],(cV)=>boolean,integer) => (cons[cV],cons[integer]).
  findDeadParams([],_,_) => ([],[]).
  findDeadParams([P,..Ps],IsUsed,Ix) => valof{
    (Keep,Dead) = findDeadParams(Ps,IsUsed,Ix+1);
    if IsUsed(P) then
      valis ([P,..Keep],Dead)
    else
      valis (Keep,[Ix,..Dead])
  }

  dropDeadArgs:(cons[cExp],cons[integer],integer) => (cons[cExp],cons[cExp]).
  dropDeadArgs([],_,_) => ([],[]).
  dropDeadArgs([A,..As],Dead,Ix) => valof{
    (Keep,Dropped) = dropDeadArgs(As,Dead,Ix+1);
    if Ix .<. Dead then
      valis (Keep, (isPureArg(A) ?? Dropped || [A,..Dropped]))
    else
      valis ([A,..Keep],Dropped)
  }

  allDeadPure:(cons[cExp],cons[integer],integer) => boolean.
  allDeadPure([],_,_) => .true.
  allDeadPure([A,..As],Dead,Ix) =>
    (~(Ix .<. Dead) || isPureArg(A)) && allDeadPure(As,Dead,Ix+1).

  -- Preserve left-to-right evaluation order when any dropped dead argument is impure.
  orderPreservingArgs:(option[locn],cons[cExp],cons[integer],integer) => (cons[cExp],cons[(cV,cExp)]).
  orderPreservingArgs(_,[],_,_) => ([],[]).
  orderPreservingArgs(Lc,[A,..As],Dead,Ix) => valof{
    (RestLive,RestBinds) = orderPreservingArgs(Lc,As,Dead,Ix+1);
    if Ix .<. Dead then {
      if isPureArg(A) then
        valis (RestLive,RestBinds)
      else {
        DV = genVar("sp_drop",typeOf(A));
        valis (RestLive,[(DV,A),..RestBinds])
      }
    } else if isSimpleArg(A) then
      valis ([A,..RestLive],RestBinds)
    else {
      LV = genVar("sp_arg",typeOf(A));
      valis ([.cVar(Lc,LV),..RestLive],[(LV,A),..RestBinds])
    }
  }

  emitSpecCallExp:(option[locn],string,cons[cExp],cons[integer],ltipe) => cExp.
  emitSpecCallExp(Lc,Nm,RawArgs,Dead,Tp) => valof{
    if allDeadPure(RawArgs,Dead,0) then {
      (LiveArgs,_) = dropDeadArgs(RawArgs,Dead,0);
      valis .cCall(Lc,Nm,LiveArgs,Tp)
    } else {
      (LiveArgs,Binds) = orderPreservingArgs(Lc,RawArgs,Dead,0);
      valis wrapLetsExp(Lc,Binds,.cCall(Lc,Nm,LiveArgs,Tp))
    }
  }

  emitSpecCallAct:(option[locn],string,cons[cExp],cons[integer],ltipe) => aAction.
  emitSpecCallAct(Lc,Nm,RawArgs,Dead,Tp) => valof{
    if allDeadPure(RawArgs,Dead,0) then {
      (LiveArgs,_) = dropDeadArgs(RawArgs,Dead,0);
      valis .aDo(Lc,.cCall(Lc,Nm,LiveArgs,Tp))
    } else {
      (LiveArgs,Binds) = orderPreservingArgs(Lc,RawArgs,Dead,0);
      valis wrapLetsAct(Lc,Binds,.aDo(Lc,.cCall(Lc,Nm,LiveArgs,Tp)))
    }
  }

  wrapLetsExp:(option[locn],cons[(cV,cExp)],cExp) => cExp.
  wrapLetsExp(_,[],E) => E.
  wrapLetsExp(Lc,[(V,B),..Rest],E) => .cLtt(Lc,V,B,wrapLetsExp(Lc,Rest,E)).

  wrapLetsAct:(option[locn],cons[(cV,cExp)],aAction) => aAction.
  wrapLetsAct(_,[],A) => A.
  wrapLetsAct(Lc,[(V,B),..Rest],A) => .aLtt(Lc,V,B,wrapLetsAct(Lc,Rest,A)).

  trySpecializeExp:(option[locn],string,cons[cExp],ltipe,map[string,cExp],string,map[string,cDefn],set[string],
      ref map[string,specEntry],ref cons[cDefn],ref integer) => cExp.
  trySpecializeExp(Lc,FnNm,Args,Tp,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter) => valof{
    if Def ?= DefMap[FnNm] && .fnDef(FLc,_,FTp,Params,Body) .= Def &&
        .fnTipe(_,RetTp) .= FTp &&
        size(Args) == size(Params) && size(Params) >= 1 &&
        size(Def) =< maxDefSize then {
      Kinds = classifyArgs(Args,Params,0,Def,Shapes);
      if hasSpec(Kinds) then {
        Key = FnNm++"|"++interleave(Kinds//specTag,",")*;
        RawArgs = buildCallArgs(Args,Kinds,Shapes);
        if Entry ?= (SpecMap!)[Key] then {
          valis emitSpecCallExp(Lc,Entry.name,RawArgs,Entry.deadIxs,Tp)
        } else if Counter! < maxSpecs then {
          BoundNames = foldLeft((.cV(Nm,_),S)=>S\+Nm,([]:set[string]),Params);
          if freeVarsOk(Body,BoundNames,InScope) then {
            SpecNm = freshSpecName(PNm,FnNm,InScope,Counter);
            Clone0 = uniqify(.fnDef(FLc,FnNm,FTp,Params,Body));
            if .fnDef(_,_,_,CParams,CBody) .= Clone0 then {
              (NewParams,RwMap) = buildCloneParams(CParams,Kinds,FLc);
              SubstBody = freshenE(CBody,RwMap);
              (LiveParams,DeadIxs) = findDeadParams(NewParams,((P)=>varUsed(SubstBody,P)),0);
              SpecMap := (SpecMap!)[Key->specEntry{name=SpecNm. deadIxs=DeadIxs}];
              RecBody = rewriteSelfCalls(SubstBody,FnNm,SpecNm,Kinds,DeadIxs);
              NewFTp = .fnTipe(LiveParams//typeOf,RetTp);
              NewDef = .fnDef(FLc,SpecNm,NewFTp,LiveParams,RecBody);
              NewDefs := [NewDef,..NewDefs!];
              valis emitSpecCallExp(Lc,SpecNm,RawArgs,DeadIxs,Tp)
            }
          }
        }
      }
    };
    valis .cCall(Lc,FnNm,Args,Tp)
  }

  trySpecializeProc:(option[locn],string,cons[cExp],ltipe,map[string,cExp],string,map[string,cDefn],set[string],
      ref map[string,specEntry],ref cons[cDefn],ref integer) => aAction.
  trySpecializeProc(Lc,PrNm,Args,Tp,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter) => valof{
    if Def ?= DefMap[PrNm] && .prDef(PLc,_,PTp,Params,Act) .= Def &&
        size(Args) == size(Params) && size(Params) >= 1 &&
        size(Def) =< maxDefSize then {
      Kinds = classifyArgs(Args,Params,0,Def,Shapes);
      if hasSpec(Kinds) then {
        Key = "P:"++PrNm++"|"++interleave(Kinds//specTag,",")*;
        RawArgs = buildCallArgs(Args,Kinds,Shapes);
        if Entry ?= (SpecMap!)[Key] then {
          valis emitSpecCallAct(Lc,Entry.name,RawArgs,Entry.deadIxs,Tp)
        } else if Counter! < maxSpecs then {
          BoundNames = foldLeft((.cV(Nm,_),S)=>S\+Nm,([]:set[string]),Params);
          if freeVarsOkAct(Act,BoundNames,InScope) then {
            SpecNm = freshSpecName(PNm,PrNm,InScope,Counter);
            Clone0 = uniqify(.prDef(PLc,PrNm,PTp,Params,Act));
            if .prDef(_,_,_,CParams,CAct) .= Clone0 then {
              (NewParams,RwMap) = buildCloneParams(CParams,Kinds,PLc);
              SubstAct = freshenA(CAct,RwMap);
              (LiveParams,DeadIxs) = findDeadParams(NewParams,((P)=>varUsed(SubstAct,P)),0);
              SpecMap := (SpecMap!)[Key->specEntry{name=SpecNm. deadIxs=DeadIxs}];
              RecAct = rewriteSelfCallsAct(SubstAct,PrNm,SpecNm,Kinds,DeadIxs);
              NewPTp = .prTipe(LiveParams//typeOf);
              NewDef = .prDef(PLc,SpecNm,NewPTp,LiveParams,RecAct);
              NewDefs := [NewDef,..NewDefs!];
              valis emitSpecCallAct(Lc,SpecNm,RawArgs,DeadIxs,Tp)
            }
          }
        }
      }
    };
    valis .aDo(Lc,trySpecializeExp(Lc,PrNm,Args,Tp,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
  }

  buildCallArgs:(cons[cExp],cons[specKind],map[string,cExp]) => cons[cExp].
  buildCallArgs([],[],_) => [].
  buildCallArgs([A,..As],[K,..Ks],Shapes) => case K in {
    | .keep => [A,..buildCallArgs(As,Ks,Shapes)]
    | .groundVal(_) => buildCallArgs(As,Ks,Shapes)
    | .constVal(_) => buildCallArgs(As,Ks,Shapes)
    | .closVal(_,_,_,_) => case resolveArg(A,Shapes,4) in {
      | .cClos(_,_,_,Fr,_) => [Fr,..buildCallArgs(As,Ks,Shapes)]
      | _ default => [A,..buildCallArgs(As,Ks,Shapes)]
    }
    | .termShape(_,_,FKs,_) => case resolveArg(A,Shapes,4) in {
      | .cTerm(_,_,_,Els) => buildFieldCallArgs(Els,FKs) ++ buildCallArgs(As,Ks,Shapes)
      | _ default => [A,..buildCallArgs(As,Ks,Shapes)]
    }
  }

  buildFieldCallArgs:(cons[cExp],cons[specKind]) => cons[cExp].
  buildFieldCallArgs([],[]) => [].
  buildFieldCallArgs([E,..Es],[K,..Ks]) => case K in {
    | .keep => [E,..buildFieldCallArgs(Es,Ks)]
    | .groundVal(_) => buildFieldCallArgs(Es,Ks)
    | .constVal(_) => buildFieldCallArgs(Es,Ks)
    | .closVal(_,_,_,_) => case E in {
      | .cClos(_,_,_,Fr,_) => [Fr,..buildFieldCallArgs(Es,Ks)]
      | _ default => [E,..buildFieldCallArgs(Es,Ks)]
    }
    | _ default => [E,..buildFieldCallArgs(Es,Ks)]
  }

  buildCloneParams:(cons[cV],cons[specKind],option[locn]) => (cons[cV],map[termLbl,cExp]).
  buildCloneParams([],[],_) => ([],([]:map[termLbl,cExp])).
  buildCloneParams([P,..Ps],[K,..Ks],Lc) => valof{
    (RPs,RMp) = buildCloneParams(Ps,Ks,Lc);
    case K in {
      | .keep do valis ([P,..RPs],RMp)
      | .groundVal(G) do valis (RPs,RMp[lName(P)->G])
      | .constVal(C) do valis (RPs,RMp[lName(P)->C])
      | .closVal(Lb,Ar,FrTp,ClTp) do {
        FrV = genVar(vName(P)++"_fr",FrTp);
        valis ([FrV,..RPs],RMp[lName(P)->.cClos(Lc,Lb,Ar,.cVar(Lc,FrV),ClTp)])
      }
      | .termShape(Op,Ix,FKs,FTps) do {
        (FPs,FExps) = buildFieldClone(vName(P),FKs,FTps,0,Lc);
        valis (FPs++RPs,RMp[lName(P)->.cTerm(Lc,Op,Ix,FExps)])
      }
    }
  }

  buildFieldClone:(string,cons[specKind],cons[ltipe],integer,option[locn]) => (cons[cV],cons[cExp]).
  buildFieldClone(_,[],_, _,_) => ([],[]).
  buildFieldClone(Base,[K,..Ks],[T,..Ts],I,Lc) => valof{
    (RPs,REs) = buildFieldClone(Base,Ks,Ts,I+1,Lc);
    case K in {
      | .keep do {
        FV = genVar(Base++"_f"++disp(I),T);
        valis ([FV,..RPs],[.cVar(Lc,FV),..REs])
      }
      | .groundVal(G) do valis (RPs,[G,..REs])
      | .constVal(C) do valis (RPs,[C,..REs])
      | .closVal(Lb,Ar,FrTp,ClTp) do {
        FV = genVar(Base++"_cf"++disp(I),FrTp);
        valis ([FV,..RPs],[.cClos(Lc,Lb,Ar,.cVar(Lc,FV),ClTp),..REs])
      }
      | _ default do {
        FV = genVar(Base++"_f"++disp(I),T);
        valis ([FV,..RPs],[.cVar(Lc,FV),..REs])
      }
    }
  }

  -- Rewrite self-recursive calls matching the specialized arguments and dead-param mask.
  rewriteSelfCalls:(cExp,string,string,cons[specKind],cons[integer]) => cExp.
  rewriteSelfCalls(E,FnNm,SpecNm,Kinds,Dead) => case E in {
    | .cCall(Lc,Nm,Args,Tp) where Nm == FnNm && size(Args) == size(Kinds) && matchesKinds(Args,Kinds) => valof{
      Raw = extractRecArgs(Args,Kinds);
      valis emitSpecCallExp(Lc,SpecNm,Raw,Dead,Tp)
    }
    | .cCall(Lc,Nm,Args,Tp) => .cCall(Lc,Nm,Args//((A)=>rewriteSelfCalls(A,FnNm,SpecNm,Kinds,Dead)),Tp)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>rewriteSelfCalls(A,FnNm,SpecNm,Kinds,Dead)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead),Ix,rewriteSelfCalls(V,FnNm,SpecNm,Kinds,Dead))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,rewriteSelfCalls(Fr,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,rewriteSelfCalls(X,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,rewriteSelfCalls(X,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,rewriteSelfCalls(Op,FnNm,SpecNm,Kinds,Dead),Args//((A)=>rewriteSelfCalls(A,FnNm,SpecNm,Kinds,Dead)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>rewriteSelfCalls(A,FnNm,SpecNm,Kinds,Dead)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>rewriteSelfCalls(A,FnNm,SpecNm,Kinds,Dead)),Tp,rewriteSelfCalls(Tk,FnNm,SpecNm,Kinds,Dead))
    | .cSeq(Lc,L,R) => .cSeq(Lc,rewriteSelfCalls(L,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead))
    | .cCnj(Lc,L,R) => .cCnj(Lc,rewriteSelfCalls(L,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead))
    | .cDsj(Lc,L,R) => .cDsj(Lc,rewriteSelfCalls(L,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead))
    | .cNeg(Lc,R) => .cNeg(Lc,rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(L,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,rewriteSelfCalls(B,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(Inn,FnNm,SpecNm,Kinds,Dead))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),
        Cs//((CL,P,R))=>(CL,P,rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead)),
        rewriteSelfCalls(D,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),
        Cs//((CL,P,R))=>(CL,P,rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead)),
        rewriteSelfCalls(D,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,rewriteSelfCalls(X,FnNm,SpecNm,Kinds,Dead))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => .cTry(Lc,rewriteSelfCalls(B,FnNm,SpecNm,Kinds,Dead),Tk,Ev,rewriteSelfCalls(H,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,rewriteSelfCalls(Tk,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(X,FnNm,SpecNm,Kinds,Dead),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,rewriteSelfCallsAct(A,FnNm,SpecNm,Kinds,Dead),Tp)
    | _ default => E
  }

  rewriteSelfCallsAct:(aAction,string,string,cons[specKind],cons[integer]) => aAction.
  rewriteSelfCallsAct(A,FnNm,SpecNm,Kinds,Dead) => case A in {
    | .aSeq(Lc,L,R) => .aSeq(Lc,rewriteSelfCallsAct(L,FnNm,SpecNm,Kinds,Dead),rewriteSelfCallsAct(R,FnNm,SpecNm,Kinds,Dead))
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,rewriteSelfCallsAct(Inn,FnNm,SpecNm,Kinds,Dead))
    | .aValis(Lc,E) => .aValis(Lc,rewriteSelfCalls(E,FnNm,SpecNm,Kinds,Dead))
    | .aDo(Lc,.cCall(CLc,Nm,Args,Tp)) where Nm == FnNm && size(Args) == size(Kinds) && matchesKinds(Args,Kinds) => valof{
      Raw = extractRecArgs(Args,Kinds);
      valis emitSpecCallAct(CLc,SpecNm,Raw,Dead,Tp)
    }
    | .aDo(Lc,E) => .aDo(Lc,rewriteSelfCalls(E,FnNm,SpecNm,Kinds,Dead))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead),Ix,rewriteSelfCalls(V,FnNm,SpecNm,Kinds,Dead))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,rewriteSelfCalls(E,FnNm,SpecNm,Kinds,Dead))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,rewriteSelfCalls(E,FnNm,SpecNm,Kinds,Dead))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,rewriteSelfCalls(L,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(R,FnNm,SpecNm,Kinds,Dead))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),
        Cs//((CL,P,R))=>(CL,P,rewriteSelfCallsAct(R,FnNm,SpecNm,Kinds,Dead)),
        rewriteSelfCallsAct(D,FnNm,SpecNm,Kinds,Dead))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),
        Cs//((CL,P,R))=>(CL,P,rewriteSelfCallsAct(R,FnNm,SpecNm,Kinds,Dead)),
        rewriteSelfCallsAct(D,FnNm,SpecNm,Kinds,Dead))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),rewriteSelfCallsAct(T,FnNm,SpecNm,Kinds,Dead),rewriteSelfCallsAct(E,FnNm,SpecNm,Kinds,Dead))
    | .aWhile(Lc,G,B) => .aWhile(Lc,rewriteSelfCalls(G,FnNm,SpecNm,Kinds,Dead),rewriteSelfCallsAct(B,FnNm,SpecNm,Kinds,Dead))
    | .aTry(Lc,B,Tk,Ev,H) => .aTry(Lc,rewriteSelfCallsAct(B,FnNm,SpecNm,Kinds,Dead),Tk,Ev,rewriteSelfCallsAct(H,FnNm,SpecNm,Kinds,Dead))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,rewriteSelfCalls(Tk,FnNm,SpecNm,Kinds,Dead),rewriteSelfCalls(E,FnNm,SpecNm,Kinds,Dead))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,rewriteSelfCalls(B,FnNm,SpecNm,Kinds,Dead),rewriteSelfCallsAct(Inn,FnNm,SpecNm,Kinds,Dead))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,rewriteSelfCalls(V,FnNm,SpecNm,Kinds,Dead),rewriteSelfCallsAct(Inn,FnNm,SpecNm,Kinds,Dead))
    | _ default => A
  }

  matchesKinds:(cons[cExp],cons[specKind]) => boolean.
  matchesKinds([],[]) => .true.
  matchesKinds([A,..As],[K,..Ks]) => matchesOneKind(A,K) && matchesKinds(As,Ks).
  matchesKinds(_,_) default => .false.

  matchesOneKind:(cExp,specKind) => boolean.
  matchesOneKind(A,K) => case K in {
    | .keep => .true
    | .groundVal(G) => sameSpecVal(A,G)
    | .constVal(C) => sameSpecVal(A,C)
    | .closVal(Lb,Ar,FrTp,ClTp) =>
      .cClos(_,Lb2,Ar2,Fr2,ClTp2) .= A &&
      Lb == Lb2 && Ar == Ar2 && typeOf(Fr2) == FrTp && ClTp == ClTp2
    | .termShape(Op,Ix,FKs,FTps) =>
      .cTerm(_,Op2,Ix2,Els) .= A &&
      Op == Op2 && Ix == Ix2 &&
      size(Els) == size(FKs) &&
      typesMatch(Els,FTps) &&
      matchesKinds(Els,FKs)
  }

  typesMatch:(cons[cExp],cons[ltipe]) => boolean.
  typesMatch([],[]) => .true.
  typesMatch([E,..Es],[T,..Ts]) => typeOf(E) == T && typesMatch(Es,Ts).
  typesMatch(_,_) default => .false.

  extractRecArgs:(cons[cExp],cons[specKind]) => cons[cExp].
  extractRecArgs([],[]) => [].
  extractRecArgs([A,..As],[K,..Ks]) => case K in {
    | .keep => [A,..extractRecArgs(As,Ks)]
    | .groundVal(_) => extractRecArgs(As,Ks)
    | .constVal(_) => extractRecArgs(As,Ks)
    | .closVal(_,_,_,_) => case A in {
      | .cClos(_,_,_,Fr,_) => [Fr,..extractRecArgs(As,Ks)]
      | _ default => [A,..extractRecArgs(As,Ks)]
    }
    | .termShape(_,_,FKs,_) => case A in {
      | .cTerm(_,_,_,Els) => buildFieldCallArgs(Els,FKs) ++ extractRecArgs(As,Ks)
      | _ default => [A,..extractRecArgs(As,Ks)]
    }
  }

  specExp:(cExp,map[string,cExp],string,map[string,cDefn],set[string],ref map[string,specEntry],ref cons[cDefn],ref integer) => cExp.
  specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter) => case E in {
    | .cCall(Lc,Nm,Args,Tp) => valof{
      SArgs = Args//((A)=>specExp(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter));
      valis trySpecializeExp(Lc,Nm,SArgs,Tp,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)
    }
    | .cTerm(Lc,Op,Ix,Args) =>
      .cTerm(Lc,Op,Ix,Args//((A)=>specExp(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)))
    | .cNth(Lc,R,Ix,Tp) =>
      .cNth(Lc,specExp(R,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) =>
      .cSetNth(Lc,specExp(R,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Ix,
        specExp(V,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .cClos(Lc,Lb,Ar,Fr,Tp) =>
      .cClos(Lc,Lb,Ar,specExp(Fr,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,specExp(X,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,specExp(X,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | .cOCall(Lc,Op,Args,Tp) =>
      .cOCall(Lc,specExp(Op,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        Args//((A)=>specExp(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),Tp)
    | .cECall(Lc,Op,Args,Tp) =>
      .cECall(Lc,Op,Args//((A)=>specExp(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) =>
      .cXECall(Lc,Op,Args//((A)=>specExp(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),Tp,
        specExp(Tk,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .cSeq(Lc,L,R) => valof{
      NL = specExp(L,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .cSeq(Lc,NL,specExp(R,dropShapeMutExp(Shapes,L),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .cCnj(Lc,L,R) => valof{
      NL = specExp(L,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .cCnj(Lc,NL,specExp(R,dropShapeCond(dropShapeMutExp(Shapes,L),L),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .cDsj(Lc,L,R) => valof{
      NL = specExp(L,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .cDsj(Lc,NL,specExp(R,dropShapeMutExp(Shapes,L),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .cNeg(Lc,R) => .cNeg(Lc,specExp(R,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .cCnd(Lc,G,L,R) => valof{
      NG = specExp(G,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      S1 = dropShapeMutExp(Shapes,G);
      valis .cCnd(Lc,NG,
        specExp(L,dropShapeCond(S1,G),PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specExp(R,S1,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .cLtt(Lc,V,B,Inn) => valof{
      NB = specExp(B,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .cLtt(Lc,V,NB,specExp(Inn,recordShape(vName(V),NB,dropShapeMutExp(Shapes,B)),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,specExp(G,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        Cs//((CL,P,R))=>(CL,P,specExp(R,dropShapeBound(Shapes,P),PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),
        specExp(D,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,specExp(G,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        Cs//((CL,P,R))=>(CL,P,specExp(R,dropShapeBound(Shapes,P),PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),
        specExp(D,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,specExp(X,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => valof{
      SB = dropShapeBound(Shapes,Tk);
      SH = dropShapeBound(SB,Ev);
      valis .cTry(Lc,specExp(B,SB,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tk,Ev,
        specExp(H,SH,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    }
    | .cThrw(Lc,Tk,X,Tp) =>
      .cThrw(Lc,specExp(Tk,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specExp(X,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | .cValof(Lc,A,Tp) =>
      .cValof(Lc,specAct(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tp)
    | _ default => E
  }

  specAct:(aAction,map[string,cExp],string,map[string,cDefn],set[string],ref map[string,specEntry],ref cons[cDefn],ref integer) => aAction.
  specAct(A,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter) => case A in {
    | .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,VTp)),E),R) => valof{
      NE = specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,VTp)),NE),
        specAct(R,recordShape(Nm,NE,dropShapeMutExp(Shapes,E)),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aSeq(Lc,.aDefn(DLc,P,E),R) => valof{
      NE = specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .aSeq(Lc,.aDefn(DLc,P,NE),
        specAct(R,dropShapeBound(dropShapeMutExp(Shapes,E),P),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aSeq(Lc,.aMatch(MLc,P,E),R) => valof{
      NE = specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .aSeq(Lc,.aMatch(MLc,P,NE),
        specAct(R,dropShapeBound(dropShapeMutExp(Shapes,E),P),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aSeq(Lc,L,R) => valof{
      NL = specAct(L,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .aSeq(Lc,NL,specAct(R,dropShapeMutAct(Shapes,L),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aLbld(Lc,Lb,Inn) =>
      .aLbld(Lc,Lb,specAct(Inn,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aValis(Lc,E) => .aValis(Lc,specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aDo(_,.cCall(CLc,Nm,Args,Tp)) => valof{
      SArgs = Args//((X)=>specExp(X,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter));
      valis trySpecializeProc(CLc,Nm,SArgs,Tp,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter)
    }
    | .aDo(Lc,E) => .aDo(Lc,specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aSetNth(Lc,R,Ix,V) =>
      .aSetNth(Lc,specExp(R,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Ix,
        specExp(V,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aAsgn(Lc,L,R) =>
      .aAsgn(Lc,specExp(L,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specExp(R,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,specExp(G,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        Cs//((CL,P,R))=>(CL,P,specAct(R,dropShapeBound(Shapes,P),PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),
        specAct(D,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,specExp(G,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        Cs//((CL,P,R))=>(CL,P,specAct(R,dropShapeBound(Shapes,P),PNm,DefMap,InScope,SpecMap,NewDefs,Counter)),
        specAct(D,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aIftte(Lc,G,T,E) => valof{
      NG = specExp(G,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      S1 = dropShapeMutExp(Shapes,G);
      valis .aIftte(Lc,NG,
        specAct(T,dropShapeCond(S1,G),PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specAct(E,S1,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aWhile(Lc,G,B) => valof{
      S0 = dropShapeMutAct(dropShapeMutExp(Shapes,G),B);
      S1 = dropShapeCond(S0,G);
      valis .aWhile(Lc,specExp(G,S0,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specAct(B,S1,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aTry(Lc,B,Tk,Ev,H) => valof{
      SB = dropShapeBound(Shapes,Tk);
      SH = dropShapeBound(SB,Ev);
      valis .aTry(Lc,specAct(B,SB,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),Tk,Ev,
        specAct(H,SH,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aThrw(Lc,Tk,E) =>
      .aThrw(Lc,specExp(Tk,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specExp(E,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | .aLtt(Lc,V,B,Inn) => valof{
      NB = specExp(B,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter);
      valis .aLtt(Lc,V,NB,specAct(Inn,recordShape(vName(V),NB,dropShapeMutExp(Shapes,B)),PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    }
    | .aVarNme(Lc,N,V,Inn) =>
      .aVarNme(Lc,N,specExp(V,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter),
        specAct(Inn,Shapes,PNm,DefMap,InScope,SpecMap,NewDefs,Counter))
    | _ default => A
  }
}
