star.compiler.unbox{
  import star.

  import star.compiler.data.
  import star.compiler.location.
  import star.compiler.ltipe.
  import star.compiler.misc.
  import star.compiler.term.
  import star.compiler.types.

  -- Tuple worker/wrapper unboxing for functions whose small tuple parameter
  -- is only accessed via .cNth and passed as a constructed tuple at call sites.
  maxDefSize:integer.
  maxDefSize = 160.
  maxTplArity:integer.
  maxTplArity = 4.

  public unboxTupleDefs:(cons[cDefn]) => cons[cDefn].
  unboxTupleDefs(Defs) => valof{
    Candidates = ref ([]:map[string,(integer,integer,cons[ltipe],string)]);
    Workers = ref ([]:cons[cDefn]);
    Updated = (Defs//((D)=>trySplitDef(D,Defs,Candidates,Workers)));
    if isEmpty(Workers!) then
      valis Defs
    else
      valis (Updated//((D)=>rewriteCallsDef(D,Candidates!))) ++ reverse(Workers!)
  }

  -- Check if Param is only ever used as target of .cNth(Param, K, ElTp) with 0 <= K < Ar.
  checkParamUses:(cExp,string,ref boolean,ref map[integer,ltipe]) => ().
  checkParamUses(E,Nm,Ok,Fields) => valof{
    if ~Ok! then valis ();
    case E in {
      | .cNth(_,.cVar(_,.cV(VNm,_)),Ix,ElTp) where VNm == Nm do {
        if Ix < 0 || Ix >= maxTplArity then
          Ok := .false
        else if Old ?= (Fields!)[Ix] then {
          if Old ~= ElTp then Ok := .false
        } else
          Fields := (Fields!)[Ix->ElTp];
      }
      | .cVar(_,.cV(VNm,_)) where VNm == Nm do Ok := .false
      | .cTerm(_,_,_,Args) do for A in Args do checkParamUses(A,Nm,Ok,Fields)
      | .cNth(_,R,_,_) do checkParamUses(R,Nm,Ok,Fields)
      | .cSetNth(_,R,_,V) do { checkParamUses(R,Nm,Ok,Fields); checkParamUses(V,Nm,Ok,Fields) }
      | .cClos(_,_,_,Fr,_) do checkParamUses(Fr,Nm,Ok,Fields)
      | .cCel(_,X,_) do checkParamUses(X,Nm,Ok,Fields)
      | .cGet(_,X,_) do checkParamUses(X,Nm,Ok,Fields)
      | .cSvDrf(_,X,_) do checkParamUses(X,Nm,Ok,Fields)
      | .cSvSet(_,L,R) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cResum(_,L,R,_) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cSusp(_,L,R,_) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cVarNme(_,_,V,X) do { checkParamUses(V,Nm,Ok,Fields); checkParamUses(X,Nm,Ok,Fields) }
      | .cCall(_,_,Args,_) do for A in Args do checkParamUses(A,Nm,Ok,Fields)
      | .cOCall(_,Op,Args,_) do { checkParamUses(Op,Nm,Ok,Fields); for A in Args do checkParamUses(A,Nm,Ok,Fields) }
      | .cECall(_,_,Args,_) do for A in Args do checkParamUses(A,Nm,Ok,Fields)
      | .cXECall(_,_,Args,_,Tk) do { for A in Args do checkParamUses(A,Nm,Ok,Fields); checkParamUses(Tk,Nm,Ok,Fields) }
      | .cSeq(_,L,R) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cCnj(_,L,R) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cDsj(_,L,R) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cNeg(_,R) do checkParamUses(R,Nm,Ok,Fields)
      | .cCnd(_,G,L,R) do { checkParamUses(G,Nm,Ok,Fields); checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .cLtt(_,V,B,Inn) do { checkParamUses(B,Nm,Ok,Fields); if vName(V) ~= Nm then checkParamUses(Inn,Nm,Ok,Fields) }
      | .cCase(_,G,Cs,D,_) do {
        checkParamUses(G,Nm,Ok,Fields);
        for (_,P,R) in Cs do { if ~isBound(P,Nm) then checkParamUses(R,Nm,Ok,Fields) };
        checkParamUses(D,Nm,Ok,Fields)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        checkParamUses(G,Nm,Ok,Fields);
        for (_,P,R) in Cs do { if ~isBound(P,Nm) then checkParamUses(R,Nm,Ok,Fields) };
        checkParamUses(D,Nm,Ok,Fields)
      }
      | .cMatch(_,P,X) do checkParamUses(X,Nm,Ok,Fields)
      | .cTry(_,B,Tk,Ev,H,_) do {
        if ~isBound(Tk,Nm) then checkParamUses(B,Nm,Ok,Fields);
        if ~isBound(Tk,Nm) && ~isBound(Ev,Nm) then checkParamUses(H,Nm,Ok,Fields)
      }
      | .cThrw(_,Tk,X,_) do { checkParamUses(Tk,Nm,Ok,Fields); checkParamUses(X,Nm,Ok,Fields) }
      | .cValof(_,A,_) do checkParamUsesAct(A,Nm,Ok,Fields)
      | _ do {}
    };
    valis ()
  }

  checkParamUsesAct:(aAction,string,ref boolean,ref map[integer,ltipe]) => ().
  checkParamUsesAct(A,Nm,Ok,Fields) => valof{
    if ~Ok! then valis ();
    case A in {
      | .aSeq(_,L,R) do {
        checkParamUsesAct(L,Nm,Ok,Fields);
        case L in {
          | .aDefn(_,P,_) where isBound(P,Nm) do {}
          | .aMatch(_,P,_) where isBound(P,Nm) do {}
          | _ do checkParamUsesAct(R,Nm,Ok,Fields)
        }
      }
      | .aLbld(_,_,Inn) do checkParamUsesAct(Inn,Nm,Ok,Fields)
      | .aValis(_,E) do checkParamUses(E,Nm,Ok,Fields)
      | .aDo(_,E) do checkParamUses(E,Nm,Ok,Fields)
      | .aSetNth(_,R,_,V) do { checkParamUses(R,Nm,Ok,Fields); checkParamUses(V,Nm,Ok,Fields) }
      | .aDefn(_,_,E) do checkParamUses(E,Nm,Ok,Fields)
      | .aMatch(_,_,E) do checkParamUses(E,Nm,Ok,Fields)
      | .aAsgn(_,L,R) do { checkParamUses(L,Nm,Ok,Fields); checkParamUses(R,Nm,Ok,Fields) }
      | .aCase(_,G,Cs,D) do {
        checkParamUses(G,Nm,Ok,Fields);
        for (_,P,R) in Cs do { if ~isBound(P,Nm) then checkParamUsesAct(R,Nm,Ok,Fields) };
        checkParamUsesAct(D,Nm,Ok,Fields)
      }
      | .aIxCase(_,G,Cs,D) do {
        checkParamUses(G,Nm,Ok,Fields);
        for (_,P,R) in Cs do { if ~isBound(P,Nm) then checkParamUsesAct(R,Nm,Ok,Fields) };
        checkParamUsesAct(D,Nm,Ok,Fields)
      }
      | .aIftte(_,G,T,E) do { checkParamUses(G,Nm,Ok,Fields); checkParamUsesAct(T,Nm,Ok,Fields); checkParamUsesAct(E,Nm,Ok,Fields) }
      | .aWhile(_,G,B) do { checkParamUses(G,Nm,Ok,Fields); checkParamUsesAct(B,Nm,Ok,Fields) }
      | .aTry(_,B,Tk,Ev,H) do {
        if ~isBound(Tk,Nm) then checkParamUsesAct(B,Nm,Ok,Fields);
        if ~isBound(Tk,Nm) && ~isBound(Ev,Nm) then checkParamUsesAct(H,Nm,Ok,Fields)
      }
      | .aThrw(_,Tk,E) do { checkParamUses(Tk,Nm,Ok,Fields); checkParamUses(E,Nm,Ok,Fields) }
      | .aLtt(_,V,B,Inn) do { checkParamUses(B,Nm,Ok,Fields); if vName(V) ~= Nm then checkParamUsesAct(Inn,Nm,Ok,Fields) }
      | .aVarNme(_,_,V,Inn) do { checkParamUses(V,Nm,Ok,Fields); checkParamUsesAct(Inn,Nm,Ok,Fields) }
      | _ do {}
    };
    valis ()
  }

  isBound:(cExp,string) => boolean.
  isBound(P,Nm) => .cV(Nm,.int64) .<. ptnVrs(P,[]).

  -- Find the tuple arity passed at call sites for parameter Ix of FnNm.
  findCallTplArity:(cons[cDefn],string,integer) => option[integer].
  findCallTplArity(Defs,FnNm,Ix) => valof{
    Found = ref (.none:option[integer]);
    for D in Defs do {
      case D in {
        | .fnDef(_,_,_,_,E) do scanTplCallExp(E,FnNm,Ix,Found)
        | .prDef(_,_,_,_,A) do scanTplCallAct(A,FnNm,Ix,Found)
        | .glDef(_,_,_,E) do scanTplCallExp(E,FnNm,Ix,Found)
        | _ do {}
      }
    };
    valis Found!
  }

  scanTplCallExp:(cExp,string,integer,ref option[integer]) => ().
  scanTplCallExp(E,FnNm,Ix,Found) => valof{
    case E in {
      | .cCall(_,Nm,Args,_) do {
        if Nm == FnNm && .some(Arg) .= Args[Ix] && .cTerm(_,Lbl,0,Els) .= Arg &&
            Lbl == tplLbl(size(Els)) && size(Els) >= 2 && size(Els) =< maxTplArity then {
          Found := .some(size(Els));
        };
        for A in Args do scanTplCallExp(A,FnNm,Ix,Found)
      }
      | .cTerm(_,_,_,Args) do for A in Args do scanTplCallExp(A,FnNm,Ix,Found)
      | .cNth(_,R,_,_) do scanTplCallExp(R,FnNm,Ix,Found)
      | .cSetNth(_,R,_,V) do { scanTplCallExp(R,FnNm,Ix,Found); scanTplCallExp(V,FnNm,Ix,Found) }
      | .cClos(_,_,_,Fr,_) do scanTplCallExp(Fr,FnNm,Ix,Found)
      | .cCel(_,X,_) do scanTplCallExp(X,FnNm,Ix,Found)
      | .cGet(_,X,_) do scanTplCallExp(X,FnNm,Ix,Found)
      | .cSvDrf(_,X,_) do scanTplCallExp(X,FnNm,Ix,Found)
      | .cSvSet(_,L,R) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cResum(_,L,R,_) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cSusp(_,L,R,_) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cVarNme(_,_,V,X) do { scanTplCallExp(V,FnNm,Ix,Found); scanTplCallExp(X,FnNm,Ix,Found) }
      | .cOCall(_,Op,Args,_) do { scanTplCallExp(Op,FnNm,Ix,Found); for A in Args do scanTplCallExp(A,FnNm,Ix,Found) }
      | .cECall(_,_,Args,_) do for A in Args do scanTplCallExp(A,FnNm,Ix,Found)
      | .cXECall(_,_,Args,_,Tk) do { for A in Args do scanTplCallExp(A,FnNm,Ix,Found); scanTplCallExp(Tk,FnNm,Ix,Found) }
      | .cSeq(_,L,R) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cCnj(_,L,R) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cDsj(_,L,R) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cNeg(_,R) do scanTplCallExp(R,FnNm,Ix,Found)
      | .cCnd(_,G,L,R) do { scanTplCallExp(G,FnNm,Ix,Found); scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .cLtt(_,_,B,Inn) do { scanTplCallExp(B,FnNm,Ix,Found); scanTplCallExp(Inn,FnNm,Ix,Found) }
      | .cCase(_,G,Cs,D,_) do {
        scanTplCallExp(G,FnNm,Ix,Found);
        for (_,_,R) in Cs do scanTplCallExp(R,FnNm,Ix,Found);
        scanTplCallExp(D,FnNm,Ix,Found)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        scanTplCallExp(G,FnNm,Ix,Found);
        for (_,_,R) in Cs do scanTplCallExp(R,FnNm,Ix,Found);
        scanTplCallExp(D,FnNm,Ix,Found)
      }
      | .cMatch(_,_,X) do scanTplCallExp(X,FnNm,Ix,Found)
      | .cTry(_,B,_,_,H,_) do { scanTplCallExp(B,FnNm,Ix,Found); scanTplCallExp(H,FnNm,Ix,Found) }
      | .cThrw(_,Tk,X,_) do { scanTplCallExp(Tk,FnNm,Ix,Found); scanTplCallExp(X,FnNm,Ix,Found) }
      | .cValof(_,A,_) do scanTplCallAct(A,FnNm,Ix,Found)
      | _ do {}
    };
    valis ()
  }

  scanTplCallAct:(aAction,string,integer,ref option[integer]) => ().
  scanTplCallAct(A,FnNm,Ix,Found) => valof{
    case A in {
      | .aSeq(_,L,R) do { scanTplCallAct(L,FnNm,Ix,Found); scanTplCallAct(R,FnNm,Ix,Found) }
      | .aLbld(_,_,Inn) do scanTplCallAct(Inn,FnNm,Ix,Found)
      | .aValis(_,E) do scanTplCallExp(E,FnNm,Ix,Found)
      | .aDo(_,E) do scanTplCallExp(E,FnNm,Ix,Found)
      | .aSetNth(_,R,_,V) do { scanTplCallExp(R,FnNm,Ix,Found); scanTplCallExp(V,FnNm,Ix,Found) }
      | .aDefn(_,_,E) do scanTplCallExp(E,FnNm,Ix,Found)
      | .aMatch(_,_,E) do scanTplCallExp(E,FnNm,Ix,Found)
      | .aAsgn(_,L,R) do { scanTplCallExp(L,FnNm,Ix,Found); scanTplCallExp(R,FnNm,Ix,Found) }
      | .aCase(_,G,Cs,D) do {
        scanTplCallExp(G,FnNm,Ix,Found);
        for (_,_,R) in Cs do scanTplCallAct(R,FnNm,Ix,Found);
        scanTplCallAct(D,FnNm,Ix,Found)
      }
      | .aIxCase(_,G,Cs,D) do {
        scanTplCallExp(G,FnNm,Ix,Found);
        for (_,_,R) in Cs do scanTplCallAct(R,FnNm,Ix,Found);
        scanTplCallAct(D,FnNm,Ix,Found)
      }
      | .aIftte(_,G,T,E) do { scanTplCallExp(G,FnNm,Ix,Found); scanTplCallAct(T,FnNm,Ix,Found); scanTplCallAct(E,FnNm,Ix,Found) }
      | .aWhile(_,G,B) do { scanTplCallExp(G,FnNm,Ix,Found); scanTplCallAct(B,FnNm,Ix,Found) }
      | .aTry(_,B,_,_,H) do { scanTplCallAct(B,FnNm,Ix,Found); scanTplCallAct(H,FnNm,Ix,Found) }
      | .aThrw(_,Tk,E) do { scanTplCallExp(Tk,FnNm,Ix,Found); scanTplCallExp(E,FnNm,Ix,Found) }
      | .aLtt(_,_,B,Inn) do { scanTplCallExp(B,FnNm,Ix,Found); scanTplCallAct(Inn,FnNm,Ix,Found) }
      | .aVarNme(_,_,V,Inn) do { scanTplCallExp(V,FnNm,Ix,Found); scanTplCallAct(Inn,FnNm,Ix,Found) }
      | _ do {}
    };
    valis ()
  }

  buildFieldTypes:(integer,map[integer,ltipe]) => option[cons[ltipe]].
  buildFieldTypes(Ar,Fields) => let{.
    go(K) where K == Ar => .some([]).
    go(K) where T ?= Fields[K] && .some(Rest) .= go(K+1) => .some([T,..Rest]).
    go(_) default => .none.
  .} in go(0).

  isTplTipe:(ltipe) => boolean.
  isTplTipe(.tplTipe(_)) => .true.
  isTplTipe(.ptr) => .true.
  isTplTipe(_) default => .false.

  defExists:(cons[cDefn],string) => boolean.
  defExists([],_) => .false.
  defExists([.fnDef(_,Nm,_,_,_),.._],Target) where Nm == Target => .true.
  defExists([.prDef(_,Nm,_,_,_),.._],Target) where Nm == Target => .true.
  defExists([.glDef(_,Nm,_,_),.._],Target) where Nm == Target => .true.
  defExists([_,..Rest],Target) => defExists(Rest,Target).

  trySplitParams:(option[locn],string,ltipe,ltipe,cons[cV],cExp,cons[cDefn],cons[cV],integer,
      ref map[string,(integer,integer,cons[ltipe],string)],ref cons[cDefn]) => cDefn.
  trySplitParams(Lc,Nm,FTp,_,Params,Body,_,[],_,_,_) => .fnDef(Lc,Nm,FTp,Params,Body).
  trySplitParams(Lc,Nm,FTp,RetTp,Params,Body,AllDefs,[P,..Rest],I,Candidates,Workers) => valof{
    WNm = Nm++"$uw"++disp(I);
    if ~defExists(AllDefs,WNm) && isTplTipe(typeOf(P)) && .some(Ar) .= findCallTplArity(AllDefs,Nm,I) then {
      Ok = ref .true;
      Fields = ref ([]:map[integer,ltipe]);
      checkParamUses(Body,vName(P),Ok,Fields);
      if Ok! && .some(ElTps) .= buildFieldTypes(Ar,Fields!) then {
        FVars = ElTps//((T)=>genVar("uw",T));
        WParams = replaceAt(Params,I,FVars);
        WBody = substNthExp(Body,vName(P),FVars,Lc);
        WFTp = .fnTipe(WParams//typeOf,RetTp);
        Workers := [.fnDef(Lc,WNm,WFTp,WParams,WBody),..Workers!];
        Candidates := (Candidates!)[Nm->(I,Ar,ElTps,WNm)];
        Unpacked = mapWithIx((T,K)=>.cNth(Lc,.cVar(Lc,P),K,T),ElTps);
        WrapArgs = replaceAt(Params//((V)=>.cVar(Lc,V)),I,Unpacked);
        valis .fnDef(Lc,Nm,FTp,Params,.cCall(Lc,WNm,WrapArgs,RetTp))
      }
    };
    valis trySplitParams(Lc,Nm,FTp,RetTp,Params,Body,AllDefs,Rest,I+1,Candidates,Workers)
  }

  trySplitDef:(cDefn,cons[cDefn],ref map[string,(integer,integer,cons[ltipe],string)],ref cons[cDefn]) => cDefn.
  trySplitDef(D,AllDefs,Candidates,Workers) => case D in {
    | .fnDef(Lc,Nm,FTp,Params,Body) where
        .fnTipe(_,RetTp) .= FTp &&
        size(D) =< maxDefSize &&
        ~isEmpty(Params) &&
        ~(_ ?= strFind(Nm,"$uw",0)) =>
      trySplitParams(Lc,Nm,FTp,RetTp,Params,Body,AllDefs,Params,0,Candidates,Workers)
    | _ default => D
  }

  replaceAt:all t ~~ (cons[t],integer,cons[t]) => cons[t].
  replaceAt([_,..Rest],0,Ins) => Ins ++ Rest.
  replaceAt([H,..Rest],Ix,Ins) => [H,..replaceAt(Rest,Ix-1,Ins)].
  replaceAt([],_,Ins) => Ins.

  mapWithIx:all a,b ~~ ((a,integer)=>b,cons[a]) => cons[b].
  mapWithIx(F,Xs) => let{.
    go([],_) => [].
    go([H,..T],I) => [F(H,I),..go(T,I+1)].
  .} in go(Xs,0).

  substNthExp:(cExp,string,cons[cV],option[locn]) => cExp.
  substNthExp(E,Nm,FVars,DLc) => case E in {
    | .cNth(Lc,.cVar(_,.cV(VNm,_)),Ix,_) where VNm == Nm && .some(FV) .= FVars[Ix] => .cVar(Lc,FV)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>substNthExp(A,Nm,FVars,DLc)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,substNthExp(R,Nm,FVars,DLc),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,substNthExp(R,Nm,FVars,DLc),Ix,substNthExp(V,Nm,FVars,DLc))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,substNthExp(Fr,Nm,FVars,DLc),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,substNthExp(X,Nm,FVars,DLc),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,substNthExp(X,Nm,FVars,DLc),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,substNthExp(X,Nm,FVars,DLc),Tp)
    | .cSvSet(Lc,L,R) => .cSvSet(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc))
    | .cResum(Lc,L,R,Tp) => .cResum(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc),Tp)
    | .cSusp(Lc,L,R,Tp) => .cSusp(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc),Tp)
    | .cVarNme(Lc,N,V,X) => .cVarNme(Lc,N,substNthExp(V,Nm,FVars,DLc),substNthExp(X,Nm,FVars,DLc))
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>substNthExp(A,Nm,FVars,DLc)),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,substNthExp(Op,Nm,FVars,DLc),Args//((A)=>substNthExp(A,Nm,FVars,DLc)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>substNthExp(A,Nm,FVars,DLc)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>substNthExp(A,Nm,FVars,DLc)),Tp,substNthExp(Tk,Nm,FVars,DLc))
    | .cSeq(Lc,L,R) => .cSeq(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc))
    | .cCnj(Lc,L,R) => .cCnj(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc))
    | .cDsj(Lc,L,R) => .cDsj(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc))
    | .cNeg(Lc,R) => .cNeg(Lc,substNthExp(R,Nm,FVars,DLc))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,substNthExp(G,Nm,FVars,DLc),substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc))
    | .cLtt(Lc,V,B,Inn) =>
      .cLtt(Lc,V,substNthExp(B,Nm,FVars,DLc),(vName(V)==Nm ?? Inn || substNthExp(Inn,Nm,FVars,DLc)))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,substNthExp(G,Nm,FVars,DLc),
        Cs//((CL,P,R))=>(CL,P,(isBound(P,Nm) ?? R || substNthExp(R,Nm,FVars,DLc))),
        substNthExp(D,Nm,FVars,DLc),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,substNthExp(G,Nm,FVars,DLc),
        Cs//((CL,P,R))=>(CL,P,(isBound(P,Nm) ?? R || substNthExp(R,Nm,FVars,DLc))),
        substNthExp(D,Nm,FVars,DLc),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,substNthExp(X,Nm,FVars,DLc))
    | .cTry(Lc,B,Tk,Ev,H,Tp) =>
      .cTry(Lc,(isBound(Tk,Nm) ?? B || substNthExp(B,Nm,FVars,DLc)),Tk,Ev,
        ((isBound(Tk,Nm) || isBound(Ev,Nm)) ?? H || substNthExp(H,Nm,FVars,DLc)),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,substNthExp(Tk,Nm,FVars,DLc),substNthExp(X,Nm,FVars,DLc),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,substNthAct(A,Nm,FVars,DLc),Tp)
    | _ default => E
  }

  substNthAct:(aAction,string,cons[cV],option[locn]) => aAction.
  substNthAct(A,Nm,FVars,DLc) => case A in {
    | .aSeq(Lc,L,R) => valof{
      NL = substNthAct(L,Nm,FVars,DLc);
      NR = case L in {
        | .aDefn(_,P,_) where isBound(P,Nm) => R
        | .aMatch(_,P,_) where isBound(P,Nm) => R
        | _ default => substNthAct(R,Nm,FVars,DLc)
      };
      valis .aSeq(Lc,NL,NR)
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,substNthAct(Inn,Nm,FVars,DLc))
    | .aValis(Lc,E) => .aValis(Lc,substNthExp(E,Nm,FVars,DLc))
    | .aDo(Lc,E) => .aDo(Lc,substNthExp(E,Nm,FVars,DLc))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,substNthExp(R,Nm,FVars,DLc),Ix,substNthExp(V,Nm,FVars,DLc))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,substNthExp(E,Nm,FVars,DLc))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,substNthExp(E,Nm,FVars,DLc))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,substNthExp(L,Nm,FVars,DLc),substNthExp(R,Nm,FVars,DLc))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,substNthExp(G,Nm,FVars,DLc),
        Cs//((CL,P,R))=>(CL,P,(isBound(P,Nm) ?? R || substNthAct(R,Nm,FVars,DLc))),
        substNthAct(D,Nm,FVars,DLc))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,substNthExp(G,Nm,FVars,DLc),
        Cs//((CL,P,R))=>(CL,P,(isBound(P,Nm) ?? R || substNthAct(R,Nm,FVars,DLc))),
        substNthAct(D,Nm,FVars,DLc))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,substNthExp(G,Nm,FVars,DLc),substNthAct(T,Nm,FVars,DLc),substNthAct(E,Nm,FVars,DLc))
    | .aWhile(Lc,G,B) => .aWhile(Lc,substNthExp(G,Nm,FVars,DLc),substNthAct(B,Nm,FVars,DLc))
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,(isBound(Tk,Nm) ?? B || substNthAct(B,Nm,FVars,DLc)),Tk,Ev,
        ((isBound(Tk,Nm) || isBound(Ev,Nm)) ?? H || substNthAct(H,Nm,FVars,DLc)))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,substNthExp(Tk,Nm,FVars,DLc),substNthExp(E,Nm,FVars,DLc))
    | .aLtt(Lc,V,B,Inn) =>
      .aLtt(Lc,V,substNthExp(B,Nm,FVars,DLc),(vName(V)==Nm ?? Inn || substNthAct(Inn,Nm,FVars,DLc)))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,substNthExp(V,Nm,FVars,DLc),substNthAct(Inn,Nm,FVars,DLc))
    | _ default => A
  }

  rewriteCallsDef:(cDefn,map[string,(integer,integer,cons[ltipe],string)]) => cDefn.
  rewriteCallsDef(.fnDef(Lc,Nm,Tp,Args,Body),Cands) => .fnDef(Lc,Nm,Tp,Args,rwCallsExp(Body,Cands)).
  rewriteCallsDef(.prDef(Lc,Nm,Tp,Args,Act),Cands) => .prDef(Lc,Nm,Tp,Args,rwCallsAct(Act,Cands)).
  rewriteCallsDef(.glDef(Lc,Nm,Tp,Val),Cands) => .glDef(Lc,Nm,Tp,rwCallsExp(Val,Cands)).
  rewriteCallsDef(D,_) default => D.

  tpsMatch:(cons[cExp],cons[ltipe]) => boolean.
  tpsMatch([],[]) => .true.
  tpsMatch([E,..Es],[T,..Ts]) => typeOf(E) == T && tpsMatch(Es,Ts).
  tpsMatch(_,_) default => .false.

  rwCallsExp:(cExp,map[string,(integer,integer,cons[ltipe],string)]) => cExp.
  rwCallsExp(E,Cands) => case E in {
    | .cCall(Lc,Nm,Args,Tp) => valof{
      NArgs = Args//((A)=>rwCallsExp(A,Cands));
      if (Ix,Ar,ElTps,WNm) ?= Cands[Nm] &&
          .some(Arg) .= NArgs[Ix] &&
          .cTerm(_,Lbl,0,Els) .= Arg &&
          Lbl == tplLbl(size(Els)) && size(Els) == Ar && tpsMatch(Els,ElTps) then
        valis .cCall(Lc,WNm,replaceAt(NArgs,Ix,Els),Tp)
      else
        valis .cCall(Lc,Nm,NArgs,Tp)
    }
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>rwCallsExp(A,Cands)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,rwCallsExp(R,Cands),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,rwCallsExp(R,Cands),Ix,rwCallsExp(V,Cands))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,rwCallsExp(Fr,Cands),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,rwCallsExp(X,Cands),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,rwCallsExp(X,Cands),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,rwCallsExp(X,Cands),Tp)
    | .cSvSet(Lc,L,R) => .cSvSet(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands))
    | .cResum(Lc,L,R,Tp) => .cResum(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands),Tp)
    | .cSusp(Lc,L,R,Tp) => .cSusp(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands),Tp)
    | .cVarNme(Lc,N,V,X) => .cVarNme(Lc,N,rwCallsExp(V,Cands),rwCallsExp(X,Cands))
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,rwCallsExp(Op,Cands),Args//((A)=>rwCallsExp(A,Cands)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>rwCallsExp(A,Cands)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>rwCallsExp(A,Cands)),Tp,rwCallsExp(Tk,Cands))
    | .cSeq(Lc,L,R) => .cSeq(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands))
    | .cCnj(Lc,L,R) => .cCnj(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands))
    | .cDsj(Lc,L,R) => .cDsj(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands))
    | .cNeg(Lc,R) => .cNeg(Lc,rwCallsExp(R,Cands))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,rwCallsExp(G,Cands),rwCallsExp(L,Cands),rwCallsExp(R,Cands))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,rwCallsExp(B,Cands),rwCallsExp(Inn,Cands))
    | .cCase(Lc,G,Cs,D,Tp) => .cCase(Lc,rwCallsExp(G,Cands),Cs//((CL,P,R))=>(CL,P,rwCallsExp(R,Cands)),rwCallsExp(D,Cands),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) => .cIxCase(Lc,rwCallsExp(G,Cands),Cs//((CL,P,R))=>(CL,P,rwCallsExp(R,Cands)),rwCallsExp(D,Cands),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,rwCallsExp(X,Cands))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => .cTry(Lc,rwCallsExp(B,Cands),Tk,Ev,rwCallsExp(H,Cands),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,rwCallsExp(Tk,Cands),rwCallsExp(X,Cands),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,rwCallsAct(A,Cands),Tp)
    | _ default => E
  }

  rwCallsAct:(aAction,map[string,(integer,integer,cons[ltipe],string)]) => aAction.
  rwCallsAct(A,Cands) => case A in {
    | .aSeq(Lc,L,R) => .aSeq(Lc,rwCallsAct(L,Cands),rwCallsAct(R,Cands))
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,rwCallsAct(Inn,Cands))
    | .aValis(Lc,E) => .aValis(Lc,rwCallsExp(E,Cands))
    | .aDo(Lc,E) => .aDo(Lc,rwCallsExp(E,Cands))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,rwCallsExp(R,Cands),Ix,rwCallsExp(V,Cands))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,rwCallsExp(E,Cands))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,rwCallsExp(E,Cands))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,rwCallsExp(L,Cands),rwCallsExp(R,Cands))
    | .aCase(Lc,G,Cs,D) => .aCase(Lc,rwCallsExp(G,Cands),Cs//((CL,P,R))=>(CL,P,rwCallsAct(R,Cands)),rwCallsAct(D,Cands))
    | .aIxCase(Lc,G,Cs,D) => .aIxCase(Lc,rwCallsExp(G,Cands),Cs//((CL,P,R))=>(CL,P,rwCallsAct(R,Cands)),rwCallsAct(D,Cands))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,rwCallsExp(G,Cands),rwCallsAct(T,Cands),rwCallsAct(E,Cands))
    | .aWhile(Lc,G,B) => .aWhile(Lc,rwCallsExp(G,Cands),rwCallsAct(B,Cands))
    | .aTry(Lc,B,Tk,Ev,H) => .aTry(Lc,rwCallsAct(B,Cands),Tk,Ev,rwCallsAct(H,Cands))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,rwCallsExp(Tk,Cands),rwCallsExp(E,Cands))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,rwCallsExp(B,Cands),rwCallsAct(Inn,Cands))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,rwCallsExp(V,Cands),rwCallsAct(Inn,Cands))
    | _ default => A
  }
}
