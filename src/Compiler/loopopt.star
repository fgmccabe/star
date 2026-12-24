star.compiler.loopopt{
  import star.
  import star.pkg.

  import star.compiler.location.
  import star.compiler.ltipe.
  import star.compiler.misc.
  import star.compiler.term.
  import star.compiler.types.

  -- Lower ascending integer range for-loops (star.range@iterateUp and specialized clones)
  -- into direct tail-recursive helpers, promoting non-escaping captured ref cells to parameters.
  maxBodySize:integer.
  maxBodySize = 600.
  maxBranchBudget:integer.
  maxBranchBudget = 2.

  loopBreakLbl:string.
  loopBreakLbl = "star.iterable#_loopBreak0".

  boundArg ::= .bParam(integer) | .bConst(cExp).

  rangeIterInfo ::= rangeIterInfo{
    name: string.
    xIdx: integer.
    fnIdx: integer.
    limitArg: boundArg.
    stepArg: boundArg.
    invIdxs: cons[integer].
    paramTps: cons[ltipe].
  }.

  consIterInfo ::= consIterInfo{
    name: string.
    listIdx: integer.
    fnIdx: integer.
    paramTps: cons[ltipe].
  }.

  rangeDispInfo ::= rangeDispInfo{
    rangeIdx: integer.
    fnIdx: integer.
    upName: string.
    upParamTps: cons[ltipe].
    upXIdx: integer.
    upLIdx: integer.
    upSIdx: integer.
    upFnIdx: integer.
  }.

  -- Match star.cons@θ_84@_iterate (and clones):
  -- index (L) in { | .cons(H, T) => { do Fn(H); do Self(T, Fn) } | .nil => {} }
  detectConsIter:(cDefn) => option[consIterInfo].
  detectConsIter(.prDef(_,Nm,_,Params,Body)) => case Body in {
    | .aIxCase(_,Scr,Cs,.aAbort(_,_)) where
        .some(LNm) .= unwrapScrVar(Scr) &&
        .some(LIdx) .= findParamIdx(Params,LNm,0) &&
        .some((FnIdx)) .= matchConsIterCases(Cs,Nm,Params,LIdx) =>
      .some(consIterInfo{
        name = Nm.
        listIdx = LIdx.
        fnIdx = FnIdx.
        paramTps = Params//typeOf.
      })
    | _ default => .none
  }
  detectConsIter(_) default => .none.

  unwrapScrVar:(cExp) => option[string].
  unwrapScrVar(.cVar(_,.cV(Nm,_))) => .some(Nm).
  unwrapScrVar(.cTerm(_,_,_,[.cVar(_,.cV(Nm,_))])) => .some(Nm).
  unwrapScrVar(_) default => .none.

  matchConsIterCases:(cons[cCase[aAction]],string,cons[cV],integer) => option[integer].
  matchConsIterCases([(_,P1,A1),(_,P2,A2)],SelfNm,Params,LIdx) =>
    (isNilPtn(P1) && .aNop(_).=A1)
      ?? matchConsArm(P2,A2,SelfNm,Params,LIdx)
      || ((isNilPtn(P2) && .aNop(_).=A2)
        ?? matchConsArm(P1,A1,SelfNm,Params,LIdx)
        || .none).
  matchConsIterCases(_,_,_,_) default => .none.

  isNilPtn:(cExp) => boolean.
  isNilPtn(.cTerm(_,"nil",_,[])) => .true.
  isNilPtn(_) default => .false.

  matchConsArm:(cExp,aAction,string,cons[cV],integer) => option[integer].
  matchConsArm(
    .cTerm(_,"cons",_,[.cVar(_,.cV(HNm,_)),.cVar(_,.cV(TNm,_))]),
    .aSeq(_,
      .aDo(_,.cOCall(_,.cVar(_,.cV(FnNm,_)),[.cVar(_,.cV(H2,_))],_)),
      .aDo(_,.cCall(_,CNm,NextArgs,_))),
    SelfNm,Params,LIdx)
    where H2 == HNm && CNm == SelfNm && size(NextArgs) == size(Params) &&
      .some(FnIdx) .= findParamIdx(Params,FnNm,0) && FnIdx ~= LIdx &&
      checkConsNextArgs(Params,NextArgs,LIdx,TNm,0) =>
    .some(FnIdx).
  matchConsArm(_,_,_,_,_) default => .none.

  checkConsNextArgs:(cons[cV],cons[cExp],integer,string,integer) => boolean.
  checkConsNextArgs(AllPs,Args,LIdx,TNm,Ix) => case Args in {
    | [] => Ix == size(AllPs)
    | [A,..As] => valof{
      Ok = (Ix == LIdx)
        ?? (.cVar(_,.cV(TN,_)).=A && TN == TNm)
        || (.cVar(_,.cV(AN,_)).=A && .some(P) .= AllPs[Ix] && AN == vName(P));
      valis Ok && checkConsNextArgs(AllPs,As,LIdx,TNm,Ix+1)
    }
  }

  -- Match star.range@θ_124@_iterate dispatcher forwarding positive-step ranges to iterateUp.
  detectRangeDisp:(cDefn,map[string,cDefn]) => option[rangeDispInfo].
  detectRangeDisp(.prDef(_,_,_,Params,Body),DefMap) => case Body in {
    | .aIftte(_,
        .cMatch(_,.cTerm(_,"star.range#range",_,[.cVar(_,.cV(FNm,_)),.cVar(_,.cV(TNm,_)),.cVar(_,.cV(SNm,_))]),.cVar(_,.cV(RNm,_))),
        .aIftte(_,
          .cECall(_,"_int_lt",[.cInt(_,0),.cVar(_,.cV(S2,_))],_),
          .aDo(_,.cCall(_,UpNm,UpArgs,_)),
          _),
        .aAbort(_,_))
      where S2 == SNm && size(UpArgs) == 4 &&
        .some(RIdx) .= findParamIdx(Params,RNm,0) &&
        UpDef ?= DefMap[UpNm] &&
        .some(Info) .= detectRangeIter(UpDef) &&
        .some(.cVar(_,.cV(A0,_))) .= UpArgs[0] && A0 == FNm &&
        .some(.cVar(_,.cV(A1,_))) .= UpArgs[1] && A1 == TNm &&
        .some(.cVar(_,.cV(A2,_))) .= UpArgs[2] && A2 == SNm &&
        .some(.cVar(_,.cV(FnNm,_))) .= UpArgs[3] &&
        .some(FnIdx) .= findParamIdx(Params,FnNm,0) && FnIdx ~= RIdx =>
      .some(rangeDispInfo{
        rangeIdx = RIdx.
        fnIdx = FnIdx.
        upName = UpNm.
        upParamTps = Info.paramTps.
        upXIdx = Info.xIdx.
        upLIdx = 1.
        upSIdx = 2.
        upFnIdx = Info.fnIdx.
      })
    | _ default => .none
  }
  detectRangeDisp(_,_) default => .none.

  fieldPlan ::= .fpTok(integer)
    | .fpCell(integer,cV,ltipe,boolean,boolean)
    | .fpInvar(integer,cV).

  public promoteRangeLoops:(pkg,cons[cDefn],cons[cDefn]) => cons[cDefn].
  promoteRangeLoops(Pkg,Imported,Defns) => valof{
    PNm = pkgName(Pkg);
    DefMap = foldLeft(indexDef,foldLeft(indexDef,([]:map[string,cDefn]),Imported),Defns);
    LocalMap = foldLeft(indexDef,([]:map[string,cDefn]),Defns);
    Used = ref (foldLeft(addDefName,([]:set[string]),Defns));
    Counter = ref 0;
    NewDefs = ref ([]:cons[cDefn]);
    OptDefs = (Defns//((D)=>optDef(D,PNm,DefMap,LocalMap,Used,Counter,NewDefs)));
    valis OptDefs ++ reverse(NewDefs!)
  }

  indexDef:(cDefn,map[string,cDefn]) => map[string,cDefn].
  indexDef(D,Mp) => case D in {
    | .fnDef(_,Nm,_,_,_) => Mp[Nm->D]
    | .prDef(_,Nm,_,_,_) => Mp[Nm->D]
    | _ default => Mp
  }

  addDefName:(cDefn,set[string]) => set[string].
  addDefName(D,S) => case D in {
    | .fnDef(_,Nm,_,_,_) => S \+ Nm
    | .prDef(_,Nm,_,_,_) => S \+ Nm
    | .glDef(_,Nm,_,_) => S \+ Nm
    | _ default => S
  }

  freshLoopName:(string,string,ref set[string],ref integer) => string.
  freshLoopName(PNm,Base,Used,Counter) => valof{
    Loop = ref .true;
    Res = ref "";
    while Loop! do {
      Counter := Counter! + 1;
      Cand = PNm++"@$lp"++disp(Counter!)++"_"++Base;
      if ~(Cand .<. Used!) then {
        Used := (Used!) \+ Cand;
        Res := Cand;
        Loop := .false;
      }
    };
    valis Res!
  }

  isIntConst:(cExp) => boolean.
  isIntConst(.cInt(_,_)) => .true.
  isIntConst(_) default => .false.

  findParamIdx:(cons[cV],string,integer) => option[integer].
  findParamIdx([],_,_) => .none.
  findParamIdx([.cV(Nm,_),..Ps],Target,Ix) =>
    (Nm == Target ?? .some(Ix) || findParamIdx(Ps,Target,Ix+1)).

  stepMatches:(cons[cV],cExp,boundArg) => boolean.
  stepMatches(AllPs,St,.bParam(SIdx)) =>
    .cVar(_,.cV(SN,_)).=St && .some(SP) .= AllPs[SIdx] && SN == vName(SP).
  stepMatches(_,St,.bConst(C)) => St == C.

  checkNextArgs:(cons[cV],cons[cExp],integer,string,boundArg,integer) => boolean.
  checkNextArgs(AllPs,Args,XIdx,XNm,StepArg,Ix) => case Args in {
    | [] => Ix == size(AllPs)
    | [A,..As] => valof{
      Ok = (Ix == XIdx)
        ?? (.cECall(_,"_int_plus",[.cVar(_,.cV(V3,_)),St],_).=A && V3 == XNm && stepMatches(AllPs,St,StepArg))
        || (.cVar(_,.cV(AN,_)).=A && .some(P) .= AllPs[Ix] && AN == vName(P));
      valis Ok && checkNextArgs(AllPs,As,XIdx,XNm,StepArg,Ix+1)
    }
  }

  invParamIdxs:(integer,integer,integer,integer) => cons[integer].
  invParamIdxs(Ix,Total,XIdx,FnIdx) where Ix >= Total => [].
  invParamIdxs(Ix,Total,XIdx,FnIdx) =>
    ((Ix == XIdx || Ix == FnIdx) ?? invParamIdxs(Ix+1,Total,XIdx,FnIdx)
      || [Ix,..invParamIdxs(Ix+1,Total,XIdx,FnIdx)]).

  -- Match any proc with body: if _int_lt(X, Limit) then { do Fn(X); do Self(X+Step, ...) } else {}.
  detectRangeIter:(cDefn) => option[rangeIterInfo].
  detectRangeIter(.prDef(_,Nm,_,Params,Body)) => case Body in {
    | .aIftte(_,
        .cECall(_,"_int_lt",[.cVar(_,.cV(XNm,_)),Limit],_),
        .aSeq(_,
          .aDo(_,.cOCall(_,.cVar(_,.cV(FnNm,_)),[.cVar(_,.cV(X2,_))],_)),
          .aDo(_,.cCall(_,SelfNm,NextArgs,_))),
        .aNop(_))
      where SelfNm == Nm && X2 == XNm && XNm ~= FnNm &&
        .some(XIdx) .= findParamIdx(Params,XNm,0) &&
        .some(FnIdx) .= findParamIdx(Params,FnNm,0) &&
        size(NextArgs) == size(Params) => valof{
      LimArg = case Limit in {
        | .cInt(_,_) => .some(.bConst(Limit))
        | .cVar(_,.cV(LN,_)) where LN ~= XNm && LN ~= FnNm && .some(LI) .= findParamIdx(Params,LN,0) =>
          .some(.bParam(LI))
        | _ default => .none
      };
      StepOpt = case NextArgs[XIdx] in {
        | .some(.cECall(_,"_int_plus",[.cVar(_,.cV(V3,_)),St],_)) where V3 == XNm => case St in {
          | .cInt(_,_) => .some(.bConst(St))
          | .cVar(_,.cV(SN,_)) where SN ~= XNm && SN ~= FnNm && .some(SI) .= findParamIdx(Params,SN,0) =>
            .some(.bParam(SI))
          | _ default => .none
        }
        | _ default => .none
      };
      if .some(LA) .= LimArg && .some(SA) .= StepOpt &&
          checkNextArgs(Params,NextArgs,XIdx,XNm,SA,0) then
        valis .some(rangeIterInfo{
          name = Nm.
          xIdx = XIdx.
          fnIdx = FnIdx.
          limitArg = LA.
          stepArg = SA.
          invIdxs = invParamIdxs(0,size(Params),XIdx,FnIdx).
          paramTps = Params//typeOf.
        })
      else
        valis .none
    }
    | _ default => .none
  }
  detectRangeIter(_) default => .none.

  -- Check if a single cell name is safe to promote in the scope R starting at its ref def:
  -- outside of the single loop closure tuple capture, it must only appear as .cGet or .aAsgn lhs.
  cellStats ::= cellStats{
    bad: boolean.
    captures: integer.
    read: boolean.
  }.

  initCStats:cellStats.
  initCStats = cellStats{ bad=.false. captures=0. read=.false }.

  -- Count whether Nm is a local ref cell with zero bad uses anywhere in E/A.
  -- When counting for loop body continuation, any occurrence counts as read/bad as appropriate.
  scanCellExp:(cExp,string,boolean,ref cellStats) => ().
  scanCellExp(E,Nm,AllowCap,St) => case E in {
    | .cGet(_,.cVar(_,.cV(VN,_)),_) where VN == Nm => valof{
      St := ((St!).read = .true);
      valis ()
    }
    | .cClos(_,_,_,.cTerm(_,_,_,Els),_) => valof{
      for El in Els do {
        if AllowCap && .cVar(_,.cV(VN,_)).=El && VN == Nm then
          St := ((St!).captures = (St!).captures + 1)
        else
          scanCellExp(El,Nm,AllowCap,St)
      };
      valis ()
    }
    | .cVar(_,.cV(VN,_)) where VN == Nm => valof{
      St := ((St!).bad = .true);
      valis ()
    }
    | .cTerm(_,_,_,Args) => valof{ for A in Args do scanCellExp(A,Nm,AllowCap,St); valis () }
    | .cNth(_,R,_,_) => scanCellExp(R,Nm,AllowCap,St)
    | .cSetNth(_,R,_,V) => valof{ scanCellExp(R,Nm,AllowCap,St); scanCellExp(V,Nm,AllowCap,St); valis () }
    | .cClos(_,_,_,Fr,_) => scanCellExp(Fr,Nm,AllowCap,St)
    | .cCel(_,X,_) => scanCellExp(X,Nm,AllowCap,St)
    | .cGet(_,X,_) => scanCellExp(X,Nm,AllowCap,St)
    | .cSvDrf(_,X,_) => scanCellExp(X,Nm,AllowCap,St)
    | .cSvSet(_,L,R) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cCall(_,_,Args,_) => valof{ for A in Args do scanCellExp(A,Nm,AllowCap,St); valis () }
    | .cOCall(_,Op,Args,_) => valof{ scanCellExp(Op,Nm,AllowCap,St); for A in Args do scanCellExp(A,Nm,AllowCap,St); valis () }
    | .cECall(_,_,Args,_) => valof{ for A in Args do scanCellExp(A,Nm,AllowCap,St); valis () }
    | .cXECall(_,_,Args,_,Tk) => valof{ for A in Args do scanCellExp(A,Nm,AllowCap,St); scanCellExp(Tk,Nm,AllowCap,St); valis () }
    | .cSeq(_,L,R) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cCnj(_,L,R) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cDsj(_,L,R) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cNeg(_,R) => scanCellExp(R,Nm,AllowCap,St)
    | .cCnd(_,G,L,R) => valof{ scanCellExp(G,Nm,AllowCap,St); scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cLtt(_,V,B,Inn) => valof{
      scanCellExp(B,Nm,AllowCap,St);
      if vName(V) ~= Nm then scanCellExp(Inn,Nm,AllowCap,St);
      valis ()
    }
    | .cCase(_,G,Cs,D,_) => valof{
      scanCellExp(G,Nm,AllowCap,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,Nm) then scanCellExp(R,Nm,AllowCap,St) };
      scanCellExp(D,Nm,AllowCap,St);
      valis ()
    }
    | .cIxCase(_,G,Cs,D,_) => valof{
      scanCellExp(G,Nm,AllowCap,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,Nm) then scanCellExp(R,Nm,AllowCap,St) };
      scanCellExp(D,Nm,AllowCap,St);
      valis ()
    }
    | .cMatch(_,P,X) => valof{ scanCellExp(P,Nm,AllowCap,St); scanCellExp(X,Nm,AllowCap,St); valis () }
    | .cResum(_,L,R,_) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cSusp(_,L,R,_) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .cVarNme(_,_,V,X) => valof{ scanCellExp(V,Nm,AllowCap,St); scanCellExp(X,Nm,AllowCap,St); valis () }
    | .cTry(_,B,Tk,Ev,H,_) => valof{
      if ~isBoundIn(Tk,Nm) then scanCellExp(B,Nm,AllowCap,St);
      if ~isBoundIn(Tk,Nm) && ~isBoundIn(Ev,Nm) then scanCellExp(H,Nm,AllowCap,St);
      valis ()
    }
    | .cThrw(_,Tk,X,_) => valof{ scanCellExp(Tk,Nm,AllowCap,St); scanCellExp(X,Nm,AllowCap,St); valis () }
    | .cValof(_,A,_) => scanCellAct(A,Nm,AllowCap,St)
    | _ default => ()
  }

  scanCellAct:(aAction,string,boolean,ref cellStats) => ().
  scanCellAct(A,Nm,AllowCap,St) => case A in {
    | .aAsgn(_,.cVar(_,.cV(VN,_)),Val) where VN == Nm => scanCellExp(Val,Nm,AllowCap,St)
    | .aSeq(_,L,R) => valof{
      scanCellAct(L,Nm,AllowCap,St);
      case L in {
        | .aDefn(_,P,_) where isBoundIn(P,Nm) do {}
        | .aMatch(_,P,_) where isBoundIn(P,Nm) do {}
        | _ do scanCellAct(R,Nm,AllowCap,St)
      };
      valis ()
    }
    | .aLbld(_,_,Inn) => scanCellAct(Inn,Nm,AllowCap,St)
    | .aValis(_,E) => scanCellExp(E,Nm,AllowCap,St)
    | .aDo(_,E) => scanCellExp(E,Nm,AllowCap,St)
    | .aSetNth(_,R,_,V) => valof{ scanCellExp(R,Nm,AllowCap,St); scanCellExp(V,Nm,AllowCap,St); valis () }
    | .aDefn(_,_,E) => scanCellExp(E,Nm,AllowCap,St)
    | .aMatch(_,_,E) => scanCellExp(E,Nm,AllowCap,St)
    | .aAsgn(_,L,R) => valof{ scanCellExp(L,Nm,AllowCap,St); scanCellExp(R,Nm,AllowCap,St); valis () }
    | .aCase(_,G,Cs,D) => valof{
      scanCellExp(G,Nm,AllowCap,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,Nm) then scanCellAct(R,Nm,AllowCap,St) };
      scanCellAct(D,Nm,AllowCap,St);
      valis ()
    }
    | .aIxCase(_,G,Cs,D) => valof{
      scanCellExp(G,Nm,AllowCap,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,Nm) then scanCellAct(R,Nm,AllowCap,St) };
      scanCellAct(D,Nm,AllowCap,St);
      valis ()
    }
    | .aIftte(_,G,T,E) => valof{ scanCellExp(G,Nm,AllowCap,St); scanCellAct(T,Nm,AllowCap,St); scanCellAct(E,Nm,AllowCap,St); valis () }
    | .aWhile(_,G,B) => valof{ scanCellExp(G,Nm,AllowCap,St); scanCellAct(B,Nm,AllowCap,St); valis () }
    | .aTry(_,B,Tk,Ev,H) => valof{
      if ~isBoundIn(Tk,Nm) then scanCellAct(B,Nm,AllowCap,St);
      if ~isBoundIn(Tk,Nm) && ~isBoundIn(Ev,Nm) then scanCellAct(H,Nm,AllowCap,St);
      valis ()
    }
    | .aThrw(_,Tk,E) => valof{ scanCellExp(Tk,Nm,AllowCap,St); scanCellExp(E,Nm,AllowCap,St); valis () }
    | .aLtt(_,V,B,Inn) => valof{
      scanCellExp(B,Nm,AllowCap,St);
      if vName(V) ~= Nm then scanCellAct(Inn,Nm,AllowCap,St);
      valis ()
    }
    | .aVarNme(_,_,V,Inn) => valof{ scanCellExp(V,Nm,AllowCap,St); scanCellAct(Inn,Nm,AllowCap,St); valis () }
    | _ default => ()
  }

  isBoundIn:(cExp,string) => boolean.
  isBoundIn(Ptn,Nm) => .cV(Nm,.int64) .<. ptnVrs(Ptn,[]).

  -- Analyze a single field Ix of the closure's free-var tuple inside LamAct.
  fieldStats ::= fieldStats{
    bad: boolean.
    read: boolean.
    written: boolean.
  }.

  initFStats:fieldStats.
  initFStats = fieldStats{ bad=.false. read=.false. written=.false }.

  scanFieldExp:(cExp,string,integer,option[string],boolean,ref fieldStats) => ().
  scanFieldExp(E,FrNm,Ix,TokOpt,InTry,St) => case E in {
    | .cGet(_,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),_) where FN == FrNm && FI == Ix => valof{
      St := ((St!).read = .true);
      valis ()
    }
    | .cNth(_,.cVar(_,.cV(FN,_)),FI,_) where FN == FrNm && FI == Ix => valof{
      St := ((St!).bad = .true);
      valis ()
    }
    | .cNth(_,.cVar(_,.cV(FN,_)),FI,_) where FN == FrNm && FI ~= Ix => ()
    | .cVar(_,.cV(FN,_)) where FN == FrNm => valof{
      St := ((St!).bad = .true);
      valis ()
    }
    | .cTerm(_,_,_,Args) => valof{ for A in Args do scanFieldExp(A,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cNth(_,R,_,_) => scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St)
    | .cSetNth(_,R,_,V) => valof{ scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(V,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cClos(_,_,_,Fr,_) => scanFieldExp(Fr,FrNm,Ix,TokOpt,InTry,St)
    | .cCel(_,X,_) => scanFieldExp(X,FrNm,Ix,TokOpt,InTry,St)
    | .cGet(_,X,_) => scanFieldExp(X,FrNm,Ix,TokOpt,InTry,St)
    | .cSvDrf(_,X,_) => scanFieldExp(X,FrNm,Ix,TokOpt,InTry,St)
    | .cSvSet(_,L,R) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cCall(_,_,Args,_) => valof{ for A in Args do scanFieldExp(A,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cOCall(_,Op,Args,_) => valof{ scanFieldExp(Op,FrNm,Ix,TokOpt,InTry,St); for A in Args do scanFieldExp(A,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cECall(_,_,Args,_) => valof{ for A in Args do scanFieldExp(A,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cXECall(_,_,Args,_,Tk) => valof{ for A in Args do scanFieldExp(A,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(Tk,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cSeq(_,L,R) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cCnj(_,L,R) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cDsj(_,L,R) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cNeg(_,R) => scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St)
    | .cCnd(_,G,L,R) => valof{ scanFieldExp(G,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cLtt(_,V,B,Inn) => valof{
      scanFieldExp(B,FrNm,Ix,TokOpt,InTry,St);
      if vName(V) ~= FrNm then scanFieldExp(Inn,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .cCase(_,G,Cs,D,_) => valof{
      scanFieldExp(G,FrNm,Ix,TokOpt,InTry,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,FrNm) then scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St) };
      scanFieldExp(D,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .cIxCase(_,G,Cs,D,_) => valof{
      scanFieldExp(G,FrNm,Ix,TokOpt,InTry,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,FrNm) then scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St) };
      scanFieldExp(D,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .cMatch(_,P,X) => valof{ scanFieldExp(P,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(X,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cResum(_,L,R,_) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cSusp(_,L,R,_) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cVarNme(_,_,V,X) => valof{ scanFieldExp(V,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(X,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .cTry(_,B,Tk,Ev,H,_) => valof{
      if ~isBoundIn(Tk,FrNm) then scanFieldExp(B,FrNm,Ix,TokOpt,.true,St);
      if ~isBoundIn(Tk,FrNm) && ~isBoundIn(Ev,FrNm) then scanFieldExp(H,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .cThrw(_,Tk,X,_) => valof{
      scanFieldExp(Tk,FrNm,Ix,TokOpt,InTry,St);
      scanFieldExp(X,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .cValof(_,A,_) => scanFieldAct(A,FrNm,Ix,TokOpt,InTry,St)
    | _ default => ()
  }

  scanFieldAct:(aAction,string,integer,option[string],boolean,ref fieldStats) => ().
  scanFieldAct(A,FrNm,Ix,TokOpt,InTry,St) => case A in {
    | .aAsgn(_,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),Val) where FN == FrNm && FI == Ix => valof{
      if .some(_) .= TokOpt then
        St := ((St!).bad = .true)
      else
        St := ((St!).written = .true);
      scanFieldExp(Val,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aThrw(_,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),.cTerm(_,BNm,_,[]))
        where FN == FrNm && FI == Ix && .some(BNm) .= TokOpt && ~InTry => ()
    | .aSeq(_,L,R) => valof{
      scanFieldAct(L,FrNm,Ix,TokOpt,InTry,St);
      case L in {
        | .aDefn(_,P,_) where isBoundIn(P,FrNm) do {}
        | .aMatch(_,P,_) where isBoundIn(P,FrNm) do {}
        | _ do scanFieldAct(R,FrNm,Ix,TokOpt,InTry,St)
      };
      valis ()
    }
    | .aLbld(_,_,Inn) => scanFieldAct(Inn,FrNm,Ix,TokOpt,InTry,St)
    | .aValis(_,E) => scanFieldExp(E,FrNm,Ix,TokOpt,InTry,St)
    | .aDo(_,E) => scanFieldExp(E,FrNm,Ix,TokOpt,InTry,St)
    | .aSetNth(_,R,_,V) => valof{ scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(V,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .aDefn(_,_,E) => scanFieldExp(E,FrNm,Ix,TokOpt,InTry,St)
    | .aMatch(_,_,E) => scanFieldExp(E,FrNm,Ix,TokOpt,InTry,St)
    | .aAsgn(_,L,R) => valof{ scanFieldExp(L,FrNm,Ix,TokOpt,InTry,St); scanFieldExp(R,FrNm,Ix,TokOpt,InTry,St); valis () }
    | .aCase(_,G,Cs,D) => valof{
      scanFieldExp(G,FrNm,Ix,TokOpt,InTry,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,FrNm) then scanFieldAct(R,FrNm,Ix,TokOpt,InTry,St) };
      scanFieldAct(D,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aIxCase(_,G,Cs,D) => valof{
      scanFieldExp(G,FrNm,Ix,TokOpt,InTry,St);
      for (_,P,R) in Cs do { if ~isBoundIn(P,FrNm) then scanFieldAct(R,FrNm,Ix,TokOpt,InTry,St) };
      scanFieldAct(D,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aIftte(_,G,T,E) => valof{
      scanFieldExp(G,FrNm,Ix,TokOpt,InTry,St);
      scanFieldAct(T,FrNm,Ix,TokOpt,InTry,St);
      scanFieldAct(E,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aWhile(_,G,B) => valof{
      -- Disallow promoted cell mutations or break throws inside nested .aWhile.
      scanFieldExp(G,FrNm,Ix,TokOpt,.true,St);
      scanFieldAct(B,FrNm,Ix,TokOpt,.true,St);
      valis ()
    }
    | .aTry(_,B,Tk,Ev,H) => valof{
      if ~isBoundIn(Tk,FrNm) then scanFieldAct(B,FrNm,Ix,TokOpt,.true,St);
      if ~isBoundIn(Tk,FrNm) && ~isBoundIn(Ev,FrNm) then scanFieldAct(H,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aThrw(_,Tk,E) => valof{
      scanFieldExp(Tk,FrNm,Ix,TokOpt,InTry,St);
      scanFieldExp(E,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aLtt(_,V,B,Inn) => valof{
      scanFieldExp(B,FrNm,Ix,TokOpt,InTry,St);
      if vName(V) ~= FrNm then scanFieldAct(Inn,FrNm,Ix,TokOpt,InTry,St);
      valis ()
    }
    | .aVarNme(_,_,V,Inn) => valof{ scanFieldExp(V,FrNm,Ix,TokOpt,InTry,St); scanFieldAct(Inn,FrNm,Ix,TokOpt,InTry,St); valis () }
    | _ default => ()
  }

  -- Check whether LamAct mutates any promoted cell inside a nested .aWhile/.aTry/.cValof
  -- (which our straight-line CPS rewriter does not descend into).
  hasComplexUseAct:(aAction,string,set[integer]) => boolean.
  hasComplexUseAct(A,FrNm,PromoIxs) => case A in {
    | .aWhile(_,G,B) => mentionsAnyFieldExp(G,FrNm,PromoIxs) || mentionsAnyFieldAct(B,FrNm,PromoIxs)
    | .aTry(_,B,_,_,H) => mentionsAnyFieldAct(B,FrNm,PromoIxs) || mentionsAnyFieldAct(H,FrNm,PromoIxs)
    | .aSeq(_,L,R) => hasComplexUseAct(L,FrNm,PromoIxs) || hasComplexUseAct(R,FrNm,PromoIxs)
    | .aLbld(_,_,Inn) => hasComplexUseAct(Inn,FrNm,PromoIxs)
    | .aIftte(_,G,T,E) => hasComplexUseExp(G,FrNm,PromoIxs) || hasComplexUseAct(T,FrNm,PromoIxs) || hasComplexUseAct(E,FrNm,PromoIxs)
    | .aCase(_,G,Cs,D) => hasComplexUseExp(G,FrNm,PromoIxs) || hasComplexCasesA(Cs,FrNm,PromoIxs) || hasComplexUseAct(D,FrNm,PromoIxs)
    | .aIxCase(_,G,Cs,D) => hasComplexUseExp(G,FrNm,PromoIxs) || hasComplexCasesA(Cs,FrNm,PromoIxs) || hasComplexUseAct(D,FrNm,PromoIxs)
    | .aLtt(_,_,B,Inn) => hasComplexUseExp(B,FrNm,PromoIxs) || hasComplexUseAct(Inn,FrNm,PromoIxs)
    | .aDefn(_,_,E) => hasComplexUseExp(E,FrNm,PromoIxs)
    | .aMatch(_,_,E) => hasComplexUseExp(E,FrNm,PromoIxs)
    | .aAsgn(_,L,R) => hasComplexUseExp(L,FrNm,PromoIxs) || hasComplexUseExp(R,FrNm,PromoIxs)
    | .aDo(_,E) => hasComplexUseExp(E,FrNm,PromoIxs)
    | .aValis(_,E) => hasComplexUseExp(E,FrNm,PromoIxs)
    | .aSetNth(_,R,_,V) => hasComplexUseExp(R,FrNm,PromoIxs) || hasComplexUseExp(V,FrNm,PromoIxs)
    | .aThrw(_,Tk,E) => hasComplexUseExp(Tk,FrNm,PromoIxs) || hasComplexUseExp(E,FrNm,PromoIxs)
    | .aVarNme(_,_,V,Inn) => hasComplexUseExp(V,FrNm,PromoIxs) || hasComplexUseAct(Inn,FrNm,PromoIxs)
    | _ default => .false
  }

  hasComplexCasesA:(cons[cCase[aAction]],string,set[integer]) => boolean.
  hasComplexCasesA([],_,_) => .false.
  hasComplexCasesA([(_,_,R),..Cs],FrNm,PromoIxs) =>
    hasComplexUseAct(R,FrNm,PromoIxs) || hasComplexCasesA(Cs,FrNm,PromoIxs).

  hasComplexCasesE:(cons[cCase[cExp]],string,set[integer]) => boolean.
  hasComplexCasesE([],_,_) => .false.
  hasComplexCasesE([(_,_,R),..Cs],FrNm,PromoIxs) =>
    hasComplexUseExp(R,FrNm,PromoIxs) || hasComplexCasesE(Cs,FrNm,PromoIxs).

  hasComplexUseExp:(cExp,string,set[integer]) => boolean.
  hasComplexUseExp(E,FrNm,PromoIxs) => case E in {
    | .cValof(_,A,_) => mentionsAnyFieldAct(A,FrNm,PromoIxs)
    | .cTerm(_,_,_,Args) => anyComplexExp(Args,FrNm,PromoIxs)
    | .cNth(_,R,_,_) => hasComplexUseExp(R,FrNm,PromoIxs)
    | .cSetNth(_,R,_,V) => hasComplexUseExp(R,FrNm,PromoIxs) || hasComplexUseExp(V,FrNm,PromoIxs)
    | .cClos(_,_,_,Fr,_) => hasComplexUseExp(Fr,FrNm,PromoIxs)
    | .cCel(_,X,_) => hasComplexUseExp(X,FrNm,PromoIxs)
    | .cGet(_,X,_) => hasComplexUseExp(X,FrNm,PromoIxs)
    | .cCall(_,_,Args,_) => anyComplexExp(Args,FrNm,PromoIxs)
    | .cOCall(_,Op,Args,_) => hasComplexUseExp(Op,FrNm,PromoIxs) || anyComplexExp(Args,FrNm,PromoIxs)
    | .cECall(_,_,Args,_) => anyComplexExp(Args,FrNm,PromoIxs)
    | .cXECall(_,_,Args,_,Tk) => anyComplexExp(Args,FrNm,PromoIxs) || hasComplexUseExp(Tk,FrNm,PromoIxs)
    | .cSeq(_,L,R) => hasComplexUseExp(L,FrNm,PromoIxs) || hasComplexUseExp(R,FrNm,PromoIxs)
    | .cCnj(_,L,R) => hasComplexUseExp(L,FrNm,PromoIxs) || hasComplexUseExp(R,FrNm,PromoIxs)
    | .cDsj(_,L,R) => hasComplexUseExp(L,FrNm,PromoIxs) || hasComplexUseExp(R,FrNm,PromoIxs)
    | .cNeg(_,R) => hasComplexUseExp(R,FrNm,PromoIxs)
    | .cCnd(_,G,L,R) => hasComplexUseExp(G,FrNm,PromoIxs) || hasComplexUseExp(L,FrNm,PromoIxs) || hasComplexUseExp(R,FrNm,PromoIxs)
    | .cLtt(_,_,B,Inn) => hasComplexUseExp(B,FrNm,PromoIxs) || hasComplexUseExp(Inn,FrNm,PromoIxs)
    | .cCase(_,G,Cs,D,_) => hasComplexUseExp(G,FrNm,PromoIxs) || hasComplexCasesE(Cs,FrNm,PromoIxs) || hasComplexUseExp(D,FrNm,PromoIxs)
    | .cIxCase(_,G,Cs,D,_) => hasComplexUseExp(G,FrNm,PromoIxs) || hasComplexCasesE(Cs,FrNm,PromoIxs) || hasComplexUseExp(D,FrNm,PromoIxs)
    | .cMatch(_,_,X) => hasComplexUseExp(X,FrNm,PromoIxs)
    | .cTry(_,B,_,_,H,_) => mentionsAnyFieldExp(B,FrNm,PromoIxs) || mentionsAnyFieldExp(H,FrNm,PromoIxs)
    | .cThrw(_,Tk,X,_) => hasComplexUseExp(Tk,FrNm,PromoIxs) || hasComplexUseExp(X,FrNm,PromoIxs)
    | _ default => .false
  }

  anyComplexExp:(cons[cExp],string,set[integer]) => boolean.
  anyComplexExp([],_,_) => .false.
  anyComplexExp([E,..Es],FrNm,PromoIxs) => hasComplexUseExp(E,FrNm,PromoIxs) || anyComplexExp(Es,FrNm,PromoIxs).

  mentionsAnyFieldExp:(cExp,string,set[integer]) => boolean.
  mentionsAnyFieldExp(E,FrNm,Ixs) => case E in {
    | .cNth(_,.cVar(_,.cV(FN,_)),FI,_) where FN == FrNm && FI .<. Ixs => .true
    | .cTerm(_,_,_,Args) => anyMentionsFieldExp(Args,FrNm,Ixs)
    | .cNth(_,R,_,_) => mentionsAnyFieldExp(R,FrNm,Ixs)
    | .cSetNth(_,R,_,V) => mentionsAnyFieldExp(R,FrNm,Ixs) || mentionsAnyFieldExp(V,FrNm,Ixs)
    | .cClos(_,_,_,Fr,_) => mentionsAnyFieldExp(Fr,FrNm,Ixs)
    | .cCel(_,X,_) => mentionsAnyFieldExp(X,FrNm,Ixs)
    | .cGet(_,X,_) => mentionsAnyFieldExp(X,FrNm,Ixs)
    | .cCall(_,_,Args,_) => anyMentionsFieldExp(Args,FrNm,Ixs)
    | .cOCall(_,Op,Args,_) => mentionsAnyFieldExp(Op,FrNm,Ixs) || anyMentionsFieldExp(Args,FrNm,Ixs)
    | .cECall(_,_,Args,_) => anyMentionsFieldExp(Args,FrNm,Ixs)
    | .cXECall(_,_,Args,_,Tk) => anyMentionsFieldExp(Args,FrNm,Ixs) || mentionsAnyFieldExp(Tk,FrNm,Ixs)
    | .cSeq(_,L,R) => mentionsAnyFieldExp(L,FrNm,Ixs) || mentionsAnyFieldExp(R,FrNm,Ixs)
    | .cCnj(_,L,R) => mentionsAnyFieldExp(L,FrNm,Ixs) || mentionsAnyFieldExp(R,FrNm,Ixs)
    | .cDsj(_,L,R) => mentionsAnyFieldExp(L,FrNm,Ixs) || mentionsAnyFieldExp(R,FrNm,Ixs)
    | .cNeg(_,R) => mentionsAnyFieldExp(R,FrNm,Ixs)
    | .cCnd(_,G,L,R) => mentionsAnyFieldExp(G,FrNm,Ixs) || mentionsAnyFieldExp(L,FrNm,Ixs) || mentionsAnyFieldExp(R,FrNm,Ixs)
    | .cLtt(_,V,B,Inn) => mentionsAnyFieldExp(B,FrNm,Ixs) || (vName(V) ~= FrNm && mentionsAnyFieldExp(Inn,FrNm,Ixs))
    | .cCase(_,G,Cs,D,_) => mentionsAnyFieldExp(G,FrNm,Ixs) || anyMentionsCasesE(Cs,FrNm,Ixs) || mentionsAnyFieldExp(D,FrNm,Ixs)
    | .cIxCase(_,G,Cs,D,_) => mentionsAnyFieldExp(G,FrNm,Ixs) || anyMentionsCasesE(Cs,FrNm,Ixs) || mentionsAnyFieldExp(D,FrNm,Ixs)
    | .cMatch(_,_,X) => mentionsAnyFieldExp(X,FrNm,Ixs)
    | .cTry(_,B,_,_,H,_) => mentionsAnyFieldExp(B,FrNm,Ixs) || mentionsAnyFieldExp(H,FrNm,Ixs)
    | .cThrw(_,Tk,X,_) => mentionsAnyFieldExp(Tk,FrNm,Ixs) || mentionsAnyFieldExp(X,FrNm,Ixs)
    | .cValof(_,A,_) => mentionsAnyFieldAct(A,FrNm,Ixs)
    | _ default => .false
  }

  anyMentionsFieldExp:(cons[cExp],string,set[integer]) => boolean.
  anyMentionsFieldExp([],_,_) => .false.
  anyMentionsFieldExp([E,..Es],FrNm,Ixs) => mentionsAnyFieldExp(E,FrNm,Ixs) || anyMentionsFieldExp(Es,FrNm,Ixs).

  anyMentionsCasesE:(cons[cCase[cExp]],string,set[integer]) => boolean.
  anyMentionsCasesE([],_,_) => .false.
  anyMentionsCasesE([(_,P,R),..Cs],FrNm,Ixs) =>
    (~isBoundIn(P,FrNm) && mentionsAnyFieldExp(R,FrNm,Ixs)) || anyMentionsCasesE(Cs,FrNm,Ixs).

  anyMentionsCasesA:(cons[cCase[aAction]],string,set[integer]) => boolean.
  anyMentionsCasesA([],_,_) => .false.
  anyMentionsCasesA([(_,P,R),..Cs],FrNm,Ixs) =>
    (~isBoundIn(P,FrNm) && mentionsAnyFieldAct(R,FrNm,Ixs)) || anyMentionsCasesA(Cs,FrNm,Ixs).

  mentionsAnyFieldAct:(aAction,string,set[integer]) => boolean.
  mentionsAnyFieldAct(A,FrNm,Ixs) => case A in {
    | .aSeq(_,L,R) => mentionsAnyFieldAct(L,FrNm,Ixs) || mentionsAnyFieldAct(R,FrNm,Ixs)
    | .aLbld(_,_,Inn) => mentionsAnyFieldAct(Inn,FrNm,Ixs)
    | .aValis(_,E) => mentionsAnyFieldExp(E,FrNm,Ixs)
    | .aDo(_,E) => mentionsAnyFieldExp(E,FrNm,Ixs)
    | .aSetNth(_,R,_,V) => mentionsAnyFieldExp(R,FrNm,Ixs) || mentionsAnyFieldExp(V,FrNm,Ixs)
    | .aDefn(_,_,E) => mentionsAnyFieldExp(E,FrNm,Ixs)
    | .aMatch(_,_,E) => mentionsAnyFieldExp(E,FrNm,Ixs)
    | .aAsgn(_,L,R) => mentionsAnyFieldExp(L,FrNm,Ixs) || mentionsAnyFieldExp(R,FrNm,Ixs)
    | .aCase(_,G,Cs,D) => mentionsAnyFieldExp(G,FrNm,Ixs) || anyMentionsCasesA(Cs,FrNm,Ixs) || mentionsAnyFieldAct(D,FrNm,Ixs)
    | .aIxCase(_,G,Cs,D) => mentionsAnyFieldExp(G,FrNm,Ixs) || anyMentionsCasesA(Cs,FrNm,Ixs) || mentionsAnyFieldAct(D,FrNm,Ixs)
    | .aIftte(_,G,T,E) => mentionsAnyFieldExp(G,FrNm,Ixs) || mentionsAnyFieldAct(T,FrNm,Ixs) || mentionsAnyFieldAct(E,FrNm,Ixs)
    | .aWhile(_,G,B) => mentionsAnyFieldExp(G,FrNm,Ixs) || mentionsAnyFieldAct(B,FrNm,Ixs)
    | .aTry(_,B,_,_,H) => mentionsAnyFieldAct(B,FrNm,Ixs) || mentionsAnyFieldAct(H,FrNm,Ixs)
    | .aThrw(_,Tk,E) => mentionsAnyFieldExp(Tk,FrNm,Ixs) || mentionsAnyFieldExp(E,FrNm,Ixs)
    | .aLtt(_,V,B,Inn) => mentionsAnyFieldExp(B,FrNm,Ixs) || (vName(V) ~= FrNm && mentionsAnyFieldAct(Inn,FrNm,Ixs))
    | .aVarNme(_,_,V,Inn) => mentionsAnyFieldExp(V,FrNm,Ixs) || mentionsAnyFieldAct(Inn,FrNm,Ixs)
    | _ default => .false
  }

  -- Check that a loop body does not contain .aBreak targeting an outer label or .aValis.
  hasNonLocalExit:(aAction) => boolean.
  hasNonLocalExit(A) => case A in {
    | .aBreak(_,_) => .true
    | .aValis(_,_) => .true
    | .aSeq(_,L,R) => hasNonLocalExit(L) || hasNonLocalExit(R)
    | .aLbld(_,_,Inn) => hasNonLocalExit(Inn)
    | .aCase(_,_,Cs,D) => anyNonLocalCases(Cs) || hasNonLocalExit(D)
    | .aIxCase(_,_,Cs,D) => anyNonLocalCases(Cs) || hasNonLocalExit(D)
    | .aIftte(_,_,T,E) => hasNonLocalExit(T) || hasNonLocalExit(E)
    | .aWhile(_,_,B) => hasNonLocalExit(B)
    | .aTry(_,B,_,_,H) => hasNonLocalExit(B) || hasNonLocalExit(H)
    | .aLtt(_,_,_,Inn) => hasNonLocalExit(Inn)
    | .aVarNme(_,_,_,Inn) => hasNonLocalExit(Inn)
    | _ default => .false
  }

  anyNonLocalCases:(cons[cCase[aAction]]) => boolean.
  anyNonLocalCases([]) => .false.
  anyNonLocalCases([(_,_,R),..Cs]) => hasNonLocalExit(R) || anyNonLocalCases(Cs).

  -- Rewrite expressions inside LamAct substituting promoted cell reads and invariant fields.
  rwLoopExp:(cExp,string,map[integer,cV],map[integer,cV]) => cExp.
  rwLoopExp(E,FrNm,InvarMap,StateMap) => case E in {
    | .cGet(Lc,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),_) where FN == FrNm && SV ?= StateMap[FI] =>
      .cVar(Lc,SV)
    | .cNth(Lc,.cVar(_,.cV(FN,_)),FI,_) where FN == FrNm && IV ?= InvarMap[FI] =>
      .cVar(Lc,IV)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>rwLoopExp(A,FrNm,InvarMap,StateMap)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,rwLoopExp(R,FrNm,InvarMap,StateMap),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,rwLoopExp(R,FrNm,InvarMap,StateMap),Ix,rwLoopExp(V,FrNm,InvarMap,StateMap))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,rwLoopExp(Fr,FrNm,InvarMap,StateMap),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,rwLoopExp(X,FrNm,InvarMap,StateMap),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,rwLoopExp(X,FrNm,InvarMap,StateMap),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,rwLoopExp(X,FrNm,InvarMap,StateMap),Tp)
    | .cSvSet(Lc,L,R) => .cSvSet(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>rwLoopExp(A,FrNm,InvarMap,StateMap)),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,rwLoopExp(Op,FrNm,InvarMap,StateMap),Args//((A)=>rwLoopExp(A,FrNm,InvarMap,StateMap)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>rwLoopExp(A,FrNm,InvarMap,StateMap)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>rwLoopExp(A,FrNm,InvarMap,StateMap)),Tp,rwLoopExp(Tk,FrNm,InvarMap,StateMap))
    | .cSeq(Lc,L,R) => .cSeq(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .cCnj(Lc,L,R) => .cCnj(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .cDsj(Lc,L,R) => .cDsj(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .cNeg(Lc,R) => .cNeg(Lc,rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,rwLoopExp(B,FrNm,InvarMap,StateMap),rwLoopExp(Inn,FrNm,InvarMap,StateMap))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),
        Cs//((CL,P,R))=>(CL,P,rwLoopExp(R,FrNm,InvarMap,StateMap)),
        rwLoopExp(D,FrNm,InvarMap,StateMap),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),
        Cs//((CL,P,R))=>(CL,P,rwLoopExp(R,FrNm,InvarMap,StateMap)),
        rwLoopExp(D,FrNm,InvarMap,StateMap),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,rwLoopExp(X,FrNm,InvarMap,StateMap))
    | .cResum(Lc,L,R,Tp) => .cResum(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap),Tp)
    | .cSusp(Lc,L,R,Tp) => .cSusp(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap),Tp)
    | .cVarNme(Lc,N,V,X) => .cVarNme(Lc,N,rwLoopExp(V,FrNm,InvarMap,StateMap),rwLoopExp(X,FrNm,InvarMap,StateMap))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => .cTry(Lc,rwLoopExp(B,FrNm,InvarMap,StateMap),Tk,Ev,rwLoopExp(H,FrNm,InvarMap,StateMap),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,rwLoopExp(Tk,FrNm,InvarMap,StateMap),rwLoopExp(X,FrNm,InvarMap,StateMap),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,rwLoopActPlain(A,FrNm,InvarMap,StateMap),Tp)
    | _ default => E
  }

  rwLoopActPlain:(aAction,string,map[integer,cV],map[integer,cV]) => aAction.
  rwLoopActPlain(A,FrNm,InvarMap,StateMap) => case A in {
    | .aSeq(Lc,L,R) => .aSeq(Lc,rwLoopActPlain(L,FrNm,InvarMap,StateMap),rwLoopActPlain(R,FrNm,InvarMap,StateMap))
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,rwLoopActPlain(Inn,FrNm,InvarMap,StateMap))
    | .aValis(Lc,E) => .aValis(Lc,rwLoopExp(E,FrNm,InvarMap,StateMap))
    | .aDo(Lc,E) => .aDo(Lc,rwLoopExp(E,FrNm,InvarMap,StateMap))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,rwLoopExp(R,FrNm,InvarMap,StateMap),Ix,rwLoopExp(V,FrNm,InvarMap,StateMap))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,rwLoopExp(E,FrNm,InvarMap,StateMap))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,rwLoopExp(E,FrNm,InvarMap,StateMap))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,rwLoopExp(L,FrNm,InvarMap,StateMap),rwLoopExp(R,FrNm,InvarMap,StateMap))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),
        Cs//((CL,P,R))=>(CL,P,rwLoopActPlain(R,FrNm,InvarMap,StateMap)),
        rwLoopActPlain(D,FrNm,InvarMap,StateMap))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),
        Cs//((CL,P,R))=>(CL,P,rwLoopActPlain(R,FrNm,InvarMap,StateMap)),
        rwLoopActPlain(D,FrNm,InvarMap,StateMap))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),rwLoopActPlain(T,FrNm,InvarMap,StateMap),rwLoopActPlain(E,FrNm,InvarMap,StateMap))
    | .aWhile(Lc,G,B) => .aWhile(Lc,rwLoopExp(G,FrNm,InvarMap,StateMap),rwLoopActPlain(B,FrNm,InvarMap,StateMap))
    | .aTry(Lc,B,Tk,Ev,H) => .aTry(Lc,rwLoopActPlain(B,FrNm,InvarMap,StateMap),Tk,Ev,rwLoopActPlain(H,FrNm,InvarMap,StateMap))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,rwLoopExp(Tk,FrNm,InvarMap,StateMap),rwLoopExp(E,FrNm,InvarMap,StateMap))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,rwLoopExp(B,FrNm,InvarMap,StateMap),rwLoopActPlain(Inn,FrNm,InvarMap,StateMap))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,rwLoopExp(V,FrNm,InvarMap,StateMap),rwLoopActPlain(Inn,FrNm,InvarMap,StateMap))
    | _ default => A
  }

  -- Flatten an action sequence into a flat list of actions (keeping .aLtt nested).
  flattenSeq:(aAction) => cons[aAction].
  flattenSeq(.aSeq(_,L,R)) => flattenSeq(L) ++ flattenSeq(R).
  flattenSeq(.aNop(_)) => [].
  flattenSeq(A) => [A].

  -- CPS rewriter over a flat action list with promoted cell state and break interception.
  rwLoopList:(cons[aAction],string,option[integer],map[integer,cV],map[integer,ltipe],map[integer,cV],
      (option[locn],map[integer,cV])=>aAction,
      (option[locn],map[integer,cV])=>aAction,
      ref integer,ref boolean) => aAction.
  rwLoopList([],_,_,_,_,StMap,_,LoopCont,_,_) => LoopCont(.none,StMap).
  rwLoopList([A,..Rest],FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok) => valof{
    if ~(Ok!) then valis .aNop(.none);
    case A in {
      | .aAsgn(Lc,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),Val)
          where FN == FrNm && .some(ElTp) .= CellTps[FI] do {
        NVal = rwLoopExp(Val,FrNm,InvarMap,StMap);
        NV = genVar("lp_s"++disp(FI),ElTp);
        NSt = StMap[FI->NV];
        Tail = isEmpty(Rest)
          ?? LoopCont(Lc,NSt)
          || rwLoopList(Rest,FrNm,TokIdx,InvarMap,CellTps,NSt,ExitCont,LoopCont,Budget,Ok);
        valis .aLtt(Lc,NV,NVal,Tail)
      }
      | .aThrw(Lc,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),.cTerm(_,BNm,_,[]))
          where FN == FrNm && .some(FI) .= TokIdx && BNm == loopBreakLbl do
        valis ExitCont(Lc,StMap)
      | .aDefn(Lc,P,E) do {
        NE = rwLoopExp(E,FrNm,InvarMap,StMap);
        Tail = isEmpty(Rest)
          ?? LoopCont(Lc,StMap)
          || rwLoopList(Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aSeq(Lc,.aDefn(Lc,P,NE),Tail)
      }
      | .aMatch(Lc,P,E) do {
        NE = rwLoopExp(E,FrNm,InvarMap,StMap);
        Tail = isEmpty(Rest)
          ?? LoopCont(Lc,StMap)
          || rwLoopList(Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aSeq(Lc,.aMatch(Lc,P,NE),Tail)
      }
      | .aLtt(Lc,V,B,Inn) do {
        NB = rwLoopExp(B,FrNm,InvarMap,StMap);
        Tail = rwLoopList(flattenSeq(Inn)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aLtt(Lc,V,NB,Tail)
      }
      | .aIftte(Lc,G,T,E) do {
        if ~isEmpty(Rest) then {
          if Budget! =< 0 then { Ok := .false; valis .aNop(Lc) };
          Budget := Budget! - 1;
        };
        NG = rwLoopExp(G,FrNm,InvarMap,StMap);
        NT = rwLoopList(flattenSeq(T)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        NE = rwLoopList(flattenSeq(E)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aIftte(Lc,NG,NT,NE)
      }
      | .aCase(Lc,G,Cs,D) do {
        if ~isEmpty(Rest) then {
          if Budget! =< 0 then { Ok := .false; valis .aNop(Lc) };
          Budget := Budget! - 1;
        };
        NG = rwLoopExp(G,FrNm,InvarMap,StMap);
        NCs = Cs//((CL,P,R))=>(CL,P,rwLoopList(flattenSeq(R)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok));
        ND = rwLoopList(flattenSeq(D)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aCase(Lc,NG,NCs,ND)
      }
      | .aIxCase(Lc,G,Cs,D) do {
        if ~isEmpty(Rest) then {
          if Budget! =< 0 then { Ok := .false; valis .aNop(Lc) };
          Budget := Budget! - 1;
        };
        NG = rwLoopExp(G,FrNm,InvarMap,StMap);
        NCs = Cs//((CL,P,R))=>(CL,P,rwLoopList(flattenSeq(R)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok));
        ND = rwLoopList(flattenSeq(D)++Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aIxCase(Lc,NG,NCs,ND)
      }
      | .aLbld(Lc,Lb,Inn) do {
        NA = rwLoopActPlain(A,FrNm,InvarMap,StMap);
        if mentionsAnyFieldAct(A,FrNm,setKeys(CellTps)) then { Ok := .false; valis .aNop(Lc) };
        Tail = isEmpty(Rest)
          ?? LoopCont(Lc,StMap)
          || rwLoopList(Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aSeq(Lc,NA,Tail)
      }
      | _ default do {
        NA = rwLoopActPlain(A,FrNm,InvarMap,StMap);
        Tail = isEmpty(Rest)
          ?? LoopCont(locOf(A),StMap)
          || rwLoopList(Rest,FrNm,TokIdx,InvarMap,CellTps,StMap,ExitCont,LoopCont,Budget,Ok);
        valis .aSeq(locOf(A),NA,Tail)
      }
    }
  }

  setKeys:(map[integer,ltipe]) => set[integer].
  setKeys(Mp) => ixLeft((K,_,Acc)=>Acc \+ K,([]:set[integer]),Mp).

  isLoopBreakHandler:(aAction,string,string) => boolean.
  isLoopBreakHandler(H,EvNm,Lb) => case H in {
    | .aIftte(_,
        .cMatch(_,.cTerm(_,BNm,_,[]),.cVar(_,.cV(E2,_))),
        .aBreak(_,BLb),
        .aAbort(_,_)) where BNm == loopBreakLbl && E2 == EvNm && BLb == Lb => .true
    | .aIftte(_,
        .cMatch(_,.cVar(_,.cV(E2,_)),.cTerm(_,BNm,_,[])),
        .aBreak(_,BLb),
        .aAbort(_,_)) where BNm == loopBreakLbl && E2 == EvNm && BLb == Lb => .true
    | _ default => .false
  }

  -- Extract (OptTkName, OptCall, OptClos) from either a labeled try-catch loop or bare call.
  unwrapLoopStmt:(aAction) => option[(option[string],option[locn],string,cons[cExp],ltipe,string,string,cons[cExp])].
  unwrapLoopStmt(A) => case A in {
    | .aLbld(_,Lb,.aTry(_,Body,.cVar(_,.cV(TkNm,_)),.cVar(_,.cV(EvNm,_)),H))
        where isLoopBreakHandler(H,EvNm,Lb) =>
      extractIterCall(Body,.some(TkNm))
    | _ default => extractIterCall(A,.none)
  }

  extractIterCall:(aAction,option[string]) => option[(option[string],option[locn],string,cons[cExp],ltipe,string,string,cons[cExp])].
  extractIterCall(A,OptTk) => case A in {
    | .aLtt(_,.cV(ClNm,_),.cClos(_,LamNm,_,Fr,_),.aDo(_,.cCall(CLc,IterNm,Args,Tp)))
        where .cTerm(_,_,_,FrEls).=Fr =>
      matchClArg(Args,ClNm) ??
        .some((OptTk,CLc,IterNm,Args,Tp,ClNm,LamNm,FrEls))
        || .none
    | .aSeq(_,.aDefn(_,.cVar(_,.cV(ClNm,_)),.cClos(_,LamNm,_,Fr,_)),.aDo(_,.cCall(CLc,IterNm,Args,Tp)))
        where .cTerm(_,_,_,FrEls).=Fr =>
      matchClArg(Args,ClNm) ??
        .some((OptTk,CLc,IterNm,Args,Tp,ClNm,LamNm,FrEls))
        || .none
    | _ default => .none
  }

  matchClArg:(cons[cExp],string) => boolean.
  matchClArg([],_) => .false.
  matchClArg([.cVar(_,.cV(Nm,_)),.._],ClNm) where Nm == ClNm => .true.
  matchClArg([_,..As],ClNm) => matchClArg(As,ClNm).

  isSimpleInit:(cExp) => boolean.
  isSimpleInit(.cVar(_,_)) => .true.
  isSimpleInit(.cInt(_,_)) => .true.
  isSimpleInit(_) default => .false.

  -- Build exit expression for the promoted mutated cells that are read after the loop.
  buildExitExp:(option[locn],cons[(integer,ltipe)],map[integer,cV]) => option[cExp].
  buildExitExp(_, [], _) => .none.
  buildExitExp(Lc, [(FI,_)], StMap) where SV ?= StMap[FI] => .some(.cVar(Lc,SV)).
  buildExitExp(Lc, Rets, StMap) => valof{
    Els = Rets//((FI,_))=> (SV ?= StMap[FI] ?? .cVar(Lc,SV) || .cVoid(Lc));
    valis .some(.cTerm(Lc,tplLbl(size(Els)),0,Els))
  }

  -- If every use of FrNm.FI in A is .cNth(_, FrNm.FI, SubIx, SubTp) for one constant SubIx,
  -- return .some((SubIx, SubTp)) so the field can be hoisted out of the loop.
  singleNthOf:(aAction,string,integer) => option[(integer,ltipe)].
  singleNthOf(A,FrNm,FI) => valof{
    Bad = ref .false;
    Found = ref (.none:option[(integer,ltipe)]);
    scanSingleNthAct(A,FrNm,FI,Bad,Found);
    valis ((~(Bad!)) ?? Found! || .none)
  }

  recordSingleNth:(integer,ltipe,ref boolean,ref option[(integer,ltipe)]) => ().
  recordSingleNth(SubIx,SubTp,Bad,Found) => valof{
    case Found! in {
      | .none do Found := .some((SubIx,SubTp))
      | .some((PrevIx,_)) where PrevIx == SubIx do {}
      | _ do Bad := .true
    };
    valis ()
  }

  scanSingleNthExp:(cExp,string,integer,ref boolean,ref option[(integer,ltipe)]) => ().
  scanSingleNthExp(E,FrNm,FI,Bad,Found) => valof{
    if Bad! then valis ();
    case E in {
      | .cNth(_,.cNth(_,.cVar(_,.cV(FN,_)),IX,_),SubIx,SubTp) where FN == FrNm && IX == FI do
        recordSingleNth(SubIx,SubTp,Bad,Found)
      | .cNth(_,.cVar(_,.cV(FN,_)),IX,_) where FN == FrNm && IX == FI do
        Bad := .true
      | .cNth(_,.cVar(_,.cV(FN,_)),_,_) where FN == FrNm do {}
      | .cTerm(_,_,_,Args) do for A in Args do scanSingleNthExp(A,FrNm,FI,Bad,Found)
      | .cNth(_,R,_,_) do scanSingleNthExp(R,FrNm,FI,Bad,Found)
      | .cSetNth(_,R,_,V) do { scanSingleNthExp(R,FrNm,FI,Bad,Found); scanSingleNthExp(V,FrNm,FI,Bad,Found) }
      | .cClos(_,_,_,Fr,_) do scanSingleNthExp(Fr,FrNm,FI,Bad,Found)
      | .cCel(_,X,_) do scanSingleNthExp(X,FrNm,FI,Bad,Found)
      | .cGet(_,X,_) do scanSingleNthExp(X,FrNm,FI,Bad,Found)
      | .cCall(_,_,Args,_) do for A in Args do scanSingleNthExp(A,FrNm,FI,Bad,Found)
      | .cOCall(_,Op,Args,_) do { scanSingleNthExp(Op,FrNm,FI,Bad,Found); for A in Args do scanSingleNthExp(A,FrNm,FI,Bad,Found) }
      | .cECall(_,_,Args,_) do for A in Args do scanSingleNthExp(A,FrNm,FI,Bad,Found)
      | .cXECall(_,_,Args,_,Tk) do { for A in Args do scanSingleNthExp(A,FrNm,FI,Bad,Found); scanSingleNthExp(Tk,FrNm,FI,Bad,Found) }
      | .cSeq(_,L,R) do { scanSingleNthExp(L,FrNm,FI,Bad,Found); scanSingleNthExp(R,FrNm,FI,Bad,Found) }
      | .cCnj(_,L,R) do { scanSingleNthExp(L,FrNm,FI,Bad,Found); scanSingleNthExp(R,FrNm,FI,Bad,Found) }
      | .cDsj(_,L,R) do { scanSingleNthExp(L,FrNm,FI,Bad,Found); scanSingleNthExp(R,FrNm,FI,Bad,Found) }
      | .cNeg(_,R) do scanSingleNthExp(R,FrNm,FI,Bad,Found)
      | .cCnd(_,G,L,R) do { scanSingleNthExp(G,FrNm,FI,Bad,Found); scanSingleNthExp(L,FrNm,FI,Bad,Found); scanSingleNthExp(R,FrNm,FI,Bad,Found) }
      | .cLtt(_,V,B,Inn) do { scanSingleNthExp(B,FrNm,FI,Bad,Found); if vName(V) ~= FrNm then scanSingleNthExp(Inn,FrNm,FI,Bad,Found) }
      | .cCase(_,G,Cs,D,_) do {
        scanSingleNthExp(G,FrNm,FI,Bad,Found);
        for (_,P,R) in Cs do if ~isBoundIn(P,FrNm) then scanSingleNthExp(R,FrNm,FI,Bad,Found);
        scanSingleNthExp(D,FrNm,FI,Bad,Found)
      }
      | .cIxCase(_,G,Cs,D,_) do {
        scanSingleNthExp(G,FrNm,FI,Bad,Found);
        for (_,P,R) in Cs do if ~isBoundIn(P,FrNm) then scanSingleNthExp(R,FrNm,FI,Bad,Found);
        scanSingleNthExp(D,FrNm,FI,Bad,Found)
      }
      | .cMatch(_,P,X) do { scanSingleNthExp(P,FrNm,FI,Bad,Found); scanSingleNthExp(X,FrNm,FI,Bad,Found) }
      | .cTry(_,B,Tk,Ev,H,_) do {
        if ~isBoundIn(Tk,FrNm) then scanSingleNthExp(B,FrNm,FI,Bad,Found);
        if ~isBoundIn(Tk,FrNm) && ~isBoundIn(Ev,FrNm) then scanSingleNthExp(H,FrNm,FI,Bad,Found)
      }
      | .cThrw(_,Tk,X,_) do { scanSingleNthExp(Tk,FrNm,FI,Bad,Found); scanSingleNthExp(X,FrNm,FI,Bad,Found) }
      | .cValof(_,A,_) do scanSingleNthAct(A,FrNm,FI,Bad,Found)
      | _ do {}
    };
    valis ()
  }

  scanSingleNthAct:(aAction,string,integer,ref boolean,ref option[(integer,ltipe)]) => ().
  scanSingleNthAct(A,FrNm,FI,Bad,Found) => valof{
    if Bad! then valis ();
    case A in {
      | .aSeq(_,L,R) do {
        scanSingleNthAct(L,FrNm,FI,Bad,Found);
        case L in {
          | .aDefn(_,P,_) where isBoundIn(P,FrNm) do {}
          | .aMatch(_,P,_) where isBoundIn(P,FrNm) do {}
          | _ do scanSingleNthAct(R,FrNm,FI,Bad,Found)
        }
      }
      | .aLbld(_,_,Inn) do scanSingleNthAct(Inn,FrNm,FI,Bad,Found)
      | .aValis(_,E) do scanSingleNthExp(E,FrNm,FI,Bad,Found)
      | .aDo(_,E) do scanSingleNthExp(E,FrNm,FI,Bad,Found)
      | .aSetNth(_,R,_,V) do { scanSingleNthExp(R,FrNm,FI,Bad,Found); scanSingleNthExp(V,FrNm,FI,Bad,Found) }
      | .aDefn(_,_,E) do scanSingleNthExp(E,FrNm,FI,Bad,Found)
      | .aMatch(_,_,E) do scanSingleNthExp(E,FrNm,FI,Bad,Found)
      | .aAsgn(_,L,R) do { scanSingleNthExp(L,FrNm,FI,Bad,Found); scanSingleNthExp(R,FrNm,FI,Bad,Found) }
      | .aCase(_,G,Cs,D) do {
        scanSingleNthExp(G,FrNm,FI,Bad,Found);
        for (_,P,R) in Cs do if ~isBoundIn(P,FrNm) then scanSingleNthAct(R,FrNm,FI,Bad,Found);
        scanSingleNthAct(D,FrNm,FI,Bad,Found)
      }
      | .aIxCase(_,G,Cs,D) do {
        scanSingleNthExp(G,FrNm,FI,Bad,Found);
        for (_,P,R) in Cs do if ~isBoundIn(P,FrNm) then scanSingleNthAct(R,FrNm,FI,Bad,Found);
        scanSingleNthAct(D,FrNm,FI,Bad,Found)
      }
      | .aIftte(_,G,T,E) do { scanSingleNthExp(G,FrNm,FI,Bad,Found); scanSingleNthAct(T,FrNm,FI,Bad,Found); scanSingleNthAct(E,FrNm,FI,Bad,Found) }
      | .aWhile(_,G,B) do { scanSingleNthExp(G,FrNm,FI,Bad,Found); scanSingleNthAct(B,FrNm,FI,Bad,Found) }
      | .aTry(_,B,Tk,Ev,H) do {
        if ~isBoundIn(Tk,FrNm) then scanSingleNthAct(B,FrNm,FI,Bad,Found);
        if ~isBoundIn(Tk,FrNm) && ~isBoundIn(Ev,FrNm) then scanSingleNthAct(H,FrNm,FI,Bad,Found)
      }
      | .aThrw(_,Tk,E) do { scanSingleNthExp(Tk,FrNm,FI,Bad,Found); scanSingleNthExp(E,FrNm,FI,Bad,Found) }
      | .aLtt(_,V,B,Inn) do { scanSingleNthExp(B,FrNm,FI,Bad,Found); if vName(V) ~= FrNm then scanSingleNthAct(Inn,FrNm,FI,Bad,Found) }
      | .aVarNme(_,_,V,Inn) do { scanSingleNthExp(V,FrNm,FI,Bad,Found); scanSingleNthAct(Inn,FrNm,FI,Bad,Found) }
      | _ do {}
    };
    valis ()
  }

  -- Rewrite .cNth(FrNm.FI, SubIx) -> .cVar(IV) when hoisted.
  rwSingleNthExp:(cExp,string,map[integer,(integer,cV)]) => cExp.
  rwSingleNthExp(E,FrNm,Mp) => case E in {
    | .cNth(Lc,.cNth(_,.cVar(_,.cV(FN,_)),FI,_),SubIx,_)
        where FN == FrNm && (SI,IV) ?= Mp[FI] && SubIx == SI => .cVar(Lc,IV)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>rwSingleNthExp(A,FrNm,Mp)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,rwSingleNthExp(R,FrNm,Mp),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,rwSingleNthExp(R,FrNm,Mp),Ix,rwSingleNthExp(V,FrNm,Mp))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,rwSingleNthExp(Fr,FrNm,Mp),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,rwSingleNthExp(X,FrNm,Mp),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,rwSingleNthExp(X,FrNm,Mp),Tp)
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>rwSingleNthExp(A,FrNm,Mp)),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,rwSingleNthExp(Op,FrNm,Mp),Args//((A)=>rwSingleNthExp(A,FrNm,Mp)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>rwSingleNthExp(A,FrNm,Mp)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>rwSingleNthExp(A,FrNm,Mp)),Tp,rwSingleNthExp(Tk,FrNm,Mp))
    | .cSeq(Lc,L,R) => .cSeq(Lc,rwSingleNthExp(L,FrNm,Mp),rwSingleNthExp(R,FrNm,Mp))
    | .cCnj(Lc,L,R) => .cCnj(Lc,rwSingleNthExp(L,FrNm,Mp),rwSingleNthExp(R,FrNm,Mp))
    | .cDsj(Lc,L,R) => .cDsj(Lc,rwSingleNthExp(L,FrNm,Mp),rwSingleNthExp(R,FrNm,Mp))
    | .cNeg(Lc,R) => .cNeg(Lc,rwSingleNthExp(R,FrNm,Mp))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,rwSingleNthExp(G,FrNm,Mp),rwSingleNthExp(L,FrNm,Mp),rwSingleNthExp(R,FrNm,Mp))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,rwSingleNthExp(B,FrNm,Mp),(vName(V)==FrNm ?? Inn || rwSingleNthExp(Inn,FrNm,Mp)))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,rwSingleNthExp(G,FrNm,Mp),Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,FrNm) ?? R || rwSingleNthExp(R,FrNm,Mp))),rwSingleNthExp(D,FrNm,Mp),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,rwSingleNthExp(G,FrNm,Mp),Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,FrNm) ?? R || rwSingleNthExp(R,FrNm,Mp))),rwSingleNthExp(D,FrNm,Mp),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,rwSingleNthExp(X,FrNm,Mp))
    | .cTry(Lc,B,Tk,Ev,H,Tp) =>
      .cTry(Lc,(isBoundIn(Tk,FrNm) ?? B || rwSingleNthExp(B,FrNm,Mp)),Tk,Ev,((isBoundIn(Tk,FrNm) || isBoundIn(Ev,FrNm)) ?? H || rwSingleNthExp(H,FrNm,Mp)),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,rwSingleNthExp(Tk,FrNm,Mp),rwSingleNthExp(X,FrNm,Mp),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,rwSingleNthAct(A,FrNm,Mp),Tp)
    | _ default => E
  }

  rwSingleNthAct:(aAction,string,map[integer,(integer,cV)]) => aAction.
  rwSingleNthAct(A,FrNm,Mp) => case A in {
    | .aSeq(Lc,L,R) => valof{
      NL = rwSingleNthAct(L,FrNm,Mp);
      NR = case L in {
        | .aDefn(_,P,_) where isBoundIn(P,FrNm) => R
        | .aMatch(_,P,_) where isBoundIn(P,FrNm) => R
        | _ default => rwSingleNthAct(R,FrNm,Mp)
      };
      valis .aSeq(Lc,NL,NR)
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,rwSingleNthAct(Inn,FrNm,Mp))
    | .aValis(Lc,E) => .aValis(Lc,rwSingleNthExp(E,FrNm,Mp))
    | .aDo(Lc,E) => .aDo(Lc,rwSingleNthExp(E,FrNm,Mp))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,rwSingleNthExp(R,FrNm,Mp),Ix,rwSingleNthExp(V,FrNm,Mp))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,rwSingleNthExp(E,FrNm,Mp))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,rwSingleNthExp(E,FrNm,Mp))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,rwSingleNthExp(L,FrNm,Mp),rwSingleNthExp(R,FrNm,Mp))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,rwSingleNthExp(G,FrNm,Mp),Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,FrNm) ?? R || rwSingleNthAct(R,FrNm,Mp))),rwSingleNthAct(D,FrNm,Mp))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,rwSingleNthExp(G,FrNm,Mp),Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,FrNm) ?? R || rwSingleNthAct(R,FrNm,Mp))),rwSingleNthAct(D,FrNm,Mp))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,rwSingleNthExp(G,FrNm,Mp),rwSingleNthAct(T,FrNm,Mp),rwSingleNthAct(E,FrNm,Mp))
    | .aWhile(Lc,G,B) => .aWhile(Lc,rwSingleNthExp(G,FrNm,Mp),rwSingleNthAct(B,FrNm,Mp))
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,(isBoundIn(Tk,FrNm) ?? B || rwSingleNthAct(B,FrNm,Mp)),Tk,Ev,((isBoundIn(Tk,FrNm) || isBoundIn(Ev,FrNm)) ?? H || rwSingleNthAct(H,FrNm,Mp)))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,rwSingleNthExp(Tk,FrNm,Mp),rwSingleNthExp(E,FrNm,Mp))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,rwSingleNthExp(B,FrNm,Mp),(vName(V)==FrNm ?? Inn || rwSingleNthAct(Inn,FrNm,Mp)))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,rwSingleNthExp(V,FrNm,Mp),rwSingleNthAct(Inn,FrNm,Mp))
    | _ default => A
  }

  -- Check whether a variable is ever passed a different expression in self-recursive calls.
  isParamRecVaryingExp:(cExp,string,integer,string) => boolean.
  isParamRecVaryingExp(E,FnNm,Ix,PNm) => case E in {
    | .cCall(_,CNm,Args,_) =>
      (CNm == FnNm && .some(Arg) .= Args[Ix] && ~(.cVar(_,.cV(VN,_)).=Arg && VN == PNm)) ||
        anyRecVaryExp(Args,FnNm,Ix,PNm)
    | .cTerm(_,_,_,Args) => anyRecVaryExp(Args,FnNm,Ix,PNm)
    | .cNth(_,R,_,_) => isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .cSetNth(_,R,_,V) => isParamRecVaryingExp(R,FnNm,Ix,PNm) || isParamRecVaryingExp(V,FnNm,Ix,PNm)
    | .cClos(_,_,_,Fr,_) => isParamRecVaryingExp(Fr,FnNm,Ix,PNm)
    | .cCel(_,X,_) => isParamRecVaryingExp(X,FnNm,Ix,PNm)
    | .cGet(_,X,_) => isParamRecVaryingExp(X,FnNm,Ix,PNm)
    | .cOCall(_,Op,Args,_) => isParamRecVaryingExp(Op,FnNm,Ix,PNm) || anyRecVaryExp(Args,FnNm,Ix,PNm)
    | .cECall(_,_,Args,_) => anyRecVaryExp(Args,FnNm,Ix,PNm)
    | .cXECall(_,_,Args,_,Tk) => anyRecVaryExp(Args,FnNm,Ix,PNm) || isParamRecVaryingExp(Tk,FnNm,Ix,PNm)
    | .cSeq(_,L,R) => isParamRecVaryingExp(L,FnNm,Ix,PNm) || isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .cCnj(_,L,R) => isParamRecVaryingExp(L,FnNm,Ix,PNm) || isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .cDsj(_,L,R) => isParamRecVaryingExp(L,FnNm,Ix,PNm) || isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .cNeg(_,R) => isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .cCnd(_,G,L,R) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || isParamRecVaryingExp(L,FnNm,Ix,PNm) || isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .cLtt(_,_,B,Inn) => isParamRecVaryingExp(B,FnNm,Ix,PNm) || isParamRecVaryingExp(Inn,FnNm,Ix,PNm)
    | .cCase(_,G,Cs,D,_) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || anyRecVaryCasesE(Cs,FnNm,Ix,PNm) || isParamRecVaryingExp(D,FnNm,Ix,PNm)
    | .cIxCase(_,G,Cs,D,_) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || anyRecVaryCasesE(Cs,FnNm,Ix,PNm) || isParamRecVaryingExp(D,FnNm,Ix,PNm)
    | .cTry(_,B,_,_,H,_) => isParamRecVaryingExp(B,FnNm,Ix,PNm) || isParamRecVaryingExp(H,FnNm,Ix,PNm)
    | .cThrw(_,Tk,X,_) => isParamRecVaryingExp(Tk,FnNm,Ix,PNm) || isParamRecVaryingExp(X,FnNm,Ix,PNm)
    | .cValof(_,A,_) => isParamRecVaryingAct(A,FnNm,Ix,PNm)
    | _ default => .false
  }

  anyRecVaryExp:(cons[cExp],string,integer,string) => boolean.
  anyRecVaryExp([],_,_,_) => .false.
  anyRecVaryExp([A,..As],FnNm,Ix,PNm) => isParamRecVaryingExp(A,FnNm,Ix,PNm) || anyRecVaryExp(As,FnNm,Ix,PNm).

  anyRecVaryCasesE:(cons[cCase[cExp]],string,integer,string) => boolean.
  anyRecVaryCasesE([],_,_,_) => .false.
  anyRecVaryCasesE([(_,_,R),..Cs],FnNm,Ix,PNm) => isParamRecVaryingExp(R,FnNm,Ix,PNm) || anyRecVaryCasesE(Cs,FnNm,Ix,PNm).

  anyRecVaryCasesA:(cons[cCase[aAction]],string,integer,string) => boolean.
  anyRecVaryCasesA([],_,_,_) => .false.
  anyRecVaryCasesA([(_,_,R),..Cs],FnNm,Ix,PNm) => isParamRecVaryingAct(R,FnNm,Ix,PNm) || anyRecVaryCasesA(Cs,FnNm,Ix,PNm).

  isParamRecVaryingAct:(aAction,string,integer,string) => boolean.
  isParamRecVaryingAct(A,FnNm,Ix,PNm) => case A in {
    | .aSeq(_,L,R) => isParamRecVaryingAct(L,FnNm,Ix,PNm) || isParamRecVaryingAct(R,FnNm,Ix,PNm)
    | .aLbld(_,_,Inn) => isParamRecVaryingAct(Inn,FnNm,Ix,PNm)
    | .aValis(_,E) => isParamRecVaryingExp(E,FnNm,Ix,PNm)
    | .aDo(_,E) => isParamRecVaryingExp(E,FnNm,Ix,PNm)
    | .aSetNth(_,R,_,V) => isParamRecVaryingExp(R,FnNm,Ix,PNm) || isParamRecVaryingExp(V,FnNm,Ix,PNm)
    | .aDefn(_,_,E) => isParamRecVaryingExp(E,FnNm,Ix,PNm)
    | .aMatch(_,_,E) => isParamRecVaryingExp(E,FnNm,Ix,PNm)
    | .aAsgn(_,L,R) => isParamRecVaryingExp(L,FnNm,Ix,PNm) || isParamRecVaryingExp(R,FnNm,Ix,PNm)
    | .aCase(_,G,Cs,D) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || anyRecVaryCasesA(Cs,FnNm,Ix,PNm) || isParamRecVaryingAct(D,FnNm,Ix,PNm)
    | .aIxCase(_,G,Cs,D) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || anyRecVaryCasesA(Cs,FnNm,Ix,PNm) || isParamRecVaryingAct(D,FnNm,Ix,PNm)
    | .aIftte(_,G,T,E) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || isParamRecVaryingAct(T,FnNm,Ix,PNm) || isParamRecVaryingAct(E,FnNm,Ix,PNm)
    | .aWhile(_,G,B) => isParamRecVaryingExp(G,FnNm,Ix,PNm) || isParamRecVaryingAct(B,FnNm,Ix,PNm)
    | .aTry(_,B,_,_,H) => isParamRecVaryingAct(B,FnNm,Ix,PNm) || isParamRecVaryingAct(H,FnNm,Ix,PNm)
    | .aThrw(_,Tk,E) => isParamRecVaryingExp(Tk,FnNm,Ix,PNm) || isParamRecVaryingExp(E,FnNm,Ix,PNm)
    | .aLtt(_,_,B,Inn) => isParamRecVaryingExp(B,FnNm,Ix,PNm) || isParamRecVaryingAct(Inn,FnNm,Ix,PNm)
    | .aVarNme(_,_,V,Inn) => isParamRecVaryingExp(V,FnNm,Ix,PNm) || isParamRecVaryingAct(Inn,FnNm,Ix,PNm)
    | _ default => .false
  }

  -- Drop scalar-constant params that are never modified on self-recursive calls.
  isScalarInit:(cExp) => boolean.
  isScalarInit(.cInt(_,_)) => .true.
  isScalarInit(.cFlt(_,_)) => .true.
  isScalarInit(.cChar(_,_)) => .true.
  isScalarInit(_) default => .false.

  substVarExp:(cExp,map[string,cExp]) => cExp.
  substVarExp(E,Mp) => case E in {
    | .cVar(_,.cV(Nm,_)) where V ?= Mp[Nm] => V
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>substVarExp(A,Mp)),Tp)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>substVarExp(A,Mp)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,substVarExp(R,Mp),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,substVarExp(R,Mp),Ix,substVarExp(V,Mp))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,substVarExp(Fr,Mp),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,substVarExp(X,Mp),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,substVarExp(X,Mp),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,substVarExp(Op,Mp),Args//((A)=>substVarExp(A,Mp)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>substVarExp(A,Mp)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>substVarExp(A,Mp)),Tp,substVarExp(Tk,Mp))
    | .cSeq(Lc,L,R) => .cSeq(Lc,substVarExp(L,Mp),substVarExp(R,Mp))
    | .cCnj(Lc,L,R) => .cCnj(Lc,substVarExp(L,Mp),substVarExp(R,Mp))
    | .cDsj(Lc,L,R) => .cDsj(Lc,substVarExp(L,Mp),substVarExp(R,Mp))
    | .cNeg(Lc,R) => .cNeg(Lc,substVarExp(R,Mp))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,substVarExp(G,Mp),substVarExp(L,Mp),substVarExp(R,Mp))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,substVarExp(B,Mp),substVarExp(Inn,Mp[~vName(V)]))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,substVarExp(G,Mp),Cs//((CL,P,R))=>(CL,P,substVarExp(R,dropExpBound(Mp,P))),substVarExp(D,Mp),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,substVarExp(G,Mp),Cs//((CL,P,R))=>(CL,P,substVarExp(R,dropExpBound(Mp,P))),substVarExp(D,Mp),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,substVarExp(X,Mp))
    | .cTry(Lc,B,Tk,Ev,H,Tp) =>
      .cTry(Lc,substVarExp(B,dropExpBound(Mp,Tk)),Tk,Ev,substVarExp(H,dropExpBound(dropExpBound(Mp,Tk),Ev)),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,substVarExp(Tk,Mp),substVarExp(X,Mp),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,substVarAct(A,Mp),Tp)
    | _ default => E
  }

  substVarAct:(aAction,map[string,cExp]) => aAction.
  substVarAct(A,Mp) => case A in {
    | .aSeq(Lc,L,R) => valof{
      NL = substVarAct(L,Mp);
      Mp1 = case L in {
        | .aDefn(_,P,_) => dropExpBound(Mp,P)
        | .aMatch(_,P,_) => dropExpBound(Mp,P)
        | _ default => Mp
      };
      valis .aSeq(Lc,NL,substVarAct(R,Mp1))
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,substVarAct(Inn,Mp))
    | .aValis(Lc,E) => .aValis(Lc,substVarExp(E,Mp))
    | .aDo(Lc,E) => .aDo(Lc,substVarExp(E,Mp))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,substVarExp(R,Mp),Ix,substVarExp(V,Mp))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,substVarExp(E,Mp))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,substVarExp(E,Mp))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,substVarExp(L,Mp),substVarExp(R,Mp))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,substVarExp(G,Mp),Cs//((CL,P,R))=>(CL,P,substVarAct(R,dropExpBound(Mp,P))),substVarAct(D,Mp))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,substVarExp(G,Mp),Cs//((CL,P,R))=>(CL,P,substVarAct(R,dropExpBound(Mp,P))),substVarAct(D,Mp))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,substVarExp(G,Mp),substVarAct(T,Mp),substVarAct(E,Mp))
    | .aWhile(Lc,G,B) => .aWhile(Lc,substVarExp(G,Mp),substVarAct(B,Mp))
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,substVarAct(B,dropExpBound(Mp,Tk)),Tk,Ev,substVarAct(H,dropExpBound(dropExpBound(Mp,Tk),Ev)))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,substVarExp(Tk,Mp),substVarExp(E,Mp))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,substVarExp(B,Mp),substVarAct(Inn,Mp[~vName(V)]))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,substVarExp(V,Mp),substVarAct(Inn,Mp))
    | _ default => A
  }

  dropExpBound:(map[string,cExp],cExp) => map[string,cExp].
  dropExpBound(Mp,Ptn) => foldLeft((.cV(Nm,_),Acc)=>Acc[~Nm],Mp,ptnVrs(Ptn,[])).

  dropRecArgsExp:(cExp,string,set[integer]) => cExp.
  dropRecArgsExp(E,FnNm,Dead) => case E in {
    | .cCall(Lc,Op,Args,Tp) where Op == FnNm =>
      .cCall(Lc,Op,keepByIdx(Args,Dead,0),Tp)
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>dropRecArgsExp(A,FnNm,Dead)),Tp)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>dropRecArgsExp(A,FnNm,Dead)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,dropRecArgsExp(R,FnNm,Dead),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,dropRecArgsExp(R,FnNm,Dead),Ix,dropRecArgsExp(V,FnNm,Dead))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,dropRecArgsExp(Fr,FnNm,Dead),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,dropRecArgsExp(X,FnNm,Dead),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,dropRecArgsExp(X,FnNm,Dead),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,dropRecArgsExp(Op,FnNm,Dead),Args//((A)=>dropRecArgsExp(A,FnNm,Dead)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>dropRecArgsExp(A,FnNm,Dead)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>dropRecArgsExp(A,FnNm,Dead)),Tp,dropRecArgsExp(Tk,FnNm,Dead))
    | .cSeq(Lc,L,R) => .cSeq(Lc,dropRecArgsExp(L,FnNm,Dead),dropRecArgsExp(R,FnNm,Dead))
    | .cCnj(Lc,L,R) => .cCnj(Lc,dropRecArgsExp(L,FnNm,Dead),dropRecArgsExp(R,FnNm,Dead))
    | .cDsj(Lc,L,R) => .cDsj(Lc,dropRecArgsExp(L,FnNm,Dead),dropRecArgsExp(R,FnNm,Dead))
    | .cNeg(Lc,R) => .cNeg(Lc,dropRecArgsExp(R,FnNm,Dead))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,dropRecArgsExp(G,FnNm,Dead),dropRecArgsExp(L,FnNm,Dead),dropRecArgsExp(R,FnNm,Dead))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,dropRecArgsExp(B,FnNm,Dead),dropRecArgsExp(Inn,FnNm,Dead))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,dropRecArgsExp(G,FnNm,Dead),Cs//((CL,P,R))=>(CL,P,dropRecArgsExp(R,FnNm,Dead)),dropRecArgsExp(D,FnNm,Dead),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,dropRecArgsExp(G,FnNm,Dead),Cs//((CL,P,R))=>(CL,P,dropRecArgsExp(R,FnNm,Dead)),dropRecArgsExp(D,FnNm,Dead),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,dropRecArgsExp(X,FnNm,Dead))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => .cTry(Lc,dropRecArgsExp(B,FnNm,Dead),Tk,Ev,dropRecArgsExp(H,FnNm,Dead),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,dropRecArgsExp(Tk,FnNm,Dead),dropRecArgsExp(X,FnNm,Dead),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,dropRecArgsAct(A,FnNm,Dead),Tp)
    | _ default => E
  }

  dropRecArgsAct:(aAction,string,set[integer]) => aAction.
  dropRecArgsAct(A,FnNm,Dead) => case A in {
    | .aSeq(Lc,L,R) => .aSeq(Lc,dropRecArgsAct(L,FnNm,Dead),dropRecArgsAct(R,FnNm,Dead))
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,dropRecArgsAct(Inn,FnNm,Dead))
    | .aValis(Lc,E) => .aValis(Lc,dropRecArgsExp(E,FnNm,Dead))
    | .aDo(Lc,E) => .aDo(Lc,dropRecArgsExp(E,FnNm,Dead))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,dropRecArgsExp(R,FnNm,Dead),Ix,dropRecArgsExp(V,FnNm,Dead))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,dropRecArgsExp(E,FnNm,Dead))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,dropRecArgsExp(E,FnNm,Dead))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,dropRecArgsExp(L,FnNm,Dead),dropRecArgsExp(R,FnNm,Dead))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,dropRecArgsExp(G,FnNm,Dead),Cs//((CL,P,R))=>(CL,P,dropRecArgsAct(R,FnNm,Dead)),dropRecArgsAct(D,FnNm,Dead))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,dropRecArgsExp(G,FnNm,Dead),Cs//((CL,P,R))=>(CL,P,dropRecArgsAct(R,FnNm,Dead)),dropRecArgsAct(D,FnNm,Dead))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,dropRecArgsExp(G,FnNm,Dead),dropRecArgsAct(T,FnNm,Dead),dropRecArgsAct(E,FnNm,Dead))
    | .aWhile(Lc,G,B) => .aWhile(Lc,dropRecArgsExp(G,FnNm,Dead),dropRecArgsAct(B,FnNm,Dead))
    | .aTry(Lc,B,Tk,Ev,H) => .aTry(Lc,dropRecArgsAct(B,FnNm,Dead),Tk,Ev,dropRecArgsAct(H,FnNm,Dead))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,dropRecArgsExp(Tk,FnNm,Dead),dropRecArgsExp(E,FnNm,Dead))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,dropRecArgsExp(B,FnNm,Dead),dropRecArgsAct(Inn,FnNm,Dead))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,dropRecArgsExp(V,FnNm,Dead),dropRecArgsAct(Inn,FnNm,Dead))
    | _ default => A
  }

  keepByIdx:all t ~~ (cons[t],set[integer],integer) => cons[t].
  keepByIdx([],_,_) => [].
  keepByIdx([X,..Xs],Dead,Ix) =>
    ((Ix .<. Dead) ?? keepByIdx(Xs,Dead,Ix+1) || [X,..keepByIdx(Xs,Dead,Ix+1)]).

  -- Try to rewrite a loop statement into a direct tail-recursive call.
  tryPromoteLoop:(aAction,cons[aAction],boolean,map[string,ltipe],map[string,(cExp,cExp,integer)],map[string,cExp],string,map[string,cDefn],map[string,cDefn],
      ref set[string],ref integer,ref cons[cDefn]) => option[aAction].
  tryPromoteLoop(Stmt,Rest,HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs) => valof{
    if .some((OptTk,CLc,IterNm,CallArgs,CallTp,ClNm,LamNm,FrEls)) .= unwrapLoopStmt(Stmt) then {
      -- Resolve range dispatcher calls when the range is a known positive-step literal.
      if IterDef ?= DefMap[IterNm] &&
          .some(Disp) .= detectRangeDisp(IterDef,DefMap) &&
          size(CallArgs) >= 2 &&
          .some(RA) .= CallArgs[Disp.rangeIdx] &&
          .some((FExp,TExp,StVal)) .= resolveRangeShape(CLc,RA,RangeShapes) &&
          StVal > 0 &&
          .some(FnArg) .= CallArgs[Disp.fnIdx] then {
        NewArgs = [FExp,TExp,.cInt(CLc,StVal),FnArg];
        NewStmt = rewrapLoopStmt(Stmt,CLc,Disp.upName,NewArgs,CallTp);
        valis tryPromoteRangeLoop(NewStmt,Rest,HasOuterLive,SafeCells,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs)
      } else if IterDef ?= DefMap[IterNm] && .some(CInfo) .= detectConsIter(IterDef) then
        valis tryPromoteConsLoop(OptTk,CLc,CInfo,CallArgs,ClNm,LamNm,FrEls,Rest,HasOuterLive,SafeCells,PNm,LocalMap,Used,Counter,NewDefs)
      else
        valis tryPromoteRangeLoop(Stmt,Rest,HasOuterLive,SafeCells,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs)
    };
    valis .none
  }

  -- Use field reads for bound range vars to avoid re-evaluating From/To expressions.
  resolveRangeShape:(option[locn],cExp,map[string,(cExp,cExp,integer)]) => option[(cExp,cExp,integer)].
  resolveRangeShape(_,.cTerm(_,"star.range#range",0,[F,T,.cInt(_,S)]),_) => .some((F,T,S)).
  resolveRangeShape(Lc,RA,Mp) where .cVar(_,.cV(Nm,_)).=RA && (_,_,S) ?= Mp[Nm] =>
    .some((.cNth(Lc,RA,0,.int64),.cNth(Lc,RA,1,.int64),S)).
  resolveRangeShape(_,_,_) default => .none.

  rewrapLoopStmt:(aAction,option[locn],string,cons[cExp],ltipe) => aAction.
  rewrapLoopStmt(.aLbld(LLc,Lb,.aTry(TLc,Body,Tk,Ev,H)),CLc,NewNm,NewArgs,Tp) =>
    .aLbld(LLc,Lb,.aTry(TLc,rewrapIterCall(Body,CLc,NewNm,NewArgs,Tp),Tk,Ev,H)).
  rewrapLoopStmt(A,CLc,NewNm,NewArgs,Tp) => rewrapIterCall(A,CLc,NewNm,NewArgs,Tp).

  rewrapIterCall:(aAction,option[locn],string,cons[cExp],ltipe) => aAction.
  rewrapIterCall(.aLtt(LLc,ClV,Cl,.aDo(DLc,.cCall(_,_, _,_))),CLc,NewNm,NewArgs,Tp) =>
    .aLtt(LLc,ClV,Cl,.aDo(DLc,.cCall(CLc,NewNm,NewArgs,Tp))).
  rewrapIterCall(.aSeq(SLc,.aDefn(DLc,ClP,Cl),.aDo(ALc,.cCall(_,_,_,_))),CLc,NewNm,NewArgs,Tp) =>
    .aSeq(SLc,.aDefn(DLc,ClP,Cl),.aDo(ALc,.cCall(CLc,NewNm,NewArgs,Tp))).
  rewrapIterCall(A,_,_,_,_) default => A.

  tryPromoteConsLoop:(option[string],option[locn],consIterInfo,cons[cExp],string,string,cons[cExp],
      cons[aAction],boolean,map[string,ltipe],string,map[string,cDefn],
      ref set[string],ref integer,ref cons[cDefn]) => option[aAction].
  tryPromoteConsLoop(OptTk,CLc,Info,CallArgs,ClNm,LamNm,FrEls,Rest,HasOuterLive,SafeCells,PNm,LocalMap,Used,Counter,NewDefs) => valof{
    if size(CallArgs) == size(Info.paramTps) &&
        .some(.cVar(_,.cV(FnArgNm,_))) .= CallArgs[Info.fnIdx] &&
        FnArgNm == ClNm &&
        LamDef ?= LocalMap[LamNm] && .prDef(LLc,_,_,[.cV(FrNm,_),.cV(ElParamNm,ElTp)],LamAct) .= LamDef &&
        size(LamDef) =< maxBodySize &&
        ~hasNonLocalExit(LamAct) then {
      TokIdxRef = ref (.none:option[integer]);
      PlansRef = ref ([]:cons[fieldPlan]);
      SeenCells = ref ([]:set[string]);
      ValidRef = ref .true;
      IxRef = ref 0;
      for El in FrEls do {
        FI = IxRef!;
        IxRef := FI + 1;
        case El in {
          | .cVar(_,.cV(ENm,ETp)) do {
            if .some(TkNm) .= OptTk && ENm == TkNm then {
              FSt = ref initFStats;
              scanFieldAct(LamAct,FrNm,FI,.some(loopBreakLbl),.false,FSt);
              if (FSt!).bad || .some(_) .= TokIdxRef! then
                ValidRef := .false
              else {
                TokIdxRef := .some(FI);
                PlansRef := [.fpTok(FI),..PlansRef!];
              }
            } else if .some(CellElTp) .= SafeCells[ENm] then {
              if ENm .<. SeenCells! then
                ValidRef := .false
              else {
                SeenCells := (SeenCells!) \+ ENm;
                FSt = ref initFStats;
                scanFieldAct(LamAct,FrNm,FI,.none,.false,FSt);
                if (FSt!).bad then
                  PlansRef := [.fpInvar(FI,.cV(ENm,ETp)),..PlansRef!]
                else {
                  RSt = ref initCStats;
                  for RA in Rest do scanCellAct(RA,ENm,.false,RSt);
                  IsReadAfter = HasOuterLive || (RSt!).read || (RSt!).bad;
                  PlansRef := [.fpCell(FI,.cV(ENm,ETp),CellElTp,(FSt!).written,IsReadAfter),..PlansRef!];
                }
              }
            } else
              PlansRef := [.fpInvar(FI,.cV(ENm,ETp)),..PlansRef!]
          }
          | _ default do ValidRef := .false
        }
      };

      Plans = reverse(PlansRef!);
      PromoIxs = foldLeft((P,S)=>case P in {
        | .fpCell(FI,_,_,_,_) => S \+ FI
        | _ default => S
      },([]:set[integer]),Plans);

      if ValidRef! && ~hasComplexUseAct(LamAct,FrNm,PromoIxs) then {
        LoopNm = freshLoopName(PNm,LamNm,Used,Counter);
        LV = genVar("lp_lst",.ptr);
        HV = genVar("lp_hd",ElTp);
        TV = genVar("lp_tl",.ptr);

        InvarMapRef = ref ([]:map[integer,cV]);
        CellTpsRef = ref ([]:map[integer,ltipe]);
        InitStMapRef = ref ([]:map[integer,cV]);
        ExtraParamsRef = ref ([]:cons[cV]);
        RetFieldsRef = ref ([]:cons[(integer,ltipe)]);
        CallBindsRef = ref ([]:cons[(cV,cExp)]);
        CallExtraArgsRef = ref ([]:cons[cExp]);
        WriteBacksRef = ref ([]:cons[(cV,integer,ltipe)]);

        for P in Plans do {
          case P in {
            | .fpTok(_) do {}
            | .fpInvar(FI,CV) do {
              IV = genVar("lp_inv"++disp(FI),typeOf(CV));
              InvarMapRef := (InvarMapRef!)[FI->IV];
              ExtraParamsRef := [IV,..ExtraParamsRef!];
              CallExtraArgsRef := [.cVar(CLc,CV),..CallExtraArgsRef!];
            }
            | .fpCell(FI,CV,CellElTp,IsW,IsRA) do {
              SV = genVar("lp_c"++disp(FI),CellElTp);
              CellTpsRef := (CellTpsRef!)[FI->CellElTp];
              InitStMapRef := (InitStMapRef!)[FI->SV];
              ExtraParamsRef := [SV,..ExtraParamsRef!];
              CallBindsRef := [(SV,.cGet(CLc,.cVar(CLc,CV),CellElTp)),..CallBindsRef!];
              CallExtraArgsRef := [.cVar(CLc,SV),..CallExtraArgsRef!];
              if IsW && IsRA then {
                RetFieldsRef := [(FI,CellElTp),..RetFieldsRef!];
                WriteBacksRef := [(CV,FI,CellElTp),..WriteBacksRef!];
              }
            }
          }
        };

        ExtraParams = reverse(ExtraParamsRef!);
        RetFields = reverse(RetFieldsRef!);
        WriteBacks = reverse(WriteBacksRef!);
        CallBinds = reverse(CallBindsRef!);
        CallExtraArgs = reverse(CallExtraArgsRef!);
        AllParams = [LV,..ExtraParams];

        IsFunc = ~isEmpty(RetFields);
        RetTp = case RetFields in {
          | [] => .vdTipe
          | [(_,T)] => T
          | _ default => .tplTipe(RetFields//(((_,T))=>T))
        };
        CallRetTp = (IsFunc ?? RetTp || .vdTipe);
        Budget = ref maxBranchBudget;
        RwOk = ref .true;

        mkRecCall = (Lc,StM) => valof{
          StArgs = Plans//((P)=>case P in {
            | .fpTok(_) => .cVoid(Lc)
            | .fpInvar(FI,_) => (IV ?= (InvarMapRef!)[FI] ?? .cVar(Lc,IV) || valof{ RwOk := .false; valis .cVar(Lc,LV) })
            | .fpCell(FI,_,_,_,_) => (SV ?= StM[FI] ?? .cVar(Lc,SV) || valof{ RwOk := .false; valis .cVar(Lc,LV) })
          }) ^/ ((E)=> ~(.cVoid(_).=E));
          Call = .cCall(Lc,LoopNm,[.cVar(Lc,TV),..StArgs],CallRetTp);
          valis (IsFunc ?? .aValis(Lc,Call) || .aDo(Lc,Call))
        };
        mkExit = (Lc,StM) =>
          (IsFunc && .some(EX) .= buildExitExp(Lc,RetFields,StM))
            ?? .aValis(Lc,EX)
            || .aNop(Lc);

        SubstLam = renameVarAct(LamAct,ElParamNm,HV);
        IterBody = rwLoopList(flattenSeq(SubstLam),FrNm,TokIdxRef!,InvarMapRef!,CellTpsRef!,InitStMapRef!,mkExit,mkRecCall,Budget,RwOk);

        if RwOk! && ~present(IterBody,(X)=>(.cVar(_,.cV(VN,_)).=X && VN == FrNm)) then {
          ConsPtn = .cTerm(LLc,"cons",0,[.cVar(LLc,HV),.cVar(LLc,TV)]);
          NilPtn = .cTerm(LLc,"nil",1,[]);
          if IsFunc && .some(DoneExp) .= buildExitExp(LLc,RetFields,InitStMapRef!) then {
            CsE = [(LLc,ConsPtn,.cValof(LLc,IterBody,RetTp)),(LLc,NilPtn,DoneExp)];
            FnBody = .cIxCase(LLc,.cVar(LLc,LV),CsE,.cAbort(LLc,"cons loop match failure"),RetTp);
            NewDefs := [.fnDef(LLc,LoopNm,.fnTipe(AllParams//typeOf,RetTp),AllParams,FnBody),..NewDefs!];
          } else {
            CsA = [(LLc,ConsPtn,IterBody),(LLc,NilPtn,.aNop(LLc))];
            PrBody = .aIxCase(LLc,.cVar(LLc,LV),CsA,.aAbort(LLc,"cons loop match failure"));
            NewDefs := [.prDef(LLc,LoopNm,.prTipe(AllParams//typeOf),AllParams,PrBody),..NewDefs!];
          };
          PreBindsRef = ref ([]:cons[(cV,cExp)]);
          LRaw = (LR0 ?= CallArgs[Info.listIdx] ?? LR0 || .cTerm(CLc,"nil",1,[]));
          ListArg = isSimpleInit(LRaw) ?? LRaw || valof{
            LVar = genVar("lp_l",.ptr);
            PreBindsRef := [(LVar,LRaw),..PreBindsRef!];
            valis .cVar(CLc,LVar)
          };
          FullCall = .cCall(CLc,LoopNm,[ListArg,..CallExtraArgs],CallRetTp);
          PostAct = case WriteBacks in {
            | [] => .aDo(CLc,FullCall)
            | [(CV,_,CellElTp)] => valof{
              OV = genVar("lp_out",CellElTp);
              valis .aLtt(CLc,OV,FullCall,.aAsgn(CLc,.cVar(CLc,CV),.cVar(CLc,OV)))
            }
            | _ default => valof{
              OV = genVar("lp_out",RetTp);
              valis .aLtt(CLc,OV,FullCall,buildWriteBacks(CLc,OV,WriteBacks,0))
            }
          };
          valis .some(wrapALtts(CLc,reverse(PreBindsRef!)++CallBinds,PostAct))
        }
      }
    };
    valis .none
  }

  tryPromoteRangeLoop:(aAction,cons[aAction],boolean,map[string,ltipe],map[string,cExp],string,map[string,cDefn],map[string,cDefn],
      ref set[string],ref integer,ref cons[cDefn]) => option[aAction].
  tryPromoteRangeLoop(Stmt,Rest,HasOuterLive,SafeCells,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs) => valof{
    if .some((OptTk,CLc,IterNm,CallArgs,_,ClNm,LamNm,FrEls)) .= unwrapLoopStmt(Stmt) &&
        IterDef ?= DefMap[IterNm] && .some(Info) .= detectRangeIter(IterDef) &&
        size(CallArgs) == size(Info.paramTps) &&
        .some(.cVar(_,.cV(FnArgNm,_))) .= CallArgs[Info.fnIdx] &&
        FnArgNm == ClNm &&
        LamDef ?= LocalMap[LamNm] && .prDef(LLc,_,_,[.cV(FrNm,_),.cV(XParamNm,XTp)],LamAct) .= LamDef &&
        size(LamDef) =< maxBodySize &&
        ~hasNonLocalExit(LamAct) then {
      -- Check each free-var slot in FrEls.
      TokIdxRef = ref (.none:option[integer]);
      PlansRef = ref ([]:cons[fieldPlan]);
      SeenCells = ref ([]:set[string]);
      ValidRef = ref .true;
      IxRef = ref 0;
      for El in FrEls do {
        FI = IxRef!;
        IxRef := FI + 1;
        case El in {
          | .cVar(_,.cV(ENm,ETp)) do {
            if .some(TkNm) .= OptTk && ENm == TkNm then {
              FSt = ref initFStats;
              scanFieldAct(LamAct,FrNm,FI,.some(loopBreakLbl),.false,FSt);
              if (FSt!).bad || .some(_) .= TokIdxRef! then
                ValidRef := .false
              else {
                TokIdxRef := .some(FI);
                PlansRef := [.fpTok(FI),..PlansRef!];
              }
            } else if .some(ElTp) .= SafeCells[ENm] then {
              if ENm .<. SeenCells! then
                ValidRef := .false
              else {
                SeenCells := (SeenCells!) \+ ENm;
                FSt = ref initFStats;
                scanFieldAct(LamAct,FrNm,FI,.none,.false,FSt);
                if (FSt!).bad then
                  PlansRef := [.fpInvar(FI,.cV(ENm,ETp)),..PlansRef!]
                else {
                  RSt = ref initCStats;
                  for RA in Rest do scanCellAct(RA,ENm,.false,RSt);
                  IsReadAfter = HasOuterLive || (RSt!).read || (RSt!).bad;
                  PlansRef := [.fpCell(FI,.cV(ENm,ETp),ElTp,(FSt!).written,IsReadAfter),..PlansRef!];
                }
              }
            } else
              PlansRef := [.fpInvar(FI,.cV(ENm,ETp)),..PlansRef!]
          }
          | _ default do ValidRef := .false
        }
      };

      Plans = reverse(PlansRef!);
      -- Bail out if any promoted field is touched inside a nested .aWhile/.aTry/.cValof.
      PromoIxs = foldLeft((P,S)=>case P in {
        | .fpCell(FI,_,_,_,_) => S \+ FI
        | _ default => S
      },([]:set[integer]),Plans);

      if ValidRef! && ~hasComplexUseAct(LamAct,FrNm,PromoIxs) then {
        -- Build parameter lists and maps for the generated tail-recursive loop function.
        LoopNm = freshLoopName(PNm,LamNm,Used,Counter);
        XV = genVar("lp_x",XTp);

        -- Optional runtime Limit and Step params (omitted when constant in iterator or call site).
        LimConstOpt = case Info.limitArg in {
          | .bConst(C) => .some(C)
          | .bParam(LI) where .some(.cInt(LL0,LVal)) .= CallArgs[LI] => .some(.cInt(LL0,LVal))
          | _ default => .none
        };
        StepConstOpt = case Info.stepArg in {
          | .bConst(C) => .some(C)
          | .bParam(SI) where .some(.cInt(SL0,SVal)) .= CallArgs[SI] => .some(.cInt(SL0,SVal))
          | _ default => .none
        };

        LimParamOpt = case LimConstOpt in {
          | .none => .some(genVar("lp_lim",.int64))
          | .some(_) => .none
        };
        StepParamOpt = case StepConstOpt in {
          | .none => .some(genVar("lp_stp",.int64))
          | .some(_) => .none
        };

        LimExp = case LimConstOpt in {
          | .some(C) => C
          | .none where .some(LV) .= LimParamOpt => .cVar(LLc,LV)
        };
        StepExp = case StepConstOpt in {
          | .some(C) => C
          | .none where .some(SV) .= StepParamOpt => .cVar(LLc,SV)
        };

        InvarMapRef = ref ([]:map[integer,cV]);
        SingleNthMapRef = ref ([]:map[integer,(integer,cV)]);
        CellTpsRef = ref ([]:map[integer,ltipe]);
        InitStMapRef = ref ([]:map[integer,cV]);
        ExtraParamsRef = ref ([]:cons[cV]);
        RetFieldsRef = ref ([]:cons[(integer,ltipe)]);
        CallBindsRef = ref ([]:cons[(cV,cExp)]);
        CallExtraArgsRef = ref ([]:cons[cExp]);
        WriteBacksRef = ref ([]:cons[(cV,integer,ltipe)]);
        CellConstMapRef = ref ([]:map[string,cExp]);

        for P in Plans do {
          case P in {
            | .fpTok(_) do {}
            | .fpInvar(FI,CV) do {
              if .some((SubIx,SubTp)) .= singleNthOf(LamAct,FrNm,FI) then {
                IV = genVar("lp_inv"++disp(FI)++"_"++disp(SubIx),SubTp);
                FV = genVar("lp_f"++disp(FI),SubTp);
                SingleNthMapRef := (SingleNthMapRef!)[FI->(SubIx,IV)];
                ExtraParamsRef := [IV,..ExtraParamsRef!];
                CallBindsRef := [(FV,.cNth(CLc,.cVar(CLc,CV),SubIx,SubTp)),..CallBindsRef!];
                CallExtraArgsRef := [.cVar(CLc,FV),..CallExtraArgsRef!];
              } else {
                IV = genVar("lp_inv"++disp(FI),typeOf(CV));
                InvarMapRef := (InvarMapRef!)[FI->IV];
                ExtraParamsRef := [IV,..ExtraParamsRef!];
                CallExtraArgsRef := [.cVar(CLc,CV),..CallExtraArgsRef!];
              }
            }
            | .fpCell(FI,CV,ElTp,IsW,IsRA) do {
              SV = genVar("lp_c"++disp(FI),ElTp);
              CellTpsRef := (CellTpsRef!)[FI->ElTp];
              InitStMapRef := (InitStMapRef!)[FI->SV];
              ExtraParamsRef := [SV,..ExtraParamsRef!];
              CallBindsRef := [(SV,.cGet(CLc,.cVar(CLc,CV),ElTp)),..CallBindsRef!];
              CallExtraArgsRef := [.cVar(CLc,SV),..CallExtraArgsRef!];
              if InitC ?= CellInits[vName(CV)] && isScalarInit(InitC) then
                CellConstMapRef := (CellConstMapRef!)[vName(SV)->InitC];
              if IsW && IsRA then {
                RetFieldsRef := [(FI,ElTp),..RetFieldsRef!];
                WriteBacksRef := [(CV,FI,ElTp),..WriteBacksRef!];
              }
            }
          }
        };

        ExtraParams = reverse(ExtraParamsRef!);
        RetFields = reverse(RetFieldsRef!);
        WriteBacks = reverse(WriteBacksRef!);
        CallBinds = reverse(CallBindsRef!);
        CallExtraArgs = reverse(CallExtraArgsRef!);

        BaseParams = [XV] ++
          (case LimParamOpt in { | .some(LV) => [LV] | .none => [] }) ++
          (case StepParamOpt in { | .some(SV) => [SV] | .none => [] });
        AllParams = BaseParams ++ ExtraParams;

        IsFunc = ~isEmpty(RetFields);
        RetTp = case RetFields in {
          | [] => .vdTipe
          | [(_,T)] => T
          | _ default => .tplTipe(RetFields//(((_,T))=>T))
        };

        CallRetTp = (IsFunc ?? RetTp || .vdTipe);
        mkRecCall = (Lc,StM) => valof{
          NextX = .cECall(Lc,"_int_plus",[.cVar(Lc,XV),StepExp],.int64);
          BaseArgs = [NextX] ++
            (case LimParamOpt in { | .some(LV) => [.cVar(Lc,LV)] | .none => [] }) ++
            (case StepParamOpt in { | .some(SV) => [.cVar(Lc,SV)] | .none => [] });
          StArgs = Plans//((P)=>case P in {
            | .fpTok(_) => .cVoid(Lc)
            | .fpInvar(FI,_) =>
              (IV ?= (InvarMapRef!)[FI] ?? .cVar(Lc,IV)
                || ((_,NV) ?= (SingleNthMapRef!)[FI] ?? .cVar(Lc,NV)
                  || valof{ RwOk := .false; valis .cVar(Lc,XV) }))
            | .fpCell(FI,_,_,_,_) => (SV ?= StM[FI] ?? .cVar(Lc,SV) || valof{ RwOk := .false; valis .cVar(Lc,XV) })
          }) ^/ ((E)=> ~(.cVoid(_).=E));
          Call = .cCall(Lc,LoopNm,BaseArgs++StArgs,CallRetTp);
          valis (IsFunc ?? .aValis(Lc,Call) || .aDo(Lc,Call))
        };
        mkExit = (Lc,StM) =>
          (IsFunc && .some(EX) .= buildExitExp(Lc,RetFields,StM))
            ?? .aValis(Lc,EX)
            || .aNop(Lc);

        -- Rename the iterator parameter XParamNm to XV and hoist single-index field reads.
        InitInvar = InvarMapRef!;
        InitSt = InitStMapRef!;
        SingleNthMap = SingleNthMapRef!;
        HoistedLam = isEmpty(SingleNthMap) ?? LamAct || rwSingleNthAct(LamAct,FrNm,SingleNthMap);
        SubstLam = renameVarAct(HoistedLam,XParamNm,XV);
        Budget = ref maxBranchBudget;
        RwOk = ref .true;
        IterBody = rwLoopList(flattenSeq(SubstLam),FrNm,TokIdxRef!,InitInvar,CellTpsRef!,InitSt,mkExit,mkRecCall,Budget,RwOk);

        if RwOk! && ~present(IterBody,(X)=>(.cVar(_,.cV(VN,_)).=X && VN == FrNm)) then {
          Cond = .cECall(LLc,"_int_lt",[.cVar(LLc,XV),LimExp],.bool);
          -- Build call site arguments first so constant invariant params can be folded out.
          PreBindsRef = ref ([]:cons[(cV,cExp)]);
          FromRaw = (FR ?= CallArgs[Info.xIdx] ?? FR || .cInt(CLc,0));
          FromArg = isSimpleInit(FromRaw) ?? FromRaw || valof{
            FV = genVar("lp_from",.int64);
            PreBindsRef := [(FV,FromRaw),..PreBindsRef!];
            valis .cVar(CLc,FV)
          };
          LimCallArgs = case LimConstOpt in {
            | .none => valof{
              LI = case Info.limitArg in { | .bParam(I) => I | _ default => 0 };
              LR = (LR0 ?= CallArgs[LI] ?? LR0 || .cInt(CLc,0));
              if isSimpleInit(LR) then valis [LR] else {
                LV = genVar("lp_l",.int64);
                PreBindsRef := [(LV,LR),..PreBindsRef!];
                valis [.cVar(CLc,LV)]
              }
            }
            | .some(_) => []
          };
          StepCallArgs = case StepConstOpt in {
            | .none => valof{
              SI = case Info.stepArg in { | .bParam(I) => I | _ default => 0 };
              SR = (SR0 ?= CallArgs[SI] ?? SR0 || .cInt(CLc,1));
              if isSimpleInit(SR) then valis [SR] else {
                SV = genVar("lp_s",.int64);
                PreBindsRef := [(SV,SR),..PreBindsRef!];
                valis [.cVar(CLc,SV)]
              }
            }
            | .some(_) => []
          };
          AllCallArgs = [FromArg]++LimCallArgs++StepCallArgs++CallExtraArgs;
          CellConstMap = CellConstMapRef!;
          ConstSubRef = ref ([]:map[string,cExp]);
          DeadIxsRef = ref ([]:set[integer]);
          PxRef = ref 0;
          for P in AllParams do {
            PI = PxRef!;
            PxRef := PI + 1;
            if .some(ConstV) .= CellConstMap[vName(P)] &&
                ~isParamRecVaryingAct(IterBody,LoopNm,PI,vName(P)) then {
              ConstSubRef := (ConstSubRef!)[vName(P)->ConstV];
              DeadIxsRef := (DeadIxsRef!) \+ PI;
            }
          };
          ConstSub = ConstSubRef!;
          DeadIxs = DeadIxsRef!;
          TrimParams = isEmpty(DeadIxs) ?? AllParams || keepByIdx(AllParams,DeadIxs,0);
          TrimCallArgs = isEmpty(DeadIxs) ?? AllCallArgs || keepByIdx(AllCallArgs,DeadIxs,0);
          FinalIter = isEmpty(DeadIxs) ?? IterBody || dropRecArgsAct(substVarAct(IterBody,ConstSub),LoopNm,DeadIxs);

          if IsFunc && .some(DoneExp) .= buildExitExp(LLc,RetFields,InitSt) then {
            FinalDone = isEmpty(DeadIxs) ?? DoneExp || substVarExp(DoneExp,ConstSub);
            FnBody = .cCnd(LLc,Cond,.cValof(LLc,FinalIter,RetTp),FinalDone);
            FnDef = .fnDef(LLc,LoopNm,.fnTipe(TrimParams//typeOf,RetTp),TrimParams,FnBody);
            NewDefs := [FnDef,..NewDefs!];
          } else {
            PrBody = .aIftte(LLc,Cond,FinalIter,.aNop(LLc));
            PrDef = .prDef(LLc,LoopNm,.prTipe(TrimParams//typeOf),TrimParams,PrBody);
            NewDefs := [PrDef,..NewDefs!];
          };

          FullCall = .cCall(CLc,LoopNm,TrimCallArgs,CallRetTp);
          PostAct = case WriteBacks in {
            | [] => .aDo(CLc,FullCall)
            | [(CV,_,ElTp)] => valof{
              OV = genVar("lp_out",ElTp);
              valis .aLtt(CLc,OV,FullCall,.aAsgn(CLc,.cVar(CLc,CV),.cVar(CLc,OV)))
            }
            | _ default => valof{
              OV = genVar("lp_out",RetTp);
              WBs = buildWriteBacks(CLc,OV,WriteBacks,0);
              valis .aLtt(CLc,OV,FullCall,WBs)
            }
          };
          valis .some(wrapALtts(CLc,reverse(PreBindsRef!)++CallBinds,PostAct))
        }
      }
    };
    valis .none
  }

  buildWriteBacks:(option[locn],cV,cons[(cV,integer,ltipe)],integer) => aAction.
  buildWriteBacks(Lc,OV,[],_) => .aNop(Lc).
  buildWriteBacks(Lc,OV,[(CV,_,ElTp)],Ix) =>
    .aAsgn(Lc,.cVar(Lc,CV),.cNth(Lc,.cVar(Lc,OV),Ix,ElTp)).
  buildWriteBacks(Lc,OV,[(CV,_,ElTp),..Rest],Ix) =>
    .aSeq(Lc,.aAsgn(Lc,.cVar(Lc,CV),.cNth(Lc,.cVar(Lc,OV),Ix,ElTp)),
      buildWriteBacks(Lc,OV,Rest,Ix+1)).

  wrapALtts:(option[locn],cons[(cV,cExp)],aAction) => aAction.
  wrapALtts(_,[],A) => A.
  wrapALtts(Lc,[(V,E),..Rest],A) => .aLtt(Lc,V,E,wrapALtts(Lc,Rest,A)).

  -- Simple capture-avoiding variable rename for the loop index parameter inside LamAct.
  renameVarExp:(cExp,string,cV) => cExp.
  renameVarExp(E,Old,NewV) => case E in {
    | .cVar(Lc,.cV(Nm,_)) where Nm == Old => .cVar(Lc,NewV)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>renameVarExp(A,Old,NewV)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,renameVarExp(R,Old,NewV),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,renameVarExp(R,Old,NewV),Ix,renameVarExp(V,Old,NewV))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,renameVarExp(Fr,Old,NewV),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,renameVarExp(X,Old,NewV),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,renameVarExp(X,Old,NewV),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,renameVarExp(X,Old,NewV),Tp)
    | .cSvSet(Lc,L,R) => .cSvSet(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV))
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>renameVarExp(A,Old,NewV)),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,renameVarExp(Op,Old,NewV),Args//((A)=>renameVarExp(A,Old,NewV)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>renameVarExp(A,Old,NewV)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>renameVarExp(A,Old,NewV)),Tp,renameVarExp(Tk,Old,NewV))
    | .cSeq(Lc,L,R) => .cSeq(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV))
    | .cCnj(Lc,L,R) => .cCnj(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV))
    | .cDsj(Lc,L,R) => .cDsj(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV))
    | .cNeg(Lc,R) => .cNeg(Lc,renameVarExp(R,Old,NewV))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,renameVarExp(G,Old,NewV),renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,renameVarExp(B,Old,NewV),(vName(V)==Old ?? Inn || renameVarExp(Inn,Old,NewV)))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,renameVarExp(G,Old,NewV),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Old) ?? R || renameVarExp(R,Old,NewV))),
        renameVarExp(D,Old,NewV),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,renameVarExp(G,Old,NewV),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Old) ?? R || renameVarExp(R,Old,NewV))),
        renameVarExp(D,Old,NewV),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,renameVarExp(X,Old,NewV))
    | .cResum(Lc,L,R,Tp) => .cResum(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV),Tp)
    | .cSusp(Lc,L,R,Tp) => .cSusp(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV),Tp)
    | .cVarNme(Lc,N,V,X) => .cVarNme(Lc,N,renameVarExp(V,Old,NewV),renameVarExp(X,Old,NewV))
    | .cTry(Lc,B,Tk,Ev,H,Tp) =>
      .cTry(Lc,(isBoundIn(Tk,Old) ?? B || renameVarExp(B,Old,NewV)),Tk,Ev,
        ((isBoundIn(Tk,Old) || isBoundIn(Ev,Old)) ?? H || renameVarExp(H,Old,NewV)),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,renameVarExp(Tk,Old,NewV),renameVarExp(X,Old,NewV),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,renameVarAct(A,Old,NewV),Tp)
    | _ default => E
  }

  renameVarAct:(aAction,string,cV) => aAction.
  renameVarAct(A,Old,NewV) => case A in {
    | .aSeq(Lc,L,R) => valof{
      NL = renameVarAct(L,Old,NewV);
      NR = case L in {
        | .aDefn(_,P,_) where isBoundIn(P,Old) => R
        | .aMatch(_,P,_) where isBoundIn(P,Old) => R
        | _ default => renameVarAct(R,Old,NewV)
      };
      valis .aSeq(Lc,NL,NR)
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,renameVarAct(Inn,Old,NewV))
    | .aValis(Lc,E) => .aValis(Lc,renameVarExp(E,Old,NewV))
    | .aDo(Lc,E) => .aDo(Lc,renameVarExp(E,Old,NewV))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,renameVarExp(R,Old,NewV),Ix,renameVarExp(V,Old,NewV))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,renameVarExp(E,Old,NewV))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,renameVarExp(E,Old,NewV))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,renameVarExp(L,Old,NewV),renameVarExp(R,Old,NewV))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,renameVarExp(G,Old,NewV),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Old) ?? R || renameVarAct(R,Old,NewV))),
        renameVarAct(D,Old,NewV))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,renameVarExp(G,Old,NewV),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Old) ?? R || renameVarAct(R,Old,NewV))),
        renameVarAct(D,Old,NewV))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,renameVarExp(G,Old,NewV),renameVarAct(T,Old,NewV),renameVarAct(E,Old,NewV))
    | .aWhile(Lc,G,B) => .aWhile(Lc,renameVarExp(G,Old,NewV),renameVarAct(B,Old,NewV))
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,(isBoundIn(Tk,Old) ?? B || renameVarAct(B,Old,NewV)),Tk,Ev,
        ((isBoundIn(Tk,Old) || isBoundIn(Ev,Old)) ?? H || renameVarAct(H,Old,NewV)))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,renameVarExp(Tk,Old,NewV),renameVarExp(E,Old,NewV))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,renameVarExp(B,Old,NewV),(vName(V)==Old ?? Inn || renameVarAct(Inn,Old,NewV)))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,renameVarExp(V,Old,NewV),renameVarAct(Inn,Old,NewV))
    | _ default => A
  }

  optDef:(cDefn,string,map[string,cDefn],map[string,cDefn],ref set[string],ref integer,ref cons[cDefn]) => cDefn.
  optDef(D,PNm,DefMap,LocalMap,Used,Counter,NewDefs) => case D in {
    | .fnDef(Lc,Nm,Tp,Args,Body) =>
      .fnDef(Lc,Nm,Tp,Args,optExp(Body,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .prDef(Lc,Nm,Tp,Args,Act) =>
      .prDef(Lc,Nm,Tp,Args,optAct(Act,[],.false,([]:map[string,ltipe]),([]:map[string,(cExp,cExp,integer)]),([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .glDef(Lc,Nm,Tp,Val) =>
      .glDef(Lc,Nm,Tp,optExp(Val,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | _ default => D
  }

  optExp:(cExp,string,map[string,cDefn],map[string,cDefn],ref set[string],ref integer,ref cons[cDefn]) => cExp.
  optExp(E,PNm,DefMap,LocalMap,Used,Counter,NewDefs) => case E in {
    | .cValof(Lc,A,Tp) =>
      .cValof(Lc,optAct(A,[],.false,([]:map[string,ltipe]),([]:map[string,(cExp,cExp,integer)]),([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//((A)=>optExp(A,PNm,DefMap,LocalMap,Used,Counter,NewDefs)))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Ix,optExp(V,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,optExp(Fr,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,optExp(X,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,optExp(X,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//((A)=>optExp(A,PNm,DefMap,LocalMap,Used,Counter,NewDefs)),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,optExp(Op,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Args//((A)=>optExp(A,PNm,DefMap,LocalMap,Used,Counter,NewDefs)),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//((A)=>optExp(A,PNm,DefMap,LocalMap,Used,Counter,NewDefs)),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//((A)=>optExp(A,PNm,DefMap,LocalMap,Used,Counter,NewDefs)),Tp,optExp(Tk,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cSeq(Lc,L,R) => .cSeq(Lc,optExp(L,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cCnj(Lc,L,R) => .cCnj(Lc,optExp(L,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cDsj(Lc,L,R) => .cDsj(Lc,optExp(L,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cNeg(Lc,R) => .cNeg(Lc,optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(L,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,optExp(B,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(Inn,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
        Cs//((CL,P,R))=>(CL,P,optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs)),
        optExp(D,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
        Cs//((CL,P,R))=>(CL,P,optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs)),
        optExp(D,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,optExp(X,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => .cTry(Lc,optExp(B,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tk,Ev,optExp(H,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,optExp(Tk,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(X,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tp)
    | _ default => E
  }

  dropCellBound:(map[string,ltipe],cExp) => map[string,ltipe].
  dropCellBound(Mp,Ptn) => foldLeft((.cV(Nm,_),Acc)=>Acc[~Nm],Mp,ptnVrs(Ptn,[])).

  dropRangeBound:(map[string,(cExp,cExp,integer)],cExp) => map[string,(cExp,cExp,integer)].
  dropRangeBound(Mp,Ptn) => foldLeft((.cV(Nm,_),Acc)=>Acc[~Nm],Mp,ptnVrs(Ptn,[])).

  recordRange:(string,cExp,map[string,(cExp,cExp,integer)]) => map[string,(cExp,cExp,integer)].
  recordRange(Nm,.cTerm(_,"star.range#range",0,[F,T,.cInt(_,S)]),Mp) => Mp[Nm->(F,T,S)].
  recordRange(Nm,_,Mp) => Mp[~Nm].

  optAct:(aAction,cons[aAction],boolean,map[string,ltipe],map[string,(cExp,cExp,integer)],map[string,cExp],string,map[string,cDefn],map[string,cDefn],
      ref set[string],ref integer,ref cons[cDefn]) => aAction.
  optAct(A,Rest,HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs) => case A in {
    | .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,Tp)),.cCel(CLc,Init,CTp)),R) => valof{
      NInit = optExp(Init,PNm,DefMap,LocalMap,Used,Counter,NewDefs);
      St = ref initCStats;
      scanCellAct(R,Nm,.true,St);
      for RA in Rest do scanCellAct(RA,Nm,.false,St);
      SC1 = (~(St!).bad && (St!).captures == 1) ?? SafeCells[Nm->typeOf(NInit)] || SafeCells[~Nm];
      CI1 = (isScalarInit(NInit) ?? CellInits[Nm->NInit] || CellInits[~Nm]);
      NR = optAct(R,Rest,HasOuterLive,SC1,RangeShapes[~Nm],CI1,PNm,DefMap,LocalMap,Used,Counter,NewDefs);
      valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,Tp)),.cCel(CLc,NInit,CTp)),NR)
    }
    | .aSeq(Lc,L,R) => valof{
      if .some(NL) .= tryPromoteLoop(L,[R,..Rest],HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs) then
        valis .aSeq(Lc,NL,optAct(R,Rest,HasOuterLive,SafeCells,RangeShapes,([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
      else {
        SC1 = case L in {
          | .aDefn(_,P,_) => dropCellBound(SafeCells,P)
          | .aMatch(_,P,_) => dropCellBound(SafeCells,P)
          | _ default => SafeCells
        };
        RS1 = case L in {
          | .aDefn(_,.cVar(_,.cV(Nm,_)),E) => recordRange(Nm,E,RangeShapes)
          | .aDefn(_,P,_) => dropRangeBound(RangeShapes,P)
          | .aMatch(_,P,_) => dropRangeBound(RangeShapes,P)
          | _ default => RangeShapes
        };
        CI1 = case L in {
          | .aAsgn(_,.cVar(_,.cV(Nm,_)),_) => CellInits[~Nm]
          | .aDefn(_,P,_) => dropExpBound(CellInits,P)
          | .aMatch(_,P,_) => dropExpBound(CellInits,P)
          | .aDo(_,_) => CellInits
          | .aNop(_) => CellInits
          | _ default => ([]:map[string,cExp])
        };
        valis .aSeq(Lc,
          optAct(L,[R,..Rest],HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
          optAct(R,Rest,HasOuterLive,SC1,RS1,CI1,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
      }
    }
    | _ default => valof{
      if .some(NA) .= tryPromoteLoop(A,Rest,HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs) then
        valis NA
      else
        valis case A in {
          | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,optAct(Inn,Rest,HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aValis(Lc,E) => .aValis(Lc,optExp(E,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aDo(Lc,E) => .aDo(Lc,optExp(E,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs),Ix,optExp(V,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aDefn(Lc,P,E) => .aDefn(Lc,P,optExp(E,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aMatch(Lc,P,E) => .aMatch(Lc,P,optExp(E,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aAsgn(Lc,L,R) => .aAsgn(Lc,optExp(L,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(R,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aCase(Lc,G,Cs,D) =>
            .aCase(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
              Cs//((CL,P,R))=>(CL,P,optAct(R,Rest,.true,dropCellBound(SafeCells,P),dropRangeBound(RangeShapes,P),([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs)),
              optAct(D,Rest,.true,SafeCells,RangeShapes,([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aIxCase(Lc,G,Cs,D) =>
            .aIxCase(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
              Cs//((CL,P,R))=>(CL,P,optAct(R,Rest,.true,dropCellBound(SafeCells,P),dropRangeBound(RangeShapes,P),([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs)),
              optAct(D,Rest,.true,SafeCells,RangeShapes,([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aIftte(Lc,G,T,E) =>
            .aIftte(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
              optAct(T,Rest,.true,SafeCells,RangeShapes,([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs),
              optAct(E,Rest,.true,SafeCells,RangeShapes,([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aWhile(Lc,G,B) =>
            .aWhile(Lc,optExp(G,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
              optAct(B,Rest,.true,SafeCells,RangeShapes,([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aTry(Lc,B,Tk,Ev,H) =>
            .aTry(Lc,optAct(B,Rest,.true,dropCellBound(SafeCells,Tk),dropRangeBound(RangeShapes,Tk),([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs),Tk,Ev,
              optAct(H,Rest,.true,dropCellBound(dropCellBound(SafeCells,Tk),Ev),dropRangeBound(dropRangeBound(RangeShapes,Tk),Ev),([]:map[string,cExp]),PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aThrw(Lc,Tk,E) => .aThrw(Lc,optExp(Tk,PNm,DefMap,LocalMap,Used,Counter,NewDefs),optExp(E,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | .aLtt(Lc,V,B,Inn) => valof{
            NB = optExp(B,PNm,DefMap,LocalMap,Used,Counter,NewDefs);
            valis .aLtt(Lc,V,NB,
              optAct(Inn,Rest,HasOuterLive,SafeCells[~vName(V)],recordRange(vName(V),NB,RangeShapes),CellInits[~vName(V)],PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          }
          | .aVarNme(Lc,N,V,Inn) =>
            .aVarNme(Lc,N,optExp(V,PNm,DefMap,LocalMap,Used,Counter,NewDefs),
              optAct(Inn,Rest,HasOuterLive,SafeCells,RangeShapes,CellInits,PNm,DefMap,LocalMap,Used,Counter,NewDefs))
          | _ default => A
        }
    }
  }
}
