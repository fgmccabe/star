star.compiler.cellopt{
  import star.

  import star.compiler.ltipe.
  import star.compiler.term.
  import star.compiler.types.

  -- Non-escaping ref cell promotion:
  -- 1. Read-only non-escaping cells: remove .cCel/.cGet and hold the value directly.
  -- 2. Straight-line store-to-load forwarding and dead-store removal for non-escaping cells.
  public promoteCells:(cons[cDefn]) => cons[cDefn].
  promoteCells(Defs) => (Defs//promoteDef).

  promoteDef:(cDefn) => cDefn.
  promoteDef(.fnDef(Lc,Nm,Tp,Args,Body)) => .fnDef(Lc,Nm,Tp,Args,optCellExp(Body)).
  promoteDef(.prDef(Lc,Nm,Tp,Args,Act)) => .prDef(Lc,Nm,Tp,Args,optCellAct(Act)).
  promoteDef(.glDef(Lc,Nm,Tp,Val)) => .glDef(Lc,Nm,Tp,optCellExp(Val)).
  promoteDef(D) default => D.

  isSimpleVal:(cExp) => boolean.
  isSimpleVal(E) => case E in {
    | .cVar(_,_) => .true
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | _ default => isGround(E)
  }

  isPureVal:(cExp) => boolean.
  isPureVal(E) => case E in {
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cVar(_,_) => .true
    | .cAnon(_,_) => .true
    | .cVoid(_) => .true
    | .cTerm(_,_,_,Els) => {? A in Els *> isPureVal(A) ?}
    | .cClos(_,_,_,Fr,_) => isPureVal(Fr)
    | _ default => .false
  }

  -- Usage stats for a candidate cell variable within its scope.
  cellStats ::= cellStats{
    escaped: boolean.
    written: boolean.
    read: boolean.
  }.

  initStats:cellStats.
  initStats = cellStats{ escaped=.false. written=.false. read=.false }.

  analyzeExp:(cExp,string,ref cellStats) => ().
  analyzeExp(E,Nm,St) => case E in {
    | .cGet(_,.cVar(_,.cV(VNm,_)),_) where VNm == Nm => valof{
      St := ((St!).read = .true);
      valis ()
    }
    | .cVar(_,.cV(VNm,_)) where VNm == Nm => valof{
      St := ((St!).escaped = .true);
      valis ()
    }
    | .cTerm(_,_,_,Args) => valof{ for A in Args do analyzeExp(A,Nm,St); valis () }
    | .cNth(_,R,_,_) => analyzeExp(R,Nm,St)
    | .cSetNth(_,R,_,V) => valof{ analyzeExp(R,Nm,St); analyzeExp(V,Nm,St); valis () }
    | .cClos(_,_,_,Fr,_) => analyzeExp(Fr,Nm,St)
    | .cCel(_,X,_) => analyzeExp(X,Nm,St)
    | .cGet(_,X,_) => analyzeExp(X,Nm,St)
    | .cSvDrf(_,X,_) => analyzeExp(X,Nm,St)
    | .cSvSet(_,L,R) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cCall(_,_,Args,_) => valof{ for A in Args do analyzeExp(A,Nm,St); valis () }
    | .cOCall(_,Op,Args,_) => valof{ analyzeExp(Op,Nm,St); for A in Args do analyzeExp(A,Nm,St); valis () }
    | .cECall(_,_,Args,_) => valof{ for A in Args do analyzeExp(A,Nm,St); valis () }
    | .cXECall(_,_,Args,_,Tk) => valof{ for A in Args do analyzeExp(A,Nm,St); analyzeExp(Tk,Nm,St); valis () }
    | .cSeq(_,L,R) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cCnj(_,L,R) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cDsj(_,L,R) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cNeg(_,R) => analyzeExp(R,Nm,St)
    | .cCnd(_,G,L,R) => valof{ analyzeExp(G,Nm,St); analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cLtt(_,V,B,Inn) => valof{
      analyzeExp(B,Nm,St);
      if vName(V) ~= Nm then analyzeExp(Inn,Nm,St);
      valis ()
    }
    | .cCase(_,G,Cs,D,_) => valof{
      analyzeExp(G,Nm,St);
      for (_,Ptn,Rep) in Cs do {
        if ~isBoundIn(Ptn,Nm) then analyzeExp(Rep,Nm,St);
      };
      analyzeExp(D,Nm,St);
      valis ()
    }
    | .cIxCase(_,G,Cs,D,_) => valof{
      analyzeExp(G,Nm,St);
      for (_,Ptn,Rep) in Cs do {
        if ~isBoundIn(Ptn,Nm) then analyzeExp(Rep,Nm,St);
      };
      analyzeExp(D,Nm,St);
      valis ()
    }
    | .cMatch(_,P,X) => valof{ analyzeExp(P,Nm,St); analyzeExp(X,Nm,St); valis () }
    | .cResum(_,L,R,_) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cSusp(_,L,R,_) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .cVarNme(_,_,V,X) => valof{ analyzeExp(V,Nm,St); analyzeExp(X,Nm,St); valis () }
    | .cTry(_,B,Tk,Ev,H,_) => valof{
      if ~isBoundIn(Tk,Nm) then analyzeExp(B,Nm,St);
      if ~isBoundIn(Tk,Nm) && ~isBoundIn(Ev,Nm) then analyzeExp(H,Nm,St);
      valis ()
    }
    | .cThrw(_,Tk,X,_) => valof{ analyzeExp(Tk,Nm,St); analyzeExp(X,Nm,St); valis () }
    | .cValof(_,A,_) => analyzeAct(A,Nm,St)
    | _ default => ()
  }

  analyzeAct:(aAction,string,ref cellStats) => ().
  analyzeAct(A,Nm,St) => case A in {
    | .aAsgn(_,.cVar(_,.cV(VNm,_)),Val) where VNm == Nm => valof{
      St := ((St!).written = .true);
      analyzeExp(Val,Nm,St);
      valis ()
    }
    | .aSeq(_,L,R) => valof{
      analyzeAct(L,Nm,St);
      case L in {
        | .aDefn(_,P,_) where isBoundIn(P,Nm) do {}
        | .aMatch(_,P,_) where isBoundIn(P,Nm) do {}
        | _ do analyzeAct(R,Nm,St)
      };
      valis ()
    }
    | .aLbld(_,_,Inn) => analyzeAct(Inn,Nm,St)
    | .aValis(_,E) => analyzeExp(E,Nm,St)
    | .aDo(_,E) => analyzeExp(E,Nm,St)
    | .aSetNth(_,R,_,V) => valof{ analyzeExp(R,Nm,St); analyzeExp(V,Nm,St); valis () }
    | .aDefn(_,_,E) => analyzeExp(E,Nm,St)
    | .aMatch(_,_,E) => analyzeExp(E,Nm,St)
    | .aAsgn(_,L,R) => valof{ analyzeExp(L,Nm,St); analyzeExp(R,Nm,St); valis () }
    | .aCase(_,G,Cs,D) => valof{
      analyzeExp(G,Nm,St);
      for (_,Ptn,Rep) in Cs do {
        if ~isBoundIn(Ptn,Nm) then analyzeAct(Rep,Nm,St);
      };
      analyzeAct(D,Nm,St);
      valis ()
    }
    | .aIxCase(_,G,Cs,D) => valof{
      analyzeExp(G,Nm,St);
      for (_,Ptn,Rep) in Cs do {
        if ~isBoundIn(Ptn,Nm) then analyzeAct(Rep,Nm,St);
      };
      analyzeAct(D,Nm,St);
      valis ()
    }
    | .aIftte(_,G,T,E) => valof{
      analyzeExp(G,Nm,St);
      analyzeAct(T,Nm,St);
      analyzeAct(E,Nm,St);
      valis ()
    }
    | .aWhile(_,G,B) => valof{ analyzeExp(G,Nm,St); analyzeAct(B,Nm,St); valis () }
    | .aTry(_,B,Tk,Ev,H) => valof{
      if ~isBoundIn(Tk,Nm) then analyzeAct(B,Nm,St);
      if ~isBoundIn(Tk,Nm) && ~isBoundIn(Ev,Nm) then analyzeAct(H,Nm,St);
      valis ()
    }
    | .aThrw(_,Tk,E) => valof{ analyzeExp(Tk,Nm,St); analyzeExp(E,Nm,St); valis () }
    | .aLtt(_,V,B,Inn) => valof{
      analyzeExp(B,Nm,St);
      if vName(V) ~= Nm then analyzeAct(Inn,Nm,St);
      valis ()
    }
    | .aVarNme(_,_,V,Inn) => valof{ analyzeExp(V,Nm,St); analyzeAct(Inn,Nm,St); valis () }
    | _ default => ()
  }

  isBoundIn:(cExp,string) => boolean.
  isBoundIn(Ptn,Nm) => .cV(Nm,.int64) .<. ptnVrs(Ptn,[]).

  -- Replace .cGet(_, .cVar(_, Nm), _) with .cVar(_, .cV(Nm, ElTp)) (for read-only cell promotion).
  unboxCellExp:(cExp,string,ltipe) => cExp.
  unboxCellExp(E,Nm,ElTp) => case E in {
    | .cGet(Lc,.cVar(VLc,.cV(VNm,_)),_) where VNm == Nm => .cVar(VLc,.cV(Nm,ElTp))
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//(A)=>unboxCellExp(A,Nm,ElTp))
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,unboxCellExp(R,Nm,ElTp),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,unboxCellExp(R,Nm,ElTp),Ix,unboxCellExp(V,Nm,ElTp))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,unboxCellExp(Fr,Nm,ElTp),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,unboxCellExp(X,Nm,ElTp),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,unboxCellExp(X,Nm,ElTp),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,unboxCellExp(X,Nm,ElTp),Tp)
    | .cSvSet(Lc,L,R) => .cSvSet(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp))
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//(A)=>unboxCellExp(A,Nm,ElTp),Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,unboxCellExp(Op,Nm,ElTp),Args//(A)=>unboxCellExp(A,Nm,ElTp),Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//(A)=>unboxCellExp(A,Nm,ElTp),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//(A)=>unboxCellExp(A,Nm,ElTp),Tp,unboxCellExp(Tk,Nm,ElTp))
    | .cSeq(Lc,L,R) => .cSeq(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp))
    | .cCnj(Lc,L,R) => .cCnj(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp))
    | .cDsj(Lc,L,R) => .cDsj(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp))
    | .cNeg(Lc,R) => .cNeg(Lc,unboxCellExp(R,Nm,ElTp))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,unboxCellExp(G,Nm,ElTp),unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp))
    | .cLtt(Lc,V,B,Inn) =>
      .cLtt(Lc,V,unboxCellExp(B,Nm,ElTp),(vName(V)==Nm ?? Inn || unboxCellExp(Inn,Nm,ElTp)))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,unboxCellExp(G,Nm,ElTp),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Nm) ?? R || unboxCellExp(R,Nm,ElTp))),
        unboxCellExp(D,Nm,ElTp),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,unboxCellExp(G,Nm,ElTp),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Nm) ?? R || unboxCellExp(R,Nm,ElTp))),
        unboxCellExp(D,Nm,ElTp),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,unboxCellExp(X,Nm,ElTp))
    | .cResum(Lc,L,R,Tp) => .cResum(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp),Tp)
    | .cSusp(Lc,L,R,Tp) => .cSusp(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp),Tp)
    | .cVarNme(Lc,N,V,X) => .cVarNme(Lc,N,unboxCellExp(V,Nm,ElTp),unboxCellExp(X,Nm,ElTp))
    | .cTry(Lc,B,Tk,Ev,H,Tp) =>
      .cTry(Lc,(isBoundIn(Tk,Nm) ?? B || unboxCellExp(B,Nm,ElTp)),Tk,Ev,
        ((isBoundIn(Tk,Nm) || isBoundIn(Ev,Nm)) ?? H || unboxCellExp(H,Nm,ElTp)),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,unboxCellExp(Tk,Nm,ElTp),unboxCellExp(X,Nm,ElTp),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,unboxCellAct(A,Nm,ElTp),Tp)
    | _ default => E
  }

  unboxCellAct:(aAction,string,ltipe) => aAction.
  unboxCellAct(A,Nm,ElTp) => case A in {
    | .aSeq(Lc,L,R) => valof{
      NL = unboxCellAct(L,Nm,ElTp);
      NR = case L in {
        | .aDefn(_,P,_) where isBoundIn(P,Nm) => R
        | .aMatch(_,P,_) where isBoundIn(P,Nm) => R
        | _ default => unboxCellAct(R,Nm,ElTp)
      };
      valis .aSeq(Lc,NL,NR)
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,unboxCellAct(Inn,Nm,ElTp))
    | .aValis(Lc,E) => .aValis(Lc,unboxCellExp(E,Nm,ElTp))
    | .aDo(Lc,E) => .aDo(Lc,unboxCellExp(E,Nm,ElTp))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,unboxCellExp(R,Nm,ElTp),Ix,unboxCellExp(V,Nm,ElTp))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,unboxCellExp(E,Nm,ElTp))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,unboxCellExp(E,Nm,ElTp))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,unboxCellExp(L,Nm,ElTp),unboxCellExp(R,Nm,ElTp))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,unboxCellExp(G,Nm,ElTp),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Nm) ?? R || unboxCellAct(R,Nm,ElTp))),
        unboxCellAct(D,Nm,ElTp))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,unboxCellExp(G,Nm,ElTp),
        Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Nm) ?? R || unboxCellAct(R,Nm,ElTp))),
        unboxCellAct(D,Nm,ElTp))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,unboxCellExp(G,Nm,ElTp),unboxCellAct(T,Nm,ElTp),unboxCellAct(E,Nm,ElTp))
    | .aWhile(Lc,G,B) => .aWhile(Lc,unboxCellExp(G,Nm,ElTp),unboxCellAct(B,Nm,ElTp))
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,(isBoundIn(Tk,Nm) ?? B || unboxCellAct(B,Nm,ElTp)),Tk,Ev,
        ((isBoundIn(Tk,Nm) || isBoundIn(Ev,Nm)) ?? H || unboxCellAct(H,Nm,ElTp)))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,unboxCellExp(Tk,Nm,ElTp),unboxCellExp(E,Nm,ElTp))
    | .aLtt(Lc,V,B,Inn) =>
      .aLtt(Lc,V,unboxCellExp(B,Nm,ElTp),(vName(V)==Nm ?? Inn || unboxCellAct(Inn,Nm,ElTp)))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,unboxCellExp(V,Nm,ElTp),unboxCellAct(Inn,Nm,ElTp))
    | _ default => A
  }

  -- Drop dead .aAsgn to an unread non-escaping cell.
  dropCellWrites:(aAction,string) => aAction.
  dropCellWrites(A,Nm) => case A in {
    | .aAsgn(Lc,.cVar(_,.cV(VNm,_)),Val) where VNm == Nm =>
      (isPureVal(Val) ?? .aNop(Lc) || .aDo(Lc,Val))
    | .aSeq(Lc,L,R) => valof{
      NL = dropCellWrites(L,Nm);
      NR = case L in {
        | .aDefn(_,P,_) where isBoundIn(P,Nm) => R
        | .aMatch(_,P,_) where isBoundIn(P,Nm) => R
        | _ default => dropCellWrites(R,Nm)
      };
      valis mkSeq(Lc,NL,NR)
    }
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,dropCellWrites(Inn,Nm))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,G,Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Nm) ?? R || dropCellWrites(R,Nm))),dropCellWrites(D,Nm))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,G,Cs//((CL,P,R))=>(CL,P,(isBoundIn(P,Nm) ?? R || dropCellWrites(R,Nm))),dropCellWrites(D,Nm))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,G,dropCellWrites(T,Nm),dropCellWrites(E,Nm))
    | .aWhile(Lc,G,B) => .aWhile(Lc,G,dropCellWrites(B,Nm))
    | .aTry(Lc,B,Tk,Ev,H) =>
      .aTry(Lc,(isBoundIn(Tk,Nm) ?? B || dropCellWrites(B,Nm)),Tk,Ev,
        ((isBoundIn(Tk,Nm) || isBoundIn(Ev,Nm)) ?? H || dropCellWrites(H,Nm)))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,B,(vName(V)==Nm ?? Inn || dropCellWrites(Inn,Nm)))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,V,dropCellWrites(Inn,Nm))
    | _ default => A
  }

  mkSeq(_,.aNop(_),R) => R.
  mkSeq(_,L,.aNop(_)) => L.
  mkSeq(Lc,L,R) => .aSeq(Lc,L,R).

  -- Explicit walk because term.star's presentAlgebra does not invoke ET on .cValof.
  hasValofExp:(cExp) => boolean.
  hasValofExp(E) => case E in {
    | .cValof(_,_,_) => .true
    | .cTerm(_,_,_,Args) => anyValofExp(Args)
    | .cNth(_,R,_,_) => hasValofExp(R)
    | .cSetNth(_,R,_,V) => hasValofExp(R) || hasValofExp(V)
    | .cClos(_,_,_,Fr,_) => hasValofExp(Fr)
    | .cCel(_,X,_) => hasValofExp(X)
    | .cGet(_,X,_) => hasValofExp(X)
    | .cSvDrf(_,X,_) => hasValofExp(X)
    | .cSvSet(_,L,R) => hasValofExp(L) || hasValofExp(R)
    | .cCall(_,_,Args,_) => anyValofExp(Args)
    | .cOCall(_,Op,Args,_) => hasValofExp(Op) || anyValofExp(Args)
    | .cECall(_,_,Args,_) => anyValofExp(Args)
    | .cXECall(_,_,Args,_,Tk) => anyValofExp(Args) || hasValofExp(Tk)
    | .cSeq(_,L,R) => hasValofExp(L) || hasValofExp(R)
    | .cCnj(_,L,R) => hasValofExp(L) || hasValofExp(R)
    | .cDsj(_,L,R) => hasValofExp(L) || hasValofExp(R)
    | .cNeg(_,R) => hasValofExp(R)
    | .cCnd(_,G,L,R) => hasValofExp(G) || hasValofExp(L) || hasValofExp(R)
    | .cLtt(_,_,B,Inn) => hasValofExp(B) || hasValofExp(Inn)
    | .cCase(_,G,Cs,D,_) => hasValofExp(G) || anyValofCases(Cs) || hasValofExp(D)
    | .cIxCase(_,G,Cs,D,_) => hasValofExp(G) || anyValofCases(Cs) || hasValofExp(D)
    | .cMatch(_,P,X) => hasValofExp(P) || hasValofExp(X)
    | .cResum(_,L,R,_) => hasValofExp(L) || hasValofExp(R)
    | .cSusp(_,L,R,_) => hasValofExp(L) || hasValofExp(R)
    | .cVarNme(_,_,V,X) => hasValofExp(V) || hasValofExp(X)
    | .cTry(_,B,_,_,H,_) => hasValofExp(B) || hasValofExp(H)
    | .cThrw(_,Tk,X,_) => hasValofExp(Tk) || hasValofExp(X)
    | _ default => .false
  }

  anyValofExp:(cons[cExp]) => boolean.
  anyValofExp([]) => .false.
  anyValofExp([E,..Es]) => hasValofExp(E) || anyValofExp(Es).

  anyValofCases:(cons[cCase[cExp]]) => boolean.
  anyValofCases([]) => .false.
  anyValofCases([(_,_,R),..Cs]) => hasValofExp(R) || anyValofCases(Cs).

  -- Forward known values across a list of expressions, clearing Mp after any .cValof.
  fwdExps:(cons[cExp],map[string,cExp]) => (cons[cExp],map[string,cExp]).
  fwdExps([],Mp) => ([],Mp).
  fwdExps([A,..As],Mp) => valof{
    NA = fwdExp(A,Mp);
    Mp1 = (hasValofExp(A) ?? ([]:map[string,cExp]) || Mp);
    (NAs,Mp2) = fwdExps(As,Mp1);
    valis ([NA,..NAs],Mp2)
  }

  -- Forward known values of non-escaping cells across straight-line sequences.
  fwdExp:(cExp,map[string,cExp]) => cExp.
  fwdExp(E,Mp) => case E in {
    | .cGet(_,.cVar(_,.cV(Nm,_)),_) where Vl ?= Mp[Nm] => Vl
    | .cTerm(Lc,Op,Ix,Args) => valof{ (NArgs,_) = fwdExps(Args,Mp); valis .cTerm(Lc,Op,Ix,NArgs) }
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,fwdExp(R,Mp),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => valof{
      NR = fwdExp(R,Mp);
      Mp1 = (hasValofExp(R) ?? ([]:map[string,cExp]) || Mp);
      valis .cSetNth(Lc,NR,Ix,fwdExp(V,Mp1))
    }
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,fwdExp(Fr,Mp),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,fwdExp(X,Mp),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,fwdExp(X,Mp),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,fwdExp(X,Mp),Tp)
    | .cSvSet(Lc,L,R) => valof{
      NL = fwdExp(L,Mp);
      Mp1 = (hasValofExp(L) ?? ([]:map[string,cExp]) || Mp);
      valis .cSvSet(Lc,NL,fwdExp(R,Mp1))
    }
    | .cCall(Lc,Op,Args,Tp) => valof{ (NArgs,_) = fwdExps(Args,Mp); valis .cCall(Lc,Op,NArgs,Tp) }
    | .cOCall(Lc,Op,Args,Tp) => valof{
      NOp = fwdExp(Op,Mp);
      Mp1 = (hasValofExp(Op) ?? ([]:map[string,cExp]) || Mp);
      (NArgs,_) = fwdExps(Args,Mp1);
      valis .cOCall(Lc,NOp,NArgs,Tp)
    }
    | .cECall(Lc,Op,Args,Tp) => valof{ (NArgs,_) = fwdExps(Args,Mp); valis .cECall(Lc,Op,NArgs,Tp) }
    | .cXECall(Lc,Op,Args,Tp,Tk) => valof{
      (NArgs,Mp1) = fwdExps(Args,Mp);
      valis .cXECall(Lc,Op,NArgs,Tp,fwdExp(Tk,Mp1))
    }
    | .cSeq(Lc,L,R) => valof{
      NL = fwdExp(L,Mp);
      Mp1 = (hasValofExp(L) ?? ([]:map[string,cExp]) || Mp);
      valis .cSeq(Lc,NL,fwdExp(R,Mp1))
    }
    | .cCnj(Lc,L,R) => valof{
      NL = fwdExp(L,Mp);
      Mp1 = (hasValofExp(L) ?? ([]:map[string,cExp]) || Mp);
      valis .cCnj(Lc,NL,fwdExp(R,Mp1))
    }
    | .cDsj(Lc,L,R) => valof{
      NL = fwdExp(L,Mp);
      Mp1 = (hasValofExp(L) ?? ([]:map[string,cExp]) || Mp);
      valis .cDsj(Lc,NL,fwdExp(R,Mp1))
    }
    | .cNeg(Lc,R) => .cNeg(Lc,fwdExp(R,Mp))
    | .cCnd(Lc,G,L,R) => valof{
      NG = fwdExp(G,Mp);
      Mp1 = (hasValofExp(G) ?? ([]:map[string,cExp]) || Mp);
      valis .cCnd(Lc,NG,fwdExp(L,Mp1),fwdExp(R,Mp1))
    }
    | .cLtt(Lc,V,B,Inn) => valof{
      NB = fwdExp(B,Mp);
      Mp1 = (hasValofExp(B) ?? ([]:map[string,cExp]) || dropValRefs(Mp,vName(V)));
      valis .cLtt(Lc,V,NB,fwdExp(Inn,Mp1))
    }
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,fwdExp(X,Mp))
    | .cThrw(Lc,Tk,X,Tp) => valof{
      NTk = fwdExp(Tk,Mp);
      Mp1 = (hasValofExp(Tk) ?? ([]:map[string,cExp]) || Mp);
      valis .cThrw(Lc,NTk,fwdExp(X,Mp1),Tp)
    }
    | _ default => E
  }

  dropValRefs:(map[string,cExp],string) => map[string,cExp].
  dropValRefs(Mp,Nm) => ixLeft((K,V,Acc)=>(
    (K == Nm || present(V,(Ex)=>(.cVar(_,.cV(Nm,_)).=Ex))) ?? Acc || Acc[K->V]
  ),([]:map[string,cExp]),Mp).

  dropSetBound:(set[string],cExp) => set[string].
  dropSetBound(S,Ptn) => foldLeft((.cV(VN,_),Acc)=>Acc\-VN,S,ptnVrs(Ptn,[])).

  canFwdBind:(string,set[string],cExp) => boolean.
  canFwdBind(Nm,NonEsc,Val) =>
    Nm .<. NonEsc && isSimpleVal(Val) && ~hasValofExp(Val) &&
      ~present(Val,(Ex)=>(.cVar(_,.cV(Nm,_)).=Ex)).

  fwdAct:(aAction,set[string],map[string,cExp]) => (aAction,map[string,cExp]).
  fwdAct(A,NonEsc,Mp) => case A in {
    | .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,VTp)),.cCel(CLc,Init,CTp)),R) => valof{
      NInit = fwdExp(Init,Mp);
      MpBase = (hasValofExp(Init) ?? ([]:map[string,cExp]) || dropValRefs(Mp,Nm));
      St = ref initStats;
      analyzeAct(R,Nm,St);
      IsNonEsc = ~(St!).escaped;
      NonEsc1 = (IsNonEsc ?? NonEsc \+ Nm || NonEsc \- Nm);
      NMp = (canFwdBind(Nm,NonEsc1,NInit) ?? MpBase[Nm->NInit] || MpBase);
      (NR,Mp2) = fwdAct(R,NonEsc1,NMp);
      valis (mkSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,VTp)),.cCel(CLc,NInit,CTp)),NR),dropValRefs(Mp2,Nm))
    }
    | .aSeq(Lc,.aDefn(DLc,P,E),R) => valof{
      NE = fwdExp(E,Mp);
      MpBase = (hasValofExp(E) ?? ([]:map[string,cExp]) || Mp);
      NMp = foldLeft((.cV(VN,_),M)=>dropValRefs(M,VN),MpBase,ptnVrs(P,[]));
      NonEsc1 = dropSetBound(NonEsc,P);
      (NR,Mp2) = fwdAct(R,NonEsc1,NMp);
      valis (mkSeq(Lc,.aDefn(DLc,P,NE),NR),Mp2)
    }
    | .aSeq(Lc,.aMatch(MLc,P,E),R) => valof{
      NE = fwdExp(E,Mp);
      MpBase = (hasValofExp(E) ?? ([]:map[string,cExp]) || Mp);
      NMp = foldLeft((.cV(VN,_),M)=>dropValRefs(M,VN),MpBase,ptnVrs(P,[]));
      NonEsc1 = dropSetBound(NonEsc,P);
      (NR,Mp2) = fwdAct(R,NonEsc1,NMp);
      valis (mkSeq(Lc,.aMatch(MLc,P,NE),NR),Mp2)
    }
    | .aSeq(Lc,L,R) => valof{
      (NL,Mp1) = fwdAct(L,NonEsc,Mp);
      (NR,Mp2) = fwdAct(R,NonEsc,Mp1);
      valis (mkSeq(Lc,NL,NR),Mp2)
    }
    | .aDefn(Lc,.cVar(VLc,.cV(Nm,VTp)),.cCel(CLc,Init,CTp)) => valof{
      NInit = fwdExp(Init,Mp);
      MpBase = (hasValofExp(Init) ?? ([]:map[string,cExp]) || dropValRefs(Mp,Nm));
      NMp = (canFwdBind(Nm,NonEsc,NInit) ?? MpBase[Nm->NInit] || MpBase);
      valis (.aDefn(Lc,.cVar(VLc,.cV(Nm,VTp)),.cCel(CLc,NInit,CTp)),NMp)
    }
    | .aDefn(Lc,P,E) => valof{
      NE = fwdExp(E,Mp);
      MpBase = (hasValofExp(E) ?? ([]:map[string,cExp]) || Mp);
      NMp = foldLeft((.cV(VN,_),M)=>dropValRefs(M,VN),MpBase,ptnVrs(P,[]));
      valis (.aDefn(Lc,P,NE),NMp)
    }
    | .aMatch(Lc,P,E) => valof{
      NE = fwdExp(E,Mp);
      MpBase = (hasValofExp(E) ?? ([]:map[string,cExp]) || Mp);
      NMp = foldLeft((.cV(VN,_),M)=>dropValRefs(M,VN),MpBase,ptnVrs(P,[]));
      valis (.aMatch(Lc,P,NE),NMp)
    }
    | .aAsgn(Lc,.cVar(VLc,.cV(Nm,VTp)),Val) => valof{
      NVal = fwdExp(Val,Mp);
      MpBase = (hasValofExp(Val) ?? ([]:map[string,cExp]) || dropValRefs(Mp,Nm));
      NMp = (canFwdBind(Nm,NonEsc,NVal) ?? MpBase[Nm->NVal] || MpBase);
      valis (.aAsgn(Lc,.cVar(VLc,.cV(Nm,VTp)),NVal),NMp)
    }
    | .aAsgn(Lc,L,R) => valof{
      NL = fwdExp(L,Mp);
      Mp1 = (hasValofExp(L) ?? ([]:map[string,cExp]) || Mp);
      valis (.aAsgn(Lc,NL,fwdExp(R,Mp1)),([]:map[string,cExp]))
    }
    | .aValis(Lc,E) => valof{
      NE = fwdExp(E,Mp);
      valis (.aValis(Lc,NE),(hasValofExp(E) ?? ([]:map[string,cExp]) || Mp))
    }
    | .aDo(Lc,E) => valof{
      NE = fwdExp(E,Mp);
      valis (.aDo(Lc,NE),(hasValofExp(E) ?? ([]:map[string,cExp]) || Mp))
    }
    | .aSetNth(Lc,R,Ix,V) => valof{
      NR = fwdExp(R,Mp);
      Mp1 = (hasValofExp(R) ?? ([]:map[string,cExp]) || Mp);
      NV = fwdExp(V,Mp1);
      Mp2 = (hasValofExp(V) ?? ([]:map[string,cExp]) || Mp1);
      valis (.aSetNth(Lc,NR,Ix,NV),Mp2)
    }
    | .aIftte(Lc,G,T,E) => valof{
      NG = fwdExp(G,Mp);
      Mp1 = (hasValofExp(G) ?? ([]:map[string,cExp]) || Mp);
      (NT,_) = fwdAct(T,NonEsc,Mp1);
      (NE,_) = fwdAct(E,NonEsc,Mp1);
      valis (.aIftte(Lc,NG,NT,NE),([]:map[string,cExp]))
    }
    | .aWhile(Lc,G,B) => valof{
      (NB,_) = fwdAct(B,NonEsc,([]:map[string,cExp]));
      valis (.aWhile(Lc,G,NB),([]:map[string,cExp]))
    }
    | .aCase(Lc,G,Cs,D) => valof{
      NG = fwdExp(G,Mp);
      Mp1 = (hasValofExp(G) ?? ([]:map[string,cExp]) || Mp);
      NCs = Cs//((CL,P,R))=>valof{
        MpP = foldLeft((.cV(VN,_),M)=>dropValRefs(M,VN),Mp1,ptnVrs(P,[]));
        (NR,_) = fwdAct(R,dropSetBound(NonEsc,P),MpP);
        valis (CL,P,NR)
      };
      (ND,_) = fwdAct(D,NonEsc,Mp1);
      valis (.aCase(Lc,NG,NCs,ND),([]:map[string,cExp]))
    }
    | .aIxCase(Lc,G,Cs,D) => valof{
      NG = fwdExp(G,Mp);
      Mp1 = (hasValofExp(G) ?? ([]:map[string,cExp]) || Mp);
      NCs = Cs//((CL,P,R))=>valof{
        MpP = foldLeft((.cV(VN,_),M)=>dropValRefs(M,VN),Mp1,ptnVrs(P,[]));
        (NR,_) = fwdAct(R,dropSetBound(NonEsc,P),MpP);
        valis (CL,P,NR)
      };
      (ND,_) = fwdAct(D,NonEsc,Mp1);
      valis (.aIxCase(Lc,NG,NCs,ND),([]:map[string,cExp]))
    }
    | .aTry(Lc,B,Tk,Ev,H) => valof{
      NEB = dropSetBound(NonEsc,Tk);
      NEH = dropSetBound(NEB,Ev);
      (NB,_) = fwdAct(B,NEB,([]:map[string,cExp]));
      (NH,_) = fwdAct(H,NEH,([]:map[string,cExp]));
      valis (.aTry(Lc,NB,Tk,Ev,NH),([]:map[string,cExp]))
    }
    | .aLbld(Lc,Lb,Inn) => valof{
      (NI,_) = fwdAct(Inn,NonEsc,([]:map[string,cExp]));
      valis (.aLbld(Lc,Lb,NI),([]:map[string,cExp]))
    }
    | .aLtt(Lc,V,B,Inn) => valof{
      NB = fwdExp(B,Mp);
      Mp1 = (hasValofExp(B) ?? ([]:map[string,cExp]) || dropValRefs(Mp,vName(V)));
      (NI,Mp2) = fwdAct(Inn,NonEsc \- vName(V),Mp1);
      valis (.aLtt(Lc,V,NB,NI),dropValRefs(Mp2,vName(V)))
    }
    | .aVarNme(Lc,N,V,Inn) => valof{
      Mp1 = (hasValofExp(V) ?? ([]:map[string,cExp]) || Mp);
      (NI,Mp2) = fwdAct(Inn,NonEsc,Mp1);
      valis (.aVarNme(Lc,N,V,NI),Mp2)
    }
    | .aThrw(Lc,Tk,E) => valof{
      NTk = fwdExp(Tk,Mp);
      Mp1 = (hasValofExp(Tk) ?? ([]:map[string,cExp]) || Mp);
      valis (.aThrw(Lc,NTk,fwdExp(E,Mp1)),([]:map[string,cExp]))
    }
    | .aBreak(_,_) => (A,([]:map[string,cExp]))
    | .aAbort(_,_) => (A,([]:map[string,cExp]))
    | _ default => (A,Mp)
  }

  optCellExp:(cExp) => cExp.
  optCellExp(E) => case E in {
    | .cLtt(Lc,.cV(Nm,Tp),.cCel(CLc,Init,CTp),Inn) => valof{
      NInit = optCellExp(Init);
      NInn = optCellExp(Inn);
      St = ref initStats;
      analyzeExp(NInn,Nm,St);
      S = St!;
      if ~S.escaped && ~S.written then {
        if ~S.read then
          valis (isPureVal(NInit) ?? NInn || .cSeq(Lc,NInit,NInn))
        else {
          ElTp = typeOf(NInit);
          valis .cLtt(Lc,.cV(Nm,ElTp),NInit,unboxCellExp(NInn,Nm,ElTp))
        }
      } else
        valis .cLtt(Lc,.cV(Nm,Tp),.cCel(CLc,NInit,CTp),NInn)
    }
    | .cLtt(Lc,V,B,Inn) => .cLtt(Lc,V,optCellExp(B),optCellExp(Inn))
    | .cTerm(Lc,Op,Ix,Args) => .cTerm(Lc,Op,Ix,Args//optCellExp)
    | .cNth(Lc,R,Ix,Tp) => .cNth(Lc,optCellExp(R),Ix,Tp)
    | .cSetNth(Lc,R,Ix,V) => .cSetNth(Lc,optCellExp(R),Ix,optCellExp(V))
    | .cClos(Lc,Lb,Ar,Fr,Tp) => .cClos(Lc,Lb,Ar,optCellExp(Fr),Tp)
    | .cCel(Lc,X,Tp) => .cCel(Lc,optCellExp(X),Tp)
    | .cGet(Lc,X,Tp) => .cGet(Lc,optCellExp(X),Tp)
    | .cSvDrf(Lc,X,Tp) => .cSvDrf(Lc,optCellExp(X),Tp)
    | .cSvSet(Lc,L,R) => .cSvSet(Lc,optCellExp(L),optCellExp(R))
    | .cCall(Lc,Op,Args,Tp) => .cCall(Lc,Op,Args//optCellExp,Tp)
    | .cOCall(Lc,Op,Args,Tp) => .cOCall(Lc,optCellExp(Op),Args//optCellExp,Tp)
    | .cECall(Lc,Op,Args,Tp) => .cECall(Lc,Op,Args//optCellExp,Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => .cXECall(Lc,Op,Args//optCellExp,Tp,optCellExp(Tk))
    | .cSeq(Lc,L,R) => .cSeq(Lc,optCellExp(L),optCellExp(R))
    | .cCnj(Lc,L,R) => .cCnj(Lc,optCellExp(L),optCellExp(R))
    | .cDsj(Lc,L,R) => .cDsj(Lc,optCellExp(L),optCellExp(R))
    | .cNeg(Lc,R) => .cNeg(Lc,optCellExp(R))
    | .cCnd(Lc,G,L,R) => .cCnd(Lc,optCellExp(G),optCellExp(L),optCellExp(R))
    | .cCase(Lc,G,Cs,D,Tp) =>
      .cCase(Lc,optCellExp(G),Cs//((CL,P,R))=>(CL,P,optCellExp(R)),optCellExp(D),Tp)
    | .cIxCase(Lc,G,Cs,D,Tp) =>
      .cIxCase(Lc,optCellExp(G),Cs//((CL,P,R))=>(CL,P,optCellExp(R)),optCellExp(D),Tp)
    | .cMatch(Lc,P,X) => .cMatch(Lc,P,optCellExp(X))
    | .cResum(Lc,L,R,Tp) => .cResum(Lc,optCellExp(L),optCellExp(R),Tp)
    | .cSusp(Lc,L,R,Tp) => .cSusp(Lc,optCellExp(L),optCellExp(R),Tp)
    | .cVarNme(Lc,N,V,X) => .cVarNme(Lc,N,optCellExp(V),optCellExp(X))
    | .cTry(Lc,B,Tk,Ev,H,Tp) => .cTry(Lc,optCellExp(B),Tk,Ev,optCellExp(H),Tp)
    | .cThrw(Lc,Tk,X,Tp) => .cThrw(Lc,optCellExp(Tk),optCellExp(X),Tp)
    | .cValof(Lc,A,Tp) => .cValof(Lc,optCellAct(A),Tp)
    | _ default => E
  }

  optCellAct:(aAction) => aAction.
  optCellAct(Act) => valof{
    A0 = optCellActRec(Act);
    (A1,_) = fwdAct(A0,([]:set[string]),([]:map[string,cExp]));
    valis optCellActRec(A1)
  }

  isFreeInAct:(aAction,string) => boolean.
  isFreeInAct(A,Nm) => valof{
    St = ref initStats;
    analyzeAct(A,Nm,St);
    S = St!;
    valis S.read || S.written || S.escaped
  }

  optCellActRec:(aAction) => aAction.
  optCellActRec(A) => case A in {
    | .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,Tp)),.cCel(CLc,Init,CTp)),R) => valof{
      NInit = optCellExp(Init);
      NR = optCellActRec(R);
      St = ref initStats;
      analyzeAct(NR,Nm,St);
      S = St!;
      if ~S.escaped then {
        if ~S.read then {
          Dropped = dropCellWrites(NR,Nm);
          valis (isPureVal(NInit) ?? Dropped || mkSeq(Lc,.aDo(DLc,NInit),Dropped))
        } else if ~S.written then {
          ElTp = typeOf(NInit);
          valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,ElTp)),NInit),unboxCellAct(NR,Nm,ElTp))
        } else
          valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,Tp)),.cCel(CLc,NInit,CTp)),NR)
      } else
        valis .aSeq(Lc,.aDefn(DLc,.cVar(VLc,.cV(Nm,Tp)),.cCel(CLc,NInit,CTp)),NR)
    }
    -- Extend .aLtt scope over trailing actions so fwdAct can forward values bound in Inn.
    | .aSeq(Lc,.aLtt(LLc,V,B,Inn),R) where ~isFreeInAct(R,vName(V)) =>
      .aLtt(LLc,V,optCellExp(B),optCellActRec(mkSeq(Lc,Inn,R)))
    | .aSeq(Lc,L,R) => mkSeq(Lc,optCellActRec(L),optCellActRec(R))
    | .aLbld(Lc,Lb,Inn) => .aLbld(Lc,Lb,optCellActRec(Inn))
    | .aValis(Lc,E) => .aValis(Lc,optCellExp(E))
    | .aDo(Lc,E) => .aDo(Lc,optCellExp(E))
    | .aSetNth(Lc,R,Ix,V) => .aSetNth(Lc,optCellExp(R),Ix,optCellExp(V))
    | .aDefn(Lc,P,E) => .aDefn(Lc,P,optCellExp(E))
    | .aMatch(Lc,P,E) => .aMatch(Lc,P,optCellExp(E))
    | .aAsgn(Lc,L,R) => .aAsgn(Lc,optCellExp(L),optCellExp(R))
    | .aCase(Lc,G,Cs,D) =>
      .aCase(Lc,optCellExp(G),Cs//((CL,P,R))=>(CL,P,optCellActRec(R)),optCellActRec(D))
    | .aIxCase(Lc,G,Cs,D) =>
      .aIxCase(Lc,optCellExp(G),Cs//((CL,P,R))=>(CL,P,optCellActRec(R)),optCellActRec(D))
    | .aIftte(Lc,G,T,E) => .aIftte(Lc,optCellExp(G),optCellActRec(T),optCellActRec(E))
    | .aWhile(Lc,G,B) => .aWhile(Lc,optCellExp(G),optCellActRec(B))
    | .aTry(Lc,B,Tk,Ev,H) => .aTry(Lc,optCellActRec(B),Tk,Ev,optCellActRec(H))
    | .aThrw(Lc,Tk,E) => .aThrw(Lc,optCellExp(Tk),optCellExp(E))
    | .aLtt(Lc,V,B,Inn) => .aLtt(Lc,V,optCellExp(B),optCellActRec(Inn))
    | .aVarNme(Lc,N,V,Inn) => .aVarNme(Lc,N,optCellExp(V),optCellActRec(Inn))
    | _ default => A
  }
}
