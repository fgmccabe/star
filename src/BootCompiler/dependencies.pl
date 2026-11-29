:- module(dependencies,[dependencies/4]).

:- use_module(topsort).
:- use_module(abstract).
:- use_module(errors).
:- use_module(misc).
:- use_module(operators).
:- use_module(wff).

dependencies(Dfs,Opts,Groups,Annots) :-
  allRefs(Dfs,[],ARefs),
  collectThetaRefs(Dfs,ARefs,Annots,Defs),!,
  topsort(Defs,Groups,misc:same),
  (is_member(showGroups,Opts) -> showGroups(Groups) ; true).

allRefs([(con(N),_,[St])|Defs],SoFar,AllRefs) :-
  conRefs(con(N),St,SoFar,Rf0),
  allRefs(Defs,Rf0,AllRefs).
allRefs([(N,_,_)|Defs],SoFar,AllRefs) :-
  allRefs(Defs,[N|SoFar],AllRefs).
allRefs([],SoFar,SoFar).

conRefs(N,St,R,Rfs) :-
  isContractStmt(St,_,_,_,_,Els),
  rfold(Els,dependencies:conRef(N),R,Rfs).

conRef(N,St,Rfs,[(var(Nm),N)|Rfs]) :-
  isTypeDecl(St,_,V,_),!,
  isIden(V,Nm).
conRef(_,_,Rfs,Rfs).

collectThetaRefs([],_,_,[]).
collectThetaRefs([(cns(Nm),Lc,[Def])|Defs],AllRefs,Annots,[(cns(Nm),Refs,Lc,[Def])|Dfns]) :-
  collectTypeRefs(Def,AllRefs,[],Refs),
  collectThetaRefs(Defs,AllRefs,Annots,Dfns).
collectThetaRefs([(Defines,Lc,Def)|Defs],AllRefs,Annots,[(Defines,Refs,Lc,Def)|Dfns]) :-
  collectStmtRefs(Def,AllRefs,Annots,[],Refs),
  collectThetaRefs(Defs,AllRefs,Annots,Dfns).

collectStmtRefs([],_,_,Refs,Refs).
collectStmtRefs([St|Stmts],All,Annots,R,Refs) :-
  collStmtRefs(St,All,Annots,R,R0),!,
  collectStmtRefs(Stmts,All,Annots,R0,Refs).

collStmtRefs(St,All,_,R,Rfs) :-
  isTypeDecl(St,_,_,Tp),!,
  collectTypeRefs(Tp,All,R,Rfs).
collStmtRefs(St,All,Annots,R,Rx) :-
  isPublic(St,_,I),!,
  collStmtRefs(I,All,Annots,R,Rx).
collStmtRefs(St,All,Annots,R,Rx) :-
  isPrivate(St,_,I),!,
  collStmtRefs(I,All,Annots,R,Rx).
collStmtRefs(St,All,Annots,SoFar,Refs) :-
  isDefn(St,_,H,Exp),
  collectAnnotRefs(H,All,Annots,SoFar,R0),
  collectHeadRefs(H,All,R0,R1),
  collectTermRefs(Exp,All,R1,Refs).
collStmtRefs(St,All,Annots,Rfs,Rfx) :-
  isAssignment(St,_,L,R),!,
  collectAnnotRefs(L,All,Annots,Rfs,R0),
  collectTermRefs(L,All,R0,Rf0),
  collectTermRefs(R,All,Rf0,Rfx).
collStmtRefs(St,All,Annots,SoFar,Refs) :-
  isEquation(St,_,H,Cond,Exp),
  collectAnnotRefs(H,All,Annots,SoFar,R0),
  collectHeadRefs(H,All,R0,R1),
  collectGuardRefs(Cond,All,R1,R2),
  collectTermRefs(Exp,All,R2,Refs).
collStmtRefs(St,All,Annots,SoFar,Refs) :-
  isProcedure(St,_,H,G,A),
  collectAnnotRefs(H,All,Annots,SoFar,R0),
  collectHeadRefs(H,All,R0,R1),
  collectGuardRefs(G,All,R1,R2),
  collectDoRefs(A,All,R2,Refs).
collStmtRefs(C,All,_,R,Refs) :-
  isAlgebraicTypeStmt(C,_,_,Cx,_,Body),
  collConstraints(Cx,All,R,Rf0),
  collectConstructorRefs(Body,All,Rf0,Refs).
collStmtRefs(C,All,_,R,Refs) :-
  isStructTypeStmt(C,_,_,_,Cx,_,_,Els),
  collConstraints(Cx,All,R,Rf0),
  collectFaceTypes(Els,All,Rf0,Refs).
collStmtRefs(C,All,_,R,Refs) :-
  isConstructorStmt(C),
  collectTypeRefs(C,All,R,Refs).
collStmtRefs(St,All,_,R0,Refs) :-
  isTypeExistsStmt(St,_,_,_,_,Tp),
  collectTypeRefs(Tp,All,R0,Refs).
collStmtRefs(St,All,_,R0,Refs) :-
  isTypeFunStmt(St,_,_,_,_,Tp),
  collectTypeRefs(Tp,All,R0,Refs).
collStmtRefs(St,All,_,R,Refs) :-
  isContractStmt(St,_,_,Cx,_,Defs),
  collConstraints(Cx,All,R,R0),
  collectFaceTypes(Defs,All,R0,Refs).
collStmtRefs(St,All,_,R0,Refs) :-
  isImplementationStmt(St,_,_,C,Con,B),
  collImplementationRefs(C,Con,B,All,R0,Refs).
collStmtRefs(St,All,_,R,Rx) :-
  isIntegrity(St,_,Inner),
  collectCondRefs(Inner,All,R,Rx).
collStmtRefs(St,All,_,R,Rx) :-
  isShow(St,_,Inner),
  collectTermRefs(Inner,All,R,Rx).
collStmtRefs(St,_,_,R,R) :-
  locOfAst(St,Lc),
  reportError("Cannot fathom definition %s",[St],Lc).

collectConstructorRefs(Body,All,Rf,Refs) :-
  isBinary(Body,_,"|",L,R),!,
  collectConstructorRefs(L,All,Rf,Rf0),
  collectConstructorRefs(R,All,Rf0,Refs).
collectConstructorRefs(Body,All,Rf,Refs) :-
  isUnary(Body,_,"|",R),!,
  collectConstructorRefs(R,All,Rf,Refs).
collectConstructorRefs(Body,_,Refs,Refs) :-
  isIden(Body,_,_),!.
collectConstructorRefs(Body,_,Refs,Refs) :-
  isEnum(Body,_,_),!.
collectConstructorRefs(Body,All,Rf,Refs) :-
  isRoundCon(Body,_,_,_,_,Args),!,
  collectTypeList(Args,All,Rf,Refs).
collectConstructorRefs(Body,All,Rf,Refs) :-
  isBraceCon(Body,_,_,_,_,Entries),!,
  collectFaceTypes(Entries,All,Rf,Refs).
collectConstructorRefs(Body,All,Rf,Refs) :-
  isPublic(Body,_,C),!,
collectConstructorRefs(C,All,Rf,Refs).
collectConstructorRefs(Body,All,Rf,Refs) :-
  isPrivate(Body,_,C),!,
collectConstructorRefs(C,All,Rf,Refs).

collImplementationRefs(C,Con,B,All,R0,Refs) :-
  collConstraints(C,All,R0,R1),
  collectTypeRefs(Con,All,R1,R2),
  collectTermRefs(B,All,R2,Refs).

collectHeadRefs(Hd,All,R0,Refs) :-
  isWhere(Hd,_,L,C),
  collectHeadRefs(L,All,R0,R1),
  collectCondRefs(C,All,R1,Refs).
collectHeadRefs(Hd,All,R0,Refs) :-
  isRoundTerm(Hd,_,A),
  collectTermListRefs(A,All,R0,Refs).
collectHeadRefs(_,_,R,R).

isConstructorStmt(C) :-
  isQuantified(C,_,I),
  isConstructorStmt(I).
isConstructorStmt(C) :-
  isXQuantified(C,_,I),
  isConstructorStmt(I).
isConstructorStmt(C) :-
  isPrivate(C,_,I),
  isConstructorStmt(I).
isConstructorStmt(C) :-
  isPublic(C,_,I),
  isConstructorStmt(I).
isConstructorStmt(C) :-
  isBinary(C,_,"<=>",_,_).

collConRefs(C,_,Refs,Refs) :-
  isIden(C,_,_).
collConRefs(C,All,R,Refs) :-
  isRoundTerm(C,_,Els),
  collectTypeList(Els,All,R,Refs).
collConRefs(C,All,R,Refs) :-
  isBraceTerm(C,_,_,A),
  collectFaceTypes(A,All,R,Refs).

collectClassRefs(Defs,All,SoFar,Refs) :-
  locallyDefined(Defs,All,Rest),
  collectStmtRefs(Defs,Rest,[],SoFar,Refs).

collectAnnotRefs(H,All,Annots,SoFar,Refs) :-
  headName(H,Nm),
  is_member((Nm,Tp),Annots),!,
  collectTypeRefs(Tp,All,SoFar,Refs).
collectAnnotRefs(_,_,_,Refs,Refs).

collConstraints([],_,R,R).
collConstraints([C|L],All,R,Refs) :-
  collConstraint(C,All,R,R0),
  collConstraints(L,All,R0,Refs).

collConstraint(C,All,SoFar,Refs) :-
  isConstrained(C,Inner,Pre),!,
  collConstraints(Pre,All,SoFar,R0),
  collConstraint(Inner,All,R0,Refs).
collConstraint(C,All,SoFar,Refs) :-
  isRndTpl(C,_,[Inner]),!,
  collConstraint(Inner,All,SoFar,Refs).
collConstraint(C,All,SoFar,Refs) :-
  isBinary(C,_,",",L,R),!,
  collConstraint(L,All,SoFar,R0),
  collConstraint(R,All,R0,Refs).
collConstraint(C,All,Refs,Rfx) :-
  isSquare(C,_,Nm,Args),!,
  collectNmRef(con(Nm),All,Refs,R0),
  collectTypeList(Args,All,R0,Rfx).
collConstraint(C,All,Refs,Rfx) :-
  isDynamic(C,_,_,Tp),!,
  collectTypeRefs(Tp,All,Refs,Rfx).
collConstraint(C,All,Refs,Rfx) :-
  isRaises(C,_,Tp),!,
  collectTypeRefs(Tp,All,Refs,Rfx).
collConstraint(_,_,Refs,Refs).

locallyDefined([],All,All).
locallyDefined([St|Stmts],All,Rest) :-
  removeLocalDef(St,All,A0),
  locallyDefined(Stmts,A0,Rest).

removeLocalDef(St,All,Rest) :-
  ruleName(St,Nm,value),
  subtract(Nm,All,Rest).
removeLocalDef(_,All,All).

collectNmRef(N,_All,Rfs,Rfs) :-
  is_member(N,Rfs),!.
collectNmRef(N,All,Rfs,[N|Rfs]) :-
  is_member(N,All),!.
collectNmRef(N,All,Rfs,[M|Rfs]) :-
  is_member((N,M),All),!.
collectNmRef(_,_,Rfs,Rfs).

collectGuardRefs(none,_,Rfs,Rfs) :-!.
collectGuardRefs(some(G),A,R0,Refs) :-
  collectCondRefs(G,A,R0,Refs).

collectCondRefs(C,A,R0,Refs) :-
  isConjunct(C,_,L,R),
  collectCondRefs(L,A,R0,R1),
  collectCondRefs(R,A,R1,Refs).
collectCondRefs(C,A,R0,Refs) :-
  isConditional(C,_,T,L,R),
  collectCondRefs(T,A,R0,R1),
  collectCondRefs(L,A,R1,R2),
  collectCondRefs(R,A,R2,Refs).
collectCondRefs(C,A,R0,Refs) :-
  isDisjunct(C,_,L,R),
  collectCondRefs(L,A,R0,R1),
  collectCondRefs(R,A,R1,Refs).
collectCondRefs(C,A,R0,Refs) :-
  isNegation(C,_,R),
  collectCondRefs(R,A,R0,Refs).
collectCondRefs(C,A,R0,Refs) :-
  isTuple(C,[Inner]),
  collectCondRefs(Inner,A,R0,Refs).
collectCondRefs(C,A,R0,Refs) :-
  collectTermRefs(C,A,R0,Refs).

collectTermRefs(E,_,Rx,Rx) :-
  isAnon(E,_),!.
collectTermRefs(E,A,R0,Rx) :-
  isTypeAnnotation(E,_,L,R),
  collectTermRefs(L,A,R0,R1),
  collectTypeRefs(R,A,R1,Rx).
collectTermRefs(E,A,R0,Rx) :-
  isCoerce(E,_,L,R),
  collectTermRefs(L,A,R0,R1),
  collectTypeRefs(R,A,R1,Rx).
collectTermRefs(E,A,R0,Rx) :-
  isOptCoerce(E,_,L,R),
  collectTermRefs(L,A,R0,R1),
  collectTypeRefs(R,A,R1,Rx).
collectTermRefs(V,A,Rfs,Rx) :-
  isIden(V,Nm),
  collectNmRef(var(Nm),A,Rfs,Rf0),
  collectNmRef(cns(Nm),A,Rf0,Rx).
collectTermRefs(T,A,Rfs,Rx) :-
  isEnum(T,_,I),
  isIden(I,Nm),!,
  collectNmRef(cns(Nm),A,Rfs,Rx).
collectTermRefs(T,A,R,Rx) :-
  isLetDef(T,_,S,B),!,
  collectStmtRefs(S,A,[],R,R0),
  collectTermRefs(B,A,R0,Rx).
collectTermRefs(T,A,R,Rx) :-
  isLetRec(T,_,S,B),!,
  collectStmtRefs(S,A,[],R,R0),
  collectTermRefs(B,A,R0,Rx).
collectTermRefs(T,All,Rf,Rx) :-
  isMatch(T,_,L,R),!,
  collectTermRefs(L,All,Rf,Rf0),
  collectTermRefs(R,All,Rf0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isRoundTerm(T,O,Args),
  collectTermRefs(O,A,R0,R1),
  collectTermListRefs(Args,A,R1,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isConApply(T,_Lc,O,Args),
  collectTermRefs(O,A,R0,R1),
  collectTermListRefs(Args,A,R1,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isParen(T,I),
  collectTermRefs(I,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isRndTpl(T,_,Els),
  collectTermListRefs(Els,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isSquareTuple(T,_,Els),
  collectTermListRefs(Els,A,R0,Rx).
collectTermRefs(T,A,Rf,Rx) :-
  isCaseExp(T,_,G,C),!,
  collectTermRefs(G,A,Rf,R0),
  collectCaseRefs(C,collectTermRefs,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isOpen(T,_,E),!,
  collectTermRefs(E,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isSuppress(T,_,E),!,
  collectTermRefs(E,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isValof(T,_,E),!,
  collectDoRefs(E,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isCollect(T,_,E),!,
  collectDoRefs(E,A,R0,Rx).
collectTermRefs(T,A,R0,Rx) :-
  isTask(T,_,E),!,
  collectDoRefs(E,A,R0,Rx).
collectTermRefs(T,All,Rf,Rfx) :-
  isTry(T,_,L,C),!,
  collectTermRefs(L,All,Rf,Rf1),
  collectCaseRefs(C,collectTermRefs,All,Rf1,Rfx).
collectTermRefs(T,All,Rf,Rfx) :-
  isThrow(T,_,E),!,
  collectTermRefs(E,All,Rf,Rfx).
collectTermRefs(T,All,Rf,Rfx) :-
  isResume(T,_,Ts,Ms),!,
  collectTermRefs(Ts,All,Rf,Rf0),
  collectTermRefs(Ms,All,Rf0,Rfx).
collectTermRefs(T,All,Rf,Rfx) :-
  isSuspend(T,_,Ts,Ms),!,
  collectTermRefs(Ts,All,Rf,Rf0),
  collectTermRefs(Ms,All,Rf0,Rfx).
collectTermRefs(T,All,Rf,Rfx) :-
  isRetire(T,_,Ts,Ms),!,
  collectTermRefs(Ts,All,Rf,Rf0),
  collectTermRefs(Ms,All,Rf0,Rfx).
collectTermRefs(T,All,R,Rx) :-
  isThunk(T,_,V),!,
  collectTermRefs(V,All,R,Rx).
collectTermRefs(T,All,R,Rx) :-
  isThunkRef(T,_,V),!,
  collectTermRefs(V,All,R,Rx).
collectTermRefs(T,All,R,Rx) :-
  isQBraceTuple(T,_,Els),
  collectClassRefs(Els,All,R,Rx).
collectTermRefs(T,All,R,Rx) :-
  isBraceTuple(T,_,Els),
  collectStmtRefs(Els,All,[],R,Rx).
collectTermRefs(T,All,R,Rx) :-
  isBraceTerm(T,_,Op,Els),
  collectTermRefs(Op,All,R,R0),
  collectClassRefs(Els,All,R0,Rx).
collectTermRefs(T,All,R,Rx) :-
  isQBraceTerm(T,_,Op,Els),
  collectTermRefs(Op,All,R,R0),
  collectStmtRefs(Els,All,[],R0,Rx).
collectTermRefs(T,All,R,Rx) :-
  isSquareTerm(T,Op,A),
  collectTermRefs(Op,All,R,R0),
  collectIndexRefs(A,All,R0,Rx).
collectTermRefs(T,All,R0,Rx) :-
  isEquation(T,_,L,C,R),
  collectTermRefs(L,All,R0,R1),
  collectGuardRefs(C,All,R1,R2),
  collectTermRefs(R,All,R2,Rx).
collectTermRefs(T,All,R0,Refs) :-
  isProcedure(T,_,H,G,A),
  collectHeadRefs(H,All,R0,R1),
  collectGuardRefs(G,All,R1,R2),
  collectDoRefs(A,All,R2,Refs).
collectTermRefs(T,All,R,Rx) :-
  isRef(T,_,A),!,
  collectTermRefs(A,All,R,Rx).
collectTermRefs(T,All,R,Rx) :-
  isCellRef(T,_,A),!,
  collectTermRefs(A,All,R,Rx).
collectTermRefs(app(_,Op,Args),All,R,Rx) :-
  collectTermRefs(Op,All,R,R0),
  collectTermRefs(Args,All,R0,Rx).
collectTermRefs(_,_,Rx,Rx).

collectTermListRefs([],_,Rx,Rx).
collectTermListRefs([E|L],A,R0,Rx) :-
  collectTermRefs(E,A,R0,R1),
  collectTermListRefs(L,A,R1,Rx).

collectLetRefs(S,B,A,R,Rx) :-
  collectStmtRefs(S,A,[],R,R0),
  collectTermRefs(B,A,R0,Rx).

collectIndexRefs([A],All,R,Rx) :-
  isBinary(A,_,"->",Ky,Vl),!,
  collectTermRefs(Ky,All,R,R0),
  collectTermRefs(Vl,All,R0,Rx).
collectIndexRefs([A],All,R,Rx) :-
  isNegation(A,_,Ky),!,
  collectTermRefs(Ky,All,R,Rx).
collectIndexRefs(A,All,R,Rx) :-
  collectTermListRefs(A,All,R,Rx).

collectFaceRefs([],_,R,R).
collectFaceRefs([St|L],All,R0,Rx) :-
  collectStmtRefs(St,All,[],R0,R1),
  collectFaceRefs(L,All,R1,Rx).

collectCaseRefs([],_,_,Rf,Rf) :-!.
collectCaseRefs([E|Cs],C,A,Rf,Rx) :-
  isEquation(E,_,L,Cond,R),!,
  collectTermRefs(L,A,Rf,R0),
  collectGuardRefs(Cond,A,R0,R1),
  call(C,R,A,R1,R2),
  collectCaseRefs(Cs,C,A,R2,Rx).
collectCaseRefs([E|Cs],C,A,Rf,Rx) :-
  isProcedure(E,_,L,Cond,R),!,
  collectTermRefs(L,A,Rf,R0),
  collectGuardRefs(Cond,A,R0,R1),
  collectDoRefs(R,A,R1,R2),
  collectCaseRefs(Cs,C,A,R2,Rx).
collectCaseRefs([C|Cs],C,A,R,Rf) :-
  locOfAst(C,Lc),
  reportError("Cannot fathom case  %s",[C],Lc),
  collectCaseRefs(Cs,C,A,R,Rf).

collectDoRefs(T,All,Rf,Rfx) :-
  isActionSeq(T,_,L,R),!,
  collectDoRefs(L,All,Rf,Rf1),
  collectDoRefs(R,All,Rf1,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isActionSeq(T,_,L),!,
  collectDoRefs(L,All,Rf,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isBraceTuple(T,_,[St]),!,
  collectDoRefs(St,All,Rf,Rfx).
collectDoRefs(T,_,Rf,Rf) :-
  isBraceTuple(T,_,[]),!.
collectDoRefs(T,All,Rf,Rfx) :-
  isLbldAction(T,_,_,[A]),!,
  collectDoRefs(A,All,Rf,Rfx).
collectDoRefs(T,_,Rfx,Rfx) :-
  isBreak(T,_,_),!.
collectDoRefs(T,All,Rf,Rfx) :-
  isTypeDecl(T,_,_,Tp),!,
  collectTypeRefs(Tp,All,Rf,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isDefn(T,_,L,R),!,
  collectTermRefs(L,All,Rf,Rf0),
  collectTermRefs(R,All,Rf0,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isMatch(T,_,L,R),!,
  collectTermRefs(L,All,Rf,Rf0),
  collectTermRefs(R,All,Rf0,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isIfThenElse(T,_,Tt,H,E),!,
  collectTermRefs(Tt,All,Rf,Rf0),
  collectDoRefs(H,All,Rf0,Rf1),
  collectDoRefs(E,All,Rf1,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isIfThen(T,_,Tt,H),!,
  collectTermRefs(Tt,All,Rf,Rf0),
  collectDoRefs(H,All,Rf0,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isCaseExp(T,_,Exp,Cases),!,
  collectTermRefs(Exp,All,Rf,R0),
  collectCaseRefs(Cases,collectDoRefs,All,R0,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isWhileDo(T,_,Tt,B),!,
  collectTermRefs(Tt,All,Rf,Rf0),
  collectDoRefs(B,All,Rf0,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isTry(T,_,L,C),!,
  collectDoRefs(L,All,Rf,Rf1),
  collectCaseRefs(C,collectDoRefs,All,Rf1,Rfx).
collectDoRefs(T,A,R,Rx) :-
  isLetDef(T,_,S,B),!,
  collectStmtRefs(S,A,[],R,R0),
  collectDoRefs(B,A,R0,Rx).
collectDoRefs(T,A,R,Rx) :-
  isLetRec(T,_,S,B),!,
  collectStmtRefs(S,A,[],R,R0),
  collectDoRefs(B,A,R0,Rx).
collectDoRefs(T,All,Rf,Rfx) :-
  isThrow(T,_,E),!,
  collectTermRefs(E,All,Rf,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isValis(T,_,E),!,
  collectTermRefs(E,All,Rf,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isElemis(T,_,E),!,
  collectTermRefs(E,All,Rf,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  isAssignment(T,_,L,R),!,
  collectTermRefs(L,All,Rf,Rf0),
  collectTermRefs(R,All,Rf0,Rfx).
collectDoRefs(T,All,Rf,Rfx) :-
  collectTermRefs(T,All,Rf,Rfx).

collectTypeRefs(V,All,SoFar,Rx) :-
  isIden(V,Nm),
  collectTypeName(Nm,All,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isSquareTerm(T,Op,A),
  collectTypeRefs(Op,All,SoFar,R0),
  collectTypeList(A,All,R0,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isGeneratorType(T,_,A),
  collectTypeRefs(A,All,SoFar,Rx).
collectTypeRefs(St,_,SoFar,SoFar) :-
  isBinary(St,_,"@",_,_).
collectTypeRefs(St,_,SoFar,SoFar) :-
  isUnary(St,_,"@",_).
collectTypeRefs(T,All,SoFar,Rx) :-
  isFuncType(T,_,L,R),
  collectTypeRefs(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isThrows(T,_,L,R),
  collectTypeRefs(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isProcType(T,_,AT,none),!,
  collectTypeRefs(AT,All,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isProcType(T,_,AT,some(ET)),!,
  collectTypeRefs(AT,All,SoFar,R0),
  collectTypeRefs(ET,All,R0,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isBinary(T,_,"<=>",L,R),
  collectTypeRefs(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rx).
collectTypeRefs(T,All,SoFar,Rest) :-
  isBinary(T,_,"|=",L,R),
  collConstraint(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rest).
collectTypeRefs(T,All,SoFar,Rest) :-
  isBinary(T,_,"->>",L,R),
  collectTypeRefs(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rest).
collectTypeRefs(T,All,SoFar,Rx) :-
  isTypeLambda(T,_,L,R),
  collectTypeRefs(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rx).
collectTypeRefs(C,All,SoFar,Rx) :-
  isBinary(C,_,",",L,R),
  collectTypeRefs(L,All,SoFar,R0),
  collectTypeRefs(R,All,R0,Rx).
collectTypeRefs(T,All,R,Rx) :-
  isFieldAcc(T,_,L,_),
  collectTermRefs(L,All,R,Rx).
collectTypeRefs(T,All,R,Rx) :-
  isTupleAcc(T,_,L,_),
  collectTermRefs(L,All,R,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isUnary(T,_,"ref",L),
  collectTypeRefs(L,All,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isBraceTuple(T,_,A),
  collectFaceTypes(A,All,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isBraceTerm(T,_,_,A),
  collectFaceTypes(A,All,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isQuantified(T,Q,A),
  filterOutQ(Q,All,SubAll),
  collectTypeRefs(A,SubAll,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isXQuantified(T,Q,A),
  filterOutQ(Q,All,SubAll),
  collectTypeRefs(A,SubAll,SoFar,Rx).
collectTypeRefs(T,All,SoFar,Rx) :-
  isTuple(T,Args),
  collectTypeList(Args,All,SoFar,Rx).
collectTypeRefs(T,All,R,Rx) :-
  isApply(T,_,Op,Arg),
  collectTypeRefs(Op,All,R,R0),
  collectTypeRefs(Arg,All,R0,Rx).

filterOutQ([],All,All).
filterOutQ([I|Q],All,Ax) :-
  isIden(I,_,Nm),
  filterOut(tpe(Nm),All,A0),
  filterOutQ(Q,A0,Ax).
filterOutQ([I|Q],All,Ax) :-
  isBinary(I,_,"/",V,_),
  isIden(V,_,Nm),
  filterOut(tpe(Nm),All,A0),
  filterOutQ(Q,A0,Ax).

filterOut(Q,A,Ax) :-
  filter(A,dependencies:notEq(Q),Ax).

notEq(A,B) :- A\=B.

collectTypeList([],_,Rx,Rx).
collectTypeList([T|List],All,SoFar,Rx) :-
  isTypeAnnotation(T,_,_,Tp),!,
  collectTypeRefs(Tp,All,SoFar,R0),
  collectTypeList(List,All,R0,Rx).
collectTypeList([Tp|List],All,SoFar,Rx) :-
  collectTypeRefs(Tp,All,SoFar,R0),
  collectTypeList(List,All,R0,Rx).

collectFaceTypes([],_,Rx,Rx).
collectFaceTypes([T|List],All,R,Rx) :-
  collectFaceType(T,All,R,R0),
  collectFaceTypes(List,All,R0,Rx).

collectFaceType(T,All,R,Rx) :-
  isTypeDecl(T,_,_,Tp),
  collectTypeRefs(Tp,All,R,Rx).
collectFaceType(T,All,R,Rx) :-
  isTypeFunStmt(T,_,_,_,_,Tp),
  collectTypeRefs(Tp,All,R,Rx).
collectFaceType(_,_,R,R).

collectTypeName(Nm,All,Rx,[tpe(Nm)|Rx]) :-
  is_member(tpe(Nm),All),
  \+is_member(tpe(Nm),Rx),!.
collectTypeName(_,_,Rx,Rx).

collectLabelRefs(Lb,All,R0,Rx) :- collectTermRefs(Lb,All,R0,Rx).

showGroups([]).
showGroups([G|M]) :-
  reportMsg("Group:",[]),
  showGroup(G),
  showGroups(M).

showGroup([]).
showGroup([(Def,Lc,St)|M]) :-
  reportMsg("Def %s",[Def],Lc),
  reportMsg("Statement(s) %s",[St],Lc),
  showGroup(M).

showRefs(Msg,Refs) :-
  reportMsg("%s references: %s",[Msg,Refs]).
