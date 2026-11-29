:-module(wff,[isAnnotation/4,isQuote/3,
	      isAlgebraicTypeStmt/6,mkAlgebraicTypeStmt/6,
	      isStructTypeStmt/8,mkStructTypeStmt/8,
	      isConstructorType/6,constructorType/6,
	      isRoundCon/6,isBraceCon/6,
	      isRndTpl/3,mkRndTpl/3,
	      isParen/3,mkParen/3,
	      isAnonBrace/3,mkAnonBrace/3,
	      isUnreachable/2,
	      isQuantified/3,isXQuantified/3,reUQuant/3,reXQuant/3,
	      isConstrained/3,reConstrain/3,
	      isSuppress/3,mkSuppress/3,
	      isContractStmt/6,contractStmt/6,
	      isImplementationStmt/6,implementationStmt/6,
	      implementedContractName/2,
	      isTypeDecl/4,mkTypeDecl/4,
	      isTypeExists/4,typeExists/4,
	      isTypeExistsStmt/6,typeExistsStmt/6,isTypeFunStmt/6,typeFunStmt/6,
	      isTypeAnnotation/4,typeAnnotation/4,isTypeField/4,mkTypeField/4,
	      isTypeLambda/4,typeLambda/4,typeName/2,
	      isFuncType/4,funcType/4,
	      isProcType/4,mkProcType/4,
	      isTaskType/3,mkTaskType/3,
	      mkSqType/4,
	      isEnum/3,mkEnum/3,isAnon/2,mkAnon/2,
	      isConApply/4,mkConApply/4,
	      isImport/3, isPrivate/3,isPublic/3,mkPrivate/3,mkPublic/3,
	      isDefault/3,isDefault/4,mkDefault/3,
	      isLiteralInteger/3,isLiteralFloat/3,isLiteralBigInt/3,
	      isIntegrity/3,isShow/3,isTrace/4,
	      isOpen/3,mkOpen/3,
	      isConditional/5,conditional/5,
	      mergeCond/4,
	      isParseCall/4,mkParseCall/4,
	      isEquation/4,isEquation/5,mkEquation/5,
	      buildEquation/7,
	      isProcedure/5,mkProcedure/5,
	      isDefn/4,isAssignment/4,isRef/3,mkRef/3,isCellRef/3,cellRef/3,
	      isSequence/4,mkSequence/3,mkSequence/4,
	      assignment/4,eqn/4,eqn/5,
	      mkDefn/4,mkLoc/2,
	      ruleName/3,headName/2,
	      isWhere/4,mkWhere/4,mkWherePtn/4,mkWhereEquality/3,
	      isCoerce/4,coerce/4,isOptCoerce/4,optCoerce/4,
	      isFieldAcc/4,fieldAcc/4,isIndexTerm/4,mkIndexTerm/4,isTupleAcc/4,tupleAcc/4,
	      isRecordUpdate/5,recordUpdate/5,
	      isSlice/5,isSplice/6,
	      isOptionMatch/4,optionMatch/4,
	      isOptVal/3,mkOptVal/3,isOptionCond/4,mkOptionCond/4,
	      isConjunct/4,conjunct/4,isDisjunct/4,disjunct/4,
	      isForall/4,mkForall/4,isNegation/3,negation/3,
	      isMatch/4,match/4,isSearch/4,search/4,
	      isMapLiteral/3,mkMapLiteral/3,
	      isDo/3,
	      isComprehension/4,mkComprehension/4,
	      isIotaComprehension/4,
	      isTotalizerComprehension/6,mkTotalizerComprehension/6,
	      isTestComprehension/3,mkTestComprehension/3,
	      isGenerator/3,mkGenerator/3,
	      isGeneratorType/3,mkGeneratorType/3,
	      isTask/3,mkTask/3,
	      isCaseExp/4,caseExp/4,
	      isValof/3,mkValof/3,isValis/3,mkValis/3,
	      isCollect/3,mkCollect/3,isElemis/3,mkElemis/3,
	      isTry/4,mkTry/4,
	      isThrow/3,mkThrow/3,
	      isThrows/4,mkThrows/4,
	      isResume/4,mkResume/4,isSuspend/4,mkSuspend/4,isRetire/4,mkRetire/4,
	      isResumeThrow/4,mkResumeThrow/4,
	      isThunk/3,mkThunk/3,isThunkRef/3,mkThunkRef/3,
	      isDynamic/4,mkDynamic/4,
	      isRaises/3,mkRaises/3,
	      isBreak/3,mkBreak/3,isLbldAction/4,mkLbldAction/4,
	      isIfThenElse/5,isIfThen/4,mkIfThenElse/5,mkIfThen/4,
	      isWhileDo/4,isForDo/4,isForDo/5,
	      isForComprehension/5,mkForComprehension/5,
	      mkWhileDo/4,mkForDo/5,
	      isActionSeq/4,isActionSeq/3,mkActionSeq/4,deSequence/2,reSequence/2,
	      isLetDef/4,isLetRec/4,mkLetDef/4,mkLetRec/4,
	      whereTerm/4,
	      packageName/2,pkgName/2,
	      collectImports/3,
	      isComma/4,comma/4,deComma/2,reComma/2,
	      isCons/4,mkCons/4,
	      isPair/4,pair/4,
	      isUnaryMinus/3,
	      unitTpl/2,
	      foldOverAction/3]).
:- use_module(abstract).
:- use_module(misc).
:- use_module(errors).
:- use_module(operators).

isAnnotation(St,Lc,none,A) :-
  isUnary(St,Lc,"@",A).
isAnnotation(St,Lc,some(L),R) :-
  isBinary(St,Lc,"@",L,R).

isImport(St,Lc,M) :-
  isUnary(St,Lc,"public",I),!,
  isImport(I,_,M).
isImport(St,Lc,M) :-
  isUnary(St,Lc,"private",I),!,
  isImport(I,_,M).
isImport(St,Lc,M) :-
  isUnary(St,Lc,"import",M).

findImport(St,_,Spec) :-
  isPrivate(St,_Lc,I),!,
  findImport(I,private,Spec).
findImport(St,_,Spec) :-
  isPublic(St,_,I),!,
  findImport(I,public,Spec).
findImport(St,Viz,importPk(Lc,Viz,Pkg)) :-
  isImport(St,Lc,P),!,
  pkgName(P,Pkg).

collectImports([],[],[]) :-!.
collectImports([A|As],[Spec|I],Oth) :-
  findImport(A,private,Spec),!,
  collectImports(As,I,Oth).
collectImports([A|As],I,[A|Oth]) :-
  collectImports(As,I,Oth).

isPrivate(St,Lc,I) :-
  isUnary(St,Lc,"private",I).

isPublic(St,Lc,I) :-
  isUnary(St,Lc,"public",I).

mkPrivate(Lc,E,Ex) :-
  unary(Lc,"private",E,Ex).

mkPublic(Lc,E,Ex) :-
  unary(Lc,"public",E,Ex).

isTypeAnnotation(St,Lc,V,T) :-
  isBinary(St,Lc,":",V,T),!.

typeAnnotation(Lc,V,T,St) :-
  binary(Lc,":",V,T,St).

isAlgebraicTypeStmt(Stmt,Lc,Q,Cx,Head,Body) :-
  isBinary(Stmt,Lc,"::=",Lhs,Body),
  isRoundConstructors(Body),!,
  getQuantifiers(Lhs,Q,Inner),
  isConstrainedTp(Inner,Cx,Head).

isRoundConstructors(Body) :-
  isBinary(Body,_,"|",L,R),!,
  isRoundConstructors(L),
  isRoundConstructors(R).
isRoundConstructors(Body) :-
  isUnary(Body,_,"|",R),!,
  isRoundConstructors(R).
isRoundConstructors(Body) :-
  isEnum(Body,_Lc,E),isIden(E,_,_),!.
isRoundConstructors(Body) :-
  isRoundCon(Body,_XQ,_XC,_Lc,_Nm,_Els),!.

mkAlgebraicTypeStmt(Lc,Q,Cx,Head,Body,S) :-
  reConstrain(Cx,Head,H0),
  reUQuant(Q,H0,H1),
  binary(Lc,"::=",H1,Body,S).

isStructTypeStmt(Stmt,Lc,Q,XQ,Cx,Head,Nm,Els) :-
  isBinary(Stmt,Lc,"::=",Lhs,Body),
  isBraceCon(Body,XQ,Cx,_,Nm,Els),
  getQuantifiers(Lhs,Q,Head).

mkStructTypeStmt(Lc,Q,X,Cx,H,Nm,Els,Stmt) :-
  braceTerm(Lc,name(Lc,Nm),Els,Br),
  reXQuant(X,Br,B1),
  reConstrain(Cx,H,H0),
  reUQuant(Q,H0,H1),
  binary(Lc,"::=",H1,B1,Stmt).

isConstructor(C,Lc,C,[]) :-
  isIden(C,Lc,_).
isConstructor(C,Lc,E,[]) :-
  isEnum(C,Lc,E),
  isIden(E,_,_).
isConstructor(C,Lc,N,Args) :-
  isRound(C,Lc,N,Args),
  isIden(N,_).
isConstructor(C,Lc,Op,Args) :-
  isEnum(C,Lc,I),
  isRound(I,_,Op,Args),
  isIden(Op,_,_).

isParen(tuple(Lc,"()",[El]),Lc,El) :-
  \+isTuple(El,_,_),!.

mkParen(Lc,El,tuple(Lc,"()",[El])).

isRndTpl(tuple(Lc,"()",Args),Lc,Args) :-!.
isRndTpl(tuple(Lc,"⟨⟩",Args),Lc,Args) :-!.
isRndTpl(A,Lc,Args) :-
  isUnary(A,Lc,".",tuple(_,"()",Args)).

mkRndTpl(Lc,Els,tuple(Lc,"⟨⟩",Els)).

isRoundCon(C,XQ,XC,Lc,Nm,Els) :-
  isCon(C,wff:isConstructor,XQ,XC,Lc,N,Els),
  isIden(N,_,Nm).

isBraceCon(C,XQ,XC,Lc,Nm,Els) :-
  isCon(C,abstract:isBraceTerm,XQ,XC,Lc,N,Els),
  isIden(N,_,Nm).

isCon(C,Tst,[],[],Lc,Nm,Els) :-
  call(Tst,C,Lc,Nm,Els).
isCon(C,Tst,XQ,XC,Lc,Nm,Els) :-
  isXQuantified(C,XQ,I),
  isCon(I,Tst,_,XC,Lc,Nm,Els).
isCon(C,Tst,XQ,XC,Lc,Nm,Els) :-
  isConstrained(C,I,XC),
  isCon(I,Tst,XQ,_,Lc,Nm,Els).

isConstructorType(A,Lc,U,X,L,R) :-
  isQuantified(A,U,I),!,
  isConstructorType(I,Lc,_U,X,L,R).
isConstructorType(A,Lc,U,X,L,R) :-
  isXQuantified(A,X,I),!,
  isConstructorType(I,Lc,U,_X,L,R).
isConstructorType(A,Lc,[],[],L,R) :-
  isBinary(A,Lc,"<=>",L,R).

constructorType(Lc,U,X,L,R,Tp) :-
  binary(Lc,"<=>",L,R,T0),
  reXQuant(X,T0,T1),
  reUQuant(U,T1,Tp).

isEnum(C,Lc,Id) :-
  isUnary(C,Lc,".",Id),!.

mkEnum(Lc,Id,E) :-
  unary(Lc,".",name(Lc,Id),E).

isConApply(T,Lc,Op,Args) :-
  isUnary(T,Lc,".",I),
  isRoundTerm(I,Op,Args),!.

mkConApply(Lc,Op,Args,T) :-
  roundTerm(Lc,Op,Args,I),
  unary(Lc,".",I,T).

isAnon(name(Lc,"_"),Lc).

mkAnon(Lc,name(Lc,"_")).

isAnonBrace(T,Lc,Els) :-
  isBraceTuple(T,Lc,Els),
  check_implies(is_member(S,Els),isDefinition(S)).

mkAnonBrace(Lc,Els,T) :-
  braceTuple(Lc,Els,T).

isQuantified(T,Q,B) :-
  isBinary(T,_,"~~",L,B),
  isUnary(L,_,"all",V),
  deComma(V,Q).

isXQuantified(T,Q,B) :-
  isBinary(T,_,"~~",L,B),
  isUnary(L,_,"exists",V),
  deComma(V,Q).

reUQuant([],T,T).
reUQuant(Q,T,QT) :-
  reComma(Q,V),
  locOfAst(T,Lc),
  unary(Lc,"all",V,QV),
  binary(Lc,"~~",QV,T,QT).

reXQuant([],T,T).
reXQuant(Q,T,QT) :-
  reComma(Q,V),
  locOfAst(T,Lc),
  unary(Lc,"exists",V,QV),
  binary(Lc,"~~",QV,T,QT).

getQuantifiers(T,Q,B) :- isQuantified(T,Q,B),!.
getQuantifiers(T,Q,T) :- isSquareTerm(T,_,Q), !.
getQuantifiers(T,[],T).

isContractStmt(St,Lc,Quants,Constraints,Con,Body) :-
  isUnary(St,Lc,"contract",I),
  isBinary(I,_,"::=",Lhs,B),
  isBraceTuple(B,_,Body),
  isContractSpec(Lhs,Quants,Constraints,Con).

contractStmt(Lc,Q,C,T,B,St) :-
  contractSpec(Lc,Q,C,T,Spec),
  braceTuple(Lc,B,Body),
  binary(Lc,"::=",Spec,Body,S0),
  unary(Lc,"contract",S0,St).

isContractSpec(S,Quants,Constraints,Con) :-
  isQuantified(S,Quants,B),
  isContractSpec(B,_,Constraints,Con).
isContractSpec(S,[],Constraints,Con) :-
  isBinary(S,_,"|=",L,R),
  deComma(L,Constraints),
  isContractSpec(R,_,_,Con).
isContractSpec(S,[],[],S) :-
  isSquareTerm(S,_,_).
isContractSpec(S,[],[],S) :-
  isIden(S,_).

contractSpec(_Lc,Q,C,Tp,Spec) :-
  reConstrain(C,Tp,T0),
  reUQuant(Q,T0,Spec).

isImplementationStmt(St,Lc,Q,Cx,Con,Body) :-
  isUnary(St,Lc,"implementation",I),
  isImplSpec(I,Q,Cx,Con,Body).

isImplSpec(S,Quants,Constraints,Con,Body) :-
  isQuantified(S,Quants,B),
  isImplSpec(B,_,Constraints,Con,Body).
isImplSpec(S,[],Constraints,Con,Body) :-
  isBinary(S,_,"|=",L,R),
  deComma(L,Constraints),
  isImplSpec(R,_,_,Con,Body).
isImplSpec(S,[],[],Con,Body) :-
  isBinary(S,_,"=>",Con,Body).

implementationStmt(Lc,Q,Cx,Con,Body,St) :-
  binary(Lc,"=>",Con,Body,S0),
  reConstrain(Cx,S0,S1),
  reUQuant(Q,S1,S2),
  unary(Lc,"implementation",S2,St).

implementedContractName(Sq,INm) :-
  isSquare(Sq,Nm,A),!,
  appStr(Nm,S0,S1),
  marker(over,M),
  surfaceNames(A,M,S1,[]),
  string_chars(INm,S0).
implementedContractName(L,Nm) :-
  isIden(L,Nm),!.
implementedContractName(L,"ref") :-
  isRef(L,_,_),!.
  
surfaceNames([],_,S,S).
surfaceNames([T|_],Sep,S0,Sx) :-
  isBinary(T,_,"->>",L,_),!,
  deComma(L,Els),
  surfaceNames(Els,Sep,S0,Sx).
surfaceNames([T|L],Sep,S0,Sx) :-
  surfaceName(T,SN),
  appStr(Sep,S0,S1),
  appStr(SN,S1,S2),
  surfaceNames(L,Sep,S2,Sx).

surfaceName(N,Nm) :-
  isIden(N,Nm).
surfaceName(N,Nm) :-
  isSquare(N,Nm,_).
surfaceName(T,Nm) :-
  isQuantified(T,_,B),
  surfaceName(B,Nm).
surfaceName(T,Nm) :-
  isTypeLambda(T,_,_,Rhs),
  surfaceName(Rhs,Nm).
surfaceName(T,Nm) :-
  isTuple(T,_,A),
  length(A,Ar),
  swritef(Nm,"()%d",[Ar]).
surfaceName(T,"=>") :-
  isFuncType(T,_,_,_).
surfaceName(T,"ref") :-
  isRef(T,_,_),!.

isDynamic(A,Lc,Nm,Tp) :-
  isBinary(A,Lc,":",L,Tp),
  isIden(L,Nm),!.

mkDynamic(Lc,Nm,Tp,D) :-
  binary(Lc,":",name(Lc,Nm),Tp,D).

isRaises(A,Lc,Tp) :-
  isUnary(A,Lc,"raises",Tp).

mkRaises(Lc,Tp,D) :-
  unary(Lc,"raises",Tp,D).

isConstrainedTp(T,C,R) :-
  isConstrained(T,R,C),!.
isConstrainedTp(T,[],T).

isFuncType(T,Lc,Lh,Rh) :-
  isBinary(T,Lc,"=>",Lh,Rh).

funcType(Lc,L,R,Tp) :-
  binary(Lc,"=>",L,R,Tp).

isProcType(T,Lc,ATp,some(Tr)) :-
  isThrows(T,Lc,L,Tr),
  isProcType(L,_,ATp,_).
isProcType(T,Lc,ATp,none) :-
  braceTerm(Lc,ATp,[],T),
  isTuple(ATp,_,_).

mkProcType(Lc,ATp,none,Tp) :-!,
  braceTerm(Lc,ATp,[],Tp).
mkProcType(Lc,ATp,some(ThTp),Tp) :-
  braceTerm(Lc,ATp,[],PrTp),
  mkThrows(Lc,PrTp,ThTp,Tp).

mkSqType(Lc,Nm,Els,Tp) :-
  squareTerm(Lc,name(Lc,Nm),Els,Tp).

isTaskType(T,Lc,Tp) :-
  isSquareApply(T,Lc,"task",[Tp]).
  
mkTaskType(Lc,Tp,T) :-
  mkSqType(Lc,"task",[Tp],T).

isComma(T,Lc,L,R) :-
  isBinary(T,Lc,",",L,R).

comma(Lc,L,R,T) :-
  binary(Lc,",",L,R,T).

deComma(T,LL) :-
  isBinary(T,_,",",L,R),
  deComma(L,Lf),
  deComma(R,Rf),
  concat(Lf,Rf,LL).
deComma(T,[T]).

reComma([T],T).
reComma([F|M],T) :-
  reComma(M,T1),
  locOfAst(F,Lc),
  binary(Lc,",",F,T1,T).

deBar(T,LL) :-
  isBinary(T,_,"|",L,R),!,
  deBar(L,Lf),
  deBar(R,Rf),
  concat(Lf,Rf,LL).
deBar(T,LL) :-
  isUnary(T,_,"|",R),!,
  deBar(R,LL).
deBar(T,[T]).

reBar([T],T).
reBar([F|M],T) :-
  reBar(M,T1),
  locOfAst(F,Lc),
  binary(Lc,"|",F,T1,T).

isCons(T,Lc,L,R) :-
  isBinary(T,Lc,",..",L,R).

mkCons(Lc,L,R,T) :-
  binary(Lc,",..",L,R,T).

isPair(T,Lc,L,R) :-
  isBinary(T,Lc,"->",L,R).

pair(Lc,L,R,T) :-
  binary(Lc,"->",L,R,T).

isConstrained(Tp,T,Cx) :-
  isBinary(Tp,_,"|=",L,T),
  deComma(L,Cx).

reConstrain([],Tp,Tp).
reConstrain(Cx,T,CT) :-
  reComma(Cx,C),
  locOfAst(T,Lc),
  binary(Lc,"|=",C,T,CT).

isSuppress(A,Lc,I) :-
  (isUnary(A,Lc,"ζ",I) ; isUnary(A,Lc,"zeta",I)).

mkSuppress(Lc,I,A) :-
  unary(Lc,"ζ",I,A).

isUnaryMinus(T,Lc,A) :-
  isUnary(T,Lc,"-",A).

isTypeDecl(A,Lc,L,R) :-
  isBinary(A,Lc,":",L,R).

mkTypeDecl(Lc,L,R,A) :-
  binary(Lc,":",L,R,A).

isTypeExists(A,Lc,L,R) :-
  isBinary(A,Lc,"<~",L,R).

typeExists(Lc,L,R,A) :-
  binary(Lc,"<~",L,R,A).

isTypeExistsStmt(St,Lc,Q,Cx,L,R) :-
  isQuantified(St,Q,B),
  isConstrainedTp(B,Cx,Inn),
  isTypeExistsStmt(Inn,Lc,_,_,L,R).
isTypeExistsStmt(St,Lc,Q,[],T,R) :-
  isBinary(St,Lc,"<~",L,R),
  getQuantifiers(L,Q,T).

typeExistsStmt(Lc,Q,C,L,R,S) :-
  binary(Lc,"<~",L,R,S0),
  reConstrain(C,S0,S1),
  reUQuant(Q,S1,S).

isTypeFunStmt(St,Lc,Q,C,L,R) :-
  isQuantified(St,Q,B),
  isConstrainedTp(B,C,Inn),
  isTypeFunStmt(Inn,Lc,_,_,L,R).
isTypeFunStmt(St,Lc,[],[],L,R) :-
  isBinary(St,Lc,"~>",L,R).

typeFunStmt(Lc,Q,C,L,R,S) :-
  binary(Lc,"~>",L,R,S0),
  reConstrain(C,S0,S1),
  reUQuant(Q,S1,S).

isTypeField(St,Lc,L,R) :-
  isUnary(St,Lc,"type",Lhs),
  isBinary(Lhs,_,":",L,R).

mkTypeField(Lc,L,R,St) :-
  binary(Lc,":",L,R,S0),
  unary(Lc,"type",S0,St).

typeName(Tp,Nm) :- isSquare(Tp,Nm,_).
typeName(Tp,Nm) :- isName(Tp,Nm).
typeName(Tp,"=>") :- isBinary(Tp,_,"=>",_,_).
typeName(Tp,Nm) :- isTuple(Tp,_,A),
  length(A,Ar),
  swritef(Nm,"()%d",[Ar]).

isTypeLambda(St,Lc,L,R) :-
  isBinary(St,Lc,"~>",L,R),
  isTuple(L,_,_).

typeLambda(Lc,L,R,T) :-
  binary(Lc,"~>",L,R,T).

isIntegrity(St,Lc,C) :-
  isUnary(St,Lc,"assert",C).

isDefault(St,Lc,Lhs) :-
  isUnary(St,Lc,"default",Lhs).

isDefault(St,Lc,Ptn,Val) :-
  isDefn(St,Lc,Lhs,Val),
  isUnary(Lhs,_,"default",Ptn).

mkDefault(Lc,I,T) :-
  unary(Lc,"default",I,T).

isShow(St,Lc,Ex) :-
  isUnary(St,Lc,"show",Ex).

isTrace(St,Lc,Grd,Ex) :-
  isUnary(St,Lc,"trace",Ex),!,
  mkEnum(Lc,"true",Grd).
isTrace(St,Lc,Grd,Ex) :-
  isBinary(St,Lc,"trace",Grd,Ex),!.

isOpen(St,Lc,Ex) :-
  isUnary(St,Lc,"open",Ex).

mkOpen(Lc,I,Trm) :-
  unary(Lc,"open",I,Trm).

isConditional(Term,Lc,Tst,Th,El) :-
  isBinary(Term,Lc,"??",Tst,Rhs),
  isBinary(Rhs,_,"||",Th,El).

conditional(Lc,Tst,Th,El,Cond) :-
    binary(Lc,"||",Th,El,Rhs),
    binary(Lc,"??",Tst,Rhs,Cond).

isParseCall(T,Lc,L,R) :-
    isBinary(T,Lc,"-->",L,R).

mkParseCall(Lc,L,R,T) :-
    binary(Lc,"-->",L,R,T).
    
ruleName(St,var(Nm),value) :-
  headOfRule(St,Hd),
  headName(Hd,Nm).

headOfRule(St,Hd) :-
  isDefn(St,_,Hd,_),!.
headOfRule(St,Hd) :-
  isAssignment(St,_,Hd,_),!.
headOfRule(St,Hd) :-
  isEquation(St,_,Hd,_,_),!.
headOfRule(St,Hd) :-
  isProcedure(St,_,Hd,_,_),!.

headName(Head,Nm) :-
  isRoundTerm(Head,Op,_),
  headName(Op,Nm).
headName(Head,Nm) :-
  isBrace(Head,_,Nm,_).
headName(Name,Nm) :-
  isIden(Name,Nm),
  \+isKeyword(Nm).
headName(tuple(_,"()",[Name]),Nm) :-
  headName(Name,Nm).
headName(Head,Nm) :-
  isDefault(Head,_,Lhs),
  headName(Lhs,Nm).

isEquation(Trm,Lc,Lhs,Cond,Rhs) :-
  isBinary(Trm,Lc,"=>",L,Rhs),
  (isWhere(L,_,Lhs,G), Cond=some(G) ; L=Lhs, Cond=none).

mkEquation(Lc,Lhs,none,Rhs,Eqn) :-
  binary(Lc,"=>",Lhs,Rhs,Eqn).
mkEquation(Lc,Args,some(G),Rhs,Eqn) :-
  whereTerm(Lc,Args,G,Lhs),
  binary(Lc,"=>",Lhs,Rhs,Eqn).
  
isEquation(Trm,Lc,Lhs,Rhs) :-
  isBinary(Trm,Lc,"=>",Lhs,Rhs).

buildEquation(Lc,Nm,Args,Cond,false,Exp,Eqn) :-!,
  roundTerm(Lc,Nm,Args,T),
  mkEquation(Lc,T,Cond,Exp,Eqn).
buildEquation(Lc,Nm,Args,Cond,true,Exp,Eqn) :-
  roundTerm(Lc,Nm,Args,T),
  mkDefault(Lc,T,H),
  mkEquation(Lc,H,Cond,Exp,Eqn).

isProcedure(Trm,Lc,Hd,none,A) :-
  isBraceTerm(Trm,Lc,Hd,Bd), (isRoundTerm(Hd,_,_,_);isTuple(Hd,_,_)),!,
  deSequence(Bd,As),
  (reSequence(As,A) ; As=[], braceTuple(Lc,[],A)).
isProcedure(Trm,Lc,Hd,Cond,A) :-
  isBinary(Trm,Lc,"do",Lhs,A),
  (isWhere(Lhs,_,Hd,G), Cond=some(G) ; Hd=Lhs, Cond=none).

mkProcedure(Lc,Hd,none,Bd,Trm) :- isRoundTerm(Hd,_,_,_),!,
  braceTerm(Lc,Hd,[Bd],Trm).
mkProcedure(Lc,Hd,none,Bd,Trm) :-
  binary(Lc,"do",Hd,Bd,Trm).
mkProcedure(Lc,Hd,some(C),Bd,Trm) :-
  whereTerm(Lc,Hd,C,Lhs),
  binary(Lc,"do",Lhs,Bd,Trm).

mergeCond(_,none,C,C) :-!.
mergeCond(_,C,none,C) :-!.
mergeCond(Lc,some(C1),some(C2),some(Cx)) :-
  conjunct(Lc,C1,C2,Cx).
  
eqn(Lc,Args,Cond,Rhs,Eqn) :-
  whereTerm(Lc,Args,Cond,Lhs),
  binary(Lc,"=>",Lhs,Rhs,Eqn).
eqn(Lc,Lhs,Rhs,Eqn) :-
  binary(Lc,"=>",Lhs,Rhs,Eqn).

isDefn(Trm,Lc,Lhs,Rhs) :-
  isBinary(Trm,Lc,"=",Lhs,Rhs).

mkDefn(Lc,L,R,Trm) :-
  binary(Lc,"=",L,R,Trm).

isLetDef(Trm,Lc,Els,Exp) :-
  isBinary(Trm,Lc,"in",L,Exp),
  isUnary(L,_,"let",Body),
  isBraceTuple(Body,_,Els),!.

isLetRec(Trm,Lc,Els,Exp) :-
  isBinary(Trm,Lc,"in",L,Exp),
  isUnary(L,_,"let",Body),
  isQBraceTuple(Body,_,Els),!.

mkLetDef(Lc,Els,Bnd,Let) :-
  braceTuple(Lc,Els,Body),
  unary(Lc,"let",Body,L),
  binary(Lc,"in",L,Bnd,Let).

mkLetRec(Lc,Els,Bnd,Let) :-
  qbraceTuple(Lc,Els,Body),
  unary(Lc,"let",Body,L),
  binary(Lc,"in",L,Bnd,Let).

isTask(T,Lc,Bd) :- isBraceApply(T,Lc,"task",[Bd]).
mkTask(Lc,Bd,T) :- braceApply(Lc,"task",[Bd],T).

isGenerator(T,Lc,Bd) :- isBraceApply(T,Lc,"generator",[Bd]).

mkGenerator(Lc,Bd,T) :- braceApply(Lc,"generator",[Bd],T).

isGeneratorType(app(Lc,Op,tuple(_,"[]",[L])),Lc,L) :- Op=name(_,"generator") ; Op=qnme(_,"generator").

mkGeneratorType(Lc,Y,T) :- squareTerm(Lc,qnme(Lc,"generator"),[Y],T).

isCaseExp(Trm,Lc,Exp,Cases) :-
  isUnary(Trm,Lc,"case",L),
  isBinary(L,_,"in",Exp,R),
  isBraceTuple(R,_,[C]),
  deBar(C,Cases).

caseExp(Lc,Exp,Cases,Trm) :-
  reBar(Cases,Cs),
  braceTuple(Lc,[Cs],R),
  binary(Lc,"in",Exp,R,C0),
  unary(Lc,"case",C0,Trm).

isAssignment(Trm,Lc,Lhs,Rhs) :-
  isBinary(Trm,Lc,":=",Lhs,Rhs).

isRef(Trm,Lc,Rhs) :-
  isUnary(Trm,Lc,"ref",Rhs).

mkRef(Lc,Rhs,Trm) :-
  unary(Lc,"ref",Rhs,Trm).

isCellRef(Trm,Lc,Rhs) :-
  isUnary(Trm,Lc,"!",Rhs).

cellRef(Lc,Rhs,Trm) :-
  unary(Lc,"!",Rhs,Trm).

assignment(Lc,Lhs,Rhs,Stmt) :-
  binary(Lc,":=",Lhs,Rhs,Stmt).

isWhere(Trm,Lc,Lhs,Rhs) :-
  isBinary(Trm,Lc,"where",Lhs,Rhs).

mkWhere(Lc,L,R,T) :-
  binary(Lc,"where",L,R,T).

mkWherePtn(Lc,Ptn,Ex,Ptrn) :-
  genIden(Lc,V), % create a new variable
  nary(Lc,Ex,[V],Cl), % call pattern generator
  mkConApply(Lc,name(Lc,"some"),[Ptn],Lhs),
  binary(Lc,".=",Lhs,Cl,Test), % Ex(V)=.some(Ptn)
  binary(Lc,"where",V,Test,Ptrn).

mkWhereEquality(Lc,name(ILc,V),Ptrn) :-
  genIden(Lc,V,VV),
  binary(Lc,"==",VV,name(ILc,V),Test),
  binary(Lc,"where",VV,Test,Ptrn).

whereTerm(_,Lhs,Cond,Lhs) :-
  isEnum(Cond,_,name(_,"true")),!.
whereTerm(Lc,Lhs,Rhs,Trm) :-
  binary(Lc,"where",Lhs,Rhs,Trm).

isOptionMatch(Trm,Lc,Ptn,Vl) :-
  isBinary(Trm,Lc,"?=",Ptn,Vl).

optionMatch(Lc,Ptn,Exp,Term) :-
  binary(Lc,"?=",Ptn,Exp,Term).

isOptVal(Trm,Lc,E) :-
  isUnary(Trm,Lc,"?",E).

mkOptVal(Lc,E,Trm) :-
  unary(Lc,"?",E,Trm).

isOptionCond(Ptn,Lc,Lhs,Rhs) :-
  isBinary(Ptn,Lc,"?|",Lhs,Rhs).

mkOptionCond(Lc,Lhs,Rhs,Exp) :-
  binary(Lc,"?|",Lhs,Rhs,Exp).

isCoerce(Trm,Lc,Lhs,Rhs) :-  isBinary(Trm,Lc,"::",Lhs,Rhs).

coerce(Lc,Lhs,Rhs,Trm) :- binary(Lc,"::",Lhs,Rhs,Trm).

isOptCoerce(Trm,Lc,Lhs,Rhs) :-  isBinary(Trm,Lc,":?",Lhs,Rhs).

optCoerce(Lc,Lhs,Rhs,Trm) :- binary(Lc,":?",Lhs,Rhs,Trm).

isSequence(Trm,Lc,Lhs,Rhs) :-
  isBinary(Trm,Lc,";",Lhs,Rhs).

mkSequence(Lc,Lhs,Rhs,Trm) :-
  binary(Lc,";",Lhs,Rhs,Trm).

mkSequence(_,[S],S) :-!.
mkSequence(Lc,[S1|Sx],Trm) :-
  mkSequence(Lc,Sx,Gx),
  binary(Lc,";",S1,Gx,Trm).

deSequence(Els,LL) :-
  deSequence(Els,LL,[]),!.
deSequence([El|Els],LL,Lx) :-
  deSequence(El,LL,L0),
  deSequence(Els,L0,Lx).
deSequence([],Lx,Lx).
deSequence(T,LL,Lx) :-
  isBinary(T,_,";",L,R),
  deSequence(L,LL,L0),
  deSequence(R,L0,Lx).
deSequence(T,LL,Lx) :-
  isUnary(T,_,";",L),
  deSequence(L,LL,Lx).
deSequence(T,[T|Lx],Lx).

reSequence([T],T).
reSequence([F|M],T) :-
  reSequence(M,T1),
  locOfAst(F,Lc),
  binary(Lc,";",F,T1,T).

isLiteralInteger(integer(Lc,Ix),Lc,Ix) :-!.
isLiteralInteger(I,Lc,Nx) :-
  isUnary(I,Lc,"-",integer(_,Ix)),!,
  Nx is -Ix.

isLiteralFloat(float(Lc,Dx),Lc,Dx) :-!.
isLiteralFloat(T,Lc,Nx) :-
  isUnary(T,Lc,"-",float(_,Dx)),!,
  Nx is -Dx.

isLiteralBigInt(bigint(Lc,Ix),Lc,Ix) :-!.

isConjunct(Trm,Lc,L,R) :-
  isBinary(Trm,Lc,"&&",L,R).

conjunct(Lc,L,R,Trm) :-
  binary(Lc,"&&",L,R,Trm).

isDisjunct(Trm,Lc,L,R) :-
  isBinary(Trm,Lc,"||",L,R).

disjunct(Lc,L,R,Trm) :-
  binary(Lc,"||",L,R,Trm).

isNegation(Trm,Lc,L) :-
  isUnary(Trm,Lc,"~",L).

negation(Lc,L,Trm) :-
  unary(Lc,"~",L,Trm).

isForall(Trm,Lc,L,R) :-
  isBinary(Trm,Lc,"*>",L,R).

mkForall(Lc,L,R,Trm) :-
  binary(Lc,"*>",L,R,Trm).

isMatch(Trm,Lc,P,E) :-
  isBinary(Trm,Lc,".=",P,E),!.

match(Lc,L,R,T) :-
  binary(Lc,".=",L,R,T).

isSearch(Trm,Lc,Ptn,Gen) :-
  isBinary(Trm,Lc,"in",Ptn,Gen).

search(Lc,L,R,T) :-
  binary(Lc,"in",L,R,T).

isMapLiteral(T,Lc,Prs) :-
  isBraceTuple(T,Lc,[E]),
  deComma(E,Prs),
  check_implies(misc:is_member(Pr,Prs),wff:isPair(Pr,_,_,_)),!.
isMapLiteral(T,Lc,[]) :-
  isBraceTuple(T,Lc,[]).

mkMapLiteral(Lc,[],M) :-!,
  braceTuple(Lc,[],M).
mkMapLiteral(Lc,Prs,M) :-
  reComma(Prs,I),
  braceTuple(Lc,[I],M).

collectPair(T,(F,E)) :-
  isPair(T,_,F,E).

isDo(E,Lc,Ax) :-
  isUnary(E,Lc,"do",A),
  isBraceTuple(A,_,As),
  deSequence(As,Ax).

isComprehension(Trm,Lc,Bnd,Body) :-
  isBraceTuple(Trm,Lc,[T]),
  isBinary(T,_,"|",Bnd,Body),
  \+isBinary(Bnd,_,"<*",_,_).

mkComprehension(Lc,Bnd,Bdy,Trm) :-
  binary(Lc,"|",Bnd,Bdy,El),
  braceTuple(Lc,[El],Trm).

isTotalizerComprehension(Trm,Lc,Fun,El,Zr,Body) :-
  isBraceTuple(Trm,Lc,[T]),
  isBinary(T,_,"|",Bnd,Body),
  isBinary(Bnd,_,"<*",L,Zr),
  isBinary(L,_,"<*",Fun,El).

mkTotalizerComprehension(Lc,Fun,El,Zr,Body,Trm) :-
  binary(Lc,"<*",Fun,El,L),
  binary(Lc,"<*",L,Zr,B),
  binary(Lc,"|",B,Body,BB),
  braceTuple(Lc,[BB],Trm).

isTestComprehension(Trm,Lc,Body) :-
  isUnary(Trm,Lc,"{??}",Body).

mkTestComprehension(Lc,Body,Trm) :-
  unary(Lc,"{??}",Body,Trm).

isIotaComprehension(Trm,Lc,Bnd,Body) :-
  isUnary(Trm,Lc,"{!!}",B),
  isBinary(B,_,"|",Bnd,Body).

mkIotaComprehension(Lc,Bnd,Body,Trm) :-
  binary(Lc,"|",Bnd,Body,B),
  unary(Lc,"{!!}",B,Trm).

isFieldAcc(Trm,Lc,Rc,Fld) :-
  isBinary(Trm,Lc,".",Rc,F),
  isIden(F,Fld),!.
isFieldAcc(Trm,Lc,Rc,Fld) :-
  isBinary(Trm,Lc,"!.",L,F),
  isIden(F,Fld),!,
  unary(Lc,"!",L,Rc).

fieldAcc(Lc,Rc,F,T) :-
  binary(Lc,".",Rc,F,T).

isRecordUpdate(Trm,Lc,Rc,Fld,Vl) :-
  isBinary(Trm,Lc,"=",Lft,Vl),
  isFieldAcc(Lft,_,Rc,Fld).

recordUpdate(Lc,Rc,Fld,Vl,T) :-
  fieldAcc(Lc,Rc,name(Lc,Fld),Lhs),
  binary(Lc,"=",Lhs,Vl,T).

isTupleAcc(Trm,Lc,Rc,Fld) :-
  isBinary(Trm,Lc,".",Rc,F),
  isInteger(F,_,Fld),!.

tupleAcc(Lc,Rc,F,T) :-
  binary(Lc,".",Rc,integer(Lc,F),T).

isIndexTerm(Trm,Lc,Lhs,Rhs) :-
  isSquareTerm(Trm,Lc,Lhs,[Rhs]),
  \+isBinary(Rhs,_,":",_,_),!.

mkIndexTerm(Lc,L,R,Trm) :-
  squareTerm(Lc,L,R,Trm).

isSlice(Trm,Lc,Lhs,Frm,To) :-
  isSquareTerm(Trm,Lc,Lhs,[Rhs]),
  isBinary(Rhs,_,":",Frm,To),!.

isSplice(Trm,Lc,S,F,T,R) :-
  isAssignment(Trm,Lc,L,R), % S[F:T]:=R
  isSquareTerm(L,_,S,X),
  isBinary(X,_,":",F,T),!.

packageName(T,Pkg) :- isIden(T,Pkg).
packageName(T,Pkg) :- isBinary(T,_,".",L,R),
  packageName(L,LP),
  packageName(R,RP),
  string_concat(LP,".",I),
  string_concat(I,RP,Pkg).

pkgName(T,pkg(Pkg,ver(Version))) :-
  isBinary(T,_,"#",L,R),
  packageName(L,Pkg),
  packageVersion(R,Version).
pkgName(T,pkg(Pkg,defltVersion)) :-
  packageName(T,Pkg).

packageVersion(T,Pkg) :- isIden(T,Pkg).
packageVersion(integer(_,Ix),Pkg) :- atom_string(Ix,Pkg).
packageVersion(T,Pkg) :- isBinary(T,_,".",L,R),
  packageVersion(L,LP),
  packageVersion(R,RP),
  string_concat(LP,".",I),
  string_concat(I,RP,Pkg).

isValof(A,Lc,E) :-
  isUnary(A,Lc,"valof",E).

mkValof(Lc,A,E) :-
  unary(Lc,"valof",A,E).

isValis(A,Lc,E) :-
  isUnary(A,Lc,"valis",E).

mkValis(Lc,A,E) :-
  unary(Lc,"valis",A,E).

isCollect(A,Lc,E) :-
  isUnary(A,Lc,"collect",E).

mkCollect(Lc,A,E) :-
  unary(Lc,"collect",A,E).

isElemis(A,Lc,E) :-
  isUnary(A,Lc,"elemis",E).

mkElemis(Lc,A,E) :-
  unary(Lc,"elemis",A,E).

isThrow(A,Lc,E) :-
  isUnary(A,Lc,"throw",E).

mkThrow(Lc,A,E) :-
  unary(Lc,"throw",A,E).

isThrows(A,Lc,V,E) :-
  isBinary(A,Lc,"throws",V,E).

mkThrows(Lc,V,E,A) :-
  binary(Lc,"throws",V,E,A).

isTry(A,Lc,B,Hs) :-
  isUnary(A,Lc,"try",I),
  isBinary(I,_,"catch",B,H),
  isBraceTuple(H,_,[Els]),
  deBar(Els,Hs).

mkTry(Lc,B,Cases,A) :-
  reBar(Cases,Cs),
  braceTuple(Lc,[Cs],Hs),
  binary(Lc,"catch",B,Hs,A0),
  unary(Lc,"try",A0,A).

isUnreachable(name(Lc,"unreachable"),Lc).

isResume(A,Lc,T,M) :-
  isBinary(A,Lc,"resume",T,M).

mkResume(Lc,T,M,A) :-
  binary(Lc,"resume",T,M,A).

% throw V resume F parses as resume(throw(V),F): throw binds tighter.
% Must be tried before isResume, which it also matches.
isResumeThrow(A,Lc,F,V) :-
  isBinary(A,Lc,"resume",L,F),
  isThrow(L,_,V).

mkResumeThrow(Lc,F,V,A) :-
  mkThrow(Lc,V,L),
  binary(Lc,"resume",L,F,A).

isSuspend(A,Lc,T,M) :-
  isBinary(A,Lc,"suspend",T,M), !.
isSuspend(A,Lc,name(Lc,"this"),M) :-
  isUnary(A,Lc,"suspend",M).

mkSuspend(Lc,T,M,A) :-
  binary(Lc,"suspend",T,M,A).

isRetire(A,Lc,T,M) :-
  isBinary(A,Lc,"retire",T,M),!.
isRetire(A,Lc,name(Lc,"this"),M) :-
  isUnary(A,Lc,"retire",M).

mkRetire(Lc,T,M,A) :-
  binary(Lc,"retire",T,M,A).

isThunk(A,Lc,Th) :-
  isUnary(A,Lc,"$$",Th).

mkThunk(Lc,Th,A) :-
  unary(Lc,"$$",Th,A).

isThunkRef(A,Lc,Th) :-
  isUnary(A,Lc,"!!",Th).

mkThunkRef(Lc,Th,A) :-
  unary(Lc,"!!",Th,A).

isBreak(A,Lc,L) :-
  isUnary(A,Lc,"break",L),
  isIden(L,_).

mkBreak(Lc,Lb,A) :-
  unary(Lc,"break",Lb,A).

isLbldAction(A,Lc,L,Ac) :-
  isBraceTerm(A,Lc,L,Ac),
  isIden(L,_).

mkLbldAction(Lc,Lb,Ac,A) :-
  braceTerm(Lc,Lb,Ac,A).

isIfThenElse(A,Lc,Ts,Th,El) :-
  isBinary(A,Lc,"else",Lhs,El),!,
  isBinary(Lhs,_,"then",LL,Th),
  isUnary(LL,_,"if",Ts).

mkIfThenElse(Lc,T,L,R,S) :-
  unary(Lc,"if",T,Ts),
  binary(Lc,"then",Ts,L,Lh),
  binary(Lc,"else",Lh,R,S).

isIfThen(A,Lc,Ts,Th) :-
  isBinary(A,Lc,"then",LL,Th),!,
  isUnary(LL,_,"if",Ts).

mkIfThen(Lc,T,L,S) :-
  unary(Lc,"if",T,Ts),
  binary(Lc,"then",Ts,L,S).

isWhileDo(A,Lc,Ts,Bd) :-
  isBinary(A,Lc,"do",LL,Bd),
  isUnary(LL,_,"while",Ts),!.

mkWhileDo(Lc,T,B,S) :-
  unary(Lc,"while",T,Ts),
  binary(Lc,"do",Ts,B,S).

isForDo(A,Lc,C,Bd) :-
  isBinary(A,Lc,"do",LL,Bd),
  isUnary(LL,_,"for",C),!.

isForDo(A,Lc,El,It,Bd) :-
  isBinary(A,Lc,"do",LL,Bd),
  isUnary(LL,_,"for",Ts),
  isBinary(Ts,_,"in",El,It),!.

mkForDo(Lc,El,It,B,S) :-
  binary(Lc,"in",El,It,T),
  unary(Lc,"for",T,Ts),
  binary(Lc,"do",Ts,B,S).

isForComprehension(A,Lc,Ptn,Cnd,Bd) :-
  isBinary(A,Lc,"do",LL,Bd),
  isUnary(LL,_,"for",Ts),
  isComprehension(Ts,_,Ptn,Cnd),!.

mkForComprehension(Lc,Ptn,Cnd,B,S) :-
  mkComprehension(Lc,Ptn,Cnd,T),
  unary(Lc,"for",T,Ts),
  binary(Lc,"do",Ts,B,S).

isActionSeq(A,Lc,S1,S2) :-
  isBinary(A,Lc,";",S1,S2).
isActionSeq(A,Lc,S) :-
  isUnary(A,Lc,";",S).

mkActionSeq(Lc,S1,S2,T) :-
  binary(Lc,";",S1,S2,T).

mkLoc(Lc,T) :-
  Lc=loc(Pk,Line,Col,Off,Ln),
  mkConApply(Lc,name(Lc,"locn"),
	     [string(Lc,Pk),
	      integer(Lc,Line),
	      integer(Lc,Col),
	      integer(Lc,Off),
	      integer(Lc,Ln)],T).

isQuote(Trm,Lc,Body) :-
  isUnary(Trm,Lc,"<||>",Body).

unitTpl(Lc,Unit) :-
  roundTuple(Lc,[],Unit).


foldOverAction(Op,A,Ax) :-
  call(Op,A,Ax),!.
foldOverAction(Op,A,Ax) :-
  actionFold(A,Op,Ax).

actionFold(A,Op,Ax) :-
  isActionSeq(A,Lc,L,R),!,
  foldOverAction(Op,L,Lx),
  foldOverAction(Op,R,Rx),
  mkActionSeq(Lc,Lx,Rx,Ax).
actionFold(A,Op,Ax) :-
  isActionSeq(A,_,L),!,
  foldOverAction(Op,L,Ax).
actionFold(A,_,A) :-
  isBraceTuple(A,_,[]),!.
actionFold(A,Op,Ax) :-
  isBraceTuple(A,Lc,Els),!,
  deSequence(Els,As),
  map(As,wff:foldOverAction(Op),Axs),
  reSequence(Axs,A1),
  braceTuple(Lc,[A1],Ax).
actionFold(A,Op,Ax) :-
  isLbldAction(A,Lc,Lb,B),!,
  foldOverAction(Op,B,Bx),
  mkLbldAction(Lc,Lb,Bx,Ax).
actionFold(A,_,A) :-
  isBreak(A,_,_),!.
actionFold(A,_,A) :-
  isDefn(A,_,_,_),!.
actionFold(A,_,A) :-
  isMatch(A,_,_,_),!.
actionFold(A,_,A) :-
  isOptionMatch(A,_,_,_),!.
actionFold(A,_,A) :-
  isAssignment(A,_,_,_),!.
actionFold(A,Op,Ax) :-
  isIfThenElse(A,Lc,T,L,R),!,
  foldOverAction(Op,L,Lx),
  foldOverAction(Op,R,Rx),
  mkIfThenElse(Lc,T,Lx,Rx,Ax).
actionFold(A,Op,Ax) :-
  isIfThen(A,Lc,T,L),!,
  foldOverAction(Op,L,Lx),
  mkIfThen(Lc,T,Lx,Ax).
actionFold(A,Op,Ax) :-
  isTry(A,Lc,B,C),!,
  foldOverAction(Op,B,Bx),
  map(C,wff:actionCaseFold(Op),Cs),
  mkTry(Lc,Bx,Cs,Ax).
actionFold(A,_,A) :-
  isThrow(A,_,_),!.
actionFold(A,Op,Ax) :-
  isWhileDo(A,Lc,T,B),!,
  foldOverAction(Op,B,Bx),
  mkWhileDo(Lc,T,Bx,Ax).
actionFold(A,Op,Ax) :-
  isForDo(A,Lc,E,T,B),!,
  foldOverAction(Op,B,Bx),
  mkForDo(Lc,E,T,Bx,Ax).
actionFold(A,Op,Ax) :-
  isForComprehension(A,Lc,P,C,B),!,
  foldOverAction(Op,B,Bx),
  mkForComprehension(Lc,P,C,Bx,Ax).
actionFold(A,_,A) :-
  isValis(A,_,_),!.
actionFold(A,_,A) :-
  isElemis(A,_,_),!.
actionFold(A,Op,Ax) :-
  isLetDef(A,Lc,D,B),!,
  foldOverAction(Op,B,Bx),
  mkLetDef(Lc,D,Bx,Ax).
actionFold(A,Op,Ax) :-
  isLetRec(A,Lc,D,B),!,
  foldOverAction(Op,B,Bx),
  mkLetRec(Lc,D,Bx,Ax).
actionFold(T,Op,Tx) :-
  isCaseExp(T,Lc,E,C),!,
  map(C,wff:actionCaseFold(Op),Cx),
  caseExp(Lc,E,Cx,Tx).
actionFold(A,_,A) :-
  isResume(A,_,_,_),!.
actionFold(A,_,A) :-
  isSuspend(A,_,_,_),!.
actionFold(A,_,A) :-
  isRetire(A,_,_,_),!.
actionFold(A,_,A) :-
  isRoundTerm(A,_,_,_),!.
actionFold(T,_,T) :-
  locOfAst(T,Lc),
  reportError("cannot figure out action %s",[ast(T)],Lc).

actionCaseFold(Op,A,Ax) :-
  isEquation(A,Lc,P,G,V),!,
  foldOverAction(Op,V,VV),
  mkEquation(Lc,P,G,VV,Ax).
actionCaseFold(Op,A,Ax) :-
  isProcedure(A,Lc,P,G,V),!,
  foldOverAction(Op,V,VV),
  mkProcedure(Lc,P,G,VV,Ax).
actionCaseFold(_,T,T) :-
  locOfAst(T,Lc),
  reportError("'%s' should be an action case",[ast(T)],Lc).
