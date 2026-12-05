:- module(resolve,[overload/4]).

:- use_module(dict).
:- use_module(declmgt).
:- use_module(meta).
:- use_module(misc).
:- use_module(errors).
:- use_module(types).
:- use_module(freshen).
:- use_module(canon).
:- use_module(unify).
:- use_module(location).
:- use_module(escapes).

overload(Defs,Dict,Opts,RDefs) :-
  map(Defs,resolve:overloadDef(Dict,Opts),RDefs).

overloadDef(Dict,Opts,funDef(Lc,Nm,ExtNm,H,Tp,Cx,Eqns),RF) :-!,
  overloadFunction(Lc,Nm,ExtNm,H,Tp,Cx,Eqns,Dict,Opts,RF).
overloadDef(Dict,Opts,prcDef(Lc,Nm,ExtNm,Tp,Cx,Rls),RF) :-!,
  overloadProcedure(Lc,Nm,ExtNm,Tp,Cx,Rls,Dict,Opts,RF).
overloadDef(Dict,Opts,varDef(Lc,Nm,ExtNm,Cx,Tp,Value),RD) :-!,
  overloadDefn(Lc,Nm,ExtNm,Cx,Tp,Value,Dict,Opts,RD).
overloadDef(_,_,Def,Def).

overloadProcedure(Lc,Nm,ExtNm,Tp,[],Rls,Dict,Opts,prcDef(Lc,Nm,ExtNm,Tp,[],RRls)) :-
  overloadRules(Rls,Dict,Opts,[],RRls),!.
overloadProcedure(Lc,Nm,ExtNm,Tp,Cx,Rls,Dict,Opts,prcDef(Lc,Nm,ExtNm,Tp,[],RRls)) :-
  defineCVars(Lc,Cx,Dict,CVars,FDict),
  overloadRules(Rls,FDict,Opts,CVars,RRls),!.

overloadRules(Rls,Dict,Opts,Extra,RRls) :-
  overloadList(Rls,overloadRule(Extra),Dict,Opts,RRls).

overloadRule(Extra,prle(Lc,Args,G,Act),Dict,Opts,prle(Lc,RArgs,RG,RAct)) :-
  defineArgVars(Args,Dict,RDict),
  resolveTerm(Args,RDict,Opts,RA),
  addExtra(Extra,RA,RArgs),
  resolveGuard(G,RDict,Opts,RG),
  resolveAction(Act,RDict,Opts,RAct),
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"overloaded rule %s",[rle(prle(Lc,RArgs,RG,RAct))])).

overloadFunction(Lc,Nm,ExtNm,H,Tp,[],Eqns,Dict,Opts,funDef(Lc,Nm,ExtNm,H,Tp,[],REqns)) :-
  overloadEquations(Eqns,Dict,Opts,[],REqns),!.
overloadFunction(Lc,Nm,ExtNm,H,Tp,Cx,Eqns,Dict,Opts,funDef(Lc,Nm,ExtNm,H,Tp,[],REqns)) :-
  defineCVars(Lc,Cx,Dict,CVars,FDict),
  overloadEquations(Eqns,FDict,Opts,CVars,REqns),!.

overloadEquations(Eqns,Dict,Opts,Extra,REqns) :-
  overloadList(Eqns,overloadEquation(Extra),Dict,Opts,REqns).

overloadEquation(Extra,rule(Lc,Args,G,Exp),Dict,Opts,rule(Lc,RArgs,RG,RExp)) :-
  defineArgVars(Args,Dict,RDict),
  resolveTerm(Args,RDict,Opts,RA),
  addExtra(Extra,RA,RArgs),
  resolveGuard(G,RDict,Opts,RG),
  resolveTerm(Exp,RDict,Opts,RExp),
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"overloaded equation %s",[rle(rule(Lc,RArgs,RG,RExp))])).

resolveGuard(none,_,_,none) :-!.
resolveGuard(some(G),Dict,Opts,some(RG)) :-
  resolveTerm(G,Dict,Opts,RG).

% These are used when resolving lambdas only. A lambda cannot introduce any dictionary variables
overloadCaseRule(Over,rule(Lc,Args,G,Exp),Dict,Opts,St,Stx,rule(Lc,RArgs,RG,RExp)) :-
  defineArgVars(Args,Dict,RDict),
  overloadTerm(Args,RDict,Opts,St,St0,RArgs),
  overloadGuard(G,RDict,Opts,St0,St1,RG),
  call(Over,Exp,RDict,Opts,St1,Stx,RExp).
overloadCaseRule(_Over,prle(Lc,Args,G,Exp),Dict,Opts,St,Stx,prle(Lc,RArgs,RG,RExp)) :-
  defineArgVars(Args,Dict,RDict),
  overloadTerm(Args,RDict,Opts,St,St0,RArgs),
  overloadGuard(G,RDict,Opts,St0,St1,RG),
  overloadAction(Exp,RDict,Opts,St1,Stx,RExp).

overloadDefn(Lc,Nm,ExtNm,[],Tp,Exp,Dict,Opts,varDef(Lc,Nm,ExtNm,[],Tp,RExp)) :-
  resolveTerm(Exp,Dict,Opts,RExp).
overloadDefn(Lc,Nm,ExtNm,Cx,Tp,Exp,Dict,
	     Opts,varDef(Lc,Nm,ExtNm,[],Tp,
			 lambda(Lc,Lbl,[],rule(Lc,tple(Lc,CVars),none,RExp),OTp))) :-
  defineCVars(Lc,Cx,Dict,CVars,FDict),
  contractTypes(Cx,Tps),
  makeContractFunType(Tp,Tps,OTp),
  resolveTerm(Exp,FDict,Opts,RExp),
  lambdaLbl(Nm,"over",Lbl).

makeContractFunType(allType(V,T),Cx,allType(V,CT)) :-
  makeContractFunType(T,Cx,CT).
makeContractFunType(constrained(T,_C),Cx,CT) :-
  makeContractFunType(T,Cx,CT).
makeContractFunType(T,Cx,funType(Cx,T)).

defineCVars(_,[],Dict,[],Dict).
defineCVars(Lc,[implementsFace(X,faceType(Flds,_))|Cx],Dict,CVars,FDict) :-
  fieldVars(Lc,X,Flds,CVars,CVrs,Dict,CDict),
  defineCVars(Lc,Cx,CDict,CVrs,FDict).
defineCVars(Lc,[implicit(Nm,Tp)|Cx],Dict,[v(Lc,Nm,Tp)|CVars],FDict) :-
  declareVr(Lc,Nm,Tp,none,Dict,DDict),
  defineCVars(Lc,Cx,DDict,CVars,FDict).
% The token variable is *named* by the mangled constraint and *typed* by the
% exception type, although it holds an integer at run time (contractType says
% integer, and conArgLtipe in types.pl gives it i64Tipe). Do not "fix" the type
% to integer: resolveRaise cross-checks the variable's type against the throw
% site's error type, and that sameType call is what binds the error type
% variable. Aligning it means carrying Tp somewhere else first.
defineCVars(Lc,[raises(Tp)|Cx],Dict,[v(Lc,Nm,Tp)|CVars],FDict) :-
  implementationName(raises(Tp),Nm),
  declareVr(Lc,Nm,Tp,none,Dict,DDict),
  defineCVars(Lc,Cx,DDict,CVars,FDict).
defineCVars(Lc,[Con|Cx],Dict,[v(Lc,CVarNm,ParamTp)|CVars],FDict) :-
  Con = constrained(_,_),!,
  getConstraints(Con,Pres,Base),!,
  implementationName(Base,ImplNm),
  genstr(ImplNm,CVarNm),
  contractType(Con,ParamTp),
  contractType(Base,BaseTp),
  putConstraints(Pres,BaseTp,DictTp),
  declareImplementation(ImplNm,CVarNm,DictTp,Dict,D0),
  declareVr(Lc,CVarNm,DictTp,none,D0,D1),
  defineCVars(Lc,Cx,D1,CVars,FDict).
defineCVars(Lc,[Con|Cx],Dict,[v(Lc,CVarNm,ConTp)|CVars],FDict) :-
  implementationName(Con,ImplNm),
  mangleName("_",value,ImplNm,CVarNm),
  contractType(Con,ConTp),
  declareImplementation(ImplNm,CVarNm,ConTp,Dict,D0),
  declareVr(Lc,CVarNm,ConTp,none,D0,D1),
  defineCVars(Lc,Cx,D1,CVars,FDict).

fieldVars(_,_,[],CVars,CVars,Dict,Dict).
fieldVars(Lc,Tp,[(FldNm,FldTp)|Flds],[v(Lc,NVNm,FTp)|CVrs],XVrs,Dict,CDict) :-
    FTp = funType([Tp],FldTp),
    genstr(FldNm,NVNm),
    declareFieldAccess(Tp,FldNm,NVNm,FTp,Dict,D0),
    fieldVars(Lc,Tp,Flds,CVrs,XVrs,D0,CDict).

defineArgVars(tple(_,Args),Dict,RDict) :-
  rfold(Args,resolve:defineArg,Dict,RDict).
defineArgVars(Arg,Dict,RDict) :-
  defineArg(Arg,Dict,RDict).

defineArg(v(Lc,Nm,Tp),Dict,RDict) :-!,
  declareVr(Lc,Nm,Tp,none,Dict,RDict).
defineArg(capply(_,_,Args,_),Dict,RDict) :-!,
  defineArgVars(Args,Dict,RDict).
defineArg(_,Dict,Dict).
  
resolveTerm(Term,Dict,Opts,Resolved) :-
  locOfCanon(Term,Lc),
  traceCheck(Opts,Lc,"resolve %s",[can(Term)]),
  overloadTerm(Term,Dict,Opts,inactive,St,RTerm),!,
  traceCheck(Opts,Lc,"resolved term %s",[can(RTerm)]),
  resolveTermAgain(inactive,St,Term,RTerm,Dict,Opts,Resolved).

% Somewhat complex logic to allow multiple iterations unless it will not help
resolveTermAgain(_Prior,resolved,Term,T,Dict,Opts,R) :- !,
  overloadTerm(T,Dict,Opts,inactive,St,T0),
  resolveTermAgain(inactive,St,Term,T0,Dict,Opts,R).
resolveTermAgain(_,inactive,_,T,_,_,T) :- !.
resolveTermAgain(active(_,Msg),active(Lc,Msg1),_,Term,_,_,Term) :-
  similarStrings(Msg,Msg1),
  reportError("cannot resolve %s because %s",[can(Term),ss(Msg)],Lc).
resolveTermAgain(_,fatal(Lc,Msg),_,Term,_,_,Term) :-
  reportError("cannot resolve %s because %s",[can(Term),ss(Msg)],Lc).
resolveTermAgain(_,active(Lc,Msg),Orig,_,Dict,Opts,R) :-
  overloadTerm(Orig,Dict,Opts,inactive,St,T0),!,
  resolveTermAgain(active(Lc,Msg),St,Orig,T0,Dict,Opts,R).

resolveAction(Act,Dict,Opts,Resolved) :-
  locOfCanon(Act,Lc),
  traceCheck(Opts,Lc,"resolve %s",[cnact(Act)]),
  overloadAction(Act,Dict,Opts,inactive,St,RAct),!,
  traceCheck(Opts,Lc,"resolved action %s",[cnact(RAct)]),
  resolveActAgain(inactive,St,Act,RAct,Dict,Opts,Resolved).

% Somewhat complex logic to allow multiple iterations unless it will not help
resolveActAgain(_Prior,resolved,Term,T,Dict,Opts,R) :- !,
  overloadAction(T,Dict,Opts,inactive,St,T0),
  resolveActAgain(inactive,St,Term,T0,Dict,Opts,R).
resolveActAgain(_,inactive,_,T,_,_,T) :- !.
resolveActAgain(active(_,Msg),active(Lc,Msg1),_,Term,_,_,Term) :-
  similarStrings(Msg,Msg1),
  reportError("cannot resolve %s because %s",[cnact(Term),ss(Msg)],Lc).
resolveActAgain(_,fatal(Lc,Msg),_,Term,_,_,Term) :-
  reportError("cannot resolve %s because %s",[cnact(Term),ss(Msg)],Lc).
resolveActAgain(_,active(Lc,Msg),Orig,_,Dict,Opts,R) :-
  overloadAction(Orig,Dict,Opts,inactive,St,T0),!,
  resolveActAgain(active(Lc,Msg),St,Orig,T0,Dict,Opts,R).

markActive(_,Lc,Msg,active(Lc,Msg)).

markFatal(_,Lc,Msg,fatal(Lc,Msg)).

markResolved(inactive,resolved).
markResolved(St,St).

overloadTerm(void,_,_,St,St,void).
overloadTerm(v(Lc,Nm,Tp),_,_,St,St,v(Lc,Nm,Tp)).
overloadTerm(anon(Lc,Tp),_,_,St,St,anon(Lc,Tp)).
overloadTerm(abort(Lc,Tp),_,_,St,St,abort(Lc,Tp)).
overloadTerm(intLit(Lc,Ix),_,_,St,St,intLit(Lc,Ix)).
overloadTerm(bigLit(Lc,Ix),_,_,St,St,bigLit(Lc,Ix)).
overloadTerm(floatLit(Lc,Dx),_,_,St,St,floatLit(Lc,Dx)).
overloadTerm(charLit(Lx,Sx),_,_,St,St,charLit(Lx,Sx)).
overloadTerm(stringLit(Lx,Sx),_,_,St,St,stringLit(Lx,Sx)).
overloadTerm(dot(Lc,Rc,Fld,Tp),Dict,Opts,St,Stx,Dot) :-
  overloadTerm(Rc,Dict,Opts,St,St0,RRc),
  resolveDot(Lc,RRc,Fld,Tp,Dict,Opts,St0,Stx,Dot).
overloadTerm(update(Lc,Rc,Fld,Vl),Dict,Opts,St,Stx,Update) :-
  overloadTerm(Rc,Dict,Opts,St,St0,Rx),
  overloadTerm(Vl,Dict,Opts,St0,St1,Vx),
  resolveUpdate(Lc,Rx,Fld,Vx,Dict,Opts,St1,Stx,Update).
overloadTerm(tdot(Lc,Rc,Fld,Tp),Dict,Opts,St,Stx,Dot) :-
  overloadTerm(Rc,Dict,Opts,St,St0,RRc),
  resolveTDot(Lc,RRc,Fld,Tp,Dict,Opts,St0,Stx,Dot).
overloadTerm(enm(Lc,Rf,Tp),_,_,St,St,enm(Lc,Rf,Tp)).
overloadTerm(tple(Lc,Args),Dict,Opts,St,Stx,tple(Lc,RArgs)) :-!,
  overloadLst(Args,resolve:overloadTerm,Dict,Opts,St,Stx,RArgs).
overloadTerm(open(Lc,Er,Tp),Dict,Opts,St,Stx,open(Lc,Err,Tp)) :-
  overloadTerm(Er,Dict,Opts,St,Stx,Err).
overloadTerm(cell(Lc,Inn),Dict,Opts,St,Stx,cell(Lc,Inn1)) :-
  overloadTerm(Inn,Dict,Opts,St,Stx,Inn1).
overloadTerm(deref(Lc,Inn,Tp),Dict,Opts,St,Stx,deref(Lc,Inn1,Tp)) :-
  overloadTerm(Inn,Dict,Opts,St,Stx,Inn1).
overloadTerm(letExp(Lc,Decls,Defs,Bound),Dict,Opts,St,Stx,
	     letExp(Lc,Decls,RDefs,RBound)) :-
  overloadLet(Lc,Decls,Defs,Bound,resolve:overloadTerm,Dict,Opts,St,Stx,RDefs,RBound).
overloadTerm(letRec(Lc,Decls,Defs,Bound),Dict,Opts,St,Stx,
	     letRec(Lc,Decls,RDefs,RBound)) :-
  overloadLetRec(Lc,Decls,Defs,Bound,resolve:overloadTerm,Dict,Opts,St,Stx,RDefs,RBound).
overloadTerm(where(Lc,Trm,Cond),Dict,Opts,St,Stx,where(Lc,RTrm,RCond)) :-
  overloadTerm(Trm,Dict,Opts,St,St0,RTrm),
  overloadTerm(Cond,Dict,Opts,St0,Stx,RCond).
overloadTerm(conj(Lc,L,R),Dict,Opts,St,Stx,conj(Lc,RL,RR)) :-
  overloadTerm(L,Dict,Opts,St,St0,RL),
  overloadTerm(R,Dict,Opts,St0,Stx,RR).
overloadTerm(disj(Lc,L,R),Dict,Opts,St,Stx,disj(Lc,RL,RR)) :-
  overloadTerm(L,Dict,Opts,St,St0,RL),
  overloadTerm(R,Dict,Opts,St0,Stx,RR).
overloadTerm(cond(Lc,T,L,R,Tp),Dict,Opts,St,Stx,cond(Lc,RT,RL,RR,Tp)) :-
  overloadTerm(T,Dict,Opts,St,St0,RT),
  overloadTerm(L,Dict,Opts,St0,St1,RL),
  overloadTerm(R,Dict,Opts,St1,Stx,RR).
overloadTerm(implies(Lc,G,T),Dict,Opts,St,Stx,implies(Lc,RG,RT)) :-
  overloadTerm(G,Dict,Opts,St,St0,RG),
  overloadTerm(T,Dict,Opts,St0,Stx,RT).
overloadTerm(neg(Lc,T),Dict,Opts,St,Stx,neg(Lc,RT)) :-
  overloadTerm(T,Dict,Opts,St,Stx,RT).
overloadTerm(match(Lc,L,R),Dict,Opts,St,Stx,match(Lc,RL,RR)) :-
  overloadTerm(L,Dict,Opts,St,St0,RL),
  overloadTerm(R,Dict,Opts,St0,Stx,RR).
overloadTerm(case(Lc,B,C,Tp),Dict,Opts,St,Stx,case(Lc,RB,RC,Tp)) :-
  overloadTerm(B,Dict,Opts,St,St0,RB),
  overloadCases(C,resolve:overloadTerm,Dict,Opts,St0,Stx,RC).
overloadTerm(apply(ALc,over(Lc,T,Cx),Args,Tp),Dict,Opts,St,Stx,Term) :-
  overloadMethod(ALc,Lc,T,Cx,Args,Tp,makeApply,Dict,Opts,St,Stx,Term).
overloadTerm(apply(ALc,overaccess(Lc,T,RcTp,Fld,FTp),Args,ATp),Dict,Opts,St,Stx,Term) :-
  overloadAccess(ALc,Lc,T,RcTp,Fld,FTp,Args,ATp,Dict,Opts,St,Stx,Term).
overloadTerm(apply(Lc,Op,Args,Tp),Dict,Opts,St,Stx,apply(Lc,ROp,RArgs,Tp)) :-
  overloadTerm(Op,Dict,Opts,St,St0,ROp),
  overloadTerm(Args,Dict,Opts,St0,Stx,RArgs).
overloadTerm(capply(Lc,Op,Args,Tp),Dict,Opts,St,Stx,capply(Lc,ROp,RArgs,Tp)) :-
  overloadTerm(Op,Dict,Opts,St,St0,ROp),
  overloadTerm(Args,Dict,Opts,St0,Stx,RArgs).
overloadTerm(escapeCall(Lc,Op,Args,Tp,Tk),Dict,Opts,St,Stx,Reslvd) :-
  overloadEscape(Lc,Op,Args,Tp,Tk,Dict,Opts,St,Stx,Reslvd).
overloadTerm(over(Lc,mtd(MLc,Nm,Tp),Cx),Dict,Opts,St,Stx,Term) :-
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"overload %s",[can(over(Lc,mtd(MLc,Nm,Tp),Cx))])),
  overloadField(Lc,MLc,Nm,Tp,Cx,Tp,makeApply,Dict,Opts,St,Stx,Term).
overloadTerm(over(Lc,anon(_VLc,_ExTp),[raises(ExTp)]),Dict,Opts,St,Stx,Term) :-
  resolveRaise(Lc,ExTp,Dict,Opts,St,Stx,Term).
overloadTerm(over(Lc,T,Cx),Dict,Opts,St,Stx,Over) :-
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"overload %s",[can(over(Lc,T,Cx))])),
  overloadOver(Lc,T,Cx,Dict,Opts,St,Stx,makeApply,Over).
overloadTerm(overaccess(Lc,T,RcTp,Fld,FTp),Dict,Opts,St,Stx,Over) :-
  resolveAccess(Lc,RcTp,Fld,FTp,Dict,Opts,St,St1,AccessOp),
  resolveRef(T,[AccessOp],[],Dict,Opts,St1,St2,OverOp,NArgs),
  curryOver(Lc,OverOp,NArgs,funType([RcTp],FTp),makeApply,Over),
  markResolved(St2,Stx);
  genMsg("cannot find accessor for %s of type %s",[ss(Fld),tpe(RcTp)],Msg),
  markFatal(St,Lc,Msg,Stx),
  Over = overaccess(Lc,T,RcTp,Fld,FTp).
overloadTerm(mtd(Lc,Nm,Tp),_,_,St,Stx,mtd(Lc,Nm,Tp)) :-
  genMsg("cannot find implementation for %s",[Nm],Msg),
  markActive(St,Lc,Msg,Stx).
overloadTerm(lambda(Lc,Lbl,Cx,Eqn,Tp),Dict,Opts,St,Stx,Lam) :-!,
  overloadLambda(Lc,Lbl,Cx,Eqn,Tp,Dict,Opts,St,Stx,Lam).
overloadTerm(valof(Lc,A,Tp),Dict,Opts,St,Stx,valof(Lc,AA,Tp)) :-!,
  overloadAction(A,Dict,Opts,St,Stx,AA).
overloadTerm(task(Lc,A,Tp),Dict,Opts,St,Stx,task(Lc,AA,Tp)) :-!,
  overloadTerm(A,Dict,Opts,St,Stx,AA).
overloadTerm(suspend(Lc,T,M,Tp),Dict,Opts,St,Stx,suspend(Lc,TT,MM,Tp)) :-!,
  overloadTerm(T,Dict,Opts,St,St0,TT),
  overloadTerm(M,Dict,Opts,St0,Stx,MM).
overloadTerm(resume(Lc,T,M,Tp),Dict,Opts,St,Stx,resume(Lc,TT,MM,Tp)) :-!,
  overloadTerm(T,Dict,Opts,St,St0,TT),
  overloadTerm(M,Dict,Opts,St0,Stx,MM).
overloadTerm(thnkRef(Lc,A,Tp),Dict,Opts,St,Stx,thnkRef(Lc,AA,Tp)) :-!,
  overloadTerm(A,Dict,Opts,St,Stx,AA).
overloadTerm(newSV(Lc,Tp),_Dict,_Opts,Stx,Stx,newSV(Lc,Tp)) :-!.
overloadTerm(svGet(Lc,A,T),Dict,Opts,St,Stx,svGet(Lc,AA,T)) :-!,
  overloadTerm(A,Dict,Opts,St,Stx,AA).
overloadTerm(svSet(Lc,Th,Vl),Dict,Opts,St,Stx,svSet(Lc,TT,VV)) :-!,
  overloadTerm(Th,Dict,Opts,St,St0,TT),
  overloadTerm(Vl,Dict,Opts,St0,Stx,VV).
overloadTerm(try(Lc,E,anon(TLc,ExTp),H),Dict,Opts,St,Stx,
	     try(Lc,EE,v(TLc,TkVr,ExTp),HH)) :-
  tokenVar(raises(ExTp),TkNm,TkVr),
  declareVrAs(TLc,TkNm,TkVr,ExTp,Dict,DDict),
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"raise token var %s:%s",[ss(TkVr),tpe(ExTp)])),
  overloadTerm(E,DDict,Opts,St,St1,EE),
  overloadCases(H,resolve:overloadTerm,Dict,Opts,St1,Stx,HH).
overloadTerm(try(Lc,E,TkV,H),Dict,Opts,St,Stx,try(Lc,EE,TkV,HH)) :-
  v(TLc,TkVr,TkTp) = TkV,
  implementationName(raises(TkTp),TkNm),
  declareVrAs(TLc,TkNm,TkVr,TkTp,Dict,DDict),
  overloadTerm(E,DDict,Opts,St,St1,EE),
  overloadCases(H,resolve:overloadTerm,Dict,Opts,St1,Stx,HH).
overloadTerm(throw(Lc,Tk,E,ErTp),Dict,Opts,St,Stx,throw(Lc,KK,EE,ErTp)) :-
  overloadTerm(Tk,Dict,Opts,St,St0,KK),
  overloadTerm(E,Dict,Opts,St0,Stx,EE).
overloadTerm(T,_,_,St,St,T) :-
  locOfCanon(T,Lc),
  reportError("invalid term to resolve %s",[can(T)],Lc).

overloadGuard(none,_,_,Stx,Stx,none) :-!.
overloadGuard(some(G),Dict,Opts,St,Stx,some(RG)) :-
  overloadTerm(G,Dict,Opts,St,Stx,RG).

overloadLambda(Lc,Lbl,[],rule(Lc,Args,G,Exp),Tp,Dict,Opts,St,Stx,
	       lambda(Lc,Lbl,[],rule(Lc,RArgs,RG,RExp),Tp)) :-!,
  defineArgVars(Args,Dict,RDict),
  overloadTerm(Args,RDict,Opts,St,St0,RArgs),
  overloadGuard(G,RDict,Opts,St0,St1,RG),
  overloadTerm(Exp,RDict,Opts,St1,Stx,RExp).
overloadLambda(Lc,Lbl,[],prle(Lc,Args,G,Exp),Tp,Dict,Opts,St,Stx,
	       lambda(Lc,Lbl,[],prle(Lc,RArgs,RG,RExp),Tp)) :-!,
  defineArgVars(Args,Dict,RDict),
  overloadTerm(Args,RDict,Opts,St,St0,RArgs),
  overloadGuard(G,RDict,Opts,St0,St1,RG),
  overloadAction(Exp,RDict,Opts,St1,Stx,RExp).
overloadLambda(Lc,Lbl,Cx,rule(RLc,Args,G,Exp),Tp,Dict,Opts,Stx,Stx,
	       lambda(Lc,Lbl,[],OEqn,Tp)) :-!,
  defineCVars(Lc,Cx,Dict,CVars,FDict),
  overloadEquation(CVars,rule(RLc,Args,G,Exp),FDict,Opts,OEqn).
overloadLambda(Lc,Lbl,Cx,prle(RLc,Args,G,Act),Tp,Dict,Opts,Stx,Stx,
	       lambda(Lc,Lbl,[],ORle,Tp)) :-
  defineCVars(Lc,Cx,Dict,CVars,FDict),
  overloadRule(CVars,prle(RLc,Args,G,Act),FDict,Opts,ORle).
					      
overloadLet(Lc,Decls,Defs,Bound,RR,Dict,Opts,St,Stx,RDefs,RBound) :-
  declareAllDecls(Decls,Lc,Dict,RDict),
  call(RR,Bound,RDict,Opts,St,Stx,RBound),
  overload(Defs,Dict,Opts,RDefs).

overloadLetRec(Lc,Decls,Defs,Bound,RR,Dict,Opts,St,Stx,RDefs,RBound) :-
  declareAllDecls(Decls,Lc,Dict,RDict),
  call(RR,Bound,RDict,Opts,St,Stx,RBound),
  overload(Defs,RDict,Opts,RDefs).

overloadEscape(Lc,Op,Args,Tp,Tk,Dict,Opts,St,Stx,
	       escapeCall(Lc,Op,RArgs,Tp,Tkx)) :-
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"overload %s",
					[can(escapeCall(Lc,Op,Args,Tp,Tk))])),
  overloadTerm(Tk,Dict,Opts,St,St0,Tkx),
  overloadTerm(Args,Dict,Opts,St0,Stx,RArgs).

overloadAction(doNop(Lc),_,_,St,St,doNop(Lc)) :-!.
overloadAction(doSeq(Lc,A,B),Dict,Opts,St,Stx,doSeq(Lc,AA,BB)) :-
  overloadAction(A,Dict,Opts,St,St1,AA),
  overloadAction(B,Dict,Opts,St1,Stx,BB).
overloadAction(doLbld(Lc,Lb,A),Dict,Opts,St,Stx,doLbld(Lc,Lb,AA)) :-!,
  overloadAction(A,Dict,Opts,St,Stx,AA).
overloadAction(doBrk(Lc,Lb),_,_,St,St,doBrk(Lc,Lb)) :-!.
overloadAction(doValis(Lc,A),Dict,Opts,St,Stx,doValis(Lc,AA)) :-
  overloadTerm(A,Dict,Opts,St,Stx,AA).
overloadAction(doDefn(Lc,V,E),Dict,Opts,St,Stx,doDefn(Lc,V,EE)) :-
  overloadTerm(E,Dict,Opts,St,Stx,EE).
overloadAction(doMatch(Lc,P,A),Dict,Opts,St,Stx,doMatch(Lc,PP,AA)) :-
  overloadTerm(P,Dict,Opts,St,St1,PP),
  overloadTerm(A,Dict,Opts,St1,Stx,AA).
overloadAction(doAssign(Lc,P,A),Dict,Opts,St,Stx,doAssign(Lc,PP,AA)) :-
  overloadTerm(P,Dict,Opts,St,St1,PP),
  overloadTerm(A,Dict,Opts,St1,Stx,AA).
overloadAction(doTry(Lc,A,anon(TLc,ExTp),H),Dict,Opts,St,Stx,
	       doTry(Lc,AA,v(TLc,TkVr,ExTp),HH)) :-
  tokenVar(raises(ExTp),TkNm,TkVr),
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"raise token var %s:%s",[ss(TkVr),tpe(ExTp)])),
  declareVrAs(TLc,TkNm,TkVr,ExTp,Dict,DDict),
  overloadAction(A,DDict,Opts,St,St1,AA),
  overloadCases(H,resolve:overloadAction,Dict,Opts,St1,Stx,HH).
overloadAction(doTry(Lc,A,v(TLc,TkVr,ExTp),H),Dict,Opts,St,Stx,
	       doTry(Lc,AA,v(TLc,TkVr,ExTp),HH)) :-
  implementationName(raises(ExTp),TkNm),
  declareVrAs(TLc,TkNm,TkVr,ExTp,Dict,DDict),
  overloadAction(A,DDict,Opts,St,St1,AA),
  overloadCases(H,resolve:overloadAction,Dict,Opts,St1,Stx,HH).
overloadAction(doThrow(Lc,Tk,E),Dict,Opts,St,Stx,doThrow(Lc,KK,EE)) :-
  overloadTerm(E,Dict,Opts,St,St0,EE),
  overloadTerm(Tk,Dict,Opts,St0,Stx,KK).
overloadAction(doIfThenElse(Lc,T,A,B),Dict,Opts,St,Stx,doIfThenElse(Lc,TT,AA,BB)) :-
  overloadTerm(T,Dict,Opts,St,St1,TT),
  overloadAction(A,Dict,Opts,St1,St2,AA),
  overloadAction(B,Dict,Opts,St2,Stx,BB).
overloadAction(doCase(Lc,B,C,Tp),Dict,Opts,St,Stx,doCase(Lc,RB,RC,Tp)) :-
  overloadTerm(B,Dict,Opts,St,St0,RB),
  overloadCases(C,resolve:overloadAction,Dict,Opts,St0,Stx,RC).
overloadAction(doWhile(Lc,T,A),Dict,Opts,St,Stx,doWhile(Lc,TT,AA)) :-
  overloadTerm(T,Dict,Opts,St,St1,TT),
  overloadAction(A,Dict,Opts,St1,Stx,AA).
overloadAction(doLet(Lc,Decls,Defs,Bound),Dict,Opts,St,Stx,doLet(Lc,Decls,RDefs,RBound)) :-
  overloadLet(Lc,Decls,Defs,Bound,resolve:overloadAction,Dict,Opts,St,Stx,RDefs,RBound).
overloadAction(doLetRec(Lc,Decls,Defs,Bound),Dict,Opts,St,Stx,doLetRec(Lc,Decls,RDefs,RBound)) :-
  overloadLetRec(Lc,Decls,Defs,Bound,resolve:overloadAction,Dict,Opts,St,Stx,RDefs,RBound).
overloadAction(case(Lc,G,C,Tp),Dict,Opts,St,Stx,case(Lc,GG,CC,Tp)) :-
  overloadTerm(G,Dict,Opts,St,St1,GG),
  overloadCases(C,resolve:overloadAction,Dict,Opts,St1,Stx,CC).
overloadAction(doExp(Lc,T),Dict,Opts,St,Stx,doExp(Lc,TT)) :-
  overloadTerm(T,Dict,Opts,St,Stx,TT).
overloadAction(A,_,_,St,St,A) :-
  locOfCanon(A,Lc),
  reportError("cannot resolve action %s",[cnact(A)],Lc).

%% overloadOver(_,T,[],_,_,St,St,_,T) :-!.
%% overloadOver(Lc,T,[C|Cx],Dict,Opts,St,Stx,Make,Over) :-
%%   overloadOvr(Lc,T,C,Dict,Opts,St,St0,Make,Ov),
%%   overloadOver(Lc,Ov,Cx,Dict,Opts,St0,Stx,Make,Over).

%% overloadOvr(Lc,T,Con,Dict,Opts,St,Stx,Make,Over) :-
%%   resolveConstraint(Lc,Con,Dict,Opts,St,St0,Ovr),!,
%%   resolveRf(T,Ovr,Make,Dict,Opts,St0,Stx,Over).

%% resolveRf(mtd(Lc,Nm,Tp),Ov,_,Dict,Opts,St,Stx,Over) :-
%%   resolveDot(Lc,Ov,Nm,Tp,Dict,Opts,St,Stx,Over),!.
%% resolveRf(anon(_,_),Ov,_,_Dict,_Opts,Stx,Stx,Ov).

overloadOver(Lc,T,Cx,Dict,Opts,St,Stx,Make,Over) :-
  resolveConstraints(Lc,Cx,Dict,Opts,St,St1,DTerms),!,
  resolveRef(T,DTerms,[],Dict,Opts,St1,St2,OverOp,NArgs),
  typeOfCanon(T,TTp),
  overApply(Lc,OverOp,NArgs,TTp,Make,Over),
  checkOpt(Opts,traceCheck,meta:showMsg(Lc,"overload over resolved term %s",[can(Over)])),
  markResolved(St2,Stx).
overloadOver(Lc,T,Cx,_Dict,_Opts,St,Stx,_,over(Lc,T,Cx)) :-
  genMsg("cannot resolve constraint(s) %s",[cons(Cx)],Msg),
  markActive(St,Lc,Msg,Stx).

overloadMethod(MLc,_Lc,T,_Cx,Args,Tp,Make,Dict,Opts,St,Stx,Reslvd) :-
  T = v(_,Nm,_), isEscape(Nm),!,
  overloadTerm(Args,Dict,Opts,St,St1,tple(_,RArgs)),
  call(Make,MLc,T,RArgs,Tp,Reslvd),
  markResolved(St1,Stx).
overloadMethod(MLc,Lc,T,Cx,Args,Tp,Make,Dict,Opts,St,Stx,Reslvd) :-
  checkOpt(Opts,traceCheck,
	   meta:showMsg(Lc,"overload method: %s:%s",
			[can(apply(Lc,over(Lc,T,Cx),Args,Tp)),tpe(Tp)])),
  (methodParts(Lc,Cx,Args,Dict,Opts,St,St1,DTerms,RArgs) ->
     resolveRef(T,DTerms,RArgs,Dict,Opts,St1,St2,OverOp,NArgs),
     call(Make,MLc,OverOp,NArgs,Tp,Reslvd),
     markResolved(St2,Stx),
     checkOpt(Opts,traceCheck,meta:showMsg(Lc,"resolved method: %s",[can(Reslvd)]))
   ; Reslvd = apply(MLc,over(Lc,T,Cx),Args,Tp),
     genMsg("cannot resolve constraint(s) %s",[cons(Cx)],Msg),
     markActive(St,Lc,Msg,Stx)).

% A constraint's type may be pinned by the arguments -- a field access, say --
% or the arguments' types by the constraint; neither order serves both, so try
% the constraints first and fall back to the arguments first. overloadTerm is
% wrapped in once/1: its catch-all error clause must not be reached by
% backtracking out of a constraint that is simply not resolvable yet.
methodParts(Lc,Cx,Args,Dict,Opts,St,Stx,DTerms,RArgs) :-
  resolveConstraints(Lc,Cx,Dict,Opts,St,St0,DTerms),
  once(overloadTerm(Args,Dict,Opts,St0,Stx,tple(_,RArgs))),!.
methodParts(Lc,Cx,Args,Dict,Opts,St,Stx,DTerms,RArgs) :-
  once(overloadTerm(Args,Dict,Opts,St,St0,tple(_,RArgs))),
  resolveConstraints(Lc,Cx,Dict,Opts,St0,Stx,DTerms).

overloadField(Lc,MLc,Nm,Tp,Cx,Tp,Make,Dict,Opts,St,Stx,Term) :-
  resolveConstraints(Lc,Cx,Dict,Opts,St,St1,DArgs),
  resolveRef(mtd(Lc,Nm,Tp),DArgs,[],Dict,Opts,St1,St2,OverOp,NArgs),
  overApply(MLc,OverOp,NArgs,Tp,Make,Term),
  markResolved(St2,Stx),
  checkOpt(Opts,traceCheck,showMsg(Lc,"resolved field: %s",[can(Term)])).  

overloadAccess(ALc,Lc,T,RcTp,Fld,Tp,Args,ATp,Dict,Opts,St,Stx,
	       apply(ALc,Op,tple(LcA,NArgs),ATp)) :-
  resolveAccess(Lc,RcTp,Fld,Tp,Dict,Opts,St,St1,AccessOp),
  overloadTerm(Args,Dict,Opts,St1,St2,tple(LcA,RArgs)),
  resolveRef(T,[AccessOp],RArgs,Dict,Opts,St2,Stx,Op,NArgs).
  
overloadCases(Cses,Resolver,Dict,Opts,St,Stx,RCases) :-
  overloadLst(Cses,resolve:overloadCaseRule(Resolver),Dict,Opts,St,Stx,RCases).

overApply(_,OverOp,[],_,_,OverOp) :- !.
overApply(Lc,OverOp,Args,Tp,Make,Over) :- \+isProgramType(Tp),!,
  call(Make,Lc,OverOp,Args,Tp,Over).
overApply(Lc,OverOp,Args,Tp,Make,Lam) :-
  curryOver(Lc,OverOp,Args,Tp,Make,Lam).

makeApply(Lc,Op,Args,Tp,apply(Lc,Op,tple(Lc,Args),Tp)).

curryOver(Lc,OverOp,Cx,Tp,Make,
    lambda(Lc,Lbl,[],prle(Lc,tple(Lc,Args),none,
			  doExp(Lc,Call)),prcType(ArTps))) :-
  isProcedureType(Tp),!,
  progArgTypes(Tp,ArTps),
  genVrs(ArTps,Lc,Args),
  concat(Cx,Args,NArgs),
  lcPk(Lc,Path),
  call(Make,Lc,OverOp,NArgs,voidType,Call),
  lambdaLbl(Path,"curry",Lbl).
curryOver(Lc,OverOp,Cx,Tp,Make,
    lambda(Lc,Lbl,[],rule(Lc,tple(Lc,Args),none,
			  Call),funType(ArTps,ResTp))) :-
  progArgTypes(Tp,ArTps),
  funResType(Tp,ResTp),
  genVrs(ArTps,Lc,Args),
  concat(Cx,Args,NArgs),
  lcPk(Lc,Path),
  call(Make,Lc,OverOp,NArgs,ResTp,Call),
  lambdaLbl(Path,"curry",Lbl).

genVrs([],_,[]).
genVrs([Tp|ArTps],Lc,[v(Lc,Id,Tp)|Vrs]) :-
  genstr("V",Id),
  genVrs(ArTps,Lc,Vrs).

overloadLst([],_,_,_,St,St,[]):-!.
overloadLst([T|L],C,D,O,St,Stx,[RT|RL]) :-
  call(C,T,D,O,St,St0,RT),
  overloadLst(L,C,D,O,St0,Stx,RL).

overloadList([],_,_,_,[]):-!.
overloadList([T|L],C,D,O,[RT|RL]) :-
  call(C,T,D,O,RT),
  overloadList(L,C,D,O,RL).

resolveRef(mtd(Lc,Nm,Tp),[DT|Ds],RArgs,Dict,Opts,St,Stx,Mtd,Args) :-
  concat(Ds,RArgs,Args),
  resolveDot(mtd,Lc,DT,Nm,Tp,Dict,Opts,St,Stx,Mtd),!.
resolveRef(C,DT,RArgs,_Dict,_Opts,Stx,Stx,C,Args) :-
  concat(DT,RArgs,Args).

resolveDot(Lc,Rc,Fld,Tp,Dict,Opts,St,Stx,Reslvd) :-
  resolveDot(fld,Lc,Rc,Fld,Tp,Dict,Opts,St,Stx,Reslvd).

resolveDot(Mde,Lc,Rc,Fld,Tp,Dict,Opts,St,Stx,Reslvd) :-
  typeOfCanon(Rc,RcTp),
  findAccess(RcTp,Fld,Dict,AccTp,FunNm),
  freshen(AccTp,Dict,_,FAccTp),
  newTypeVar("FF",RTp),
  (sameType(funType([RcTp],RTp),FAccTp,Lc,Dict),
   freshen(RTp,Dict,_,CFTp),
   getConstraints(CFTp,Cx,FTp),
   sameType(FTp,Tp,Lc,Dict),
   V = v(Lc,FunNm,funType([RcTp],Tp)),
   fldConstraints(Mde,Cx,Lc,apply(Lc,V,tple(Lc,[Rc]),Tp),Reslvd),
   traceCheck(Opts,Lc,"dot resolved term %s",[can(Reslvd)]),
   markResolved(St,Stx);
   genMsg("accessor defined for %s:%s in %s\nnot consistent with\n%s",
	  [Fld,tpe(FAccTp),can(dot(Lc,Rc,Fld,Tp)),tpe(Tp)],Msg),
   markFatal(St,Lc,Msg,Stx),
   Reslvd = dot(Lc,Rc,Fld,Tp)).
resolveDot(_,Lc,Rc,Fld,Tp,_Dict,_,St,Stx,dot(Lc,Rc,Fld,Tp)) :-
  typeOfCanon(Rc,RcTp),
  genMsg("no accessor defined for %s for type %s in %s",
	 [Fld,tpe(RcTp),can(dot(Lc,Rc,Fld,Tp))],Msg),
  markActive(St,Lc,Msg,Stx).

% A contract member's own constraints are already in the method's own
% constraint set, resolved by the caller into its dictionary arguments;
% wrapping them here too would pass each one twice.
fldConstraints(mtd,_,_,Acc,Acc) :-!.
fldConstraints(fld,Cx,Lc,Acc,Reslvd) :-
  manageConstraints(Cx,Lc,Acc,Reslvd).

resolveTDot(Lc,Rc,Ix,Tp,Dict,_Opts,St,Stx,tdot(Lc,Rc,Ix,Tp)) :-
  typeOfCanon(Rc,RcTp),
  deRef(RcTp,tplType(Els)),!,
  (length(Els,Ar), Ar>Ix ->
   nth_of(Els,Ix,ElTp),
   (sameType(ElTp,Tp,Lc,Dict) -> St=Stx ;
    genMsg("%sth type of %s:%s not consistent with expected type %s",
	   [ix(Ix),tpe(ElTp),tpe(Tp)],Msg),
    markFatal(St,Lc,Msg,Stx));
   genMsg("%type of %s:%s not a tuple of at least %d",
	   [can(Rc),tpe(RcTp),ix(Ix)],Msg),
   markFatal(St,Lc,Msg,Stx)).
resolveTDot(Lc,Rc,Ix,Tp,_Dict,_,St,Stx,tdot(Lc,Rc,Ix,Tp)) :-
  typeOfCanon(Rc,RcTp),
  genMsg("%type of %s:%s not a tuple of at least %d",
	 [can(Rc),tpe(RcTp),ix(Ix)],Msg),
  markFatal(St,Lc,Msg,Stx).

resolveAccess(Lc,RcTp,Fld,Tp,Dict,_Opts,St,Stx,Reslvd) :-
  findAccess(RcTp,Fld,Dict,AccTp,FunNm),
  freshen(AccTp,Dict,_,FAccTp),
  newTypeVar("FF",RTp),
  (sameType(funType([RcTp],RTp),FAccTp,Lc,Dict),
   freshen(RTp,Dict,_,CFTp),
   getConstraints(CFTp,Cx,FTp),
   sameType(FTp,Tp,Lc,Dict),
   V = v(Lc,FunNm,funType([RcTp],FTp)),
   manageConstraints(Cx,Lc,V,Reslvd),
   markResolved(St,Stx);
   genMsg("no accessor for %s defined for type %s",[ss(Fld),tpe(RcTp)],Msg),
   Reslvd=void,
   markFatal(St,Lc,Msg,Stx)).

resolveUpdate(Lc,Rc,Fld,Vl,Dict,Opts,St,Stx,Reslvd) :-
  typeOfCanon(Rc,RcTp),
  typeOfCanon(Vl,VlTp),
  findUpdate(RcTp,Fld,Dict,AccTp,FunNm),
  freshen(AccTp,Dict,_,FAccTp),
  newTypeVar("FF",VTp),
  (sameType(funType([RcTp,VTp],RcTp),FAccTp,Lc,Dict),
   freshen(VTp,Dict,_,CVTp),
   getConstraints(CVTp,Cx,FTp),
   sameType(FTp,VlTp,Lc,Dict),
   V = v(Lc,FunNm,funType([RcTp,VlTp],RcTp)),
   Acc = apply(Lc,V,tple(Lc,[Rc,Vl]),RcTp),
   resolveConstraints(Lc,Cx,Dict,Opts,St,St0,DTerms),
   resolveRef(Acc,DTerms,[],Dict,Opts,St0,St1,OverOp,NArgs),
   overApply(Lc,OverOp,NArgs,RcTp,makeApply,Reslvd),
   markResolved(St1,Stx);
   genMsg("updater defined for %s:%s in %s\nnot consistent with\n%s",
	  [Fld,tpe(FAccTp),can(update(Lc,Rc,Fld,Vl)),tpe(RcTp)],Msg),
   markFatal(St,Lc,Msg,Stx),
   Reslvd = update(Lc,Rc,Fld,Vl)).
resolveUpdate(Lc,Rc,Fld,Vl,_Dict,_,St,Stx,update(Lc,Rc,Fld,Vl)) :-
  typeOfCanon(Rc,RcTp),
  genMsg("no updater defined for %s for type %s in %s",
	 [Fld,tpe(RcTp),can(upate(Lc,Rc,Fld,Vl))],Msg),
  markFatal(St,Lc,Msg,Stx).

resolveConstraints(_,[],_,_,St,St,[]).
resolveConstraints(Lc,[Con|C],Dict,Opts,St,Stx,[Over|Exs]) :-
  resolveConstraint(Lc,Con,Dict,Opts,St,St0,Over),!,
  resolveConstraints(Lc,C,Dict,Opts,St0,Stx,Exs).

resolveConstraint(Lc,implicit(Nm,Tp),Dict,Opts,St,Stx,Over) :-
  resolveImplicit(Lc,Nm,Tp,Dict,Opts,St,Stx,Over).
resolveConstraint(Lc,implementsFace(RcTp,faceType([(Fld,FldTp)],_)),Dict,Opts,St,Stx,Over) :- !,
  resolveAccess(Lc,RcTp,Fld,FldTp,Dict,Opts,St,Stx,Over).
resolveConstraint(Lc,raises(Tp),Dict,Opts,St,Stx,Over) :-
  resolveRaise(Lc,Tp,Dict,Opts,St,Stx,Over).
resolveConstraint(Lc,Con,Dict,Opts,St,Stx,Over) :-
  Con = constrained(_,_),!,
  resolveConstrained(Lc,Con,Dict,Opts,St,Stx,Over).
resolveConstraint(Lc,C,Dict,Opts,St,Stx,Over) :-
  resolveContract(Lc,C,Dict,Opts,St,Stx,Over).

resolveConstrained(Lc,Con,Dict,Opts,St,Stx,Lam) :-
  checkOpt(Opts,traceCheck,showMsg(Lc,"resolve constrained constraint %s",[con(Con)])),
  getConstraints(Con,Pres,BaseCon),!,
  pushScope(Dict,D0),
  defineFreshCVars(Lc,Pres,D0,PreVars,SubDict),!,
  resolveConstraint(Lc,BaseCon,SubDict,Opts,inactive,St1,Body),
  (St1 = active(_,_) -> fail ;
   St1 = fatal(_,_) ->
     contractType(Con,LamTp),
     Stx = St1,
     Lam = over(Lc,anon(Lc,LamTp),[Con]) ;
   markResolved(St,Stx),
   contractType(Con,LamTp),
   lcPk(Lc,Path),
   lambdaLbl(Path,"con",Lbl),
   Lam = lambda(Lc,Lbl,[],rule(Lc,tple(Lc,PreVars),none,Body),LamTp)).

defineFreshCVars(_,[],Dict,[],Dict) :- !.
defineFreshCVars(Lc,[implementsFace(X,faceType(Flds,_))|Cx],Dict,CVars,FDict) :- !,
  fieldVars(Lc,X,Flds,CVars,CVrs,Dict,CDict),
  defineFreshCVars(Lc,Cx,CDict,CVrs,FDict).
defineFreshCVars(Lc,[implicit(Nm,Tp)|Cx],Dict,[v(Lc,VrNm,Tp)|CVars],FDict) :- !,
  genstr(Nm,VrNm),
  declareVrAs(Lc,Nm,VrNm,Tp,Dict,DDict),
  defineFreshCVars(Lc,Cx,DDict,CVars,FDict).
defineFreshCVars(Lc,[raises(Tp)|Cx],Dict,[v(Lc,TkVr,type("integer"))|CVars],FDict) :- !,
  tokenVar(raises(Tp),TkNm,TkVr),
  declareVrAs(Lc,TkNm,TkVr,Tp,Dict,DDict),
  defineFreshCVars(Lc,Cx,DDict,CVars,FDict).
defineFreshCVars(Lc,[Con|Cx],Dict,[v(Lc,CVarNm,ParamTp)|CVars],FDict) :-
  Con = constrained(_,_),!,
  getConstraints(Con,Pres,Base),!,
  implementationName(Base,ImplNm),
  genstr(ImplNm,CVarNm),
  contractType(Con,ParamTp),
  contractType(Base,BaseTp),
  putConstraints(Pres,BaseTp,DictTp),
  declareImplementation(ImplNm,CVarNm,DictTp,Dict,D0),
  declareVr(Lc,CVarNm,DictTp,none,D0,D1),
  defineFreshCVars(Lc,Cx,D1,CVars,FDict).
defineFreshCVars(Lc,[Con|Cx],Dict,[v(Lc,CVarNm,ConTp)|CVars],FDict) :- !,
  implementationName(Con,ImplNm),
  genstr(ImplNm,CVarNm),
  contractType(Con,ConTp),
  declareImplementation(ImplNm,CVarNm,ConTp,Dict,D0),
  declareVr(Lc,CVarNm,ConTp,none,D0,D1),
  defineFreshCVars(Lc,Cx,D1,CVars,FDict).

resolveContract(Lc,C,Dict,Opts,St,Stx,Over) :-
  checkOpt(Opts,traceCheck,showMsg(Lc,"resolve contract %s",[con(C)])),
  implementationName(C,ImpNm),
  getImplementation(Dict,ImpNm,ImplVrNm,_ImplTp),
  getVar(Lc,ImplVrNm,Dict,Impl,ITp),
  contractType(C,CTp),
  sameType(ITp,CTp,Lc,Dict),
  checkOpt(Opts,traceCheck,showMsg(Lc,"found implementation %s:%s",[can(Impl),tpe(CTp)])),
  markResolved(St,St1),
  (over(_,Vr,Cx) = Impl ->
     resolveConstraints(Lc,Cx,Dict,Opts,St1,Stx,Args),!,
     overApply(Lc,Vr,Args,ITp,makeApply,Over)
  ; overaccess(_,Vr,RcTp,Fld,FldTp) = Impl ->
     resolveAccess(Lc,RcTp,Fld,FldTp,Dict,Opts,St1,Stx,Acc),!,
     overApply(Lc,Vr,[Acc],ITp,makeApply,Over)
  ; Stx=St1,Over=Impl).

resolveImplicit(Lc,Nm,Tp,Dict,Opts,St,Stx,Over) :-
  checkOpt(Opts,traceCheck,meta:showConstraint(Lc,"resolve %s",implicit(Nm,Tp))),
  (getVar(Lc,Nm,Dict,Over,ITp),
   (sameType(ITp,Tp,Lc,Dict),
    markResolved(St,Stx);
    genMsg("implicit %s:%s not consistent with %s",[Nm,tpe(ITp),tpe(Tp)],Msg),
    markFatal(St,Lc,Msg,Stx),
    Over=void) ;
   genMsg("implicit %s:%s not defined",[Nm,tpe(Tp)],Msg),
   markFatal(St,Lc,Msg,Stx),
   Over=void).

resolveRaise(Lc,Tp,Dict,Opts,St,Stx,Over) :-
  checkOpt(Opts,traceCheck,meta:showConstraint(Lc,"resolve %s",raises(Tp))),
  implementationName(raises(Tp),TkNm),
  (getVar(Lc,TkNm,Dict,Tk,ITp),
   (sameType(ITp,Tp,Lc,Dict),
    (Tk = v(VLc,VrNm,_) -> Over = v(VLc,VrNm,type("integer")) ; Over = Tk),
    markResolved(St,Stx);
    genMsg("raises %s not consistent with %s",[tpe(ITp),tpe(Tp)],Msg),
    markFatal(St,Lc,Msg,Stx),
    Over=void);
   genMsg("raises %s:%s not defined",[TkNm,tpe(Tp)],Msg),
   markActive(St,Lc,Msg,Stx),
   Over=over(Lc,anon(Lc,Tp),[raises(Tp)])).

% A try's token is looked up by the mangled constraint name, but each try
% needs its own variable: two in one scope would otherwise share a slot.
tokenVar(Con,TkNm,TkVr) :-
  implementationName(Con,TkNm),
  genstr(TkNm,TkVr).

genVar(Nm,Lc,Tp,v(Lc,NV,Tp)) :-
  genstr(Nm,NV).

findAccess(Tp,FldNm,Dict,AccTp,FunNm) :-
    getFieldAccess(Tp,FldNm,FunNm,AccTp,Dict).
findAccess(Tp,FldNm,Dict,AccTp,FunNm) :-
    tpName(Tp,TpNm),
    makeKey(TpNm,Key),
    is_member(access(Key,FldNm,v(_,FunNm,AccTp)),Dict),!.

findUpdate(Tp,FldNm,Dict,AccTp,FunNm) :-
  getFieldUpdater(Tp,FldNm,FunNm,AccTp,Dict),!.
findUpdate(_Tp,FldNm,Dict,AccTp,FunNm) :-
  is_member(update(FldNm,v(_,FunNm,AccTp)),Dict),!.

addExtra(Extra,tple(Lc,Els),tple(Lc,EEls)) :-
  concat(Extra,Els,EEls).

addExtraDefs([],Els,Els).
addExtraDefs([v(Lc,Nm,Tp)|Ex],Els,REls) :-
  addExtraDefs(Ex,[varDef(Lc,Nm,Nm,[],Tp,v(Lc,Nm,Tp))|Els],REls).

traceCheck(Opts,Lc,Msg,Args) :-
  is_member(traceCheck,Opts),!,
  reportMsg(Msg,Args,Lc).
traceCheck(_,_,_,_).

