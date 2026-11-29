star.compiler.resolve{
  import star.

  import star.compiler.canon.
  import star.compiler.dict.
  import star.compiler.dict.mgt.
  import star.compiler.errors.
  import star.compiler.freevars.
  import star.compiler.freshen.
  import star.compiler.location.
  import star.compiler.meta.
  import star.compiler.misc.
  import star.compiler.opts.
  import star.compiler.term.
  import star.compiler.types.
  import star.compiler.unify.

  public overloadProgram:(cons[cons[canonDef]],dict) => cons[cons[canonDef]].
  overloadProgram(Gps,Dict) => overloadGroups(Gps,[],Dict).

  contract all e ~~ resolve[e] ::= {
    resolve:(e,dict,resolveState) => (e,resolveState)
  }

  overloadGroups:(cons[cons[canonDef]],cons[cons[canonDef]],dict) =>
    cons[cons[canonDef]].
  overloadGroups([],Gps,_) => reverse(Gps).
  overloadGroups([Gp,..Gps],RG,Dict) => valof{
    (RGp,NDict) = overloadGroup(Gp,Dict);
    valis overloadGroups(Gps,[RGp,..RG],NDict)
  }

  overloadGroup:(cons[canonDef],dict)=>(cons[canonDef],dict).
  overloadGroup(Dfs,Dict) => overloadDefs(Dfs,Dict,[]).

  overloadDefs:(cons[canonDef],dict,cons[canonDef]) => (cons[canonDef],dict).
  overloadDefs([],Dict,Dfx) => (reverse(Dfx),Dict).
  overloadDefs([D,..Defs],Dict,Dfx) => valof{
    DD = overloadDef(D,Dict);
    valis overloadDefs(Defs,Dict,[DD,..Dfx])
  }

  overloadDef:(canonDef,dict)=>canonDef.
  overloadDef(.funDef(Lc,Nm,Eqs,Cx,Tp),Dict) =>
    overloadFunction(Dict,Lc,Nm,Eqs,Cx,Tp).
  overloadDef(.prcDef(Lc,Nm,Rls,Cx,Tp),Dict) =>
    overloadProcedure(Dict,Lc,Nm,Rls,Cx,Tp).
  overloadDef(.varDef(Lc,Nm,FullNm,Val,Cx,Tp),Dict) =>
    overloadVarDef(Dict,Lc,Nm,FullNm,Val,Cx,Tp).
  overloadDef(.implDef(Lc,Nm,FullNm,Val,Cx,Tp),Dict) =>
    overloadImplDef(Dict,Lc,Nm,FullNm,Val,Cx,Tp).
  overloadDef(.typeDef(Lc,Nm,Tp,TpRl),Dict) => .typeDef(Lc,Nm,Tp,TpRl).
  overloadDef(.cnsDef(Lc,Nm,Ix,Tp),Dict) => .cnsDef(Lc,Nm,Ix,Tp).
  overloadDef(Def,Dict) default => valof{
    reportError("cannot overload $(Def)",locOf(Def));
    valis Def
  }

  -- quantified variables are always .kVar/.kFun.
  quantNm(.kVar(Nm)) => Nm.
  quantNm(.kFun(Nm,_)) => Nm.

  overloadFunction:(dict,option[locn],string,cons[eqn],cons[constraint],tipe)=>
    canonDef.
  overloadFunction(Dict,Lc,Nm,Eqns,Cx,Tp) => valof{
    if traceResolve! then{
      showMsg("overload function $(Nm) = $(Eqns), Cx=$(Cx), Tp=$(Tp)");
    };

    (Qx,Qt) = deQuant(Tp);
    (Extra,CDict0) = defineCVars(Lc,Cx,[],Dict);
    CDict = declareTypeVars(Qx//(V)=>(quantNm(V),V),CDict0);

    REqns = Eqns//(Eq)=>resolveEqn(Eq,Extra,CDict);
    (_,ITp) = deConstrain(Qt);
    if (AITp,RITp) ?= isFunType(deRef(ITp)) then {
      CTp = reQuant(Qx,.funType((Cx//typeOf)++AITp,RITp));
      if traceResolve! then
	showMsg("overloaded fun $(.funDef(Lc,Nm,REqns,[],CTp))");
      valis .funDef(Lc,Nm,REqns,[],CTp)
    } else{
      reportError("type of $(Nm) not a function type",Lc);
      valis .funDef(Lc,Nm,REqns,[],Tp)
    }
  }

  resolveEqn(Rl,Extra,Dict) => case overload(Rl,Dict) in {
    | .eqn(Lc,A,C,V) => .eqn(Lc,addExtra(A,Extra),C,V)
  }.

  overloadProcedure:(dict,option[locn],string,cons[prle],cons[constraint],tipe)=>
    canonDef.
  overloadProcedure(Dict,Lc,Nm,Rls,Cx,Tp) => valof{
    if traceResolve! then
      showMsg("overload procedure $(Nm) = $(Rls), Cx=$(Cx)");
    (Qx,Qt) = deQuant(Tp);
    (Extra,CDict0) = defineCVars(Lc,Cx,[],Dict);
    CDict = declareTypeVars(Qx//(V)=>(quantNm(V),V),CDict0);

    RRls = Rls//(Eq)=>resolveRule(Eq,Extra,CDict);

    (_,ITp) = deConstrain(Qt);
    if AITp ?= isPrType(deRef(ITp)) then{
      CTp = reQuant(Qx,procType((Cx//typeOf)++AITp));
      if traceResolve! then
	showMsg("overloaded proc $(.prcDef(Lc,Nm,RRls,[],CTp))");
      valis .prcDef(Lc,Nm,RRls,[],CTp)
    } else{
      reportError("type of $(Nm) not a procedure type",Lc);
      valis .prcDef(Lc,Nm,RRls,[],Tp)
    }
  }

  resolveRule(Rl,Extra,Dict) =>
    case overload(Rl,Dict) in {
    | .prle(Lc,A,C,V) => .prle(Lc,addExtra(A,Extra),C,V)
    }.

  overloadVarDef:(dict,option[locn],string,string,canon,cons[constraint],tipe)=>
    canonDef.
  overloadVarDef(Dict,Lc,Nm,FullNm,Val,[],Tp) =>
    .varDef(Lc,Nm,FullNm,overload(Val,Dict),[],Tp).
  overloadVarDef(Dict,Lc,Nm,FullNm,Val,Cx,Tp) => valof{
    if traceResolve! then
      showMsg("overload definition $(Nm) = $(Val), Cx=$(Cx)");

    (Qx,Qt) = deQuant(Tp);
    (Cvrs,CDict0) = defineCVars(Lc,Cx,[],Dict);
    CDict = declareTypeVars(Qx//(V)=>(quantNm(V),V),CDict0);
    RVal = overload(Val,CDict);
    (_,ITp) = deConstrain(Qt);
    CTp = reQuant(Qx,funcType(Cx//typeOf,ITp));

    ODefn = .varDef(Lc,Nm,FullNm,.lambda(Lc,lambdaLbl(Lc),.eqn(Lc,Cvrs,.none,RVal),CTp),[],Tp);

    if traceResolve! then
      showMsg("overloaded definition $(ODefn)");

    valis ODefn
  }

  overloadImplDef:(dict,option[locn],string,string,canon,cons[constraint],tipe) =>
    canonDef.
  overloadImplDef(Dict,Lc,Nm,FullNm,Val,_,Tp) => valof{
    if traceResolve! then{
      showMsg("overload implementation definition $(Nm) = $(Val)\:$(Tp)");
    }

    (Qx,Qt) = deQuant(Tp);
    (Cx,ITp) = deConstrain(Qt);

    (Cvrs,CDict0) = defineCVars(Lc,Cx,[],Dict);
    CDict = declareTypeVars(Qx//(V)=>(quantNm(V),V),CDict0);

    if traceResolve! then
      showMsg("Qx = $(Qx), Cx=$(Cx), NtTp=$(ITp)");

    RVal = overload(Val,CDict);

    if isEmpty(Cvrs) then {
      CTp = reQuant(Qx,ITp);

      OverImp = .implDef(Lc,Nm,FullNm,RVal,[],Tp);

      if traceResolve! then
	showMsg("overloaded implementation $(OverImp)");

      valis OverImp
    } else {
      CTp = reQuant(Qx,funcType(Cx//genContractType,ITp));

      OverImp = .implDef(Lc,Nm,FullNm,.lambda(Lc,lambdaLbl(Lc),.eqn(Lc,Cvrs,.none,RVal),CTp),[],Tp);

      if traceResolve! then
	showMsg("overloaded implementation $(OverImp)");

      valis OverImp
    }
  }

  genContractType(.conTract(Nm,Tps,Dps)) => mkConType(Nm,Tps,Dps).
  genContractType(.implicit(Nm,Tp)) => Tp.
  genContractType(.hasField(Tp,_,FTp)) => funcType([Tp],FTp).
  genContractType(.raIses(_)) => .nomnal("integer").
  genContractType(.constrainedCon(C,P))
      where (Pres,Base) .= deConstrainCon(.constrainedCon(C,P)) =>
    funcType(Pres//genContractType,genContractType(Base)).

  defineCVars:(option[locn],cons[constraint],cons[canon],dict) => (cons[canon],dict).
  defineCVars(_,[],Vrs,D) => (reverse(Vrs),D).
  defineCVars(Lc,[(T where .conTract(CNm,CTps,CDTps).=T),..Tps],Vrs,D) => valof{
    TpNm = implementationName(T);
    Tp=typeOf(T);
    valis defineCVars(Lc,Tps,[.vr(Lc,TpNm,Tp),..Vrs],
      declareVar(TpNm,TpNm,Lc,Tp,.none,
	declareImplementation(Lc,TpNm,TpNm,Tp,D)))
  }
  defineCVars(Lc,[.hasField(Tp,Nm,FTp),..Tps],Vrs,D) => valof{
    Vnm = genId("Nm");
    Vtp = funcType([Tp],FTp);
    valis defineCVars(Lc,Tps,[.vr(Lc,Vnm,Vtp),..Vrs],
      declareVar(Vnm,Vnm,Lc,Vtp,.none,
	declareAccessor(Lc,Tp,Nm,Vnm,.none,Vtp,D)))
  }
  defineCVars(Lc,[.implicit(Nm,Tp),..Tps],Vrs,D) => valof{
    valis defineCVars(Lc,Tps,[.vr(Lc,Nm,Tp),..Vrs],
      declareVar(Nm,Nm,Lc,Tp,.none,D))
  }
  -- The token variable is *named* by the mangled constraint and *typed* by the
  -- exception type, although it holds an integer at run time (genContractType
  -- above, and conArg in ltipe.star, both say integer). Do not "fix" that to
  -- integer: resolveConstraint below cross-checks the found variable's type
  -- against the throw site's error type, and that sameType call is what binds
  -- the error type variable. Aligning it means carrying ETp somewhere else
  -- first.
  defineCVars(Lc,[(T where .raIses(ETp).=T),..Tps],Vrs,D) => valof{
    TkNm = implementationName(T);
    valis defineCVars(Lc,Tps,[.vr(Lc,TkNm,ETp),..Vrs],
      declareVar(TkNm,TkNm,Lc,ETp,.none,D))
  }
  defineCVars(Lc,[(T where .constrainedCon(_,_).=T),..Tps],Vrs,D) => valof{
    (Pres,Base) = deConstrainCon(T);
    TpNm = implementationName(Base);
    VrNm = genId(TpNm);
    ParamTp = typeOf(T);
    DictTp = reConstrainType(Pres,typeOf(Base));
    valis defineCVars(Lc,Tps,[.vr(Lc,VrNm,ParamTp),..Vrs],
      declareVar(VrNm,VrNm,Lc,DictTp,.none,
        declareImplementation(Lc,TpNm,VrNm,DictTp,D)))
  }

  defineFreshCVars:(option[locn],cons[constraint],cons[canon],dict) => (cons[canon],dict).
  defineFreshCVars(_,[],Vrs,D) => (reverse(Vrs),D).
  defineFreshCVars(Lc,[(T where .conTract(_,_,_).=T),..Tps],Vrs,D) => valof{
    TpNm = implementationName(T);
    VrNm = genId(TpNm);
    Tp = typeOf(T);
    valis defineFreshCVars(Lc,Tps,[.vr(Lc,VrNm,Tp),..Vrs],
      declareVar(VrNm,VrNm,Lc,Tp,.none,
        declareImplementation(Lc,TpNm,VrNm,Tp,D)))
  }
  defineFreshCVars(Lc,[.hasField(Tp,Nm,FTp),..Tps],Vrs,D) => valof{
    Vnm = genId(Nm);
    Vtp = funcType([Tp],FTp);
    valis defineFreshCVars(Lc,Tps,[.vr(Lc,Vnm,Vtp),..Vrs],
      declareVar(Vnm,Vnm,Lc,Vtp,.none,
        declareAccessor(Lc,Tp,Nm,Vnm,.none,Vtp,D)))
  }
  defineFreshCVars(Lc,[.implicit(Nm,Tp),..Tps],Vrs,D) => valof{
    VrNm = genId(Nm);
    valis defineFreshCVars(Lc,Tps,[.vr(Lc,VrNm,Tp),..Vrs],
      declareVar(Nm,VrNm,Lc,Tp,.none,D))
  }
  defineFreshCVars(Lc,[(T where .raIses(ETp).=T),..Tps],Vrs,D) => valof{
    TkKey = implementationName(T);
    TkVr = genId(TkKey);
    valis defineFreshCVars(Lc,Tps,[.vr(Lc,TkVr,.nomnal("integer")),..Vrs],
      declareVar(TkKey,TkVr,Lc,ETp,.none,D))
  }
  defineFreshCVars(Lc,[(T where .constrainedCon(_,_).=T),..Tps],Vrs,D) => valof{
    (Pres,Base) = deConstrainCon(T);
    TpNm = implementationName(Base);
    VrNm = genId(TpNm);
    ParamTp = typeOf(T);
    DictTp = reConstrainType(Pres,typeOf(Base));
    valis defineFreshCVars(Lc,Tps,[.vr(Lc,VrNm,ParamTp),..Vrs],
      declareVar(VrNm,VrNm,Lc,DictTp,.none,
        declareImplementation(Lc,TpNm,VrNm,DictTp,D)))
  }

  defineArgVars(Ptns,D) =>
    foldLeft(defineArg,D,ptnTplVars(Ptns,[],[])).

  defineArg(.var(Nm,Tp),D) => declareVar(Nm,Nm,.none,Tp,.none,D).

  overload:all e ~~ resolve[e] |= (e,dict) => e.
  overload(C,D) => resolveAgain(.inactive,C,resolve(C,D,.inactive),D).

  resolveAgain:all e ~~ resolve[e] |= (resolveState,e,(e,resolveState),dict) => e.
  resolveAgain(_,_,(T,.resolved),D) =>
    resolveAgain(.inactive,T,resolve(T,D,.inactive),D).
  resolveAgain(_,_,(T,.inactive),_) => T.
  resolveAgain(.active(_,Msg),_,(T,.active(Lc,Msg)),_) => valof{
    reportError(Msg,Lc);
    valis T
  }
  resolveAgain(_,_,(T,.fatal(Lc,Msg)),_) => valof{
    reportError(Msg,Lc);
    valis T
  }
  resolveAgain(_,O,(_,.active(Lc,Msg)),D) =>
    resolveAgain(.active(Lc,Msg),O,resolve(O,D,.inactive),D).

  implementation resolve[canon] => {
    resolve(T,D,S) => overloadTerm(T,D,S)
  }

  overloadTerm:(canon,dict,resolveState) => (canon,resolveState).
  overloadTerm(.anon(Lc,Tp),_,St) => (.anon(Lc,Tp),St).
  overloadTerm(.unreach(Lc,Tp),_,St) => (.unreach(Lc,Tp),St).
  overloadTerm(.vr(Lc,Nm,Tp),_,St) => (.vr(Lc,Nm,Tp),St).
  overloadTerm(.intr(Lc,Ix),_,St) => (.intr(Lc,Ix),St).
  overloadTerm(.bintr(Lc,Ix),_,St) => (.bintr(Lc,Ix),St).
  overloadTerm(.flt(Lc,Dx),_,St) => (.flt(Lc,Dx),St).
  overloadTerm(.kar(Lc,Cx),_,St) => (.kar(Lc,Cx),St).
  overloadTerm(.strng(Lc,Sx),_,St) => (.strng(Lc,Sx),St).
  overloadTerm(.enm(Lc,FullNm,Tp),_,St) => (.enm(Lc,FullNm,Tp),St).
  overloadTerm(.dot(Lc,Rc,Fld,Tp),Dict,St) => valof{
    (Rc1,St1) = overloadTerm(Rc,Dict,St);
    valis resolveDot(Lc,Rc1,Fld,Tp,Dict,St1);
  }
  overloadTerm(.update(Lc,R,F,V),Dict,St) => valof{
    (OR,St1) = overloadTerm(R,Dict,St);
    (OV,St2) = overloadTerm(V,Dict,St1);
    valis resolveUpdate(Lc,OR,F,OV,Dict,St2);
  }
  overloadTerm(.tdot(Lc,Rc,Fld,Tp),Dict,St) => valof{
    (Rc1,St1) = overloadTerm(Rc,Dict,St);
    valis resolveTDot(Lc,Rc1,Fld,Tp,Dict,St1);
  }
  overloadTerm(.tple(Lc,Els),Dict,St) => valof{
    (REls,St1) = overloadTplEls(Els,Dict,St);
    valis (.tple(Lc,REls),St1)
  }
  overloadTerm(.owpen(Lc,Rc),Dict,St) => valof{
    (Rc1,St1) = overloadTerm(Rc,Dict,St);
    valis (.owpen(Lc,Rc1),St1);
  }
  overloadTerm(.mtd(Lc,Nm,Tp),Dict,St) =>
    (.mtd(Lc,Nm,Tp),.active(Lc,"cannot resolve unconstrained method #(Nm)\:$(Tp)")).
  -- A bare raise-token placeholder resolves to the token itself, not to an
  -- application of it.
  overloadTerm(.over(Lc,.anon(_,_),(C where .raIses(_).=C)),Dict,St) =>
    resolveConstraint(Lc,C,Dict,St).
  overloadTerm(.over(Lc,T,Cx),Dict,St) => valof{
    (DArg,St1) = resolveConstraint(Lc,Cx,Dict,St);
    (OverOp,NArgs,St2) = resolveRef(T,DArg,[],Dict,St1);
    valis overloadTerm(overApply(Lc,OverOp,NArgs,typeOf(T)),Dict,markResolved(St2))
  }
  overloadTerm(.apply(lc,.over(OLc,T,Cx),Args,Tp),Dict,St) => valof{
    if traceResolve! then
      showMsg("$(lc)\: overload call $(.apply(lc,.over(OLc,T,Cx),Args,Tp))");

    (DArg,St1) = resolveConstraint(OLc,Cx,Dict,St);
    (RArgs,St2) = overloadTplEls(Args,Dict,St1);
    (OverOp,NArgs,St3) = resolveRef(T,DArg,RArgs,Dict,St2);

    if traceResolve! then
      showMsg("overloaded $(.over(OLc,T,Cx)) is $(OverOp)");

    valis overloadTerm(.apply(lc,OverOp,NArgs,Tp),Dict,markResolved(St3))
  }
  overloadTerm(.apply(lc,Op,Args,Tp),Dict,St) => valof{
    (ROp,St1) = overloadTerm(Op,Dict,St);
    (RArgs,St2) = overloadTplEls(Args,Dict,St1);
    valis (.apply(lc,ROp,RArgs,Tp),St2)
  }
  overloadTerm(.escapeCall(Lc,Nm,Args,Tp,Tk),Dict,St) => valof{
    (KK,St0) = overloadTerm(Tk,Dict,St);
    (RArgs,St1) = overloadTplEls(Args,Dict,St0);
    valis (.escapeCall(Lc,Nm,RArgs,Tp,KK),St1)
  }
  overloadTerm(.match(Lc,Ptn,Src),Dict,St) => valof{
    (RPtn,St1) = overloadTerm(Ptn,Dict,St);
    (RSrc,St2) = overloadTerm(Src,Dict,St1);
    valis (.match(Lc,RPtn,RSrc),St2)
  }
  overloadTerm(.conj(Lc,Lhs,Rhs),Dict,St) => valof{
    (RLhs,St1) = overloadTerm(Lhs,Dict,St);
    (RRhs,St2) = overloadTerm(Rhs,Dict,St1);
    valis (.conj(Lc,RLhs,RRhs),St2)
  }
  overloadTerm(.disj(Lc,Lhs,Rhs),Dict,St) => valof{
    (RLhs,St1) = overloadTerm(Lhs,Dict,St);
    (RRhs,St2) = overloadTerm(Rhs,Dict,St1);
    valis (.disj(Lc,RLhs,RRhs),St2)
  }
  overloadTerm(.neg(Lc,Rhs),Dict,St) => valof{
    (RRhs,St1) = overloadTerm(Rhs,Dict,St);
    valis (.neg(Lc,RRhs),St1)
  }
  overloadTerm(.cond(Lc,Tst,Lhs,Rhs),Dict,St) => valof{
    (RTst,St1) = overloadTerm(Tst,Dict,St);
    (RLhs,St2) = overloadTerm(Lhs,Dict,St1);
    (RRhs,St3) = overloadTerm(Rhs,Dict,St2);
    valis (.cond(Lc,RTst,RLhs,RRhs),St3)
  }
  overloadTerm(.thunk(Lc,Rhs,Tp),Dict,St) => valof{
    (RRhs,St1) = overloadTerm(Rhs,Dict,St);
    valis (.thunk(Lc,RRhs,Tp),St1)
  }
  overloadTerm(.thRef(Lc,Rhs,Tp),Dict,St) => valof{
    (RRhs,St1) = overloadTerm(Rhs,Dict,St);
    valis (.thRef(Lc,RRhs,Tp),St1)
  }
  overloadTerm(.svGet(Lc,Rhs,Tp),Dict,St) => valof{
    (RRhs,St1) = overloadTerm(Rhs,Dict,St);
    valis (.svGet(Lc,RRhs,Tp),St1)
  }
  overloadTerm(.svSet(Lc,Th,Vl),Dict,St) => valof{
    (TT,St1) = overloadTerm(Th,Dict,St);
    (VV,St2) = overloadTerm(Vl,Dict,St1);
    valis (.svSet(Lc,TT,VV),St2)
  }
  overloadTerm(.newSav(Lc,Tp),Dict,St) => (.newSav(Lc,Tp),St).
  overloadTerm(.cell(Lc,Rhs,Tp),Dict,St) => valof{
    (RRhs,St1) = overloadTerm(Rhs,Dict,St);
    valis (.cell(Lc,RRhs,Tp),St1)
  }
  overloadTerm(.get(Lc,Rhs,Tp),Dict,St) => valof{
    (RRhs,St1) = overloadTerm(Rhs,Dict,St);
    valis (.get(Lc,RRhs,Tp),St1)
  }
  overloadTerm(.lambda(Lc,Nm,Rl,Tp),Dict,St) => valof{
    if traceResolve! then
      showMsg("overload lambda $(.lambda(Lc,Nm,Rl,Tp))\:$(Tp) @ $(Lc)");

    if isConstrainedType(Tp) then{
      (Cx,UTp) = deConstrain(Tp);
      if traceResolve! then
	showMsg("constrained lambda, Cx= $(Cx)");

      (Extra,CDict) = defineCVars(Lc,Cx,[],Dict);

      Eqn = resolveEqn(Rl,Extra,CDict);
      (Qx,Qt) = deQuant(Tp);
      (_,ITp) = deConstrain(Qt);
      if .funType(AITp,RITp).=deRef(ITp) then {
	CTp = reQuant(Qx,.funType((Cx//typeOf)++AITp,RITp));
	if traceResolve! then
	  showMsg("overloaded constrained lambda $(.lambda(Lc,Nm,Eqn,CTp))");
	valis (.lambda(Lc,Nm,Eqn,CTp),St)
      } else{
	reportError("type of $(Nm) not a function type",Lc);
	valis (.lambda(Lc,Nm,Eqn,Tp),St)
      }
    } else{
      (RRl,St1) = overloadEqn([],Rl,Dict,St);

      if traceResolve! then
	showMsg("overloaded lambda $(.lambda(Lc,Nm,RRl,Tp))\:$(Tp)");

      valis (.lambda(Lc,Nm,RRl,Tp),St1)
    }
  }
  overloadTerm(.prc(Lc,Nm,Rl,Tp),Dict,St) => valof{
    if traceResolve! then
      showMsg("overload proc $(.prc(Lc,Nm,Rl,Tp))\:$(Tp) @ $(Lc)");

    if isConstrainedType(Tp) then{
      (Cx,UTp) = deConstrain(Tp);
      if traceResolve! then
	showMsg("constrained lambda, Cx= $(Cx)");

      (Extra,CDict) = defineCVars(Lc,Cx,[],Dict);

      RRle = resolveRule(Rl,Extra,CDict);
      (Qx,Qt) = deQuant(Tp);
      (_,ITp) = deConstrain(Qt);
      -- isPrType/procType, as overloadProcedure above already uses: a procedure
      -- has a prcType, not a funType. This clause was copied from the lambda
      -- one and kept its funType test, so a constrained procedure lambda
      -- (`raises E |= (..){}`) reported "not a function type" and lost its
      -- token parameter.
      if AITp ?= isPrType(deRef(ITp)) then {
	CTp = reQuant(Qx,procType((Cx//typeOf)++AITp));
	if traceResolve! then
	  showMsg("overloaded constrained rule $(.prc(Lc,Nm,RRle,CTp))");
	valis (.prc(Lc,Nm,RRle,CTp),St)
      } else{
	reportError("type of $(Nm) not a procedure type",Lc);
	valis (.prc(Lc,Nm,RRle,Tp),St)
      }
    } else{
      (RRl,St1) = overloadRule([],Rl,Dict,St);

      if traceResolve! then
	showMsg("overloaded rule $(.prc(Lc,Nm,RRl,Tp))\:$(Tp)");

      valis (.prc(Lc,Nm,RRl,Tp),St1)
    }
  }
  overloadTerm(.letExp(Lc,Gp,Decls,Rhs),Dict,St) => valof{
    TDict = declareDecls(Decls,Dict);
    (RDfs,_) = overloadGroup(Gp,TDict);
--    RQDfs = RDfs//(D)=>requantifyDef(quantifiedTypeVars(TDict),D);
    (RRhs,St1) = overloadTerm(Rhs,TDict,St);
    valis (.letExp(Lc,RDfs,Decls,RRhs),St1)
  }
  overloadTerm(.letRec(Lc,Gp,Decs,Rhs),Dict,St) => valof{
    LDict = declareDecls(Decs,Dict);
    (RDfs,RDct) = overloadGroup(Gp,LDict);
--    RQDfs = RDfs//(D)=>requantifyDef(quantifiedTypeVars(LDict),D);
    (RRhs,St2) = overloadTerm(Rhs,RDct,St);
    valis (.letRec(Lc,RDfs,Decs,RRhs),St2)
  }
  overloadTerm(.csexp(Lc,Gov,Cases,Tp),Dict,St) => valof{
    (RGov,St1) = overloadTerm(Gov,Dict,St);
    (RCases,St2) = overloadEqns([],Cases,Dict,St1);
    valis (.csexp(Lc,RGov,RCases,Tp),St2)
  }
  overloadTerm(.trycatch(Lc,B,.anon(TLc,ETp),H,Tp),Dict,St) => valof{
    TkKey = implementationName(.raIses(ETp));
    TkVr = genId(TkKey);
    BDict = declareVar(TkKey,TkVr,TLc,ETp,.none,Dict);
    (BB,St0) = overloadTerm(B,BDict,St);
    (HH,St1) = overloadEqns([],H,Dict,St0);
    valis (.trycatch(Lc,BB,.vr(TLc,TkVr,ETp),HH,Tp),St1)
  }
  overloadTerm(.trycatch(Lc,B,(K where .vr(TLc,TkVr,ETp).=K),H,Tp),Dict,St) => valof{
    TkKey = implementationName(.raIses(ETp));
    BDict = declareVar(TkKey,TkVr,TLc,ETp,.none,Dict);
    (BB,St0) = overloadTerm(B,BDict,St);
    (HH,St1) = overloadEqns([],H,Dict,St0);
    valis (.trycatch(Lc,BB,K,HH,Tp),St1)
  }
  overloadTerm(.thrw(Lc,Tk,E,Tp),Dict,St) => valof{
    (KK,St0) = overloadTerm(Tk,Dict,St);
    (EE,St1) = overloadTerm(E,Dict,St0);
    valis (.thrw(Lc,KK,EE,Tp),St1)
  }
  overloadTerm(.susp(Lc,T,M,Tp),Dict,St) => valof{
    (TT,St1) = overloadTerm(T,Dict,St);
    (MM,St2) = overloadTerm(M,Dict,St1);
    valis (.susp(Lc,TT,MM,Tp),St2)
  }
  overloadTerm(.retyre(Lc,T,M,Tp),Dict,St) => valof{
    (TT,St1) = overloadTerm(T,Dict,St);
    (MM,St2) = overloadTerm(M,Dict,St1);
    valis (.retyre(Lc,TT,MM,Tp),St2)
  }
  overloadTerm(.resum(Lc,T,M,Tp),Dict,St) => valof{
    (TT,St1) = overloadTerm(T,Dict,St);
    (MM,St2) = overloadTerm(M,Dict,St1);
    valis (.resum(Lc,TT,MM,Tp),St2)
  }
  overloadTerm(.resumThrw(Lc,F,Tk,E,Tp),Dict,St) => valof{
    (FF,St1) = overloadTerm(F,Dict,St);
    (KK,St2) = overloadTerm(Tk,Dict,St1);
    (EE,St3) = overloadTerm(E,Dict,St2);
    valis (.resumThrw(Lc,FF,KK,EE,Tp),St3)
  }
  overloadTerm(.vlof(Lc,Act,Tp),Dict,St) => valof{
    (Ac,St1) = overloadAction(Act,Dict,St);
    valis (.vlof(Lc,Ac,Tp),St1)
  }
  overloadTerm(T,_,St) => valof{
    Lc = locOf(T);
    reportError("cannot resolve term $(T)",Lc);
    valis (T,.active(Lc,"cannot resolve term $(T)"))
  }

  resolveRef(.mtd(Lc,Nm,Tp),DT,Args,Dict,St) => valof{
    (OverOp,St1) = resolveDot(Lc,DT,Nm,Tp,Dict,St);
    valis (OverOp,Args,St1)
  }
  resolveRef(C,DArg,Args,_,St) default => (C,[DArg,..Args],St).

  overApply(_,OverOp,[],_) => OverOp.
  overApply(Lc,OverOp,Args,Tp) where ~ _ ?= isFunType(Tp) =>
    .apply(Lc,OverOp,Args,Tp).
  overApply(Lc,OverOp,Args,Tp) =>
    curryOver(Lc,OverOp,Args,Tp).

  curryOver(Lc,OverOp,Args,Tp) where ArgTps ?= funTypeArg(Tp) => valof{
    Vrs = { .vr(Lc,genSym("A"),ArgTp) | ArgTp in ArgTps};
    NArgs = Args++Vrs;
    valis .lambda(Lc,lambdaLbl(Lc),
      .eqn(Lc,Vrs,.none,.apply(Lc,OverOp,NArgs,Tp)),
      funcType(ArgTps,Tp))
  }

  implementation resolve[canonAction] => {
    resolve(T,D,S) => overloadAction(T,D,S)
  }

  overloadAction(.doNop(Lc),_,St) => (.doNop(Lc),St).
  overloadAction(.doSeq(Lc,L,R),Dict,St) => valof{
    (LL,St1) = overloadAction(L,Dict,St);
    (RR,St2) = overloadAction(R,Dict,St1);
    valis (.doSeq(Lc,LL,RR),St2)
  }
  overloadAction(.doLbld(Lc,Lb,A),Dict,St) => valof{
    (AA,St1) = overloadAction(A,Dict,St);
    valis (.doLbld(Lc,Lb,AA),St1)
  }
  overloadAction(.doBrk(Lc,Lb),Dict,St) => (.doBrk(Lc,Lb),St).
  overloadAction(.doValis(Lc,E),Dict,St) => valof{
    (EE,St1) = overloadTerm(E,Dict,St);
    valis (.doValis(Lc,EE),St1)
  }
  overloadAction(.doThrow(Lc,Tk,E),Dict,St) => valof{
    (KK,St0) = overloadTerm(Tk,Dict,St);
    (EE,St1) = overloadTerm(E,Dict,St0);
    valis (.doThrow(Lc,KK,EE),St1)
  }
  overloadAction(.doDefn(Lc,P,V),Dict,St) => valof{
    (PP,St1) = overloadTerm(P,Dict,St);
    (VV,St2) = overloadTerm(V,Dict,St1);
    valis (.doDefn(Lc,PP,VV),St2)
  }
  overloadAction(.doMatch(Lc,P,V),Dict,St) => valof{
    (PP,St1) = overloadTerm(P,Dict,St);
    (VV,St2) = overloadTerm(V,Dict,St1);
    valis (.doMatch(Lc,PP,VV),St2)
  }
  overloadAction(.doAssign(Lc,P,V),Dict,St) => valof{
    (PP,St1) = overloadTerm(P,Dict,St);
    (VV,St2) = overloadTerm(V,Dict,St1);
    valis (.doAssign(Lc,PP,VV),St2)
  }
  overloadAction(.doTry(Lc,A,.anon(TLc,ETp),H),Dict,St) => valof{
    TkKey = implementationName(.raIses(ETp));
    TkVr = genId(TkKey);
    BDict = declareVar(TkKey,TkVr,TLc,ETp,.none,Dict);
    (AA,St0) = overloadAction(A,BDict,St);
    (HH,St1) = overloadRules([],H,Dict,St0);
    valis (.doTry(Lc,AA,.vr(TLc,TkVr,ETp),HH),St1)
  }
  overloadAction(.doTry(Lc,A,(K where .vr(TLc,TkVr,ETp).=K),H),Dict,St) => valof{
    TkKey = implementationName(.raIses(ETp));
    BDict = declareVar(TkKey,TkVr,TLc,ETp,.none,Dict);
    (AA,St0) = overloadAction(A,BDict,St);
    (HH,St1) = overloadRules([],H,Dict,St0);
    valis (.doTry(Lc,AA,K,HH),St1)
  }
  overloadAction(.doIfThen(Lc,T,Th,El),Dict,St) => valof{
    (TT,St1) = overloadTerm(T,Dict,St);
    (TTh,St2) = overloadAction(Th,Dict,St1);
    (EEl,St3) = overloadAction(El,Dict,St2);
    valis (.doIfThen(Lc,TT,TTh,EEl),St3)
  }
  overloadAction(.doWhile(Lc,T,A),Dict,St) => valof{
    (TT,St1) = overloadTerm(T,Dict,St);
    (AA,St2) = overloadAction(A,Dict,St1);
    valis (.doWhile(Lc,TT,AA),St2)
  }
  overloadAction(.doLet(Lc,Gp,Decls,B),Dict,St) => valof{
    TDict = declareDecls(Decls,Dict);
    (RDfs,_) = overloadGroup(Gp,TDict);
    (BB,St1) = overloadAction(B,TDict,St);
    valis (.doLet(Lc,RDfs,Decls,BB),St1)
  }
  overloadAction(.doLetRec(Lc,Gp,Decs,B),Dict,St) => valof{
    (RDfs,RDct) = overloadGroup(Gp,declareDecls(Decs,Dict));
    (BB,St2) = overloadAction(B,RDct,St);
    valis (.doLetRec(Lc,RDfs,Decs,BB),St2)
  }
  overloadAction(.doCase(Lc,A,H),Dict,St) => valof{
    (AA,St1) = overloadTerm(A,Dict,St);
    (HH,St2) = overloadRules([],H,Dict,St1);
    valis (.doCase(Lc,AA,HH),St2)
  }
  overloadAction(.doExp(Lc,E),Dict,St) => valof{
    (EE,St1) = overloadTerm(E,Dict,St);

    valis (.doExp(Lc,EE),St1)
  }

  implementation resolve[eqn] => {
    resolve(T,D,S) => overloadEqn([],T,D,S)
  }

  overloadEqns:(cons[canon],cons[eqn],dict,resolveState)=> (cons[eqn],resolveState).
  overloadEqns(_,[],Dict,St) => ([],St).
  overloadEqns(Extra,[Rl,..Rls],Dict,St) => valof{
    (ORl,OSt) = overloadEqn(Extra,Rl,Dict,St);
    (ORls,Stx) = overloadEqns(Extra,Rls,Dict,OSt);
    valis ([ORl,..ORls],Stx)
  }

  overloadEqn:(cons[canon],eqn,dict,resolveState) => (eqn,resolveState).
  overloadEqn(Extra,.eqn(Lc,Ptns,.none,Exp),Dict,St) => valof{
    RDict = defineArgVars(Ptns,Dict);
    (RPtns,St1) = overloadTplEls(Ptns,RDict,St);
    (RExp,St2) = overloadTerm(Exp,RDict,St1);
    valis (.eqn(Lc,addExtra(RPtns,Extra),.none,RExp),St2)
  }
  overloadEqn(Extra,.eqn(Lc,Ptns,.some(C),Exp),Dict,St) => valof{
    RDict = defineArgVars(Ptns,Dict);
    (RPtns,St1) = overloadTplEls(Ptns,RDict,St);
    (RExp,St2) = overloadTerm(Exp,RDict,St1);
    (RC,St3) = resolve(C,RDict,St2);
    valis (.eqn(Lc,addExtra(RPtns,Extra),.some(RC),RExp),St3)
  }

  implementation resolve[prle] => {
    resolve(T,D,S) => overloadRule([],T,D,S)
  }

  overloadRules:(cons[canon],cons[prle],dict,resolveState) => (cons[prle],resolveState).
  overloadRules(_,[],Dict,St) => ([],St).
  overloadRules(Extra,[Rl,..Rls],Dict,St) => valof{
    (ORl,OSt) = overloadRule(Extra,Rl,Dict,St);
    (ORls,Stx) = overloadRules(Extra,Rls,Dict,OSt);
    valis ([ORl,..ORls],Stx)
  }

  overloadRule:(cons[canon],prle,dict,resolveState) => (prle,resolveState).
  overloadRule(Extra,.prle(Lc,Ptns,.none,Act),Dict,St) => valof{
    RDict = defineArgVars(Ptns,Dict);
    (RPtns,St1) = overloadTplEls(Ptns,RDict,St);
    (RAct,St2) = overloadAction(Act,RDict,St1);
    valis (.prle(Lc,addExtra(RPtns,Extra),.none,RAct),St2)
  }
  overloadRule(Extra,.prle(Lc,Ptns,.some(C),Act),Dict,St) => valof{
    RDict = defineArgVars(Ptns,Dict);
    (RPtns,St1) = overloadTplEls(Ptns,RDict,St);
    (RAct,St2) = overloadAction(Act,RDict,St1);
    (RC,St3) = resolve(C,RDict,St2);
    valis (.prle(Lc,addExtra(RPtns,Extra),.some(RC),RAct),St3)
  }

  addExtra(Els,Extra) => Extra++Els.

  overloadTerms:all e ~~ resolve[e] |= (cons[e],cons[e],dict,resolveState) => (cons[e],resolveState).
  overloadTerms([],Els,Dict,St) => (reverse(Els),St).
  overloadTerms([T,..Ts],Els,Dict,St) => valof{
    (RT,St1) = resolve(T,Dict,St);
    valis overloadTerms(Ts,[RT,..Els],Dict,St1)
  }

  overloadTplEls:all e ~~ resolve[e] |= (cons[e],dict,resolveState) => (cons[e],resolveState).
  overloadTplEls(Els,Dict,St) => overloadTerms(Els,[],Dict,St).

  resolveConstraint:(option[locn],constraint,dict,resolveState) => (canon,resolveState).
  resolveConstraint(Lc,.implicit(Id,Tp),Dict,St) => valof{
    if traceResolve! then
      showMsg("resolve implicit $(Id)\:$(Tp) @ $(Lc)");

    if Var ?= findVar(Lc,Id,.true,Dict) then{
      if sameType(snd(freshen(Tp,Dict)),typeOf(Var),Dict) then {
	valis (Var,markResolved(St))
      } else{
	valis (.anon(Lc,Tp),
	  .fatal(Lc,"implicit $(Id)\:$(typeOf(Var)) not consistent with expected type: $(Tp)"))
      }
    }
    else{
      valis (.anon(Lc,Tp),.active(Lc,"cannot find an definition for implicit var #(Id)\:$(Tp)"))
    }
  }
  resolveConstraint(Lc,.hasField(RcTp,Fld,FldTp),Dict,St) => valof{
    if (AccessOp,St1) ?= resolveAccess(Lc,RcTp,Fld,FldTp,Dict,St) then{
      valis (AccessOp,St1)
    } else{
      valis (.anon(Lc,FldTp),.active(Lc,"cannot find accessor for $(RcTp).#(Fld)"))
    }
  }
  resolveConstraint(Lc,(C where .raIses(ETp).=C),Dict,St) => valof{
    if traceResolve! then
      showMsg("resolve raises $(ETp) @ $(Lc)");

    TkNm = implementationName(C);
    if Tk ?= findVar(Lc,TkNm,.true,Dict) then{
      if sameType(typeOf(Tk),ETp,Dict) then{
        Tok = (.vr(VLc,VrNm,_) .= Tk ?? .vr(VLc,VrNm,.nomnal("integer")) || Tk);
	valis (Tok,markResolved(St))
      } else{
	valis (.anon(Lc,ETp),
	  .fatal(Lc,"raises $(typeOf(Tk)) not consistent with $(ETp)"))
      }
    } else{
      valis (.anon(Lc,ETp),.active(Lc,"raises #(TkNm)\:$(ETp) not defined"))
    }
  }
  resolveConstraint(Lc,(Con where .constrainedCon(_,_).=Con),Dict,St) => valof{
    if traceResolve! then
      showMsg("resolve constrained constraint $(Con) @ $(Lc)");

    (Pres,BaseCon) = deConstrainCon(Con);
    (PreVars,SubDict) = defineFreshCVars(Lc,Pres,[],pushScope(Dict));
    (Body,St1) = resolveConstraint(Lc,BaseCon,SubDict,.inactive);
    LamTp = typeOf(Con);
    valis case St1 in {
      | .active(_,_) => (.anon(Lc,LamTp),St1)
      | .fatal(_,_) => (.anon(Lc,LamTp),St1)
      | _ default =>
        (.lambda(Lc,lambdaLbl(Lc),.eqn(Lc,PreVars,.none,Body),LamTp),markResolved(St))
    }
  }
  resolveConstraint(Lc,Con,Dict,St) => valof{
    if traceResolve! then
      showMsg("resolve contract $(Con) @ $(Lc)");

    ImpNm = implementationName(Con);
    Tp = typeOf(Con);
    if Impl?=findImplementation(Dict,ImpNm) then {
      if sameType(typeOf(Impl),Tp,Dict) then {
	if traceResolve! then
	  showMsg("found implementation $(Impl)\:$(Tp) @ $(Lc)");

	valis overloadTerm(Impl,Dict,markResolved(St))
      } else{
	valis (.anon(Lc,Tp),.fatal(Lc,"implementation $(typeOf(Impl)) not consistent with $(Con)"))
      }
    } else{
      valis (.anon(Lc,Tp),.active(Lc,"cannot find an implementation for $(Tp)"))
    }
  }

  resolveAccess:(option[locn],tipe,string,tipe,dict,resolveState) => option[(canon,resolveState)].
  resolveAccess(Lc,RcTp,Fld,Tp,Dict,St) => valof{
    if AccFn ?= findAccess(Lc,RcTp,Fld,Dict) then{
      Ft = newTypeVar("F");
      if sameType(typeOf(AccFn),funcType([RcTp],Ft),Dict) then{
	if sameType(Tp,snd(freshen(Ft,Dict)),Dict) then{
	  valis .some((AccFn,markResolved(St)))
	} else{
	  valis .none
	}
      } else {
	valis .none
      }
    } else{
      valis .none
    }
  }

  resolveDot:(option[locn],canon,string,tipe,dict,resolveState) => (canon,resolveState).
  resolveDot(Lc,Rc,Fld,Tp,Dict,St) => valof{
    if traceResolve! then
      showMsg("resolve $(Rc).#(Fld)\:$(Tp) @ $(Lc)");
    RcTp = typeOf(Rc);
    if AccFn ?= findAccess(Lc,RcTp,Fld,Dict) then{
      Ft = newTypeVar("F");
      if sameType(typeOf(AccFn),funcType([RcTp],Ft),Dict) then{
	FrFt = snd(freshen(Ft,Dict));
	(Cx,FldT) = deConstrain(FrFt);

	if sameType(Tp,FldT,Dict) then{
	if traceResolve! then
	    showMsg("check field type $(Ft)=$(FldT) against $(Tp)");

	  if Ix ?= fieldOffset(Lc,RcTp,Fld,Dict) then{
	    if traceResolve! then
	      showMsg("field $(Tp).#(Fld) access at $(Ix)");
	    valis (manageConstraints(FrFt,Lc,(TT)=>.tdot(Lc,Rc,Ix,Tp)),markResolved(St))
	  } else{
	    valis (manageConstraints(FrFt,Lc,(TT)=>.apply(Lc,AccFn,[Rc],FldT)),markResolved(St))
	  }
	} else {
	  valis (.dot(Lc,Rc,Fld,Tp),
	    .fatal(Lc,"field $(Rc).$(Fld)\:$(Ft) not consistent with required type $(Tp)")).
	}
      } else {
	valis (.dot(Lc,Rc,Fld,Tp),
	  .fatal(Lc,"accessor for field $(Rc).$(Fld)\:$(typeOf(AccFn)) for $(RcTp) not consistent with required type $(Tp)"))
      }
    } else{
      if traceResolve! then
	showMsg("cannot find accessor for $(Rc)\:$(typeOf(Rc)).#(Fld) in $(Dict)");
      valis (.dot(Lc,Rc,Fld,Tp),.active(Lc,"cannot find accessor for field $(Fld) for $(RcTp)"))
    }
  }

  resolveUpdate:(option[locn],canon,string,canon,dict,resolveState) => (canon,resolveState).
  resolveUpdate(Lc,Rc,Fld,Vl,Dict,St) => valof{
    RcTp = typeOf(Rc);
    if AccFn ?= findUpdate(Lc,RcTp,Fld,Dict) then{
      Ft = newTypeVar("F");
      if sameType(typeOf(AccFn),funcType([RcTp,Ft],RcTp),Dict) then{
	if sameType(typeOf(Vl),snd(freshen(Ft,Dict)),Dict) then{
	  valis overloadTerm(.apply(Lc,AccFn,[Rc,Vl],RcTp),Dict,markResolved(St))
	} else{
	  valis (.update(Lc,Rc,Fld,Vl),
	    .fatal(Lc,"field $(Fld)\:$(Ft) not consistent with required type $(typeOf(Vl))"))
	}
      }
      else {
	valis (.update(Lc,Rc,Fld,Vl),
	  .fatal(Lc,"updater for field $(Fld) for $(RcTp) not consistent with required type $(typeOf(Vl))"))
      }
    } else {
      valis (.update(Lc,Rc,Fld,Vl),
	.active(Lc,"cannot find updater for field $(Fld) for $(RcTp) not consistent with required type $(typeOf(Vl))"))
    }
  }

  resolveTDot:(option[locn],canon,integer,tipe,dict,resolveState) => (canon,resolveState).
  resolveTDot(Lc,Rc,Ix,Tp,Dict,St) => valof{
    if .tupleType(Els) .= deRef(typeOf(Rc)) then{
      if ElTp ?= Els[Ix] then{
	if sameType(ElTp,Tp,Dict) then{
	  valis (.tdot(Lc,Rc,Ix,Tp),St)
	} else{
	  valis (.tdot(Lc,Rc,Ix,Tp),
	    .fatal(Lc,"type of $(Rc).$(Ix)\:$(ElTp) not consistent with required type $(Tp)"))
	}
      }
      else
      valis (.tdot(Lc,Rc,Ix,Tp),
	.fatal(Lc,"Index $(Ix) not in range of $(typeOf(Rc))"))
    } else if .faceType(Els,_) .= deRef(typeOf(Rc)) then{
      if (_,ElTp) ?= Els[Ix] then{
	if sameType(ElTp,Tp,Dict) then{
	  valis (.tdot(Lc,Rc,Ix,Tp),St)
	} else{
	  valis (.tdot(Lc,Rc,Ix,Tp),
	    .fatal(Lc,"type of $(Rc).$(Ix)\:$(ElTp) not consistent with required type $(Tp)"))
	}
      }
      else
      valis (.tdot(Lc,Rc,Ix,Tp),
	.fatal(Lc,"Index $(Ix) not in range of $(typeOf(Rc))"))
    }
    else{
      valis (.tdot(Lc,Rc,Ix,Tp), St)
	-- .active(Lc,"type of $(Rc)\:$(typeOf(Rc)) not known to be a tuple type of length > $(Ix)"))
    }
  }

  resolveState ::=
    .inactive |
    .resolved |
    .active(option[locn],string) |
    .fatal(option[locn],string).

  markResolved(.inactive) => .resolved.
  markResolved(St) => St.

  implementation display[resolveState] => {
    disp(.inactive) => "inactive".
    disp(.resolved) => "resolved".
    disp(.active(Lc,Msg)) => "active $(Lc)\:#(Msg)".
    disp(.fatal(Lc,Msg)) => "error $(Lc)\:#(Msg)".
  }

  public splitupProgramType(Lc,Env,PTp,ATp) => valof{
    RTp = newTypeVar("_R");

    if sameType(.funType(ATp,RTp),PTp,Env) then
      valis (ATp,RTp)
    else{
      reportError("expecting a function type, not $(PTp)",Lc);
      valis (ATp,RTp)
    }
  }
}
