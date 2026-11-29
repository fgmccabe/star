star.compiler.gencode{
  import star.
  import star.multi.
  import star.pkg.
  import star.sort.

  import star.compiler.term.
  import star.compiler.encode.
  import star.compiler.errors.
  import star.compiler.escapes.
  import star.compiler.intrinsics.
  import star.compiler.meta.
  import star.compiler.misc.
  import star.compiler.opts.
  import star.compiler.peephole.
  import star.compiler.ltipe.
  import star.compiler.ssa.
  import star.compiler.types.

  import star.compiler.location.
  import star.compiler.data.

  public compProg:(pkg,cons[cDefn],cons[decl])=>cons[codeSegment].
  compProg(Pkg,Defs,Decls) => valof{
    Vars = foldLeft(declGlobal,[],Decls);
    Tps = foldLeft(declType,foldLeft(declType,[],Decls),stdTypes);

    valis compDefs(Defs,Vars,Tps)
  }

  declGlobal(.varDec(_,_,Nm,Tp), Vrs) => Vrs[Nm->(Tp::ltipe,.glbVar(Nm,Tp::ltipe))].
  declGlobal(_,Vrs) => Vrs.

  declType:(decl,map[string,indexMap])=>map[string,indexMap].
  declType(.tpeDec(_,Nm,Tp,_,Map),Tps) => Tps[tpName(Tp)->Map].
  declType(_,Tps) => Tps.

  compDefs:(cons[cDefn],map[string,(ltipe,srcLoc)],map[string,indexMap])=> cons[codeSegment].
  compDefs(Dfs,Glbs,Tps) => (Dfs//(D)=>genDef(D,Glbs,Tps)).

  genDef:(cDefn,map[string,(ltipe,srcLoc)],map[string,indexMap]) => codeSegment.
  genDef(.fnDef(Lc,Nm,Tp,Args,Val),Glbs,Tps) => genFun(Lc,Nm,Tp,Args,Val,Glbs,Tps).
  genDef(.prDef(Lc,Nm,Tp,Args,Val),Glbs,Tps) => genPrc(Lc,Nm,Tp,Args,Val,Glbs,Tps).
  genDef(.glDef(Lc,Nm,Tp,Val),Glbs,Tps) => genGlb(Lc,Nm,Tp,Val,Glbs,Tps).
  genDef(.tpDef(Lc,Tp,TpRl,Index),_,_) => .tipe(Tp,TpRl,Index).
  genDef(.lblDef(_Lc,Lbl,Tp,Ix),_,_) => .struct(Lbl,Tp,Ix).

  identifier ~> string.

  genFun:(option[locn],identifier,ltipe,cons[cV],cExp,map[identifier,(ltipe,srcLoc)],map[identifier,indexMap]) => codeSegment.
  genFun(Lc,FnNm,Tp,Args,Val,Glbs,Tps) => valof{
    Ctx = emptyCtx(Glbs,Tps);

    if traceCodegen! then
      showMsg("Compile $(.fnDef(Lc,FnNm,Tp,Args,Val))\n");

    AbrtCde = compAbort(Lc,"function: $(FnNm) aborted",Ctx);
    AbrtLbl = defineLbl(Ctx,"Abrt");
    Brks = noBrks(AbrtLbl);

    Ct1 = declareArgs(Args,Ctx);
    (EC,EV) = bindExpToVar(Val,Lc,Brks,.noMore,Ct1);

    C0 = genDbg(Lc,[.iEntry(Args//((.cV(ArgNm,_))=>ArgNm),varNms(Ctx))])++
    [.iLbl(AbrtLbl,.iBlock([],
	  EC++genDbg(Lc,[.iRet(EV)]))),..AbrtCde];

    Code = .func(.tLbl(FnNm,[|Tp|]),.hardDefinition,Tp,varInfo(Ct1),C0);

    if traceCodegen! then{
      showMsg("non-peep code is $(Code)");
    };

    Peeped = peepOptimize(Code);

    if traceCodegen! then
      showMsg("peeped code is $(Peeped)");

--    validateCode(Peeped);

    valis Peeped;
  }


  genPrc:(option[locn],identifier,ltipe,cons[cV],aAction,map[identifier,(ltipe,srcLoc)],map[identifier,indexMap]) => codeSegment.
  genPrc(Lc,PrNm,Tp,Args,Act,Glbs,Tps) => valof{
    Ctx = emptyCtx(Glbs,Tps);

    if traceCodegen! then
      showMsg("Compile $(.prDef(Lc,PrNm,Tp,Args,Act))\n");

    AbrtCde = compAbort(Lc,"procedure: $(PrNm) aborted",Ctx);
    AbrtLbl = defineLbl(Ctx,"Abrt");

    Brks = noBrks(AbrtLbl);

    Ct1 = declareArgs(Args,Ctx);
    EC = compAction(Act,Lc,Brks,.noMore,Ct1);

    C0 = genDbg(Lc,[.iEntry(Args//((.cV(Nm,_))=>Nm),varNms(Ctx))])++
    [.iLbl(AbrtLbl,.iBlock([],EC++genDbg(Lc,[.iRtn]))),..AbrtCde];

    Code = .func(.tLbl(PrNm,[|Tp|]),.hardDefinition,Tp,varInfo(Ct1),C0);

    if traceCodegen! then
      showMsg("non-peep code is $(Code)");
    Peeped = peepOptimize(Code);
    if traceCodegen! then
      showMsg("peeped code is $(Peeped)");

    valis Peeped;
  }

  genGlb:(option[locn],identifier,ltipe,cExp,map[identifier,(ltipe,srcLoc)],map[identifier,indexMap]) => codeSegment.
  genGlb(Lc,GNm,Tp,Val,Glbs,Tps) => valof{
    Ctx = emptyCtx(Glbs,Tps);

    AbrtCde = compAbort(Lc,"global eval: $(GNm) aborted",Ctx);
    AbrtLbl = defineLbl(Ctx,"Abrt");
    Brks = noBrks(AbrtLbl);

    (GC,GV) = bindExpToVar(Val,Lc,Brks,.notLast,Ctx);

    C0 = genDbg(Lc,[.iEntry([],varNms(Ctx))])++
    [.iLbl(AbrtLbl,.iBlock([],GC++[.iSG(GNm,GV)]++genDbg(Lc,[.iRet(GV)])))]
      ++AbrtCde;

    Code = .func(.tLbl(GNm,0),.hardDefinition,Tp,varInfo(Ctx),C0);

    if traceCodegen! then
      showMsg("non-peep code is $(Code)");
    Peeped = peepOptimize(Code);
    if traceCodegen! then
      showMsg("peeped code is $(Peeped)");

    valis Peeped;
  }

  compReturn ~> (multi[insOp],cV).

  bindExpToVar:(cExp,option[locn],breakLvls,tailMode,codeCtx) => (multi[insOp],identifier).
  bindExpToVar(.cVar(_,.cV(Nm,Tp)),Lc,Bks,Tail,Ctx) =>
    compIdExp(Nm,Tp,Lc,Bks,Tail,Ctx).
  bindExpToVar(Exp,Lc,Bks,Tail,Ctx) => valof{
    TV = defineTmpVar(typeOf(Exp),Ctx);
    valis (compExp(Exp,Lc,TV,Bks,Tail,Ctx),TV)
  }

  compIdExp(Nm,_Tp,Lc,_Bks,_Tail,Ctx) where (_,VrSpec) ?= locateVar(Nm,Ctx) =>
    compVar(Lc,VrSpec,Ctx).
  compIdExp(Nm,Tp,Lc,_,_,_) => valof{
    reportError("Cannot locate variable '#(Nm)'",Lc);
    valis ([],Nm)
  }

  compVar:(option[locn],srcLoc,codeCtx) => (multi[insOp],identifier).
  compVar(_,.argVar(Nm,_),_) => ([],Nm).
  compVar(_,.lclVar(Nm,_),_) => ([],Nm).
  compVar(Lc,.glbVar(Nm,Tp),Ctx) => valof{
    TV = defineTmpVar(Tp,Ctx);
    valis (genDbg(Lc,[.iLG(Nm),.iRSP(TV)]),TV)
  }

  bindExpsToVars:(cons[cExp],option[locn],breakLvls,codeCtx) => (multi[insOp],cons[identifier]).
  bindExpsToVars(Exps,Lc,Brks,Ctx) =>
    foldLeft((E,(Es,Vs))=>valof{
      (C,V) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
      valis (Es++C,Vs++[V])
    },([],[]),Exps).

  compExp:(cExp,option[locn],identifier,breakLvls,tailMode,codeCtx) => multi[insOp].
  compExp(.cUnrch(Lc,_),_,_,_,_,Ctx) => compAbort(Lc,"unreachable",Ctx).
  compExp(.cAbort(Lc,Msg),_,_,_,_,Ctx) => compAbort(Lc,Msg,Ctx).
  compExp(E,_Lc,Vr,Brks,Last,Ctx) where isGround(E) => [.iMC(Vr,E:?data)].
  -- compExp(.cVar(_,.cV(S,Tp)),Lc,Vr,Brks,Last,Ctx) => valof{
  --   (VCde,SVr) = compIdExp(S,Tp,Lc,Brks,.notLast,Ctx);
  --   valis VCde++[.iMv(Vr,SVr)]
  -- }
  compExp(.cVar(_,.cV(S,Tp)),Lc,Vr,Brks,Last,Ctx) => valof{
    if (_,VrSpec) ?= locateVar(S,Ctx) then{
      case VrSpec in {
	| .argVar(Nm,_) do{
	  valis [.iMv(Vr,Nm)]
	}
	| .lclVar(Nm,_) do{
	  valis [.iMv(Vr,Nm)]
	}
	| .glbVar(Nm,_) do{
	  valis genDbg(Lc,[.iLG(Nm),.iRSP(Vr)])
	}
      }
    } else {
      reportError("Cannot locate variable '#(S)'",Lc);
      valis []
    }
  }
  compExp(.cVoid(_),_Lc,Vr,Brks,Last,Ctx) => [.iMC(Vr,.symb(.tLbl("void",0)))].
  compExp(.cAnon(_,_),_Lc,Vr,Brks,Last,Ctx) => [.iMC(Vr,.symb(.tLbl("void",0)))].
  compExp(.cTerm(_,Nm,Ix,Args),Lc,Vr,Brks,Last,Ctx) => valof{
    (AC,AV) = bindExpsToVars(Args,Lc,Brks,Ctx);
    valis AC++[.iAlloc(.tLbl(Nm,[|Args|]),Vr,AV)]
  }
  compExp(.cCall(Lc,Nm,Args,Tp),OLc,Vr,Brks,Last,Ctx) => valof{
    {
      (ArgCode,AV) = bindExpsToVars(Args,Lc,Brks,Ctx);
      if .noMore.=Last then
	valis chLine(OLc,Lc)++ArgCode++
	genDbg(Lc,[.iTCall(.tLbl(Nm,[|Args|]),AV)])
      else
      valis chLine(OLc,Lc)++ArgCode++
	genDbg(Lc,[.iCall(.tLbl(Nm,[|Args|]),AV),.iRSP(Vr)])
    }
  }
  compExp(.cECall(Lc,Nm,Args,Tp),OLc,Vr,Brks,Last,Ctx) =>
    compEscape(OLc,Lc,Nm,Args,Tp,.none,Vr,Brks,Last,Ctx).
  compExp(.cXECall(Lc,Nm,Args,Tp,Tk),OLc,Vr,Brks,Last,Ctx) => valof{
    (TkCode,TkV) = bindExpToVar(Tk,Lc,Brks,.notLast,Ctx);
    valis TkCode++compEscape(OLc,Lc,Nm,Args,Tp,.some(TkV),Vr,Brks,Last,Ctx)
  }
  compExp(.cOCall(Lc,Lm,Args,_Tp),OLc,Vr,Brks,Last,Ctx) => valof{
    (ArgCode,AV) = bindExpsToVars(Args,Lc,Brks,Ctx);
    (LmCode,LV) = bindExpToVar(Lm,OLc,Brks,.notLast,Ctx);
    if .noMore.=Last then
      valis chLine(OLc,Lc)++ArgCode++LmCode++genDbg(Lc,[.iTOCall(LV,AV)])
    else
    valis chLine(OLc,Lc)++ArgCode++LmCode++genDbg(Lc,[.iOCall(LV,AV),.iRSP(Vr)])
  }
  compExp(.cClos(Lc,Nm,Ar,F,Tp),OLc,Vr,Brks,_Last,Ctx) => valof{
    (FreeCode,FV) = bindExpToVar(F,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++FreeCode++[.iClosure(.tLbl(Nm,Ar),Vr,FV)]
  }
  compExp(.cSv(Lc,Tp),OLc,Vr,Brks,_Last,Ctx) => [.iSav(Vr)].
  compExp(.cSvSet(Lc,Th,Vl),OLc,Vr,Brks,_Last,Ctx) => valof{
    (ThCode,ThVr) = bindExpToVar(Th,Lc,Brks,.notLast,Ctx);
    (VlCode,VlVr) = bindExpToVar(Vl,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++VlCode++ThCode++[.iStSav(Vr,ThVr,VlVr)]
  }
  compExp(.cCel(Lc,Vl,_Tp),OLc,Vr,Brks,_Last,Ctx) => valof{
    (VlCode,VlVr) = bindExpToVar(Vl,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++VlCode++[.iCell(Vr,VlVr)]
  }
  compExp(.cGet(Lc,Vl,_Tp),OLc,Vr,Brks,_Last,Ctx) => valof{
    (ClCode,ClVr) = bindExpToVar(Vl,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++ClCode++[.iGet(Vr,ClVr)]
  }
  compExp(.cNth(Lc,E,Ix,_),OLc,Vr,Brks,_Last,Ctx) => valof{
    (ECode,EVr) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++ECode++[.iNth(Vr,Ix,EVr)]
  }
  compExp(.cSetNth(Lc,R,Ix,V),OLc,Vr,Brks,_Last,Ctx) => valof{
    RCode = compExp(R,Lc,Vr,Brks,.notLast,Ctx);
    (VCode,VlVr) = bindExpToVar(V,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++RCode++VCode++[.iStNth(Vr,Ix,VlVr)]
  }
  compExp(.cSeq(Lc,L,R),OLc,Vr,Brks,_Last,Ctx) => valof{
    (LCode,_) = bindExpToVar(L,Lc,Brks,.notLast,Ctx);
    RCode = compExp(R,Lc,Vr,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++LCode++RCode
  }
  compExp(.cCnd(Lc,G,A,B),OLc,Vr,Brks,Last,Ctx) => valof{
    Fl = defineLbl(Ctx,"Fl");
    Ok = defineLbl(Ctx,"CnOk");
    CC = compCond(G,Lc,Fl,Brks,Ctx);
    (AC,AV) = bindExpToVar(A,Lc,Brks,Last,Ctx);
    (BC,BV) = bindExpToVar(B,Lc,Brks,Last,Ctx);
    valis chLine(OLc,Lc)++[.iLbl(Ok,.iBlock([Vr],
	  [.iLbl(Fl,.iBlock([],CC++AC++[.iResult(Ok,[AV])]))]++
	  BC++[.iResult(Ok,[BV])]))]
  }
  compExp(.cCase(Lc,Gov,Cases,Deflt,Tp),OLc,Vr,Brks,Last,Ctx) => valof{
    Ok = defineLbl(Ctx,"Ok");
    valis [.iLbl(Ok,.iBlock([Vr],
	  compCase(Lc,Gov,Cases,Deflt,
	    (E,L,B,T,C) => valof{
	      (EC,EV) = bindExpToVar(E,L,B,T,C);
	      valis EC++[.iResult(Ok,[EV])]
	    },Brks,Last,Ctx)))]
  }
  compExp(.cIxCase(Lc,Gov,Cases,Deflt,Tp),OLc,Vr,Brks,Last,Ctx) => valof{
    Ok = defineLbl(Ctx,"Ok");
    valis [.iLbl(Ok,.iBlock([Vr],
	  compIndexCase(Lc,Gov,Cases,Deflt,
	    (E,L,B,T,C) => valof{
	      (EC,EV) = bindExpToVar(E,L,B,T,C);
	      valis EC++[.iResult(Ok,[EV])]
	    },Brks,Last,Ctx)))]
  }
  compExp(.cLtt(Lc,.cV(LVr,LVTp),Val,Bnd),OLc,Vr,Brks,Last,Ctx) => valof{
    defineLclVar(LVr,LVTp,Ctx);
    VC = compExp(Val,Lc,LVr,Brks,.notLast,Ctx);
    BC = compExp(Bnd,Lc,Vr,Brks,Last,Ctx);
    valis chLine(OLc,Lc)++VC++BC
  }
  -- One Try block: the body's normal exit pops its own frame, and an unwind
  -- lands immediately after the block, where the handler sits. RSP delivers the
  -- caught value into Er, like any other call result.
  compExp(.cTry(Lc,B,.cVar(_,.cV(Tk,TkTp)),.cVar(_,.cV(Er,ETp)),H,Tp),
	  OLc,Vr,Brks,Last,Ctx) => valof{
    if traceCodegen! then{
      showMsg("compiling try catch @$(Lc), $(B), catch $(H)");
    }

    Ok = defineLbl(Ctx,"Ok");
    Ctx0 = defineLclVar(Tk,TkTp,Ctx);
    Ctx1 = defineLclVar(Er,ETp,Ctx0);

    (BC,BV) = bindExpToVar(B,Lc,pushTk(Brks,Tk),.notLast,Ctx1);
    (HC,HV) = bindExpToVar(H,Lc,Brks,Last,Ctx1);

    valis chLine(OLc,Lc)++[.iLbl(Ok,.iBlock([Vr],
	  [.iTry(Er,Tk,BC++[.iPopTry(Tk),.iResult(Ok,[BV])])]++
	  [.iRSP(Er)]++HC++[.iResult(Ok,[HV])]))]
  }
  compExp(.cThrw(Lc,Tk,E,_),OLc,_Vr,Brks,Last,Ctx) => valof{
    (TC,TV) = bindExpToVar(Tk,Lc,Brks,.notLast,Ctx);
    (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++TC++EC++[.iThrow(TV,EV)]
  }
  compExp(.cResum(Lc,T,E,Tp),OLc,Vr,Brks,_Last,Ctx) => valof{
    (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
    (TC,TV) = bindExpToVar(T,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++EC++TC++[.iResume(TV,EV),.iRSP(Vr)]
  }
  compExp(.cRsmThrw(Lc,F,Tk,E,_Tp),OLc,Vr,Brks,_Last,Ctx) => valof{
    (FC,FV) = bindExpToVar(F,Lc,Brks,.notLast,Ctx);
    (KC,KV) = bindExpToVar(Tk,Lc,Brks,.notLast,Ctx);
    (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
    -- RSP picks up the fiber's suspend event, if it catches and suspends back
    valis chLine(OLc,Lc)++FC++KC++EC++[.iResumeThrow(FV,KV,EV),.iRSP(Vr)]
  }
  compExp(.cSusp(Lc,T,E,Tp),OLc,Vr,Brks,_Last,Ctx) => valof{
    (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
    (TC,TV) = bindExpToVar(T,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++EC++TC++[.iSuspend(TV,EV),.iRSP(Vr)]
  }
  compExp(.cRetyr(Lc,T,E,Tp),OLc,_,Brks,_,Ctx) => valof{
    (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
    (TC,TV) = bindExpToVar(T,Lc,Brks,.notLast,Ctx);
    valis chLine(OLc,Lc)++EC++TC++[.iRetire(TV,EV)]
  }
  compExp(.cVarNme(Lc,ONm,V,E),_,Vr,Brks,Last,Ctx) => valof{
    if .cVar(_,.cV(VNm,_)) .= V then
      valis genBind(Lc,ONm,VNm)++compExp(E,Lc,Vr,Brks,Last,Ctx)
    else
    valis compExp(E,Lc,Vr,Brks,Last,Ctx)
  }
  compExp(.cValof(Lc,A,Tp),OLc,Vr,Brks,Last,Ctx) => valof{
    VLbl = defineLbl(Ctx,"Vl");
    AC = compAction(A,Lc,addBrk(Brks,"$valof",VLbl),Last,Ctx);
    valis chLine(OLc,Lc)++[.iLbl(VLbl,.iBlock([Vr],AC))]
  }
  compExp(C where isCond(C),Lc,Vr,Brks,Last,Ctx) => valof{
    Ok = defineLbl(Ctx,"CndOk");
    Fl = defineLbl(Ctx,"Fl");
    CC = compCond(C,Lc,Fl,Brks,Ctx);
    OkVr = defineTmpVar(.bool,Ctx);
    FlVr = defineTmpVar(.bool,Ctx);
    valis [.iLbl(Ok,.iBlock([Vr],
	  [.iLbl(Fl,.iBlock([],CC++[.iMC(OkVr,trueEnum),.iResult(Ok,[OkVr])])),
	    .iMC(FlVr,falseEnum),.iResult(Ok,[FlVr])]))]
  }
  compExp(C,Lc,_,_,_,_) => valof{
    reportError("cannot compile expression $(C)",Lc);
    valis []
  }

  -- A throwing escape still returns its {status,value} pair; the RSX that reads
  -- it unwinds via the token, which the caller has already bound to TkV. An
  -- escape's own argument list never carries the token.
  compEscape:(option[locn],option[locn],identifier,cons[cExp],ltipe,
    option[identifier],identifier,breakLvls,tailMode,codeCtx) => multi[insOp].
  compEscape(OLc,Lc,Nm,Args,Tp,Tk,Vr,Brks,Last,Ctx) => valof{
    (ArgCode,AV) = bindExpsToVars(Args,Lc,Brks,Ctx);

    if (ITp,Ins)?=intrinsic(Nm) then{
      if traceCodegen! then
	showMsg("Compile intrinsic #(Nm)$(Args)\:$(ITp)");

      if _ ?= raisesType(ITp) then{
	if TkV ?= Tk then{
	  valis chLine(OLc,Lc)++ArgCode++[Ins([Vr,..AV],TkV)]
	} else{
	  reportError("invoke throwing escape: #(Nm) with no raise token",Lc);
	  valis []
	}
      } else {
	valis chLine(OLc,Lc)++ArgCode++[Ins([Vr,..AV],"")]
      }
    } else if ETp?=escapeType(Nm) && _ ?= raisesType(ETp) then{
      if TkV ?= Tk then{
	valis ArgCode++[.iEscape(Nm,AV),.iRSX(TkV,Vr)]
      } else {
	reportError("invoke throwing escape: #(Nm) with no raise token",Lc);
	valis []
      }
    } else {
      valis chLine(OLc,Lc)++ArgCode++[.iEscape(Nm,AV),.iRSP(Vr)]
    }
  }

  compCond:(cExp,option[locn],assemLbl,breakLvls,codeCtx) => multi[insOp].
  compCond(C,OLc,Fail,Brks,Ctx) => case C in {
    | X where isTrue(X) => []
    | X where isFalse(X) => [.iBreak(Fail)]
    | .cCnj(Lc,L,R) => valof{
      LC = compCond(L,Lc,Fail,Brks,Ctx);
      RC = compCond(R,Lc,Fail,Brks,Ctx);
      valis chLine(OLc,Lc)++LC++RC
    }
    | .cDsj(Lc,L,R) => valof{
      Fl = defineLbl(Ctx,"Fl");
      Ok = defineLbl(Ctx,"DsjOk");
      LC = compCond(L,Lc,Fl,Brks,Ctx);
      RC = compCond(R,Lc,Fail,Brks,Ctx);

      valis chLine(OLc,Lc)++[.iLbl(Ok,.iBlock([],
	    [.iLbl(Fl,.iBlock([],LC++[.iBreak(Ok)]))]++RC
	    ++[.iBreak(Ok)]))]
    }
    | .cNeg(Lc,R) => compNegated(R,OLc,Fail,Brks,Ctx)
    | .cCnd(Lc,T,L,R) => valof{
      Fl = defineLbl(Ctx,"Fl");
      Ok = defineLbl(Ctx,"DsjOk");
      TC = compCond(T,Lc,Fl,Brks,Ctx);
      LC = compCond(L,Lc,Fail,Brks,Ctx);
      RC = compCond(R,Lc,Fail,Brks,Ctx);

      valis chLine(OLc,Lc)++[.iLbl(Ok,.iBlock([],
	    [.iLbl(Fl,.iBlock([],TC++LC++[.iBreak(Ok)]))]++RC
	    ++[.iBreak(Ok)]))]
    }
    | .cMatch(Lc,Ptn,Exp) => valof{
      (EC,EV) = bindExpToVar(Exp,Lc,Brks,.notLast,Ctx);
      PC = compPtn(Ptn,Lc,EV,Fail,Brks,Ctx);
      valis chLine(OLc,Lc)++EC++PC
    }
    | Exp default => valof{
      (EC,EV) = bindExpToVar(Exp,OLc,Brks,.notLast,Ctx);
      valis EC++[.iCLbl(.tLbl("true",0),Fail,EV)]
    }
  }

  compNegated:(cExp,option[locn],assemLbl,breakLvls,codeCtx) => multi[insOp].
  compNegated(C,OLc,Fail,Brks,Ctx) => case C in {
    | X where isFalse(X) => []
    | X where isTrue(X) => [.iBreak(Fail)]
    | .cCnj(Lc,L,R) => compCond(.cDsj(Lc,.cNeg(Lc,L),.cNeg(Lc,R)),OLc,Fail,Brks,Ctx)
    | .cDsj(Lc,L,R) => compCond(.cCnj(Lc,.cNeg(Lc,L),.cNeg(Lc,R)),OLc,Fail,Brks,Ctx)
    | .cNeg(Lc,R) => compCond(R,OLc,Fail,Brks,Ctx)
    | .cCnd(Lc,T,L,R) => compCond(.cCnd(Lc,T,.cNeg(Lc,L),.cNeg(Lc,R)),OLc,Fail,Brks,Ctx)
    | .cMatch(Lc,Ptn,Exp) => valof{
      NegOk = defineLbl(Ctx,"NegOk");
      (EC,EV) = bindExpToVar(Exp,Lc,Brks,.notLast,Ctx);
      PC = compPtn(Ptn,Lc,EV,NegOk,Brks,Ctx);
      valis chLine(OLc,Lc)++EC++[.iLbl(NegOk,.iBlock([],PC++[.iBreak(Fail)]))]
    }
    | Exp default => valof{
      (EC,EV) = bindExpToVar(Exp,OLc,Brks,.notLast,Ctx);
      valis EC++[.iCLbl(.tLbl("false",0),Fail,EV)]
    }
  }

  compAction:(aAction,option[locn],breakLvls,tailMode,codeCtx) => multi[insOp].
  compAction(A,OLc,Brks,Last,Ctx) => case A in {
    | .aNop(_Lc) => []
    | .aSeq(Lc,L,R) =>
      compAction(L,Lc,Brks,.notLast,Ctx)++compAction(R,Lc,Brks,Last,Ctx)
    | .aLbld(Lc,Lb,LbldA) => valof{
      Ex = defineLbl(Ctx,Lb);
      LBrks = addBrk(Brks,Lb,Ex);
      LC = compAction(LbldA,Lc,LBrks,.notLast,Ctx);
      valis chLine(OLc,Lc)++[.iLbl(Ex,.iBlock([],LC++[.iBreak(Ex)]))]
    }
    | .aBreak(Lc,Lb) => valof{
      if (XLbl,Pops) ?= findBrk(Brks,Lb) then{
	valis Pops++[.iBreak(XLbl)]
      }
      else{
	reportError("unknown break label $(Lb)",Lc);
	valis []
      }
    }
    | .aValis(Lc,E) => valof{
      (VC,VV) = bindExpToVar(E,Lc,Brks,Last,Ctx);
      if (VLbl,Pops) ?= findBrk(Brks,"$valof") then{
	valis chLine(OLc,Lc)++VC++Pops++[.iResult(VLbl,[VV])]
      }
      else{
	reportError("not in scope of valof",Lc);
	valis []
      }
    }
    | .aThrw(Lc,Tk,E) => valof{
      (TC,TV) = bindExpToVar(Tk,Lc,Brks,.notLast,Ctx);
      (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
      valis chLine(OLc,Lc)++TC++EC++[.iThrow(TV,EV)]
    }
    | .aDo(Lc,E) => bindExpToVar(E,Lc,Brks,Last,Ctx).0
    | .aDefn(Lc,P,E) => valof{
      if .cVar(_,.cV(Nm,Tp)).=P then{
	defineLclVar(Nm,Tp,Ctx);
	EC = compExp(E,Lc,Nm,Brks,.notLast,Ctx);
	valis chLine(OLc,Lc)++EC
      } else{
	(EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
	Ab = defineLbl(Ctx,"Ab");
	Ok = defineLbl(Ctx,"MtchOk");
	PC = compPtn(P,Lc,EV,Ab,Brks,Ctx);
	valis chLine(OLc,Lc)++[.iLbl(Ok,
	    .iBlock([],[.iLbl(Ab,
		  .iBlock([],EC++PC++[.iBreak(Ok)]))]++
	      compAbort(Lc,"definition failed",Ctx)))]
      }
    }
    | .aMatch(Lc,P,E) => valof{
      (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
      Ab = defineLbl(Ctx,"Ab");
      Ok = defineLbl(Ctx,"MtchOk");
      PC = compPtn(P,Lc,EV,Ab,Brks,Ctx);
      valis chLine(OLc,Lc)++[.iLbl(Ok,
	  .iBlock([],[.iLbl(Ab,
		.iBlock([],EC++PC++[.iBreak(Ok)]))]++
	    compAbort(Lc,"match failed",Ctx)))]
    }
    | .aAsgn(Lc,P,E) => valof{
      (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
      (PC,PV) = bindExpToVar(P,Lc,Brks,.notLast,Ctx);
      valis chLine(OLc,Lc)++EC++PC++genDbg(Lc,[.iAssign(PV,EV)])
    }
    | .aSetNth(Lc,P,Ix,E) => valof{
      (EC,EV) = bindExpToVar(E,Lc,Brks,.notLast,Ctx);
      (PC,PV) = bindExpToVar(P,Lc,Brks,.notLast,Ctx);
      valis chLine(OLc,Lc)++EC++PC++[.iStNth(PV,Ix,EV)]
    }
    | .aCase(Lc,Gov,Cases,Deflt) => valof{
      Ok = defineLbl(Ctx,"Ok");

      valis [.iLbl(Ok,.iBlock([],
	  compCase(Lc,Gov,Cases,Deflt,
	    (E,L,B,T,C) => valof{
		EC = compAction(E,L,B,T,C);
		valis EC++[.iBreak(Ok)]
	    },Brks,Last,Ctx)))]
    }
    | .aIxCase(Lc,Gov,Cases,Deflt) => valof{
      Ok = defineLbl(Ctx,"Ok");

      valis [.iLbl(Ok,.iBlock([],
	  compIndexCase(Lc,Gov,Cases,Deflt,
	    (E,L,B,T,C) => valof{
		EC = compAction(E,L,B,T,C);
		valis EC++[.iBreak(Ok)]
	    },Brks,Last,Ctx)))]
    }
    | .aIftte(Lc,G,L,R) => valof{
      Fl = defineLbl(Ctx,"Fl");
      Ok = defineLbl(Ctx,"IfOk");
      CC = compCond(G,Lc,Fl,Brks,Ctx);
      LC = compAction(L,Lc,Brks,Last,Ctx);
      RC = compAction(R,Lc,Brks,Last,Ctx);
      valis chLine(OLc,Lc)++[.iLbl(Ok,.iBlock([],
	    [.iLbl(Fl,.iBlock([],
		  CC++LC++[.iBreak(Ok)]))]++
	      RC++[.iBreak(Ok)]))]
    }
    | .aWhile(Lc,G,B) => valof{
      Lp = defineLbl(Ctx,"Lp");
      Done = defineLbl(Ctx,"Done");

      GC = compCond(G,Lc,Done,Brks,Ctx);
      BC = compAction(B,Lc,Brks,.notLast,Ctx);

      valis [.iLbl(Done,.iBlock([],[.iLbl(Lp,
		.iBlock([],GC++BC++[.iCont(Lp)]))]))]
    }
    |.aLtt(Lc,.cV(Vr,VTp),Val,Bnd) => valof{
      Ctx1 = defineLclVar(Vr,VTp,Ctx);
      VV = compExp(Val,Lc,Vr,Brks,.notLast,Ctx);
      BB = compAction(Bnd,Lc,Brks,Last,Ctx1);
      valis chLine(OLc,Lc)++VV++BB
    }
    | .aTry(Lc,B,.cVar(_,.cV(Tk,TkTp)),.cVar(_,.cV(Er,ETp)),H) => valof{
      if traceCodegen! then
	showMsg("compiling try catch @$(Lc), Er=$(Er)");

      Ok = defineLbl(Ctx,"ATrOk");
      Ctx0 = defineLclVar(Tk,TkTp,Ctx);
      Ctx1 = defineLclVar(Er,ETp,Ctx0);

      BC = compAction(B,Lc,pushTk(Brks,Tk),.notLast,Ctx1);
      HC = compAction(H,Lc,Brks,Last,Ctx1);

      valis chLine(OLc,Lc)++
      [.iLbl(Ok,.iBlock([],
	    [.iTry(Er,Tk,BC++[.iPopTry(Tk),.iResult(Ok,[])])]++
	    [.iRSP(Er)]++HC++[.iBreak(Ok)]))]
    }
    | .aAbort(Lc,Msg) => compAbort(Lc,Msg,Ctx)
    | .aVarNme(Lc,OgNm,Vr,Act) => valof{
      if .cVar(_,.cV(VNm,_)) .= Vr then
	valis genBind(Lc,OgNm,VNm)++compAction(Act,Lc,Brks,Last,Ctx)
      else{
	valis compAction(Act,Lc,Brks,Last,Ctx)
      }
    }
    | _ default => valof{
      reportError("cannot compile action $(A)",locOf(A));
      valis []
    }
  }

  all e ~~ caseHandler[e] ~> (e,option[locn],breakLvls,tailMode,codeCtx)=>multi[insOp].
  caseWrap ~> (multi[insOp]) => multi[insOp].

  compCase:all e ~~ display[e] |=
  (option[locn],cExp,cons[cCase[e]],e,
    caseHandler[e],breakLvls,tailMode,codeCtx) => multi[insOp].
  compCase(Lc,Gv,Cases,Deflt,Hndlr,Brks,Last,Ctx) => valof{
    if traceCodegen! then
      showMsg("compiling case @$(Lc), Gov=$(Gv), Deflt=$(Deflt), Cases=$(Cases)");
    Df = defineLbl(Ctx,"Df");

    (GC,GV) = bindExpToVar(Gv,Lc,Brks,.notLast,Ctx);

    (Table,Max) = genCaseTable(Cases);

    if traceCodegen! then
      showMsg("case tablees=$(Table); max=$(Max)");
    DC = Hndlr(Deflt,Lc,Brks,Last,Ctx);

    if traceCodegen! then
      showMsg("DC=$(DC)");

    Caser = ((Bks)=>(.int64==typeOf(Gv) ?? [.iICase(GV,Bks)] || [.iCase(GV,Bks)]));

    CC = compCases(Table,0,Max,GV,Df,Hndlr,Brks,Last,[],Caser,Ctx);

    valis GC++[.iLbl(Df,.iBlock([],CC))]++DC
  }

  compIndexCase:all e ~~ display[e] |=
    (option[locn],cExp,cons[cCase[e]],e,
    caseHandler[e],breakLvls,tailMode,codeCtx) => multi[insOp].
  compIndexCase(Lc,Gv,Cases,Deflt,Hndlr,Brks,Last,Ctx) => valof{
    Df = defineLbl(Ctx,"Df");
    (GC,GVr) = bindExpToVar(Gv,Lc,Brks,.notLast,Ctx);

    Table = genIndexTable(Cases,Ctx);
    Mx = maxIndex(Table).

    DC = Hndlr(Deflt,Lc,Brks,Last,Ctx);

    CC = compCases(Table,0,Mx,GVr,Df,Hndlr,Brks,Last,[],((Bks)=>[.iIxCase(GVr,Bks)]),Ctx);

    valis GC++[.iLbl(Df,.iBlock([],CC))]++DC
  }
  compIndexCase(Lc,Gv,Cases,Deflt,Hndlr,Brks,Last,Ctx) =>
    compCase(Lc,Gv,Cases,Deflt,Hndlr,Brks,Last,Ctx).

  compCases:all e ~~ display[e] |=
    (cons[csEntry[e]],integer,integer,identifier,assemLbl,caseHandler[e],
    breakLvls,tailMode,multi[insOp],caseWrap,codeCtx) => multi[insOp].
  compCases([],Ix,Mx,_GVar,_Df,_Hndlr,_Brks,_Last,CaseCode,Caser,Ctx) where
      Ix>=Mx => Caser(CaseCode).
  compCases([],Ix,Mx,GVar,Df,Hndlr,Brks,Last,CaseCode,Caser,Ctx) =>
    compCases([],Ix+1,Mx,GVar,Df,Hndlr,Brks,Last,CaseCode++[.iBreak(Df)],Caser,Ctx).
  compCases([(Ix,Case),..Cs],Ix,Mx,GVar,Df,Hndlr,Brks,Last,CaseCode,Caser,Ctx) => valof{
    El = defineLbl(Ctx,"El");
    CSC = compCases(Cs,Ix+1,Mx,GVar,Df,Hndlr,Brks,Last,CaseCode++[.iBreak(El)],Caser,Ctx);
    CC = compCaseBranch(Case,GVar,Hndlr,Df,Brks,Last,Ctx);

    valis [.iLbl(El,.iBlock([],CSC))]++CC
  }
  compCases([(Iy,Case),..Cs],Ix,Mx,GVar,Df,Hndlr,Brks,Last,CaseCode,Caser,Ctx) where Ix<Iy =>
    compCases([(Iy,Case),..Cs],Ix+1,Mx,GVar,Df,Hndlr,Brks,Last,CaseCode++[.iBreak(Df)],Caser,Ctx).

  compCaseBranch:all e ~~ display[e] |=
  (cons[cCase[e]],identifier,caseHandler[e],assemLbl,breakLvls,tailMode,codeCtx) =>
    multi[insOp].
  compCaseBranch([(Lc,P,E)],Gv,Hndlr,Df,Brks,Last,Ctx) => valof{
    PC = compPtn(P,Lc,Gv,Df,Brks,Ctx);
    EC = Hndlr(E,Lc,Brks,Last,Ctx);
    valis chLine(.none,Lc)++PC++EC
  }
  compCaseBranch([],_Gv,_Hndlr,Df,_Brks,_Last,Ctx) =>
    [.iBreak(Df)].
  compCaseBranch([(Lc,P,E),..Cs],Gv,Hndlr,Df,Brks,Last,Ctx) => valof{
    Fl = defineLbl(Ctx,"Fl");
    PC = compPtn(P,Lc,Gv,Fl,Brks,Ctx);
    EC = Hndlr(E,Lc,Brks,Last,Ctx);
    CC = compCaseBranch(Cs,Gv,Hndlr,Df,Brks,Last,Ctx);
    valis chLine(.none,Lc)++[.iLbl(Fl,.iBlock([],PC++EC))]++CC
  }

  all e ~~ csEntry[e] ~> (integer,cons[cCase[e]]).

  genCaseTable(Cases) where Mx.=nextPrime(size(Cases)) =>
    (sortCases(caseHashes(Cases,Mx)),Mx).

  caseHashes:all e ~~ (cons[cCase[e]],integer)=>cons[(option[locn],cExp,integer,e)].
  caseHashes(Cases,Mx) => (Cases//((Lc,Pt,Ex))=>(Lc,Pt,
      (try caseHash(Pt)%Mx catch {(_:exception) => 0}),Ex)).

  caseHash:(cExp)=>integer.
  caseHash(E) => case E in {
    | .cVar(_,_) => 0
    | .cInt(_,Ix) => Ix
    | .cBig(_,Bx) => hash(Bx)
    | .cFlt(_,Dx) => hash(Dx)
    | .cChar(_,Cx) => hash(Cx)
    | .cString(_,Sx) => hash(Sx)
    | .cTerm(_,Nm,_,Args) => size(Args)*37+hash(Nm)
  }.

  genIndexTable:all e ~~ (cons[cCase[e]],codeCtx) => cons[csEntry[e]].
  genIndexTable(Cases,Ctx) => sortCases(caseIndices(Cases,Ctx)).

  caseIndices(Cases,Ctx) => (Cases//((Lc,Pt,Ex))=>(Lc,Pt,caseIndex(Pt,Ctx),Ex)).

  caseIndex:(cExp,codeCtx) => integer.
  caseIndex(.cTerm(Lc,Nm,Ix,Els),Ctx) => Ix.

  maxIndex:all e ~~ (cons[csEntry[e]]) => integer.
  maxIndex(Cases) => foldRight(((Ix,_),Mx) => max(Ix,Mx),0,Cases).

  sortCases:all e ~~ (cons[(option[locn],cExp,integer,e)]) => cons[csEntry[e]].
  sortCases(Cases) => mergeDuplicates(sort(Cases,((_,_,H1,_),(_,_,H2,_))=>H1<H2)).

  mergeDuplicates:all e ~~ (cons[(option[locn],cExp,integer,e)])=>cons[csEntry[e]].
  mergeDuplicates([])=>[].
  mergeDuplicates([(Lc,Pt,Hx,Ex),..M]) where (D,Rs).=mergeDuplicate(M,Hx,[]) =>
    [(Hx,[(Lc,Pt,Ex),..D]),..mergeDuplicates(Rs)].

  mergeDuplicate:all e ~~ (cons[(option[locn],cExp,integer,e)],integer,cons[(option[locn],cExp,e)]) => (cons[(option[locn],cExp,e)],cons[(option[locn],cExp,integer,e)]).
  mergeDuplicate([(Lc,Pt,Hx,Ex),..M],Hx,SoFar) =>
    mergeDuplicate(M,Hx,SoFar++[(Lc,Pt,Ex)]).
  mergeDuplicate(M,_,SoFar) default => (SoFar,M).

  compPtn:(cExp,option[locn],identifier,assemLbl,breakLvls,codeCtx) => multi[insOp].
  compPtn(Ptn,OLc,PVr,Fail,Brks,Ctx) => case Ptn in {
    | .cVar(_,.cV("_",_)) => []
    | .cVar(Lc,.cV(Vr,Tp)) => valof{
      defineLclVar(Vr,Tp,Ctx);
      valis [.iMv(Vr,PVr)]
    }
    | .cVoid(Lc) => []
    | .cAnon(Lc,_) => []
    | .cTerm(Lc,Nm,Ix,Args) where canFail(Nm,Ctx) => valof{
      SCde = compArgPtns(Args,Lc,0,PVr,Fail,Brks,Ctx);
      valis chLine(OLc,Lc)++[.iCLbl(.tLbl(Nm,size(Args)),Fail,PVr)]++SCde
    }
    | .cTerm(Lc,Nm,Ix,Args) where ~canFail(Nm,Ctx) =>
      chLine(OLc,Lc)++compArgPtns(Args,Lc,0,PVr,Fail,Brks,Ctx)
    | .cSvDrf(Lc,P,Tp) => valof{
      SVr = defineTmpVar(Tp,Ctx);
      PC = compPtn(P,Lc,SVr,Fail,Brks,Ctx);
      valis [.iLdSav(SVr,Fail,PVr)]++PC
    }
    | .cInt(_,Ix) => [.iCInt(Ptn:?data,Fail,PVr)]
    | .cChar(_,Cx) => [.iCChar(Ptn:?data,Fail,PVr)]
    | .cFlt(_,Dx) => [.iCFlt(Ptn:?data,Fail,PVr)]
    | _ default => ( isGround(Ptn) ??
      [.iCLit(Ptn:?data,Fail,PVr)] || valof{
	reportError("uncompilable pattern $(Ptn)",locOf(Ptn));
	valis [.iBreak(Fail)]
      }
    )
  }

  compArgPtns:(cons[cExp],option[locn],integer,identifier,assemLbl,breakLvls,codeCtx) => multi[insOp].
  compArgPtns(Es,Lc,Ix,Src,Fail,Brks,Ctx) => case Es in {
    | [] => []
    | [A,..As] => valof{
      AV = defineTmpVar(typeOf(A),Ctx);
      AC = compPtn(A,Lc,AV,Fail,Brks,Ctx);
      AsC = compArgPtns(As,Lc,Ix+1,Src,Fail,Brks,Ctx);
      valis [.iNth(AV,Ix,Src)]++AC++AsC
    }
  }

  declareArgs:(cons[cV],codeCtx) => codeCtx.
  declareArgs(Args,Ctx) => foldLeft(((.cV(Nm,Tp),C)=>defineArgVar(Nm,Tp,C)),Ctx,Args).

  defineArgVar:(identifier,ltipe,codeCtx) => codeCtx.
  defineArgVar(Nm,Tp,Ctx) => valof{
    Ctx.vars:=Ctx.vars![Nm->(Tp,.argVar(Nm,Tp))];
    valis Ctx
  }

  compAbort:(option[locn],string,codeCtx) => multi[insOp].
  compAbort(.some(Lc),Msg,Ctx) => valof{
    TV = defineTmpVar(.ptr,Ctx);
    valis [.iMC(TV,.strg(Msg)),.iAbort(Lc::data,TV)]
  }

  defineLclVar:(identifier,ltipe,codeCtx) => codeCtx.
  defineLclVar(Nm,Tp,Ctx) => valof{
    Ctx.vars:=Ctx.vars![Nm->(Tp,.lclVar(Nm,Tp))];
    valis Ctx
  }

  defineTmpVar:(ltipe,codeCtx) => identifier.
  defineTmpVar(Tp,Ctx) => valof{
    VrNm = genId("\u3bd;");
    defineLclVar(VrNm,Tp,Ctx);
    valis VrNm
  }

  locateVar:(string,codeCtx) => option[(ltipe,srcLoc)].
  locateVar(Nm,Ctx) => Ctx.vars![Nm].

  srcLoc ::=
    .argVar(identifier,ltipe) |
    .lclVar(identifier,ltipe) |
    .glbVar(identifier,ltipe) |
    .glbFun(termLbl,ltipe).

  -- A break map, plus the try tokens active here, innermost first. A token is
  -- pushed only while compiling a try's *body*: by the time the handler runs the
  -- VM has already popped that frame. Each entry records the tokens active where
  -- it was registered, so a break or valis whose target lies outside one or more
  -- enclosing trys can pop the frames it skips -- findAndUnwindTry runs only for
  -- a real throw, never for an ordinary lexical jump.
  breakLvls ~> (map[identifier,(assemLbl,cons[identifier])],cons[identifier]).

  noBrks:(assemLbl) => breakLvls.
  noBrks(AbrtLbl) => (["$abort" -> (AbrtLbl,[])],[]).

  addBrk:(breakLvls,identifier,assemLbl) => breakLvls.
  addBrk((Lbls,Tks),Nm,Lbl) => (Lbls[Nm->(Lbl,Tks)],Tks).

  pushTk:(breakLvls,identifier) => breakLvls.
  pushTk((Lbls,Tks),Tk) => (Lbls,[Tk,..Tks]).

  -- the label, and the pops to emit before jumping to it
  findBrk:(breakLvls,identifier) => option[(assemLbl,multi[insOp])].
  findBrk((Lbls,Tks),Nm) where (Lbl,TksAtDef) ?= Lbls[Nm] =>
    .some((Lbl,popTrysTo(Tks,TksAtDef))).
  findBrk(_,_) default => .none.

  -- One iPopTry does for every scope the jump leaves: it searches the try-frame
  -- region for its token and pops down to and including that frame, so naming
  -- the outermost token skipped closes all of them. TksAtDef is always a suffix
  -- of Tks under correct nesting; skipping nothing emits nothing.
  popTrysTo:(cons[identifier],cons[identifier]) => multi[insOp].
  popTrysTo(Tks,TksAtDef) => valof{
    if Tk ?= outermostSkipped(Tks,TksAtDef) then
      valis [.iPopTry(Tk)]
    else
      valis []
  }

  outermostSkipped:(cons[identifier],cons[identifier]) => option[identifier].
  outermostSkipped(Tks,TksAtDef) => valof{
    if Tks==TksAtDef then
      valis .none
    else if [Tk,..Rest] .= Tks then{
      if Rest==TksAtDef then
        valis .some(Tk)
      else
        valis outermostSkipped(Rest,TksAtDef)
    }
    else
      valis .none
  }

  codeCtx ::= codeCtx{
    vars : ref map[identifier,(ltipe,srcLoc)].
    tps : map[identifier,indexMap].
    lbls : ref integer.
  }

  emptyCtx:(map[identifier,(ltipe,srcLoc)],map[identifier,indexMap])=>codeCtx.
  emptyCtx(Glbs,Tps) => codeCtx{
    vars = ref Glbs.
    tps = Tps.
    lbls = ref 0.
  }

  varInfo:(codeCtx) => cons[(identifier,data)].
  varInfo(Ctx) => { (Nm, Tp::data) | (Nm -> (Tp,.lclVar(_,_))) in Ctx.vars! }.

  varNms:(codeCtx) => cons[identifier].
  varNms(Ctx) => { Nm | (Nm -> (_,.lclVar(_,_))) in Ctx.vars! }.

  defineLbl:(codeCtx,identifier)=>assemLbl.
  defineLbl(C,Pr) => valof{
    CurLbl = C.lbls!;
    C.lbls := CurLbl+1;
    valis "#(Pr)$(CurLbl)"
  }

  implementation display[codeCtx] => {
    disp(C) => "<C $(C.vars!) C>".
  }

  implementation display[srcLoc] => {
    disp(L) => case L in {
      | .lclVar(Nm,Tpe) => "lcl $(Nm)\:$(Tpe)"
      | .glbVar(Off,Tpe) => "glb $(Off)\:$(Tpe)"
      | .glbFun(Off,Tpe) => "fun $(Off)\:$(Tpe)"
    }
  }

  chLine:(option[locn],option[locn]) => multi[insOp].
  chLine(_,.none) => [].
  chLine(.some(Lc),.some(Lc)) => [].
  chLine(_,.some(Lc)) => (genDebug! ?? [.iLine(Lc::data)] || []).

  genDbg:(option[locn],multi[insOp]) => multi[insOp].
  genDbg(.some(Lc),Ins) => (genDebug! ?? [.iDBug(Lc::data),..Ins] || Ins).
  genDbg(.none,Ins) => Ins.

  genBind:(option[locn],identifier,identifier) => multi[insOp].
  genBind(.some(Lc),OrigNm,VrNm) => (
    genDebug! ?? [.iBind(.strg(OrigNm),Lc::data,VrNm)] || []).
  genBind(.none,_,_) => [].

  tailMode ::= .noMore | .notLast.

  implementation equality[tailMode] => {
    .noMore == .noMore => .true.
    .notLast == .notLast => .true.
    _ == _ default => .false.
  }

  implementation display[tailMode] => {
    disp(.noMore) => "noMore".
    disp(.notLast) => "notLast".
  }

  canFail:(identifier,codeCtx) => boolean.
  canFail(Nm,_Ctx) where isTplLbl(Nm) => .false.
  canFail(_,_) default => .true.
}
