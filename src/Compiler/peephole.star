star.compiler.peephole{
  import star.
  import star.pkg.
  import star.multi.

  import star.compiler.ssa.
  import star.compiler.errors.
  import star.compiler.meta.
  import star.compiler.misc.

  import star.compiler.location.
  import star.compiler.data.

  public peepOptimize:(codeSegment)=>codeSegment.
  peepOptimize(.func(Lbl,Pol,Tp,LcMap,Ins)) => valof{
    Ins0 = copyProp(peepCode(Ins,[]),([]:map[varNm,varNm]));
    (LcMp1,Ins1) = findUnusedVars(LcMap,Ins0);
    (LcMp2,Ins2) = findUnusedVars(LcMp1,peepCode(Ins1,[]));
    valis .func(Lbl,Pol,Tp,LcMp2,adjustEntry(Ins2,LcMp2//fst))
  }
  peepOptimize(Df) default => Df.

  peepCode(Ins,Lbls) => peep(dropUnreachable(Ins),Lbls).

  findUnusedVars([],Ins) => ([],Ins).
  findUnusedVars([(Nm,Spec),..LcMp],Ins) => valof{
    if varRead(Nm,Ins) then {
      (Lm1,I1) = findUnusedVars(LcMp,Ins);
      valis ([(Nm,Spec),..Lm1],I1)
    } else {
      valis findUnusedVars(LcMp,dropVar(Nm,Ins))
    }
  }

  varRead(Vr,[]) => .false.
  varRead(Vr,[I,..Is]) => vrRead(Vr,I) || varRead(Vr,Is).

  vrRead(Vr,.iEntry(As,_)) => Vr .<. As.
  vrRead(Vr,.iCall(_,As)) => Vr .<. As.
  vrRead(Vr,.iTCall(_,As)) => Vr .<. As.
  -- Escapes have side effects; keep their destination var live in LcMp.
  vrRead(Vr,.iEscape(_,V,As)) => V==Vr || Vr .<. As.
  vrRead(Vr,.iEscapeX(_,K,V,As)) => K==Vr || V==Vr || Vr .<. As.
  vrRead(Vr,.iOCall(O,As)) => O==Vr || Vr .<. As.
  vrRead(Vr,.iTOCall(O,As)) => O==Vr || Vr .<. As.
  vrRead(Vr,.iHalt(V)) => V==Vr.
  vrRead(Vr,.iAbort(_,V)) => V==Vr.
  vrRead(Vr,.iRet(V)) => V==Vr.
  vrRead(Vr,.iThrow(K,V)) => K==Vr || V==Vr.
  vrRead(Vr,.iPopTry(K)) => K==Vr.
  vrRead(Vr,.iTry(E,K,Is)) => E==Vr || K==Vr || varRead(Vr,Is).

  vrRead(Vr,.iBlock(As,Is)) => Vr.<.As || varRead(Vr,Is).
  vrRead(Vr,.iResult(_,As)) => Vr .<. As.
  vrRead(Vr,.iLoop(Ps,Is,BI)) => Vr.<.Ps || Vr.<.Is || varRead(Vr,BI).
  vrRead(Vr,.iLoopCont(_,As)) => Vr .<. As.
  vrRead(Vr,.iFiber(_,V)) => V==Vr.
  vrRead(Vr,.iSuspend(T,E)) => T==Vr || E==Vr.
  vrRead(Vr,.iResume(T,E)) => T==Vr || E==Vr.

  vrRead(Vr,.iBind(_,_,V)) => V==Vr.
  vrRead(Vr,.iMv(_,V)) => V==Vr.
  vrRead(Vr,.iSG(_,V)) => V==Vr.
  vrRead(Vr,.iLdSav(_,_,V)) => V==Vr.
  vrRead(Vr,.iTstSav(_,V)) => V==Vr.
  vrRead(Vr,.iStSav(_,S,V)) => V==Vr || S==Vr.
  vrRead(Vr,.iCell(_,V)) => V==Vr.
  vrRead(Vr,.iGet(_,V)) => V==Vr.
  vrRead(Vr,.iAssign(T,V)) => V==Vr || T==Vr.

  vrRead(Vr,.iCLbl(_,_,V)) => V==Vr.
  vrRead(Vr,.iCChar(_,_,V)) => V==Vr.
  vrRead(Vr,.iCInt(_,_,V)) => V==Vr.
  vrRead(Vr,.iCFlt(_,_,V)) => V==Vr.
  vrRead(Vr,.iCLit(_,_,V)) => V==Vr.

  vrRead(Vr,.iNth(_,_,V)) => V==Vr.
  vrRead(Vr,.iStNth(T,_,V)) => V==Vr || T==Vr.

  vrRead(Vr,.iICase(V,_)) => V==Vr.
  vrRead(Vr,.iCase(V,_)) => V==Vr.
  vrRead(Vr,.iIxCase(V,_)) => V==Vr.

  vrRead(Vr,.iIAbs(_,L)) => L==Vr.
  vrRead(Vr,.iIAdd(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iISub(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iIMul(_,L,R)) => L==Vr || R==Vr.
  -- Division/modulo can throw; keep destination var live in LcMp.
  vrRead(Vr,.iIDiv(K,V,L,R)) => K==Vr || V==Vr || L==Vr || R==Vr.
  vrRead(Vr,.iIMod(K,V,L,R)) => K==Vr || V==Vr || L==Vr || R==Vr.

  vrRead(Vr,.iFAbs(_,L)) => L==Vr.
  vrRead(Vr,.iFAdd(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iFSub(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iFMul(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iFMAdd(_,A,B,C)) => A==Vr || B==Vr || C==Vr.
  vrRead(Vr,.iFDiv(K,V,L,R)) => K==Vr || V==Vr || L==Vr || R==Vr.
  vrRead(Vr,.iFMod(K,V,L,R)) => K==Vr || V==Vr || L==Vr || R==Vr.

  vrRead(Vr,.iIEq(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iILt(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iIGe(_,L,R)) => L==Vr || R==Vr.

  vrRead(Vr,.iCEq(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iCLt(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iCGe(_,L,R)) => L==Vr || R==Vr.

  vrRead(Vr,.iFEq(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iFLt(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iFGe(_,L,R)) => L==Vr || R==Vr.

  vrRead(Vr,.iBNot(_,L)) => L==Vr.
  vrRead(Vr,.iBAnd(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iBOr(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iBXor(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iBLsl(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iBAsr(_,L,R)) => L==Vr || R==Vr.
  vrRead(Vr,.iBLsr(_,L,R)) => L==Vr || R==Vr.

  vrRead(Vr,.iAlloc(_,_,As)) => Vr .<. As.
  vrRead(Vr,.iClosure(_,_,F)) => F==Vr.

  vrRead(Vr,.iLbl(_,I)) => vrRead(Vr,I).
  vrRead(_,_) default => .false.

  vrWrite(Vr,.iRSP(V)) => V==Vr.
  vrWrite(Vr,.iTry(E,K,_)) => E==Vr || K==Vr.
  vrWrite(Vr,.iBlock(Vrs,_)) => Vr .<. Vrs.
  vrWrite(Vr,.iFiber(V,_)) => V==Vr.

  vrWrite(Vr,.iMv(V,_)) => V==Vr.
  vrWrite(Vr,.iMC(V,_)) => V==Vr.

  vrWrite(Vr,.iSav(V)) => V==Vr.

  vrWrite(Vr,.iLdSav(V,_,_)) => V==Vr.
  vrWrite(Vr,.iTstSav(V,_)) => V==Vr.
  vrWrite(Vr,.iStSav(V,_,_)) => V==Vr.

  vrWrite(Vr,.iCell(V,_)) => V==Vr.
  vrWrite(Vr,.iGet(V,_)) => V==Vr.

  vrWrite(Vr,.iNth(V,_,_)) => V==Vr.

  vrWrite(Vr,.iIAdd(V,_,_)) => V==Vr.
  vrWrite(Vr,.iISub(V,_,_)) => V==Vr.
  vrWrite(Vr,.iIMul(V,_,_)) => V==Vr.
  vrWrite(Vr,.iIDiv(_,V,_,_)) => V==Vr.
  vrWrite(Vr,.iIMod(_,V,_,_)) => V==Vr.
  vrWrite(Vr,.iIAbs(V,_)) => V==Vr.

  vrWrite(Vr,.iFAdd(V,_,_)) => V==Vr.
  vrWrite(Vr,.iFSub(V,_,_)) => V==Vr.
  vrWrite(Vr,.iFMul(V,_,_)) => V==Vr.
  vrWrite(Vr,.iFMAdd(V,_,_,_)) => V==Vr.
  vrWrite(Vr,.iFDiv(_,V,_,_)) => V==Vr.
  vrWrite(Vr,.iFMod(_,V,_,_)) => V==Vr.
  vrWrite(Vr,.iFAbs(V,_)) => V==Vr.

  vrWrite(Vr,.iIEq(V,_,_)) => V==Vr.
  vrWrite(Vr,.iILt(V,_,_)) => V==Vr.
  vrWrite(Vr,.iIGe(V,_,_)) => V==Vr.

  vrWrite(Vr,.iFEq(V,_,_)) => V==Vr.
  vrWrite(Vr,.iFLt(V,_,_)) => V==Vr.
  vrWrite(Vr,.iFGe(V,_,_)) => V==Vr.

  vrWrite(Vr,.iCEq(V,_,_)) => V==Vr.
  vrWrite(Vr,.iCLt(V,_,_)) => V==Vr.
  vrWrite(Vr,.iCGe(V,_,_)) => V==Vr.

  vrWrite(Vr,.iBAnd(V,_,_)) => V==Vr.
  vrWrite(Vr,.iBOr(V,_,_)) => V==Vr.
  vrWrite(Vr,.iBXor(V,_,_)) => V==Vr.
  vrWrite(Vr,.iBLsl(V,_,_)) => V==Vr.
  vrWrite(Vr,.iBAsr(V,_,_)) => V==Vr.
  vrWrite(Vr,.iBLsr(V,_,_)) => V==Vr.
  vrWrite(Vr,.iBNot(V,_)) => V==Vr.

  vrWrite(Vr,.iAlloc(_,V,_)) => V==Vr.
  vrWrite(Vr,.iClosure(_,V,_)) => V==Vr.

  vrWrite(_,_) default => .false.

  dropVar(Vr,[]) => [].
  dropVar(Vr,[.iBlock(Vs,BI),..Is]) => [.iBlock(Vs,dropVar(Vr,BI)),..dropVar(Vr,Is)].
  dropVar(Vr,[.iLoop(Ps,Vs,BI),..Is]) => [.iLoop(Ps,Vs,dropVar(Vr,BI)),..dropVar(Vr,Is)].
  dropVar(Vr,[.iTry(E,Tk,BI),..Is]) => [.iTry(E,Tk,dropVar(Vr,BI)),..dropVar(Vr,Is)].
  dropVar(Vr,[.iLbl(Lb,I),..Is]) => valof{
    Ix = dropVar(Vr,[I]);
    if isEmpty(Ix) then
      valis dropVar(Vr,Is)
    else if [Ir] .= Ix then
      valis [.iLbl(Lb,Ir),..dropVar(Vr,Is)]
    else{
      reportTrap("problem in dropVar $(I)");
      valis []
    }
  }
  dropVar(Vr,[I,..Is]) where vrWrite(Vr,I) => dropVar(Vr,Is).
  dropVar(Vr,[I,..Is]) => [I,..dropVar(Vr,Is)].

  dropUnreachable([]) => [].
  dropUnreachable([.iBreak(Lvl),.._]) => [.iBreak(Lvl)].
  dropUnreachable([.iResult(Lbl,Vrs),.._]) => [.iResult(Lbl,Vrs)].
  dropUnreachable([.iLoopCont(Lvl,As),.._]) => [.iLoopCont(Lvl,As)].
  dropUnreachable([.iRtn,.._]) => [.iRtn].
  dropUnreachable([.iRet(V),.._]) => [.iRet(V)].
  dropUnreachable([.iThrow(K,V),.._]) => [.iThrow(K,V)].
  dropUnreachable([.iTCall(Lb,As),.._]) => [.iTCall(Lb,As)].
  dropUnreachable([.iTOCall(O,As),.._]) => [.iTOCall(O,As)].
  dropUnreachable([.iAbort(Lc,Vr),.._]) => [.iAbort(Lc,Vr)].
  dropUnreachable([.iHalt(Vr),.._]) => [.iHalt(Vr)].
  dropUnreachable([.iCase(Mx,Cs),.._]) => [.iCase(Mx,Cs)].
  dropUnreachable([.iICase(Mx,Cs),.._]) => [.iICase(Mx,Cs)].
  dropUnreachable([.iIxCase(Mx,Cs),.._]) => [.iIxCase(Mx,Cs)].
  dropUnreachable([I,..Is]) => [I,..dropUnreachable(Is)].

  -- Low-level optimizations.
  peep:(multi[insOp],cons[(string,multi[insOp])])=>multi[insOp].
  peep([],_) => [].
  peep([.iLine(Lc),.iLine(_),..Ins],Lbls) => peep([.iLine(Lc),..Ins],Lbls).
  peep([.iMv(D,S),.iRet(D),.._],_) => [.iRet(S)].
  peep([.iBlock(L,Is),..Ins],Lbls) => [.iBlock(L,peepCode(Is,Lbls)),..peep(Ins,Lbls)].
  peep([.iLoop(Ps,Vs,Is),..Ins],Lbls) => [.iLoop(Ps,Vs,peepCode(Is,Lbls)),..peep(Ins,Lbls)].
  peep([.iTry(E,Tk,Is),..Ins],Lbls) => [.iTry(E,Tk,peepCode(Is,Lbls)),..peep(Ins,Lbls)].
  peep([.iLbl(Lb,.iLoop(Ps,Vs,Is)),..Ins],Lbls) =>
    [.iLbl(Lb,.iLoop(Ps,Vs,peepCode(Is,[(Lb,[]),..Lbls]))),..peep(Ins,Lbls)].
  peep([.iLbl(Lb,.iBlock(Vs,Is)),..Ins],Lbls) => valof{
    -- Only forward 0-value blocks; forwarding value blocks into a Break mismatches arity.
    Fwd = (isEmpty(Vs) ?? Ins || []);
    Is0 = peepCode(Is,[(Lb,Fwd),..Lbls]);
    if lblReferenced(Lb,Is0) then
      valis [.iLbl(Lb,.iBlock(Vs,Is0)),..peep(Ins,Lbls)]
    else{
      valis peepCode(Is0++Ins,Lbls)
    }
  }
  peep([.iCLbl(Tgt,Lb,Vr),..Ins],Lbls) =>
    [.iCLbl(Tgt,resolveLbl(Lb,Lbls),Vr),..peep(Ins,Lbls)].
  peep([.iCInt(Tgt,Lb,Vr),..Ins],Lbls) =>
    [.iCInt(Tgt,resolveLbl(Lb,Lbls),Vr),..peep(Ins,Lbls)].
  peep([.iCChar(Tgt,Lb,Vr),..Ins],Lbls) =>
    [.iCChar(Tgt,resolveLbl(Lb,Lbls),Vr),..peep(Ins,Lbls)].
  peep([.iCFlt(Tgt,Lb,Vr),..Ins],Lbls) =>
    [.iCFlt(Tgt,resolveLbl(Lb,Lbls),Vr),..peep(Ins,Lbls)].
  peep([.iCLit(Tgt,Lb,Vr),..Ins],Lbls) =>
    [.iCLit(Tgt,resolveLbl(Lb,Lbls),Vr),..peep(Ins,Lbls)].
  peep([.iBreak(Lb),.._],Lbls) =>
    [.iBreak(resolveLbl(Lb,Lbls))].
  peep([.iResult(Lb,[]),.._],Lbls) => [.iResult(resolveLbl(Lb,Lbls),[])].
  peep([.iResult(Lb,Vs),.._],_Lbls) => [.iResult(Lb,Vs)].
  peep([.iLoopCont(Lb,As),.._],_Lbls) => [.iLoopCont(Lb,As)].
  peep([.iLdSav(D,Lb,S),..Ins],Lbls) =>
    [.iLdSav(D,resolveLbl(Lb,Lbls),S),..peep(Ins,Lbls)].
  peep([.iMv(I,S),.iMv(T,I),..Ins],Lbls) => peep([.iMv(I,S),.iMv(T,S),..Ins],Lbls).
  peep([.iRtn,.._],_Lbls) => [.iRtn].
  peep([.iRet(Vr),.._],_Lbls) => [.iRet(Vr)].
  peep([.iThrow(K,Vr),.._],_Lbls) => [.iThrow(K,Vr)].
  peep([.iICase(Mx,Cs),.._],Lbls) => [.iICase(Mx,Cs)].
  peep([.iCase(Mx,Cs),.._],Lbls) => [.iCase(Mx,Cs)].
  peep([.iIxCase(Mx,Cs),.._],Lbls) => [.iIxCase(Mx,Cs)].
  peep([.iAbort(Lc,Vr),.._],Lbls) => [.iAbort(Lc,Vr)].
  peep([.iCall(Lb,As),.iRSP(Rslt),.iRet(Rslt),.._],Lbls) => [.iTCall(Lb,As)].
  peep([.iOCall(Lb,As),.iRSP(Rslt),.iRet(Rslt),.._],Lbls) => [.iTOCall(Lb,As)].
  peep([I,..Ins],Lbls) => [I,..peep(Ins,Lbls)].

  lblReferenced(_,[]) => .false.
  lblReferenced(Lb,[.iBreak(Lb),.._]) => .true.
  lblReferenced(Lb,[.iLoopCont(Lb,_),.._]) => .true.
  lblReferenced(Lb,[.iResult(Lb,_),.._]) => .true.
  lblReferenced(Lb,[.iCInt(_,Lb,_),.._]) => .true.
  lblReferenced(Lb,[.iCChar(_,Lb,_),.._]) => .true.
  lblReferenced(Lb,[.iCFlt(_,Lb,_),.._]) => .true.
  lblReferenced(Lb,[.iCLit(_,Lb,_),.._]) => .true.
  lblReferenced(Lb,[.iCLbl(_,Lb,_),.._]) => .true.
  -- iEscapeX and div/mod take a local-var try token, not a block label.
  lblReferenced(Lb,[.iLbl(_,I),..Ins]) =>
    lblReferenced(Lb,[I]) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iBlock(_,I),..Ins]) =>
    lblReferenced(Lb,I) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iLoop(_,_,I),..Ins]) =>
    lblReferenced(Lb,I) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iTry(_,_,I),..Ins]) =>
    lblReferenced(Lb,I) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iCase(_,I),..Ins]) =>
    lblReferenced(Lb,I) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iICase(_,I),..Ins]) =>
    lblReferenced(Lb,I) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iIxCase(_,I),..Ins]) =>
    lblReferenced(Lb,I) || lblReferenced(Lb,Ins).
  lblReferenced(Lb,[.iLdSav(_,Lb,_),.._]) => .true.
  lblReferenced(Lb,[_,..Ins]) => lblReferenced(Lb,Ins).

  resolveLbl(Lb,[]) default => Lb.
  resolveLbl(Lb,[(Lb,Is),..Lbls]) where [.iBreak(Lbx),.._].=Is =>
    resolveLbl(Lbx,Lbls).
  resolveLbl(Lb,[(Lb,_),.._]) => Lb.
  resolveLbl(Lb,[_,..Lbls]) => resolveLbl(Lb,Lbls).

  -- Forward SSA copy propagation for .iMv(D, S); leaves dead .iMv for findUnusedVars.
  resolveCopy:(map[varNm,varNm],varNm) => varNm.
  resolveCopy(Mp,V) where S ?= Mp[V] => resolveCopy(Mp,S).
  resolveCopy(_,V) default => V.

  resolveCopies:(map[varNm,varNm],cons[varNm]) => cons[varNm].
  resolveCopies(_,[]) => [].
  resolveCopies(Mp,[V,..Vs]) => [resolveCopy(Mp,V),..resolveCopies(Mp,Vs)].

  copyProp:(multi[insOp],map[varNm,varNm]) => multi[insOp].
  copyProp([],_) => [].
  copyProp([.iMv(D,S),..Ins],Mp) => valof{
    RS = resolveCopy(Mp,S);
    NMp = (D == RS ?? Mp || Mp[D->RS]);
    valis [.iMv(D,RS),..copyProp(Ins,NMp)]
  }
  copyProp([.iLbl(Lb,I),..Ins],Mp) => valof{
    if [I1] .= copyProp([I],Mp) then
      valis [.iLbl(Lb,I1),..copyProp(Ins,Mp)]
    else
      valis [.iLbl(Lb,I),..copyProp(Ins,Mp)]
  }
  copyProp([.iBlock(Ps,BI),..Ins],Mp) =>
    [.iBlock(Ps,copyProp(BI,Mp)),..copyProp(Ins,Mp)].
  copyProp([.iLoop(Ps,Is,BI),..Ins],Mp) =>
    [.iLoop(Ps,resolveCopies(Mp,Is),copyProp(BI,Mp)),..copyProp(Ins,Mp)].
  copyProp([.iTry(E,Tk,BI),..Ins],Mp) =>
    [.iTry(E,Tk,copyProp(BI,Mp)),..copyProp(Ins,Mp)].
  copyProp([.iCase(V,BI),..Ins],Mp) =>
    [.iCase(resolveCopy(Mp,V),copyProp(BI,Mp)),..copyProp(Ins,Mp)].
  copyProp([.iICase(V,BI),..Ins],Mp) =>
    [.iICase(resolveCopy(Mp,V),copyProp(BI,Mp)),..copyProp(Ins,Mp)].
  copyProp([.iIxCase(V,BI),..Ins],Mp) =>
    [.iIxCase(resolveCopy(Mp,V),copyProp(BI,Mp)),..copyProp(Ins,Mp)].
  copyProp([I,..Ins],Mp) => [rwCopyIns(I,Mp),..copyProp(Ins,Mp)].

  rwCopyIns:(insOp,map[varNm,varNm]) => insOp.
  rwCopyIns(I,Mp) => case I in {
    | .iCall(Lb,As) => .iCall(Lb,resolveCopies(Mp,As))
    | .iTCall(Lb,As) => .iTCall(Lb,resolveCopies(Mp,As))
    | .iOCall(O,As) => .iOCall(resolveCopy(Mp,O),resolveCopies(Mp,As))
    | .iTOCall(O,As) => .iTOCall(resolveCopy(Mp,O),resolveCopies(Mp,As))
    | .iEscape(E,D,As) => .iEscape(E,D,resolveCopies(Mp,As))
    | .iEscapeX(E,K,D,As) => .iEscapeX(E,resolveCopy(Mp,K),D,resolveCopies(Mp,As))
    | .iHalt(V) => .iHalt(resolveCopy(Mp,V))
    | .iAbort(L,V) => .iAbort(L,resolveCopy(Mp,V))
    | .iRet(V) => .iRet(resolveCopy(Mp,V))
    | .iThrow(K,V) => .iThrow(resolveCopy(Mp,K),resolveCopy(Mp,V))
    | .iPopTry(K) => .iPopTry(resolveCopy(Mp,K))
    | .iResult(Lb,As) => .iResult(Lb,resolveCopies(Mp,As))
    | .iLoopCont(Lb,As) => .iLoopCont(Lb,resolveCopies(Mp,As))
    | .iFiber(D,V) => .iFiber(D,resolveCopy(Mp,V))
    | .iSuspend(T,E) => .iSuspend(resolveCopy(Mp,T),resolveCopy(Mp,E))
    | .iResume(T,E) => .iResume(resolveCopy(Mp,T),resolveCopy(Mp,E))
    | .iBind(N,L,V) => .iBind(N,L,resolveCopy(Mp,V))
    | .iSG(G,V) => .iSG(G,resolveCopy(Mp,V))
    | .iLdSav(D,Lb,V) => .iLdSav(D,Lb,resolveCopy(Mp,V))
    | .iTstSav(D,V) => .iTstSav(D,resolveCopy(Mp,V))
    | .iStSav(D,S,V) => .iStSav(D,resolveCopy(Mp,S),resolveCopy(Mp,V))
    | .iCell(D,V) => .iCell(D,resolveCopy(Mp,V))
    | .iGet(D,V) => .iGet(D,resolveCopy(Mp,V))
    | .iAssign(T,V) => .iAssign(resolveCopy(Mp,T),resolveCopy(Mp,V))
    | .iCLbl(S,Lb,V) => .iCLbl(S,Lb,resolveCopy(Mp,V))
    | .iCChar(S,Lb,V) => .iCChar(S,Lb,resolveCopy(Mp,V))
    | .iCInt(S,Lb,V) => .iCInt(S,Lb,resolveCopy(Mp,V))
    | .iCFlt(S,Lb,V) => .iCFlt(S,Lb,resolveCopy(Mp,V))
    | .iCLit(S,Lb,V) => .iCLit(S,Lb,resolveCopy(Mp,V))
    | .iNth(D,Ix,V) => .iNth(D,Ix,resolveCopy(Mp,V))
    | .iStNth(T,Ix,V) => .iStNth(resolveCopy(Mp,T),Ix,resolveCopy(Mp,V))
    | .iIAbs(D,L) => .iIAbs(D,resolveCopy(Mp,L))
    | .iIAdd(D,L,R) => .iIAdd(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iISub(D,L,R) => .iISub(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iIMul(D,L,R) => .iIMul(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iIDiv(K,D,L,R) => .iIDiv(resolveCopy(Mp,K),D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iIMod(K,D,L,R) => .iIMod(resolveCopy(Mp,K),D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFAbs(D,L) => .iFAbs(D,resolveCopy(Mp,L))
    | .iFAdd(D,L,R) => .iFAdd(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFSub(D,L,R) => .iFSub(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFMul(D,L,R) => .iFMul(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFMAdd(D,A,B,C) => .iFMAdd(D,resolveCopy(Mp,A),resolveCopy(Mp,B),resolveCopy(Mp,C))
    | .iFDiv(K,D,L,R) => .iFDiv(resolveCopy(Mp,K),D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFMod(K,D,L,R) => .iFMod(resolveCopy(Mp,K),D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iIEq(D,L,R) => .iIEq(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iILt(D,L,R) => .iILt(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iIGe(D,L,R) => .iIGe(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iCEq(D,L,R) => .iCEq(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iCLt(D,L,R) => .iCLt(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iCGe(D,L,R) => .iCGe(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFEq(D,L,R) => .iFEq(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFLt(D,L,R) => .iFLt(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iFGe(D,L,R) => .iFGe(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iBNot(D,L) => .iBNot(D,resolveCopy(Mp,L))
    | .iBAnd(D,L,R) => .iBAnd(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iBOr(D,L,R) => .iBOr(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iBXor(D,L,R) => .iBXor(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iBLsl(D,L,R) => .iBLsl(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iBAsr(D,L,R) => .iBAsr(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iBLsr(D,L,R) => .iBLsr(D,resolveCopy(Mp,L),resolveCopy(Mp,R))
    | .iAlloc(Lb,D,As) => .iAlloc(Lb,D,resolveCopies(Mp,As))
    | .iClosure(Lb,D,F) => .iClosure(Lb,D,resolveCopy(Mp,F))
    | _ default => I
  }

  adjustEntry([.iEntry(As,Ls),..Ins],Lsx) => [.iEntry(As,Lsx),..Ins].
  adjustEntry([Op,..Ins],Cnt) => [Op,..adjustEntry(Ins,Cnt)].
}
