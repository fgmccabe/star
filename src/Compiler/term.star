star.compiler.term{
  import star.
  import star.topsort.
  import star.multi.

  import star.compiler.data.
  import star.compiler.decode.
  import star.compiler.encode.
  import star.compiler.errors.
  import star.compiler.location.
  import star.compiler.ltipe.
  import star.compiler.meta.
  import star.compiler.misc.
  import star.compiler.opts.
  import star.compiler.types.

  import star.pkg.

  public cExp ::= .cVoid(option[locn])
  | .cAnon(option[locn],ltipe)
  | .cUnrch(option[locn],ltipe)
  | .cVar(option[locn],cV)
  | .cCel(option[locn],cExp,ltipe)
  | .cGet(option[locn],cExp,ltipe)
  | .cInt(option[locn],integer)
  | .cChar(option[locn],char)
  | .cBig(option[locn],bigint)
  | .cFlt(option[locn],float)
  | .cString(option[locn],string)
  | .cTerm(option[locn],string,integer,cons[cExp])
  | .cNth(option[locn],cExp,integer,ltipe)
  | .cSetNth(option[locn],cExp,integer,cExp)
  | .cClos(option[locn],string,integer,cExp,ltipe)
  | .cSv(option[locn],ltipe)
  | .cSvDrf(option[locn],cExp,ltipe)
  | .cSvSet(option[locn],cExp,cExp)
  | .cCall(option[locn],string,cons[cExp],ltipe)
  | .cOCall(option[locn],cExp,cons[cExp],ltipe)
  | .cECall(option[locn],string,cons[cExp],ltipe)
  | .cXECall(option[locn],string,cons[cExp],ltipe,cExp)
  | .cSeq(option[locn],cExp,cExp)
  | .cCnj(option[locn],cExp,cExp)
  | .cDsj(option[locn],cExp,cExp)
  | .cNeg(option[locn],cExp)
  | .cCnd(option[locn],cExp,cExp,cExp)
  | .cLtt(option[locn],cV,cExp,cExp)
  | .cCase(option[locn],cExp,cons[cCase[cExp]],cExp,ltipe)
  | .cIxCase(option[locn],cExp,cons[cCase[cExp]],cExp,ltipe)
  | .cMatch(option[locn],cExp,cExp)
  | .cResum(option[locn],cExp,cExp,ltipe)
  | .cSusp(option[locn],cExp,cExp,ltipe)
  | .cRetyr(option[locn],cExp,cExp,ltipe)
  | .cVarNme(option[locn],string,cExp,cExp)
  | .cAbort(option[locn],string)
  | .cTry(option[locn],cExp,cExp,cExp,cExp,ltipe)
  | .cThrw(option[locn],cExp,cExp,ltipe)
  -- throw V resume F: fiber, token, thrown value
  | .cRsmThrw(option[locn],cExp,cExp,cExp,ltipe)
  | .cValof(option[locn],aAction,ltipe).

  public cV ::= .cV(string,ltipe).

  public all e ~~ cCase[e] ~> (option[locn],cExp,e).

  public aAction ::= .aNop(option[locn])
  | .aSeq(option[locn],aAction,aAction)
  | .aLbld(option[locn],string,aAction)
  | .aBreak(option[locn],string)
  | .aValis(option[locn],cExp)
  | .aDo(option[locn],cExp)
  | .aSetNth(option[locn],cExp,integer,cExp)
  | .aDefn(option[locn],cExp,cExp)
  | .aMatch(option[locn],cExp,cExp)
  | .aAsgn(option[locn],cExp,cExp)
  | .aCase(option[locn],cExp,cons[cCase[aAction]],aAction)
  | .aIxCase(option[locn],cExp,cons[cCase[aAction]],aAction)
  | .aIftte(option[locn],cExp,aAction,aAction)
  | .aWhile(option[locn],cExp,aAction)
  | .aTry(option[locn],aAction,cExp,cExp,aAction)
  | .aThrw(option[locn],cExp,cExp)
  | .aLtt(option[locn],cV,cExp,aAction)
  | .aVarNme(option[locn],string,cExp,aAction)
  | .aAbort(option[locn],string).

  public cDefn ::= .fnDef(option[locn],string,ltipe,cons[cV],cExp)
  | .prDef(option[locn],string,ltipe,cons[cV],aAction)
  | .glDef(option[locn],string,ltipe,cExp)
  | .tpDef(option[locn],tipe,typeRule,indexMap)
  | .lblDef(option[locn],termLbl,tipe,integer).

  public dispCrProg:(cons[cDefn])=>string.
  dispCrProg(Defs) => interleave(Defs//disp,".\n")*.

  public implementation display[cDefn] => {
    disp(Df) => dspDef(Df,.false,"  ").
  }

  public implementation format[cDefn] => {
    _format(D,F) where (ShTp,Depth) .= interpretFmt(F) => dspDef(D,ShTp,spaces(Depth))
  }

  interpretFmt("") => (.false,0).
  interpretFmt("t") => (.true,0).

  dspDef:(cDefn,boolean,string) => string.
  dspDef(Df,ShTp,Off) => case Df in {
    | .fnDef(_Lc,Nm,Tp,Args,Rep) =>
      "#(ShTp??"#(Nm)\:$(Tp)\n"||"")fn: #(Nm)(#(interleave(Args//disp,",")*)) => #(dspExp(Rep,ShTp,Off))"
    | .prDef(_Lc,Nm,Tp,Args,Act) =>
      "#(ShTp??"#(Nm)\:$(Tp)\n"||"")pr: #(Nm)(#(interleave(Args//disp,",")*)) => #(dspAct(Act,ShTp,Off))"
    | .glDef(_Lc,Nm,Tp,Rep) => "#(ShTp??"#(Nm)\:$(Tp)\n"||"")vr: #(Nm)=#(dspExp(Rep,ShTp,Off))"
    | .tpDef(_Lc,Tp,TpRl,Map) => "tp: $(TpRl) with $(Map)"
    | .lblDef(_Lc,Lbl,Tp,Ix) => "lb: $(Lbl)\:$(Tp)@$(Ix)"
  }

  public defName:(cDefn)=>string.
  defName(.fnDef(_Lc,Nm,_Tp,_Args,_Rep)) => "Fn: #(Nm)".
  defName(.prDef(_Lc,Nm,_Tp,_Args,_Act)) => "Pr: #(Nm)".
  defName(.glDef(_Lc,Nm,_Tp,_Rep)) => "Gb: #(Nm)".
  defName(.tpDef(_Lc,Tp,_Rl,_Map)) => "Tp: #(tpName(Tp))".
  defName(.lblDef(_Lc,Nm,_Tp,_Ix)) => "Lb: $(Nm)".

  dspExp:(cExp,boolean,string) => string.
  dspExp(Exp,ShTp,Off) => case Exp in {
    | .cVoid(_) => "void"
    | .cAnon(_,Tp) => "_#(ShTp??disp(Tp)||"")"
    | .cUnrch(_,_) => "unreachable"
    | .cVar(_,.cV(V,Tp)) => "%#(V)"++(ShTp??":$(Tp)"||"")
    | .cInt(_,Ix) => disp(Ix)
    | .cChar(_,Ix) => disp(Ix)
    | .cBig(_,Ix) => disp(Ix)
    | .cFlt(_,Dx) => disp(Dx)
    | .cString(_,Sx) => disp(Sx)
    | .cCall(_,Op,As,Tp) => "#(Op)(#(dsplyExps(As,ShTp,Off)*))#(ShTp??":$(Tp)"||"")"
    | .cOCall(_,Op,As,Tp) => "#(pDspExp(Op,ShTp,Off))°(#(dsplyExps(As,ShTp,Off)*))#(ShTp??":$(Tp)"||"")"
    | .cECall(_,Op,As,Tp) => "ε#(Op)(#(dsplyExps(As,ShTp,Off)*))#(ShTp??":$(Tp)"||"")"
    | .cXECall(_,Op,As,Tp,Tk) => "ε#(Op)(#(dsplyExps(As,ShTp,Off)*))#(ShTp??":$(Tp)"||"") via #(dspExp(Tk,ShTp,Off))"
    | .cTerm(_,Op,_,As) where isTplLbl(Op) => "(#(dsplyExps(As,ShTp,Off)*))"
    | .cTerm(_,Op,Ix,As) => ".#(Op)[$(Ix)](#(dsplyExps(As,ShTp,Off)*))"
    | .cNth(_,O,Ix,Tp) => "#(dspExp(O,ShTp,Off)).$(Ix)#(ShTp??":$(Tp)"||"")"
    | .cSetNth(_,O,Ix,E) => "(#(dspExp(O,ShTp,Off)).$(Ix) <- #(dspExp(E,ShTp,Off)))"
    | .cClos(_,Nm,Ar,Fr,Tp) => "<#(Nm)/$(Ar)\:#(dspExp(Fr,ShTp,Off))>#(ShTp??":$(Tp)"||"")"
    | .cCel(_,E,Tp) => "ref #(dspExp(E,ShTp,Off))#(ShTp??":$(Tp)"||"")"
    | .cGet(_,E,Tp) => "#(dspExp(E,ShTp,Off))!#(ShTp??":$(Tp)"||"")"
    | .cSv(_,Tp) => "^$(Tp)"
    | .cSvDrf(_,E,_) => "#(dspExp(E,ShTp,Off))^"
    | .cSvSet(_,E,V) => "#(dspExp(E,ShTp,Off))<-#(dspExp(V,ShTp,Off))"
    | .cLtt(_,V,D,I) => valof{
      Off2=Off++"  ";
      valis "let $(V) = #(dspExp(D,ShTp,Off2)) in\n#(Off2)#(dspExp(I,ShTp,Off2))"
    }
    | .cCase(_,E,Cs,D,Tp)  =>
      "case #(dspExp(E,ShTp,Off)) in {#(dspCases(Cs,dspExp,ShTp,Off++"  ")*)\n#(Off)} else #(dspExp(D,ShTp,Off))#(ShTp??":$(Tp)"||"")"
    | .cIxCase(_,E,Cs,D,Tp)  =>
      "index #(dspExp(E,ShTp,Off)) in {#(dspCases(Cs,dspExp,ShTp,Off++"  ")*)\n#(Off)} else #(dspExp(D,ShTp,Off))"
    | .cMatch(_,P,E) => "#(dspExp(P,ShTp,Off)).=#(dspExp(E,ShTp,Off))"
    | .cCnj(_,L,R) => "#(dspExp(L,ShTp,Off)) && #(dspExp(R,ShTp,Off))"
    | .cDsj(_,L,R) => "(#(dspExp(L,ShTp,Off)) || #(dspExp(R,ShTp,Off)))"
    | .cCnd(_,T,L,R) => valof{
      Off2=Off++"  ";
      valis "(#(dspExp(T,ShTp,Off)) ?? #(dspExp(L,ShTp,Off2)) ||\n #(Off2)#(dspExp(R,ShTp,Off2)))"
    }
    | .cNeg(_,R) => "~#(dspExp(R,ShTp,Off))"
    | .cSeq(Lc,L,R) => "{#(dspSeq(.cSeq(Lc,L,R),ShTp,Off++"  "))}"
    | .cResum(_,P,E,_) => "#(dspExp(P,ShTp,Off)) resume #(dspExp(E,ShTp,Off))"
    | .cSusp(_,P,E,_) => "#(dspExp(P,ShTp,Off)) suspend #(dspExp(E,ShTp,Off))"
    | .cRetyr(_,P,E,_) => "#(dspExp(P,ShTp,Off)) retire #(dspExp(E,ShTp,Off))"
    | .cVarNme(_,Nm,V,E) => "<var #(Nm) = #(dspExp(V,ShTp,Off)) in #(dspExp(E,ShTp,Off))>"
    | .cAbort(_,M) => "abort #(M)"
    | .cTry(_,B,Tk,E,H,_)=>
      "(try [#(dspExp(Tk,ShTp,Off))] #(dspExp(B,ShTp,Off)) catch $(E) in #(dspExp(H,ShTp,Off)))"
    | .cThrw(_,Tk,E,_) => "throw [#(dspExp(Tk,ShTp,Off))] #(dspExp(E,ShTp,Off))"
    | .cRsmThrw(_,F,Tk,E,_) =>
      "throw [#(dspExp(Tk,ShTp,Off))] #(dspExp(E,ShTp,Off)) resume #(dspExp(F,ShTp,Off))"
    | .cValof(_,A,_) => "valof #(dspAct(A,ShTp,Off))"
  }

  pDspExp:(cExp,boolean,string) => string.
  pDspExp(E,ShTp,Off) where needParens(E) => "(#(dspExp(E,ShTp,Off)))".
  pDspExp(E,ShTp,Off) default => "#(dspExp(E,ShTp,Off))".

  needParens(.cLtt(_,_,_,_)) => .true.
  needParens(.cOCall(_,_,_,_)) => .true.
  needParens(.cCnj(_,_,_)) => .true.
  needParens(.cCnj(_,_,_)) => .true.
  needParens(.cDsj(_,_,_)) => .true.
  needParens(.cNeg(_,_)) => .true.
  needParens(.cCnd(_,_,_,_)) => .true.
  needParens(.cVarNme(_,_,_,_)) => .true.
  needParens(.cCase(_,_,_,_,_)) => .true.
  needParens(.cIxCase(_,_,_,_,_)) => .true.
  needParens(.cTry(_,_,_,_,_,_)) => .true.
  needParens(_) default => .false.

  dspAct:(aAction,boolean,string)=>string.
  dspAct(Act,ShTp,Off) => case Act in {
    | .aNop(_) => "{}"
    | .aSeq(_,L,R) => valof{
      Off2=Off++"  ";
      valis "{ #(dspAct(L,ShTp,Off2)); #(dspActSeq(R,ShTp,Off2)) }"
    }
    | .aLbld(_,Lb,A) => "#(Lb) : #(dspAct(A,ShTp,Off))"
    | .aBreak(_,Lb) => "break #(Lb)"
    | .aValis(_,E) => "valis #(dspExp(E,ShTp,Off))"
    | .aDo(_,E) => "do #(dspExp(E,ShTp,Off))"
    | .aSetNth(_,T,Ix,V) => "update #(dspExp(T,ShTp,Off))[$(Ix)] <- #(dspExp(V,ShTp,Off))"
    | .aDefn(_,P,E) => "#(dspExp(P,ShTp,Off)) = #(dspExp(E,ShTp,Off))"
    | .aMatch(_,P,E) => "#(dspExp(P,ShTp,Off)) = #(dspExp(E,ShTp,Off))"
    | .aAsgn(_,P,E) => "#(dspExp(P,ShTp,Off)) := #(dspExp(E,ShTp,Off))"
    | .aCase(_,E,Cs,Df) =>
      "case (#(dspExp(E,ShTp,Off))) in {#(dspCases(Cs,dspAct,ShTp,Off++"  ")*)\n#(Off)} else #(dspAct(Df,ShTp,Off))"
    | .aIxCase(_,E,Cs,Df) =>
      "index (#(dspExp(E,ShTp,Off))) in {#(dspCases(Cs,dspAct,ShTp,Off++"  ")*)\n#(Off)} else #(dspAct(Df,ShTp,Off))"
    | .aIftte(_,C,T,E) => valof{
      Off2=Off++"  ";
      valis "if #(dspExp(C,ShTp,Off)) then\n#(Off2)#(dspAct(T,ShTp,Off2)) else\n#(Off2)#(dspAct(E,ShTp,Off2))"
    }
    | .aWhile(_,C,A) => valof{
      Off2=Off++"  ";
      valis "while #(dspExp(C,ShTp,Off)) do#(dspAct(A,ShTp,Off2))"
    }
    | .aTry(_,B,Tk,V,H) => "{ try [#(dspExp(Tk,ShTp,Off))] #(dspAct(B,ShTp,Off)) catch $(V) in #(dspAct(H,ShTp,Off))}"
    | .aThrw(_,Tk,E) => "throw [#(dspExp(Tk,ShTp,Off))] #(dspExp(E,ShTp,Off))"
    | .aLtt(_,V,D,I) => valof{
      Off2=Off++"  ";
      valis "let $(V) = #(dspExp(D,ShTp,Off2)) in\n#(Off2)#(dspAct(I,ShTp,Off2))"
    }
    | .aVarNme(_,N,V,A) => "<vars #(N) = #(dspExp(V,ShTp,Off)) in #(dspAct(A,ShTp,Off))>"
    | .aAbort(_,M) => "abort #(M)"
  }

  dspActSeq(.aSeq(_,L,R),ShTp,Off) => "\n#(Off)#(dspAct(L,ShTp,Off));#(dspActSeq(R,ShTp,Off))".
  dspActSeq(A,ShTp,Off) => dspAct(A,ShTp,Off).

  dspCases:all e ~~ (cons[cCase[e]],(e,boolean,string)=>string,boolean,string)=>cons[string].
  dspCases(Cs,F,ShTp,Off) =>
    (Cs//((_,P,V))=>"\n#(Off)| #(dspExp(P,ShTp,Off))=>#(F(V,ShTp,Off))").

  dsplyExps(Es,ShTp,Off) => interleave(Es//(E)=>"#(dspExp(E,ShTp,Off))",", ").

  dspSeq(.cSeq(_,L,R),ShTp,Off) => "#(dspSeq(L,ShTp,Off));#(dspSeq(R,ShTp,Off))".
  dspSeq(T,ShTp,Off) => dspExp(T,ShTp,Off).

  public mcTpl:(option[locn],cons[cExp]) => cExp.
  mcTpl(Lc,Args) => .cTerm(Lc,tplLbl(size(Args)),0,Args).

  public mcSome:(option[locn],cExp) => cExp.
  mcSome(Lc,Arg) => .cTerm(Lc,"some",1,[Arg]).

  public mcNone:(option[locn]) => cExp.
  mcNone(Lc) => .cTerm(Lc,"none",0,[]).

  public contract all e ~~ rewrite[e] ::= {
    rewrite:(e,(cExp)=>option[cExp])=>e
  }

  public rwVar:(map[string,cExp])=>(cExp)=>option[cExp].
  rwVar(M) => let{
    test(.cVar(_,.cV(Nm,_))) => M[Nm].
    test(_) => .none.
  } in test.

  public implementation equality[cV] => {
    .cV(N1,T1) == .cV(N2,T2) => N1==N2.
  }

  public implementation hashable[cV] => {
    hash(.cV(N,T)) => hash(N).
  }

  /*
    eqTerm/eqAct: fold E1 into a comparator (cExp/aAction)=>boolean closed over
    E1, then apply it to E2, turns binary tree-equality into a unary fold.
  */

  eqAlgebra:treeAlgebra[(),(cExp)=>boolean,(aAction)=>boolean].
  eqAlgebra = treeAlgebra{
    onVoid(_,_)=>(X2)=>(.cVoid(_).=X2).
    onAnon(_,_,T1)=>(X2)=>(.cAnon(_,T2).=X2 && T1==T2).
    onUnrch(_,_,T1)=>(X2)=>(.cUnrch(_,T2).=X2 && T1==T2).
    onVar(_,_,V1)=>(X2)=>(.cVar(_,V2).=X2 && V1==V2).
    onCel(_,_,ECmp,_)=>(X2)=>(.cCel(_,T2,_).=X2 && ECmp(T2)).
    onGet(_,_,ECmp,_)=>(X2)=>(.cGet(_,T2,_).=X2 && ECmp(T2)).
    onInt(_,_,N1)=>(X2)=>(.cInt(_,N2).=X2 && N1==N2).
    onChar(_,_,C1)=>(X2)=>(.cChar(_,C2).=X2 && C1==C2).
    onBig(_,_,N1)=>(X2)=>(.cBig(_,N2).=X2 && N1==N2).
    onFlt(_,_,D1)=>(X2)=>(.cFlt(_,D2).=X2 && D1==D2).
    onString(_,_,S1)=>(X2)=>(.cString(_,S2).=X2 && S1==S2).
    onSv(_,_,_)=>(X2)=>(.cSv(_,_).=X2).
    onTerm(_,_,S1,Ix,ArgCmps)=>(X2)=>(.cTerm(_,S2,Ix,A2).=X2 && S1==S2 && eqsWith(ArgCmps,A2)).
    onNth(_,_,RCmp,F1,_)=>(X2)=>(.cNth(_,R2,F2,_).=X2 && RCmp(R2) && F1==F2).
    onSetNth(_,_,RCmp,Ix1,VCmp)=>(X2)=>(.cSetNth(_,R2,Ix2,V2).=X2 && RCmp(R2) && Ix1==Ix2 && VCmp(V2)).
    onClos(_,_,L1,A1,FCmp,_)=>(X2)=>(.cClos(_,L2,A2,F2,_).=X2 && L1==L2 && A1==A2 && FCmp(F2)).
    onSvDrf(_,_,TCmp,_)=>(X2)=>(.cSvDrf(_,T2,_).=X2 && TCmp(T2)).
    onSvSet(_,_,TCmp,VCmp)=>(X2)=>(.cSvSet(_,T2,V2).=X2 && TCmp(T2) && VCmp(V2)).
    onCall(_,_,S1,ArgCmps,_)=>(X2)=>(.cCall(_,S2,A2,_).=X2 && S1==S2 && eqsWith(ArgCmps,A2)).
    onOCall(_,_,OpCmp,ArgCmps,_)=>(X2)=>(.cOCall(_,S2,A2,_).=X2 && OpCmp(S2) && eqsWith(ArgCmps,A2)).
    onECall(_,_,S1,ArgCmps,_)=>(X2)=>(.cECall(_,S2,A2,_).=X2 && S1==S2 && eqsWith(ArgCmps,A2)).
    onXECall(_,_,S1,ArgCmps,_,TkCmp)=>(X2)=>(.cXECall(_,S2,A2,_,K2).=X2 && S1==S2 && eqsWith(ArgCmps,A2) && TkCmp(K2)).
    onSeq(_,_,LCmp,RCmp)=>(X2)=>(.cSeq(_,L2,R2).=X2 && LCmp(L2) && RCmp(R2)).
    onCnj(_,_,LCmp,RCmp)=>(X2)=>(.cCnj(_,L2,R2).=X2 && LCmp(L2) && RCmp(R2)).
    onDsj(_,_,LCmp,RCmp)=>(X2)=>(.cDsj(_,L2,R2).=X2 && LCmp(L2) && RCmp(R2)).
    onNeg(_,_,RCmp)=>(X2)=>(.cNeg(_,R2).=X2 && RCmp(R2)).
    onCnd(_,_,TCmp,LCmp,RCmp)=>(X2)=>(.cCnd(_,T2,L2,R2).=X2 && TCmp(T2) && LCmp(L2) && RCmp(R2)).
    onLtt(_,_,V1,DCmp,ECmp)=>(X2)=>(.cLtt(_,V2,D2,E2).=X2 && V1==V2 && DCmp(D2) && ECmp(E2)).
    onCase(_,_,SelCmp,Cases,DfltCmp,_)=>(X2)=>(.cCase(_,S2,C2,D2,_).=X2 && SelCmp(S2) && eqCasesE(Cases,C2) && DfltCmp(D2)).
    onIxCase(_,_,SelCmp,Cases,DfltCmp,_)=>(X2)=>(.cIxCase(_,S2,C2,D2,_).=X2 && SelCmp(S2) && eqCasesE(Cases,C2) && DfltCmp(D2)).
    onMatch(_,_,PCmp,VCmp)=>(X2)=>(.cMatch(_,P2,V2).=X2 && VCmp(V2) && PCmp(P2)).
    onResum(_,_,PCmp,VCmp,_)=>(X2)=>(.cResum(_,P2,V2,_).=X2 && VCmp(V2) && PCmp(P2)).
    onSusp(_,_,PCmp,VCmp,_)=>(X2)=>(.cSusp(_,P2,V2,_).=X2 && VCmp(V2) && PCmp(P2)).
    onRetyr(_,_,PCmp,VCmp,_)=>(X2)=>(.cRetyr(_,P2,V2,_).=X2 && VCmp(V2) && PCmp(P2)).
    onVarNme(_,_,N1,VCmp,BCmp)=>(X2)=>(.cVarNme(_,N2,V2,B2).=X2 && N1==N2 && VCmp(V2) && BCmp(B2)).
    onAbort(_,_,M1)=>(X2)=>(.cAbort(_,M2).=X2 && M1==M2).
    onTry(_,_,MCmp,KCmp,ECmp,HCmp,_)=>(X2)=>(.cTry(_,M2,K2,E2,H2,_).=X2 && MCmp(M2) && KCmp(K2) && ECmp(E2) && HCmp(H2)).
    onThrw(_,_,KCmp,SCmp,_)=>(X2)=>(.cThrw(_,K2,S2,_).=X2 && KCmp(K2) && SCmp(S2)).
    onRsmThrw(_,_,FCmp,KCmp,ECmp,_)=>(X2)=>
      (.cRsmThrw(_,F2,K2,E2,_).=X2 && FCmp(F2) && KCmp(K2) && ECmp(E2)).
    onValof(_,_,ACmp,_)=>(X2)=>(.cValof(_,A2,_).=X2 && ACmp(A2)).

    onANop(_,_)=>(X2)=>(.aNop(_).=X2).
    onASeq(_,_,LCmp,RCmp)=>(X2)=>(.aSeq(_,L2,R2).=X2 && LCmp(L2) && RCmp(R2)).
    onALbld(_,_,L1,ACmp)=>(X2)=>(.aLbld(_,L2,Ac2).=X2 && L1==L2 && ACmp(Ac2)).
    onABreak(_,_,L1)=>(X2)=>(.aBreak(_,L2).=X2 && L1==L2).
    onAValis(_,_,ECmp)=>(X2)=>(.aValis(_,E2).=X2 && ECmp(E2)).
    onADo(_,_,ECmp)=>(X2)=>(.aDo(_,E2).=X2 && ECmp(E2)).
    onASetNth(_,_,VCmp,Ix1,TCmp)=>(X2)=>(.aSetNth(_,V2,Ix2,T2).=X2 && VCmp(V2) && Ix1==Ix2 && TCmp(T2)).
    onADefn(_,_,C1,C2)=>(X2)=>(.aDefn(_,E2,V2).=X2 && C1(E2) && C2(V2)).
    onAMatch(_,_,C1,C2)=>(X2)=>(.aMatch(_,E2,V2).=X2 && C1(E2) && C2(V2)).
    onAAsgn(_,_,C1,C2)=>(X2)=>(.aAsgn(_,E2,V2).=X2 && C1(E2) && C2(V2)).
    onACase(_,_,SCmp,Cs,DCmp)=>(X2)=>(.aCase(_,S2,C2,D2).=X2 && SCmp(S2) && eqCasesA(Cs,C2) && DCmp(D2)).
    onAIxCase(_,_,SCmp,Cs,DCmp)=>(X2)=>(.aIxCase(_,S2,C2,D2).=X2 && SCmp(S2) && eqCasesA(Cs,C2) && DCmp(D2)).
    onAIftte(_,_,CCmp,LCmp,RCmp)=>(X2)=>(.aIftte(_,C2,L2,R2).=X2 && CCmp(C2) && LCmp(L2) && RCmp(R2)).
    onAWhile(_,_,CCmp,LCmp)=>(X2)=>(.aWhile(_,C2,L2).=X2 && CCmp(C2) && LCmp(L2)).
    onATry(_,_,MCmp,KCmp,ECmp,HCmp)=>(X2)=>(.aTry(_,M2,K2,E2,H2).=X2 && MCmp(M2) && KCmp(K2) && ECmp(E2) && HCmp(H2)).
    onAThrw(_,_,KCmp,ECmp)=>(X2)=>(.aThrw(_,K2,E2).=X2 && KCmp(K2) && ECmp(E2)).
    onALtt(_,_,V1,DCmp,ACmp)=>(X2)=>(.aLtt(_,V2,D2,Ac2).=X2 && V1==V2 && DCmp(D2) && ACmp(Ac2)).
    onAVarNme(_,_,N1,VCmp,ACmp)=>(X2)=>(.aVarNme(_,N2,V2,Ac2).=X2 && N1==N2 && VCmp(V2) && ACmp(Ac2)).
    onAAbort(_,_,M1)=>(X2)=>(.aAbort(_,M2).=X2 && M1==M2).

    extendLtt(Nv,_)=>Nv.
    onRaw(_,_)=>.none.
    onARaw(_,_)=>.none.
    }.

  eqsWith:(cons[(cExp)=>boolean],cons[cExp]) => boolean.
  eqsWith(Cmps,Es2) => case Cmps in {
    | [] => isEmpty(Es2)
    | [Cmp,..Rest] => case Es2 in {
        | [E2,..Rest2] => Cmp(E2) && eqsWith(Rest,Rest2)
        | _ default => .false
      }
  }.

  eqCasesE:(cons[cCase[cExp]],cons[cCase[cExp]]) => boolean.
  eqCasesE(Cs1,Cs2) => case Cs1 in {
    | [] => isEmpty(Cs2)
    | [(_,Ptn1,Rep1),..Rest1] => case Cs2 in {
        | [(_,Ptn2,Rep2),..Rest2] =>
          foldExp(Ptn1,(),eqAlgebra)(Ptn2) && foldExp(Rep1,(),eqAlgebra)(Rep2) && eqCasesE(Rest1,Rest2)
        | _ default => .false
      }
    | _ default => .false
  }.

  eqCasesA:(cons[cCase[aAction]],cons[cCase[aAction]]) => boolean.
  eqCasesA(Cs1,Cs2) => case Cs1 in {
    | [] => isEmpty(Cs2)
    | [(_,Ptn1,Rep1),..Rest1] => case Cs2 in {
        | [(_,Ptn2,Rep2),..Rest2] =>
          foldExp(Ptn1,(),eqAlgebra)(Ptn2) && foldAct(Rep1,(),eqAlgebra)(Rep2) && eqCasesA(Rest1,Rest2)
        | _ default => .false
      }
    | _ default => .false
  }.

  eqTerm:(cExp,cExp) => boolean.
  eqTerm(E1,E2) => foldExp(E1,(),eqAlgebra)(E2).

  eqAct:(aAction,aAction) => boolean.
  eqAct(A1,A2) => foldAct(A1,(),eqAlgebra)(A2).

  public implementation equality[cExp] => {
    X == Y => eqTerm(X,Y)
  }

  public implementation equality[aAction] => {
    X == Y => eqAct(X,Y)
  }

  public implementation hasLoc[cExp] => {
    locOf(Tr) => case Tr in {
      | .cVoid(Lc) => Lc
      | .cAnon(Lc,_) => Lc
      | .cUnrch(Lc,_) => Lc
      | .cVar(Lc,_) => Lc
      | .cInt(Lc,_) => Lc
      | .cBig(Lc,_) => Lc
      | .cChar(Lc,_) => Lc
      | .cFlt(Lc,_) => Lc
      | .cString(Lc,_) => Lc
      | .cNth(Lc,_,_,_) => Lc
      | .cSetNth(Lc,_,_,_) => Lc
      | .cTerm(Lc,_,_,_) => Lc
      | .cClos(Lc,_,_,_,_) => Lc
      | .cSv(Lc,_) => Lc
      | .cSvDrf(Lc,_,_) => Lc
      | .cSvSet(Lc,_,_) => Lc
      | .cCel(Lc,_,_) => Lc
      | .cGet(Lc,_,_) => Lc
      | .cMatch(Lc,_,_) => Lc
      | .cLtt(Lc,_,_,_) => Lc
      | .cCase(Lc,_,_,_,_) => Lc
      | .cIxCase(Lc,_,_,_,_) => Lc
      | .cCall(Lc,_,_,_)=>Lc
      | .cOCall(Lc,_,_,_)=>Lc
      | .cECall(Lc,_,_,_)=>Lc
      | .cXECall(Lc,_,_,_,_)=>Lc
      | .cSeq(Lc,_,_) => Lc
      | .cCnj(Lc,_,_) => Lc
      | .cDsj(Lc,_,_) => Lc
      | .cNeg(Lc,_) => Lc
      | .cCnd(Lc,_,_,_) => Lc
      | .cAbort(Lc,_) => Lc
      | .cResum(Lc,_,_,_) => Lc
      | .cSusp(Lc,_,_,_) => Lc
      | .cRetyr(Lc,_,_,_) => Lc
      | .cVarNme(Lc,_,_,_) => Lc
      | .cTry(Lc,_,_,_,_,_) => Lc
      | .cThrw(Lc,_,_,_) => Lc
      | .cRsmThrw(Lc,_,_,_,_) => Lc
      | .cValof(Lc,_,_) => Lc
    }
  }

  public implementation hasType[cExp->>ltipe] => let{.
    tpOf(Tr) => case Tr in {
      | .cVoid(_) => .vdTipe
      | .cAnon(_,Tp) => Tp
      | .cUnrch(_,Tp) => Tp
      | .cVar(_,V) => typeOf(V)
      | .cInt(_,_) => .int64
      | .cBig(_,_) => .ptr
      | .cChar(_,_) => .uni
      | .cFlt(_,_) => .flt64
      | .cString(_,_) => .ptr
      | .cTerm(_,_,_,_) => .ptr
      | .cClos(_,_,_,_,Tp) => Tp
      | .cSv(_,Tp) => Tp
      | .cSvDrf(_,_,Tp) => Tp
      | .cSvSet(_,_,Vl) => tpOf(Vl)
      | .cCel(_,_,Tp) => Tp
      | .cGet(_,_,Tp) => Tp
      | .cCall(_,_,_,Tp) => Tp
      | .cOCall(_,_,_,Tp) => Tp
      | .cECall(_,_,_,Tp) => Tp
      | .cXECall(_,_,_,Tp,_) => Tp
      | .cThrw(_,_,_,Tp) => Tp
      | .cRsmThrw(_,_,_,_,Tp) => Tp
      | .cNth(_,_,_,Tp) => Tp
      | .cSetNth(_,T,_,_) => tpOf(T)
      | .cSeq(_,_,R) => tpOf(R)
      | .cCnj(_,_,_) => .bool
      | .cDsj(_,_,_) => .bool
      | .cNeg(_,_) => .bool
      | .cLtt(_,_,_,E) => tpOf(E)
      | .cCase(_,_,_,_,Tp) => Tp
      | .cIxCase(_,_,_,_,Tp) => Tp
      | .cCnd(_,_,L,_) => tpOf(L)
      | .cMatch(_,_,_) => .bool
      | .cResum(_,_,_,T) => T
      | .cSusp(_,_,_,T) => T
      | .cRetyr(_,_,_,T) => T
      | .cTry(_,_,_,_,_,T) => T
      | .cValof(_,_,T) => T
      | .cAbort(_,_) => .vdTipe
      | .cVarNme(_,_,_,E) => tpOf(E)
    }
  .} in {
    typeOf = tpOf
  }

  public implementation hasType[cV->>ltipe] => {
    typeOf(.cV(_,Tp)) => Tp.
  }

  public implementation display[cExp] => {
    disp(T) => dspExp(T,.false,"")
  }

  public implementation format[cExp] => {
    _format(T,F) where (ShTp,Depth) .= interpretFmt(F) => dspExp(T,ShTp,spaces(Depth)).
  }

  public implementation display[cV] => {
    disp(.cV(Nm,Tp)) => "%#(Nm)".
  }

  public implementation hasLoc[aAction] => {
    locOf(Ac) => case Ac in {
      | .aNop(Lc) => Lc
      | .aSeq(Lc,_,_) => Lc
      | .aLbld(Lc,_,_) => Lc
      | .aBreak(Lc,_) => Lc
      | .aValis(Lc,_) => Lc
      | .aDo(Lc,_) => Lc
      | .aSetNth(Lc,_,_,_) => Lc
      | .aDefn(Lc,_,_) => Lc
      | .aMatch(Lc,_,_) => Lc
      | .aAsgn(Lc,_,_) => Lc
      | .aCase(Lc,_,_,_) => Lc
      | .aIxCase(Lc,_,_,_) => Lc
      | .aIftte(Lc,_,_,_) => Lc
      | .aWhile(Lc,_,_) => Lc
      | .aTry(Lc,_,_,_,_) => Lc
      | .aThrw(Lc,_,_) => Lc
      | .aLtt(Lc,_,_,_) => Lc
      | .aVarNme(Lc,_,_,_) => Lc
      | .aAbort(Lc,_) => Lc
    }
  }

  public implementation display[aAction] => {
    disp(A) => dspAct(A,.false,"")
  }

  public implementation raises exception |= coercion[cExp,data] => {.
    _coerce(Tr) => case Tr in {
      | .cInt(_,Ix) => .intgr(Ix)
      | .cBig(_,Ix) => .bigi(Ix)
      | .cChar(_,Cx) => .chr(Cx)
      | .cFlt(_,Dx) => .flot(Dx)
      | .cString(_,Sx) => .strg(Sx)
      | .cVoid(_) => .symb(.tLbl("void",0))
      | .cInt(_,Ix) => .intgr(Ix)
      | .cTerm(_,Nm,_,Args) where NArgs .= mapArgs(Args,[]) => .term(Nm,NArgs)
      | .cClos(_,L,A,F,Tp) where NF .= _coerce(F) => .clos(.tLbl(L,A),NF,Tp)
      | _ default => throw .exception("Cannot coerce $(Tr) to data")
    }.

    private mapArgs:raises exception |= (cons[cExp],cons[data]) =>
      cons[data].
    mapArgs([],So) => reverse(So).
    mapArgs([A,..As],So) where NA.=_coerce(A) => mapArgs(As,[NA,..So]).
  .}

  public implementation coercion[locn,cExp] => {
    _coerce(Lc) where .locn(Nm,Line,Col,Off,Len).=Lc &&
	OLc .= .some(Lc) =>
      mcTpl(OLc,[.cString(OLc,Nm),
	    .cInt(OLc,Line),.cInt(OLc,Col),.cInt(OLc,Off),.cInt(OLc,Len)])
  }

  dropVar:(string,(cExp)=>option[cExp])=>(cExp)=>option[cExp].
  dropVar(Nm,Tst) => let{
    test(.cVar(_,.cV(Nm,_))) => .none.
    test(T) default => Tst(T)
  } in test.

  public implementation rewrite[cExp] => {
    rewrite(E,F) => rwTerm(E,F).
  }

  public implementation rewrite[aAction] => {
    rewrite(E,F) => rwAct(E,F).
  }

  public rewriteTerm:(cExp,(cExp)=>option[cExp])=>cExp.
  rewriteTerm(T,F) => rwTerm(T,F).

  public rewriteTerms:all e ~~ rewrite[e] |= (cons[e],(cExp)=>option[cExp])=>cons[e].
  rewriteTerms(Els,F) => (Els//(E)=>rewrite(E,F)).

  -- Catamorphism over cExp/aAction: one field per constructor,
  --   written once here instead of once per walker.

  public all env,r,ra ~~ treeAlgebra[env,r,ra] ::= treeAlgebra{
    onVoid   : (env,option[locn]) => r.
    onAnon   : (env,option[locn],ltipe) => r.
    onUnrch  : (env,option[locn],ltipe) => r.
    onVar    : (env,option[locn],cV) => r.
    onCel    : (env,option[locn],r,ltipe) => r.
    onGet    : (env,option[locn],r,ltipe) => r.
    onInt    : (env,option[locn],integer) => r.
    onChar   : (env,option[locn],char) => r.
    onBig    : (env,option[locn],bigint) => r.
    onFlt    : (env,option[locn],float) => r.
    onString : (env,option[locn],string) => r.
    onTerm   : (env,option[locn],string,integer,cons[r]) => r.
    onNth    : (env,option[locn],r,integer,ltipe) => r.
    onSetNth : (env,option[locn],r,integer,r) => r.
    onClos   : (env,option[locn],string,integer,r,ltipe) => r.
    onSv     : (env,option[locn],ltipe) => r.
    onSvDrf  : (env,option[locn],r,ltipe) => r.
    onSvSet  : (env,option[locn],r,r) => r.
    onCall   : (env,option[locn],string,cons[r],ltipe) => r.
    onOCall  : (env,option[locn],r,cons[r],ltipe) => r.
    onECall  : (env,option[locn],string,cons[r],ltipe) => r.
    onXECall : (env,option[locn],string,cons[r],ltipe,r) => r.
    onSeq    : (env,option[locn],r,r) => r.
    onCnj    : (env,option[locn],r,r) => r.
    onDsj    : (env,option[locn],r,r) => r.
    onNeg    : (env,option[locn],r) => r.
    onCnd    : (env,option[locn],r,r,r) => r.
    onLtt    : (env,option[locn],cV,r,r) => r.
    onCase   : (env,option[locn],r,cons[cCase[cExp]],r,ltipe) => r.
    onIxCase : (env,option[locn],r,cons[cCase[cExp]],r,ltipe) => r.
    onMatch  : (env,option[locn],r,r) => r.
    onResum  : (env,option[locn],r,r,ltipe) => r.
    onSusp   : (env,option[locn],r,r,ltipe) => r.
    onRetyr  : (env,option[locn],r,r,ltipe) => r.
    onVarNme : (env,option[locn],string,r,r) => r.
    onAbort  : (env,option[locn],string) => r.
    onTry    : (env,option[locn],r,r,r,r,ltipe) => r.
    onThrw   : (env,option[locn],r,r,ltipe) => r.
    onRsmThrw: (env,option[locn],r,r,r,ltipe) => r.
    onValof  : (env,option[locn],ra,ltipe) => r.

    onANop   : (env,option[locn]) => ra.
    onASeq   : (env,option[locn],ra,ra) => ra.
    onALbld  : (env,option[locn],string,ra) => ra.
    onABreak : (env,option[locn],string) => ra.
    onAValis : (env,option[locn],r) => ra.
    onADo    : (env,option[locn],r) => ra.
    onASetNth: (env,option[locn],r,integer,r) => ra.
    onADefn  : (env,option[locn],r,r) => ra.
    onAMatch : (env,option[locn],r,r) => ra.
    onAAsgn  : (env,option[locn],r,r) => ra.
    onACase  : (env,option[locn],r,cons[cCase[aAction]],ra) => ra.
    onAIxCase: (env,option[locn],r,cons[cCase[aAction]],ra) => ra.
    onAIftte : (env,option[locn],r,ra,ra) => ra.
    onAWhile : (env,option[locn],r,ra) => ra.
    onATry   : (env,option[locn],ra,r,r,ra) => ra.
    onAThrw  : (env,option[locn],r,r) => ra.
    onALtt   : (env,option[locn],cV,r,ra) => ra.
    onAVarNme: (env,option[locn],string,r,ra) => ra.
    onAAbort : (env,option[locn],string) => ra.

    extendLtt: (env,cV) => env.

    /* Escape hatch: a .some(Rp) return short-circuits foldExp/foldAct straight to Rp
    */

    onRaw : (env,cExp) => option[r].
    onARaw: (env,aAction) => option[ra].
    }.

  public foldExp:all env,r,ra ~~ (cExp,env,treeAlgebra[env,r,ra]) => r.
  foldExp(Trm,Nv,Alg) => Ov ?= Alg.onRaw(Nv,Trm) ?? Ov || case Trm in {
    | .cVoid(Lc) => Alg.onVoid(Nv,Lc)
    | .cAnon(Lc,Tp) => Alg.onAnon(Nv,Lc,Tp)
    | .cUnrch(Lc,Tp) => Alg.onUnrch(Nv,Lc,Tp)
    | .cVar(Lc,V) => Alg.onVar(Nv,Lc,V)
    | .cCel(Lc,E,Tp) => Alg.onCel(Nv,Lc,foldExp(E,Nv,Alg),Tp)
    | .cGet(Lc,E,Tp) => Alg.onGet(Nv,Lc,foldExp(E,Nv,Alg),Tp)
    | .cInt(Lc,Ix) => Alg.onInt(Nv,Lc,Ix)
    | .cChar(Lc,Cx) => Alg.onChar(Nv,Lc,Cx)
    | .cBig(Lc,Ix) => Alg.onBig(Nv,Lc,Ix)
    | .cFlt(Lc,Dx) => Alg.onFlt(Nv,Lc,Dx)
    | .cString(Lc,Sx) => Alg.onString(Nv,Lc,Sx)
    | .cTerm(Lc,Op,Ix,Args) => Alg.onTerm(Nv,Lc,Op,Ix,foldExps(Args,Nv,Alg))
    | .cNth(Lc,R,Ix,Tp) => Alg.onNth(Nv,Lc,foldExp(R,Nv,Alg),Ix,Tp)
    | .cSetNth(Lc,R,Ix,E) => Alg.onSetNth(Nv,Lc,foldExp(R,Nv,Alg),Ix,foldExp(E,Nv,Alg))
    | .cClos(Lc,L,A,F,Tp) => Alg.onClos(Nv,Lc,L,A,foldExp(F,Nv,Alg),Tp)
    | .cSv(Lc,Tp) => Alg.onSv(Nv,Lc,Tp)
    | .cSvDrf(Lc,E,Tp) => Alg.onSvDrf(Nv,Lc,foldExp(E,Nv,Alg),Tp)
    | .cSvSet(Lc,E,V) => Alg.onSvSet(Nv,Lc,foldExp(E,Nv,Alg),foldExp(V,Nv,Alg))
    | .cCall(Lc,Op,Args,Tp) => Alg.onCall(Nv,Lc,Op,foldExps(Args,Nv,Alg),Tp)
    | .cOCall(Lc,Op,Args,Tp) => Alg.onOCall(Nv,Lc,foldExp(Op,Nv,Alg),foldExps(Args,Nv,Alg),Tp)
    | .cECall(Lc,Op,Args,Tp) => Alg.onECall(Nv,Lc,Op,foldExps(Args,Nv,Alg),Tp)
    | .cXECall(Lc,Op,Args,Tp,Tk) => Alg.onXECall(Nv,Lc,Op,foldExps(Args,Nv,Alg),Tp,foldExp(Tk,Nv,Alg))
    | .cSeq(Lc,L,R) => Alg.onSeq(Nv,Lc,foldExp(L,Nv,Alg),foldExp(R,Nv,Alg))
    | .cCnj(Lc,L,R) => Alg.onCnj(Nv,Lc,foldExp(L,Nv,Alg),foldExp(R,Nv,Alg))
    | .cDsj(Lc,L,R) => Alg.onDsj(Nv,Lc,foldExp(L,Nv,Alg),foldExp(R,Nv,Alg))
    | .cNeg(Lc,R) => Alg.onNeg(Nv,Lc,foldExp(R,Nv,Alg))
    | .cCnd(Lc,G,L,R) => Alg.onCnd(Nv,Lc,foldExp(G,Nv,Alg),foldExp(L,Nv,Alg),foldExp(R,Nv,Alg))
    | .cLtt(Lc,V,D,E) => Alg.onLtt(Nv,Lc,V,foldExp(D,Nv,Alg),foldExp(E,Alg.extendLtt(Nv,V),Alg))
    | .cCase(Lc,Sel,Cases,Dflt,Tp) =>
      Alg.onCase(Nv,Lc,foldExp(Sel,Nv,Alg),Cases,foldExp(Dflt,Nv,Alg),Tp)
    | .cIxCase(Lc,Sel,Cases,Dflt,Tp) =>
      Alg.onIxCase(Nv,Lc,foldExp(Sel,Nv,Alg),Cases,foldExp(Dflt,Nv,Alg),Tp)
    | .cMatch(Lc,P,E) => Alg.onMatch(Nv,Lc,foldExp(P,Nv,Alg),foldExp(E,Nv,Alg))
    | .cResum(Lc,T,M,Tp) => Alg.onResum(Nv,Lc,foldExp(T,Nv,Alg),foldExp(M,Nv,Alg),Tp)
    | .cSusp(Lc,T,M,Tp) => Alg.onSusp(Nv,Lc,foldExp(T,Nv,Alg),foldExp(M,Nv,Alg),Tp)
    | .cRetyr(Lc,T,M,Tp) => Alg.onRetyr(Nv,Lc,foldExp(T,Nv,Alg),foldExp(M,Nv,Alg),Tp)
    | .cVarNme(Lc,N,V,E) => Alg.onVarNme(Nv,Lc,N,foldExp(V,Nv,Alg),foldExp(E,Nv,Alg))
    | .cAbort(Lc,Ms) => Alg.onAbort(Nv,Lc,Ms)
    | .cTry(Lc,B,Tk,E,H,Tp) => Alg.onTry(Nv,Lc,foldExp(B,Nv,Alg),foldExp(Tk,Nv,Alg),foldExp(E,Nv,Alg),foldExp(H,Nv,Alg),Tp)
    | .cThrw(Lc,Tk,E,Tp) => Alg.onThrw(Nv,Lc,foldExp(Tk,Nv,Alg),foldExp(E,Nv,Alg),Tp)
    | .cRsmThrw(Lc,F,Tk,E,Tp) =>
      Alg.onRsmThrw(Nv,Lc,foldExp(F,Nv,Alg),foldExp(Tk,Nv,Alg),foldExp(E,Nv,Alg),Tp)
    | .cValof(Lc,A,Tp) => Alg.onValof(Nv,Lc,foldAct(A,Nv,Alg),Tp)
  }.

  foldExps:all env,r,ra ~~ (cons[cExp],env,treeAlgebra[env,r,ra]) => cons[r].
  foldExps(Es,Nv,Alg) => (Es//(E)=>foldExp(E,Nv,Alg)).

  foldCasesE:all env,r,ra ~~ (cons[cCase[cExp]],env,treeAlgebra[env,r,ra]) => cons[cCase[r]].
  foldCasesE(Cs,Nv,Alg) => (Cs//((Lc,Ptn,Rep))=>(Lc,Ptn,foldExp(Rep,Nv,Alg))).

  public foldAct:all env,r,ra ~~ (aAction,env,treeAlgebra[env,r,ra]) => ra.
  foldAct(Ac,Nv,Alg) => Ov ?= Alg.onARaw(Nv,Ac) ?? Ov || case Ac in {
    | .aNop(Lc) => Alg.onANop(Nv,Lc)
    | .aSeq(Lc,L,R) => Alg.onASeq(Nv,Lc,foldAct(L,Nv,Alg),foldAct(R,Nv,Alg))
    | .aLbld(Lc,L,A) => Alg.onALbld(Nv,Lc,L,foldAct(A,Nv,Alg))
    | .aBreak(Lc,L) => Alg.onABreak(Nv,Lc,L)
    | .aValis(Lc,E) => Alg.onAValis(Nv,Lc,foldExp(E,Nv,Alg))
    | .aDo(Lc,E) => Alg.onADo(Nv,Lc,foldExp(E,Nv,Alg))
    | .aSetNth(Lc,V,Ix,E) => Alg.onASetNth(Nv,Lc,foldExp(V,Nv,Alg),Ix,foldExp(E,Nv,Alg))
    | .aDefn(Lc,V,E) => Alg.onADefn(Nv,Lc,foldExp(V,Nv,Alg),foldExp(E,Nv,Alg))
    | .aMatch(Lc,V,E) => Alg.onAMatch(Nv,Lc,foldExp(V,Nv,Alg),foldExp(E,Nv,Alg))
    | .aAsgn(Lc,V,E) => Alg.onAAsgn(Nv,Lc,foldExp(V,Nv,Alg),foldExp(E,Nv,Alg))
    | .aCase(Lc,G,Cs,D) => Alg.onACase(Nv,Lc,foldExp(G,Nv,Alg),Cs,foldAct(D,Nv,Alg))
    | .aIxCase(Lc,G,Cs,D) => Alg.onAIxCase(Nv,Lc,foldExp(G,Nv,Alg),Cs,foldAct(D,Nv,Alg))
    | .aIftte(Lc,C,L,R) => Alg.onAIftte(Nv,Lc,foldExp(C,Nv,Alg),foldAct(L,Nv,Alg),foldAct(R,Nv,Alg))
    | .aWhile(Lc,C,B) => Alg.onAWhile(Nv,Lc,foldExp(C,Nv,Alg),foldAct(B,Nv,Alg))
    | .aTry(Lc,B,Tk,E,Hs) => Alg.onATry(Nv,Lc,foldAct(B,Nv,Alg),foldExp(Tk,Nv,Alg),foldExp(E,Nv,Alg),foldAct(Hs,Nv,Alg))
    | .aThrw(Lc,Tk,E) => Alg.onAThrw(Nv,Lc,foldExp(Tk,Nv,Alg),foldExp(E,Nv,Alg))
    | .aLtt(Lc,V,D,A) => Alg.onALtt(Nv,Lc,V,foldExp(D,Nv,Alg),foldAct(A,Alg.extendLtt(Nv,V),Alg))
    | .aVarNme(Lc,N,V,E) => Alg.onAVarNme(Nv,Lc,N,foldExp(V,Nv,Alg),foldAct(E,Nv,Alg))
    | .aAbort(Lc,Ms) => Alg.onAAbort(Nv,Lc,Ms)
  }.

  foldCasesA:all env,r,ra ~~ (cons[cCase[aAction]],env,treeAlgebra[env,r,ra]) => cons[cCase[ra]].
  foldCasesA(Cs,Nv,Alg) => (Cs//((Lc,Ptn,Rep))=>(Lc,Ptn,foldAct(Rep,Nv,Alg))).

  public identityAlgebra:all env ~~ treeAlgebra[env,cExp,aAction].
  identityAlgebra = treeAlgebra{
    onVoid(_,Lc)=>.cVoid(Lc).
    onAnon(_,Lc,Tp)=>.cAnon(Lc,Tp).
    onUnrch(_,Lc,Tp)=>.cUnrch(Lc,Tp).
    onVar(_,Lc,V)=>.cVar(Lc,V).
    onCel(_,Lc,E,Tp)=>.cCel(Lc,E,Tp).
    onGet(_,Lc,E,Tp)=>.cGet(Lc,E,Tp).
    onInt(_,Lc,Ix)=>.cInt(Lc,Ix).
    onChar(_,Lc,Cx)=>.cChar(Lc,Cx).
    onBig(_,Lc,Ix)=>.cBig(Lc,Ix).
    onFlt(_,Lc,Dx)=>.cFlt(Lc,Dx).
    onString(_,Lc,Sx)=>.cString(Lc,Sx).
    onTerm(_,Lc,Op,Ix,Args)=>.cTerm(Lc,Op,Ix,Args).
    onNth(_,Lc,R,Ix,Tp)=>.cNth(Lc,R,Ix,Tp).
    onSetNth(_,Lc,R,Ix,E)=>.cSetNth(Lc,R,Ix,E).
    onClos(_,Lc,L,A,F,Tp)=>.cClos(Lc,L,A,F,Tp).
    onSv(_,Lc,Tp)=>.cSv(Lc,Tp).
    onSvDrf(_,Lc,E,Tp)=>.cSvDrf(Lc,E,Tp).
    onSvSet(_,Lc,E,V)=>.cSvSet(Lc,E,V).
    onCall(_,Lc,Op,Args,Tp)=>.cCall(Lc,Op,Args,Tp).
    onOCall(_,Lc,Op,Args,Tp)=>.cOCall(Lc,Op,Args,Tp).
    onECall(_,Lc,Op,Args,Tp)=>.cECall(Lc,Op,Args,Tp).
    onXECall(_,Lc,Op,Args,Tp,Tk)=>.cXECall(Lc,Op,Args,Tp,Tk).
    onSeq(_,Lc,L,R)=>.cSeq(Lc,L,R).
    onCnj(_,Lc,L,R)=>.cCnj(Lc,L,R).
    onDsj(_,Lc,L,R)=>.cDsj(Lc,L,R).
    onNeg(_,Lc,R)=>.cNeg(Lc,R).
    onCnd(_,Lc,G,L,R)=>.cCnd(Lc,G,L,R).
    onLtt(_,Lc,V,D,E)=>.cLtt(Lc,V,D,E).
    onCase(Nv,Lc,Sel,Cases,Dflt,Tp)=>.cCase(Lc,Sel,foldCasesE(Cases,Nv,identityAlgebra),Dflt,Tp).
    onIxCase(Nv,Lc,Sel,Cases,Dflt,Tp)=>.cIxCase(Lc,Sel,foldCasesE(Cases,Nv,identityAlgebra),Dflt,Tp).
    onMatch(_,Lc,P,E)=>.cMatch(Lc,P,E).
    onResum(_,Lc,T,M,Tp)=>.cResum(Lc,T,M,Tp).
    onSusp(_,Lc,T,M,Tp)=>.cSusp(Lc,T,M,Tp).
    onRetyr(_,Lc,T,M,Tp)=>.cRetyr(Lc,T,M,Tp).
    onVarNme(_,Lc,N,V,E)=>.cVarNme(Lc,N,V,E).
    onAbort(_,Lc,Ms)=>.cAbort(Lc,Ms).
    onTry(_,Lc,B,Tk,E,H,Tp)=>.cTry(Lc,B,Tk,E,H,Tp).
    onThrw(_,Lc,Tk,E,Tp)=>.cThrw(Lc,Tk,E,Tp).
    onRsmThrw(_,Lc,F,Tk,E,Tp)=>.cRsmThrw(Lc,F,Tk,E,Tp).
    onValof(_,Lc,A,Tp)=>.cValof(Lc,A,Tp).

    onANop(_,Lc)=>.aNop(Lc).
    onASeq(_,Lc,L,R)=>.aSeq(Lc,L,R).
    onALbld(_,Lc,L,A)=>.aLbld(Lc,L,A).
    onABreak(_,Lc,L)=>.aBreak(Lc,L).
    onAValis(_,Lc,E)=>.aValis(Lc,E).
    onADo(_,Lc,E)=>.aDo(Lc,E).
    onASetNth(_,Lc,V,Ix,E)=>.aSetNth(Lc,V,Ix,E).
    onADefn(_,Lc,V,E)=>.aDefn(Lc,V,E).
    onAMatch(_,Lc,V,E)=>.aMatch(Lc,V,E).
    onAAsgn(_,Lc,V,E)=>.aAsgn(Lc,V,E).
    onACase(Nv,Lc,G,Cs,D)=>.aCase(Lc,G,foldCasesA(Cs,Nv,identityAlgebra),D).
    onAIxCase(Nv,Lc,G,Cs,D)=>.aIxCase(Lc,G,foldCasesA(Cs,Nv,identityAlgebra),D).
    onAIftte(_,Lc,C,L,R)=>.aIftte(Lc,C,L,R).
    onAWhile(_,Lc,C,B)=>.aWhile(Lc,C,B).
    onATry(_,Lc,B,Tk,E,Hs)=>.aTry(Lc,B,Tk,E,Hs).
    onAThrw(_,Lc,Tk,E)=>.aThrw(Lc,Tk,E).
    onALtt(_,Lc,V,D,A)=>.aLtt(Lc,V,D,A).
    onAVarNme(_,Lc,N,V,E)=>.aVarNme(Lc,N,V,E).
    onAAbort(_,Lc,Ms)=>.aAbort(Lc,Ms).

    extendLtt(Nv,_)=>Nv.
    onRaw(_,_)=>.none.
    onARaw(_,_)=>.none.
    }.

  /* rwTerm/rwAct: replace matching variables with replacement expression */
  public rewriteAlgebra:treeAlgebra[(cExp)=>option[cExp],cExp,aAction].
  rewriteAlgebra = treeAlgebra{
    onVoid(_,Lc)=>.cVoid(Lc).
    onAnon(_,Lc,Tp)=>.cAnon(Lc,Tp).
    onUnrch(_,Lc,Tp)=>.cUnrch(Lc,Tp).
    onVar(Tst,Lc,V)=>Vl?=Tst(.cVar(Lc,V)) ?? Vl || .cVar(Lc,V).
    onCel(_,Lc,E,Tp)=>.cCel(Lc,E,Tp).
    onGet(_,Lc,E,Tp)=>.cGet(Lc,E,Tp).
    onInt(_,Lc,Ix)=>.cInt(Lc,Ix).
    onChar(_,Lc,Cx)=>.cChar(Lc,Cx).
    onBig(_,Lc,Ix)=>.cBig(Lc,Ix).
    onFlt(_,Lc,Dx)=>.cFlt(Lc,Dx).
    onString(_,Lc,Sx)=>.cString(Lc,Sx).
    onTerm(_,Lc,Op,Ix,Args)=>.cTerm(Lc,Op,Ix,Args).
    onNth(_,Lc,R,Ix,Tp)=>.cNth(Lc,R,Ix,Tp).
    onSetNth(_,Lc,R,Ix,E)=>.cSetNth(Lc,R,Ix,E).
    onClos(_,Lc,L,A,F,Tp)=>.cClos(Lc,L,A,F,Tp).
    onSv(_,Lc,Tp)=>.cSv(Lc,Tp).
    onSvDrf(_,Lc,E,Tp)=>.cSvDrf(Lc,E,Tp).
    onSvSet(_,Lc,E,V)=>.cSvSet(Lc,E,V).
    onCall(_,Lc,Op,Args,Tp)=>.cCall(Lc,Op,Args,Tp).
    onOCall(_,Lc,Op,Args,Tp)=>.cOCall(Lc,Op,Args,Tp).
    onECall(_,Lc,Op,Args,Tp)=>.cECall(Lc,Op,Args,Tp).
    onXECall(_,Lc,Op,Args,Tp,Tk)=>.cXECall(Lc,Op,Args,Tp,Tk).
    onSeq(_,Lc,L,R)=>.cSeq(Lc,L,R).
    onCnj(_,Lc,L,R)=>.cCnj(Lc,L,R).
    onDsj(_,Lc,L,R)=>.cDsj(Lc,L,R).
    onNeg(_,Lc,R)=>.cNeg(Lc,R).
    onCnd(_,Lc,G,L,R)=>.cCnd(Lc,G,L,R).
    onLtt(_,Lc,V,D,E)=>.cLtt(Lc,V,D,E).
    onCase(Tst,Lc,Sel,Cases,Dflt,Tp)=>.cCase(Lc,Sel,rwCasesE(Cases,Tst),Dflt,Tp).
    onIxCase(Tst,Lc,Sel,Cases,Dflt,Tp)=>.cIxCase(Lc,Sel,rwCasesE(Cases,Tst),Dflt,Tp).
    onMatch(_,Lc,P,E)=>.cMatch(Lc,P,E).
    onResum(_,Lc,T,M,Tp)=>.cResum(Lc,T,M,Tp).
    onSusp(_,Lc,T,M,Tp)=>.cSusp(Lc,T,M,Tp).
    onRetyr(_,Lc,T,M,Tp)=>.cRetyr(Lc,T,M,Tp).
    onVarNme(_,Lc,N,V,E)=>.cVarNme(Lc,N,V,E).
    onAbort(_,Lc,Ms)=>.cAbort(Lc,Ms).
    onTry(_,Lc,B,Tk,E,H,Tp)=>.cTry(Lc,B,Tk,E,H,Tp).
    onThrw(_,Lc,Tk,E,Tp)=>.cThrw(Lc,Tk,E,Tp).
    onRsmThrw(_,Lc,F,Tk,E,Tp)=>.cRsmThrw(Lc,F,Tk,E,Tp).
    onValof(_,Lc,A,Tp)=>.cValof(Lc,A,Tp).

    onANop(_,Lc)=>.aNop(Lc).
    onASeq(_,Lc,L,R)=>.aSeq(Lc,L,R).
    onALbld(_,Lc,L,A)=>.aLbld(Lc,L,A).
    onABreak(_,Lc,L)=>.aBreak(Lc,L).
    onAValis(_,Lc,E)=>.aValis(Lc,E).
    onADo(_,Lc,E)=>.aDo(Lc,E).
    onASetNth(_,Lc,V,Ix,E)=>.aSetNth(Lc,V,Ix,E).
    onADefn(_,Lc,V,E)=>.aDefn(Lc,V,E).
    onAMatch(_,Lc,V,E)=>.aMatch(Lc,V,E).
    onAAsgn(_,Lc,V,E)=>.aAsgn(Lc,V,E).
    onACase(Tst,Lc,G,Cs,D)=>.aCase(Lc,G,rwCasesA(Cs,Tst),D).
    onAIxCase(Tst,Lc,G,Cs,D)=>.aIxCase(Lc,G,rwCasesA(Cs,Tst),D).
    onAIftte(_,Lc,C,L,R)=>.aIftte(Lc,C,L,R).
    onAWhile(_,Lc,C,B)=>.aWhile(Lc,C,B).
    onATry(_,Lc,B,Tk,E,Hs)=>.aTry(Lc,B,Tk,E,Hs).
    onAThrw(_,Lc,Tk,E)=>.aThrw(Lc,Tk,E).
    onALtt(_,Lc,V,D,A)=>.aLtt(Lc,V,D,A).
    onAVarNme(_,Lc,N,V,E)=>.aVarNme(Lc,N,V,E).
    onAAbort(_,Lc,Ms)=>.aAbort(Lc,Ms).

    extendLtt(Tst,V)=>dropVar(cName(V),Tst).
    onRaw(_,_)=>.none.
    onARaw(_,_)=>.none.
    }.

  rwCasesE:(cons[cCase[cExp]],(cExp)=>option[cExp]) => cons[cCase[cExp]].
  rwCasesE(Cs,Tst) => (Cs//((Lc,Ptn,Rep))=>(Lc,foldExp(Ptn,Tst,rewriteAlgebra),foldExp(Rep,Tst,rewriteAlgebra))).

  rwCasesA:(cons[cCase[aAction]],(cExp)=>option[cExp]) => cons[cCase[aAction]].
  rwCasesA(Cs,Tst) => (Cs//((Lc,Ptn,Rep))=>(Lc,foldExp(Ptn,Tst,rewriteAlgebra),foldAct(Rep,Tst,rewriteAlgebra))).

  rwTerm:(cExp,(cExp)=>option[cExp]) => cExp.
  rwTerm(E,Tst) => foldExp(E,Tst,rewriteAlgebra).

  rwAct:(aAction,(cExp)=>option[cExp]) => aAction.
  rwAct(A,Tst) => foldAct(A,Tst,rewriteAlgebra).

  public implementation measured[cDefn->>integer] => {
    [|.fnDef(_,_,_,_,Vl)|] => termCnt(Vl).
    [|.prDef(_,_,_,_,Act)|] => actCnt(Act).
    [|.glDef(_,_,_,Vl)|] => termCnt(Vl).
    [|.tpDef(_,_,_,_)|] => 0.
    [|.lblDef(_,_,_,_)|] => 0.
  }

  /* termCnt/actCnt: using treeAlgebra[(),integer,integer]  */
  termCnt:(cExp) => integer.
  termCnt(E) => foldExp(E,(),countAlgebra).

  actCnt:(aAction) => integer.
  actCnt(A) => foldAct(A,(),countAlgebra).

  sum1:(cons[integer]) => integer.
  sum1(Ns) => foldLeft((N,Cx)=>N+Cx,1,Ns).

  sum0:(cons[integer]) => integer.
  sum0(Ns) => foldLeft((N,Cx)=>N+Cx,0,Ns).

  caseSumE:(cons[cCase[cExp]],(),integer) => integer.
  caseSumE(Cs,Nv,Base) => foldLeft(((_,Ptn,Rep),Cx)=>termCnt(Ptn)+foldExp(Rep,Nv,countAlgebra)+1+Cx,Base,Cs).

  caseSumA:(cons[cCase[aAction]],(),integer) => integer.
  caseSumA(Cs,Nv,Base) => foldLeft(((_,Ptn,Rep),Cx)=>termCnt(Ptn)+foldAct(Rep,Nv,countAlgebra)+1+Cx,Base,Cs).

  countAlgebra:treeAlgebra[(),integer,integer].
  countAlgebra = treeAlgebra{
    onVoid(_,_)=>1. onAnon(_,_,_)=>1. onUnrch(_,_,_)=>1. onVar(_,_,_)=>1.
    onInt(_,_,_)=>1. onChar(_,_,_)=>1. onBig(_,_,_)=>1. onFlt(_,_,_)=>1.
    onString(_,_,_)=>1. onSv(_,_,_)=>1. onAbort(_,_,_)=>1.

    onCel(_,_,E,_)=>sum1([E]).
    onGet(_,_,E,_)=>sum1([E]).
    onTerm(_,_,_,_,As)=>sum1(As).
    onNth(_,_,R,_,_)=>sum1([R]).
    onSetNth(_,_,R,_,E)=>sum1([R,E]).
    onClos(_,_,_,_,F,_)=>sum1([F]).
    onSvDrf(_,_,E,_)=>sum1([E]).
    onSvSet(_,_,E,V)=>sum1([E,V]).
    onCall(_,_,_,As,_)=>sum1(As).
    onOCall(_,_,Op,As,_)=>sum1([Op,..As]).
    onECall(_,_,_,As,_)=>sum1(As).
    onXECall(_,_,_,As,_,Tk)=>sum1([Tk,..As]).
    onThrw(_,_,Tk,E,_)=>sum1([Tk,E]).
    onRsmThrw(_,_,F,Tk,E,_)=>sum1([F,Tk,E]).
    onSeq(_,_,L,R)=>sum0([L,R]).
    onCnj(_,_,L,R)=>sum1([L,R]).
    onDsj(_,_,L,R)=>sum1([L,R]).
    onNeg(_,_,R)=>sum1([R]).
    onCnd(_,_,G,L,R)=>sum1([G,L,R]).
    onLtt(_,_,_,D,E)=>sum1([D,E]).
    onCase(Nv,_,Sel,Cases,Dflt,_)=>caseSumE(Cases,Nv,Sel)+Dflt+1.
    onIxCase(Nv,_,Sel,Cases,Dflt,_)=>caseSumE(Cases,Nv,Sel)+Dflt+1.
    onMatch(_,_,P,E)=>sum1([P,E]).
    onResum(_,_,T,M,_)=>sum1([T,M]).
    onSusp(_,_,T,M,_)=>sum1([T,M]).
    onRetyr(_,_,T,M,_)=>sum1([T,M]).
    onVarNme(_,_,_,_,E)=>sum1([E]).
    onTry(_,_,B,Tk,_,H,_)=>sum1([B,Tk,H]).
    onValof(_,_,A,_)=>A.

    onANop(_,_)=>1. onABreak(_,_,_)=>1. onAAbort(_,_,_)=>1.
    onALbld(_,_,_,A)=>A.
    onASeq(_,_,L,R)=>sum0([L,R]).
    onAValis(_,_,E)=>sum1([E]).
    onADo(_,_,E)=>E.
    onASetNth(_,_,V,_,E)=>sum1([V,E]).
    onADefn(_,_,_,E)=>sum1([E]).
    onAMatch(_,_,V,E)=>sum1([V,E]).
    onAAsgn(_,_,V,E)=>sum1([V,E]).
    onACase(Nv,_,G,Cs,D)=>caseSumA(Cs,Nv,G)+D+1.
    onAIxCase(Nv,_,G,Cs,D)=>caseSumA(Cs,Nv,G)+D+1.
    onAIftte(_,_,C,L,R)=>sum1([C,L,R]).
    onAWhile(_,_,C,B)=>sum1([C,B]).
    onATry(_,_,B,Tk,_,Hs)=>sum1([B,Tk,Hs]).
    onAThrw(_,_,Tk,E)=>sum1([Tk,E]).
    onALtt(_,_,_,D,A)=>sum1([D,A]).
    onAVarNme(_,_,_,_,E)=>E.

    extendLtt(Nv,_)=>Nv.
    onRaw(_,_)=>.none.
    onARaw(_,_)=>.none.
    }.

  public freshenE:(cExp,map[termLbl,cExp])=>cExp.
  freshenE(E,Mp) => foldExp(E,[Mp],frshnAlgebra).

  scope ~> cons[map[termLbl,cExp]].

  hasBinding:(termLbl,scope) => option[cExp].
  hasBinding(_,[]) => .none.
  hasBinding(V,[M,.._]) where Vl ?= M[V] => .some(Vl).
  hasBinding(V,[_,..Ms]) => hasBinding(V,Ms).

  newVars:(set[cV],scope) => scope.
  newVars(Vrs,[Mp,..Ms]) => let{
    def:(cV,map[termLbl,cExp]) => map[termLbl,cExp].
    def(V,M) where Nm .= lName(V) => (_ ?= M[Nm] ?? M || M[Nm->newVar(V)]).
  } in [foldLeft(def,Mp,Vrs),..Ms].

  public newVar(.cV(Nm,Tp)) => .cVar(.none,.cV(genId(Nm),Tp)).

  pushScope:(scope) => scope.
  pushScope(Sc) => [[],..Sc].

  public lName:(cV) => termLbl.
  lName(.cV(Nm,_)) => .tLbl(Nm,0).

  public vName:(cV) => string.
  vName(.cV(Nm,_)) => Nm.

  public freshenA:(aAction,map[termLbl,cExp])=>aAction.
  freshenA(A,Mp) => foldAct(A,[Mp],frshnAlgebra).

  /* frshnE/frshnA: freshen an expression with new variables */

  frshnAlgebra:treeAlgebra[scope,cExp,aAction].
  frshnAlgebra = treeAlgebra{
    onVoid(_,Lc)=>.cVoid(Lc).
    onAnon(_,Lc,Tp)=>.cAnon(Lc,Tp).
    onUnrch(_,Lc,Tp)=>.cUnrch(Lc,Tp).
    onVar(Sc,Lc,V)=>(Rp?=hasBinding(lName(V),Sc) ?? Rp || .cVar(Lc,V)).
    onCel(_,Lc,E,Tp)=>.cCel(Lc,E,Tp).
    onGet(_,Lc,E,Tp)=>.cGet(Lc,E,Tp).
    onInt(_,Lc,Ix)=>.cInt(Lc,Ix).
    onChar(_,Lc,Cx)=>.cChar(Lc,Cx).
    onBig(_,Lc,Ix)=>.cBig(Lc,Ix).
    onFlt(_,Lc,Dx)=>.cFlt(Lc,Dx).
    onString(_,Lc,Sx)=>.cString(Lc,Sx).
    onTerm(_,Lc,Op,Ix,Args)=>.cTerm(Lc,Op,Ix,Args).
    onNth(_,Lc,R,Ix,Tp)=>.cNth(Lc,R,Ix,Tp).
    onSetNth(_,Lc,R,Ix,E)=>.cSetNth(Lc,R,Ix,E).
    onClos(_,Lc,L,A,F,Tp)=>.cClos(Lc,L,A,F,Tp).
    onSv(_,Lc,Tp)=>.cSv(Lc,Tp).
    onSvDrf(_,Lc,E,Tp)=>.cSvDrf(Lc,E,Tp).
    onSvSet(_,Lc,E,V)=>.cSvSet(Lc,E,V).
    onCall(_,Lc,Op,Args,Tp)=>.cCall(Lc,Op,Args,Tp).
    onOCall(_,Lc,Op,Args,Tp)=>.cOCall(Lc,Op,Args,Tp).
    onECall(_,Lc,Op,Args,Tp)=>.cECall(Lc,Op,Args,Tp).
    onXECall(_,Lc,Op,Args,Tp,Tk)=>.cXECall(Lc,Op,Args,Tp,Tk).
    onSeq(_,Lc,L,R)=>.cSeq(Lc,L,R).
    onCnj(_,Lc,L,R)=>.cCnj(Lc,L,R).
    onDsj(_,Lc,L,R)=>.cDsj(Lc,L,R).
    onNeg(_,Lc,R)=>.cNeg(Lc,R).
    onCnd(_,Lc,G,L,R)=>.cCnd(Lc,G,L,R).
    onLtt(_,Lc,V,D,E)=>.cLtt(Lc,V,D,E).
    onCase(Sc,Lc,Sel,Cases,Dflt,Tp)=>.cCase(Lc,Sel,frshnCasesE(Cases,Sc),Dflt,Tp).
    onIxCase(Sc,Lc,Sel,Cases,Dflt,Tp)=>.cIxCase(Lc,Sel,frshnCasesE(Cases,Sc),Dflt,Tp).
    onMatch(_,Lc,P,E)=>.cMatch(Lc,P,E).
    onResum(_,Lc,T,M,Tp)=>.cResum(Lc,T,M,Tp).
    onSusp(_,Lc,T,M,Tp)=>.cSusp(Lc,T,M,Tp).
    onRetyr(_,Lc,T,M,Tp)=>.cRetyr(Lc,T,M,Tp).
    onVarNme(_,Lc,N,V,E)=>.cVarNme(Lc,N,V,E).
    onAbort(_,Lc,Ms)=>.cAbort(Lc,Ms).
    onTry(_,Lc,B,Tk,E,H,Tp)=>.cTry(Lc,B,Tk,E,H,Tp).
    onThrw(_,Lc,Tk,E,Tp)=>.cThrw(Lc,Tk,E,Tp).
    onRsmThrw(_,Lc,F,Tk,E,Tp)=>.cRsmThrw(Lc,F,Tk,E,Tp).
    onValof(_,Lc,A,Tp)=>.cValof(Lc,A,Tp).

    onANop(_,Lc)=>.aNop(Lc).
    onASeq(_,Lc,L,R)=>.aSeq(Lc,L,R).
    onALbld(_,Lc,L,A)=>.aLbld(Lc,L,A).
    onABreak(_,Lc,L)=>.aBreak(Lc,L).
    onAValis(_,Lc,E)=>.aValis(Lc,E).
    onADo(_,Lc,E)=>.aDo(Lc,E).
    onASetNth(_,Lc,V,Ix,E)=>.aSetNth(Lc,V,Ix,E).
    onADefn(_,Lc,V,E)=>.aDefn(Lc,V,E).
    onAMatch(_,Lc,V,E)=>.aMatch(Lc,V,E).
    onAAsgn(_,Lc,V,E)=>.aAsgn(Lc,V,E).
    onACase(Sc,Lc,G,Cs,D)=>.aCase(Lc,G,frshnCasesA(Cs,Sc),D).
    onAIxCase(Sc,Lc,G,Cs,D)=>.aIxCase(Lc,G,frshnCasesA(Cs,Sc),D).
    onAIftte(_,Lc,C,L,R)=>.aIftte(Lc,C,L,R).
    onAWhile(_,Lc,C,B)=>.aWhile(Lc,C,B).
    onATry(_,Lc,B,Tk,E,Hs)=>.aTry(Lc,B,Tk,E,Hs).
    onAThrw(_,Lc,Tk,E)=>.aThrw(Lc,Tk,E).
    onALtt(_,Lc,V,D,A)=>.aLtt(Lc,V,D,A).
    onAVarNme(_,Lc,N,V,E)=>.aVarNme(Lc,N,V,E).
    onAAbort(_,Lc,Ms)=>.aAbort(Lc,Ms).

    -- shadow V with itself so an outer Mp entry of the same name can't leak
    -- into the body; onLtt never sees this scope, so V can't be renamed here.
    extendLtt(Sc,V)=>[[][lName(V)->.cVar(.none,V)],..Sc].
    onRaw=frshnOnRaw.
    onARaw=frshnOnARaw.
  }.

  frshnOnRaw:(scope,cExp) => option[cExp].
  frshnOnRaw(Sc,.cCnd(Lc,G,L,R)) => .some(valof{
      Sc1 = newVars(glVars(G,[]),Sc);
      valis .cCnd(Lc,foldExp(G,Sc1,frshnAlgebra),foldExp(L,Sc1,frshnAlgebra),foldExp(R,Sc,frshnAlgebra))
    }).
  frshnOnRaw(Sc,.cCnj(Lc,L,R)) => .some(valof{
      Sc1 = newVars(glVars(L,[]),Sc);
      valis .cCnj(Lc,foldExp(L,Sc1,frshnAlgebra),foldExp(R,Sc1,frshnAlgebra))
    }).
  frshnOnRaw(Sc,Trm) where .cDsj(Lc,L,R).=Trm => .some(valof{
      Sc1 = newVars(glVars(Trm,[]),Sc);
      valis .cDsj(Lc,foldExp(L,Sc1,frshnAlgebra),foldExp(R,Sc1,frshnAlgebra))
    }).
  -- The token is bound by the Try and used in the body; the error variable is
  -- bound by it and used in the handler. Both need fresh names when a branch
  -- carrying a try gets duplicated, or two copies share one local slot.
  frshnOnRaw(Sc,.cTry(Lc,B,Tk,E,H,Tp)) => .some(valof{
      Sc0 = newVars(ptnVrs(Tk,[]),pushScope(Sc));
      Sc1 = newVars(ptnVrs(E,[]),Sc0);
      valis .cTry(Lc,foldExp(B,Sc0,frshnAlgebra),foldExp(Tk,Sc0,frshnAlgebra),
	  foldExp(E,Sc1,frshnAlgebra),foldExp(H,Sc1,frshnAlgebra),Tp)
    }).
  frshnOnRaw(Sc,.cValof(Lc,Act,Tp)) =>
    .some(.cValof(Lc,foldAct(Act,pushScope(Sc),frshnAlgebra),Tp)).
  frshnOnRaw(_,_) default => .none.

  frshnOnARaw:(scope,aAction) => option[aAction].
  frshnOnARaw(Sc,.aSeq(Lc,.aDefn(LL,P,E),R)) => .some(valof{
      Sc1 = newVars(ptnVrs(P,[]),Sc);
      valis .aSeq(Lc,.aDefn(LL,foldExp(P,Sc1,frshnAlgebra),foldExp(E,Sc,frshnAlgebra)),foldAct(R,Sc1,frshnAlgebra))
    }).
  frshnOnARaw(Sc,.aSeq(Lc,.aMatch(LL,P,E),R)) => .some(valof{
      Sc1 = newVars(ptnVrs(P,[]),Sc);
      valis .aSeq(Lc,.aMatch(LL,foldExp(P,Sc1,frshnAlgebra),foldExp(E,Sc,frshnAlgebra)),foldAct(R,Sc1,frshnAlgebra))
    }).
  frshnOnARaw(Sc,.aIftte(Lc,C,L,R)) => .some(valof{
      Sc0 = pushScope(Sc);
      Sc1 = newVars(glVars(C,[]),Sc0);
      valis .aIftte(Lc,foldExp(C,Sc1,frshnAlgebra),foldAct(L,Sc1,frshnAlgebra),foldAct(R,Sc,frshnAlgebra))
    }).
  frshnOnARaw(Sc,.aWhile(Lc,C,B)) => .some(valof{
      Sc0 = pushScope(Sc);
      Sc1 = newVars(glVars(C,[]),Sc0);
      valis .aWhile(Lc,foldExp(C,Sc1,frshnAlgebra),foldAct(B,Sc1,frshnAlgebra))
    }).
  frshnOnARaw(_,_) default => .none.

  frshnCasesE:(cons[cCase[cExp]],scope) => cons[cCase[cExp]].
  frshnCasesE(Cs,Sc) => (Cs//((Lc,Ptn,Rep)) => valof{
      Sc1 = newVars(ptnVrs(Ptn,[]),pushScope(Sc));
      valis (Lc,foldExp(Ptn,Sc1,frshnAlgebra),foldExp(Rep,Sc1,frshnAlgebra))
    }).

  frshnCasesA:(cons[cCase[aAction]],scope) => cons[cCase[aAction]].
  frshnCasesA(Cs,Sc) => (Cs//((Lc,Ptn,Rep)) => valof{
      Sc1 = newVars(ptnVrs(Ptn,[]),pushScope(Sc));
      valis (Lc,foldExp(Ptn,Sc1,frshnAlgebra),foldAct(Rep,Sc1,frshnAlgebra))
    }).

  public implementation hasLoc[cDefn] => {
    locOf(Df) => case Df in {
      | .fnDef(Lc,_,_,_,_) => Lc
      | .prDef(Lc,_,_,_,_) => Lc
      | .glDef(Lc,_,_,_) => Lc
      | .tpDef(Lc,_,_,_) => Lc
      | .lblDef(Lc,_,_,_) => Lc
    }
  }

  public isTypeDef:(cDefn)=>boolean.
  isTypeDef(.tpDef(_,_,_,_)) => .true.
  isTypeDef(_) default => .false.

  public cName:(cV) => string.
  cName(.cV(Nm,_))=>Nm.

  public cType:(cV) => ltipe.
  cType(.cV(_,Tp)) => Tp.

  public isCond:(cExp)=>boolean.
  isCond(C) => case C in {
    | .cCnj(_,_,_)=>.true
    | .cDsj(_,_,_)=>.true
    | .cNeg(_,_)=>.true
    | .cCnd(_,_,L,R)=>(isCond(L)||isCond(R))
    | .cMatch(_,_,_)=>.true
    | _ default => .false
  }

  public isGround:(cExp) => boolean.
  isGround(T) => case T in {
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cFlt(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cTerm(_,_,_,Els) => {? E in Els *> isGround(E) ?}
    | .cClos(_,_,_,F,_) => isGround(F)
    | _ default => .false
  }

  public mergeGoal:(option[locn],option[cExp],option[cExp])=>option[cExp].
  mergeGoal(Lc,G1,G2) => case (G1,G2) in {
    | (G,.none) => G
    | (.none,G) => G
    | (.some(G),.some(H)) => .some(.cCnj(Lc,G,H))
  }

  public contract all e ~~ reform[e] ::= {
    mkCond:(option[locn],cExp,e,e)=>e.
    mkCase:(option[locn],cExp,cons[cCase[e]],e) => e.
    mkIndex:(option[locn],cExp,cons[cCase[e]],e) => e.
    decorateVar:(option[locn],string,cExp,e)=>e.
    pullWhere:(e) => (e,option[cExp]).
    mkLtt:(option[locn],cV,cExp,e) => e.
  }

  public falseEn(Lc) => .cTerm(Lc,"false",0,[]).
  public trueEn(Lc) => .cTerm(Lc,"true",1,[]).

  public isTrue(.cTerm(_,"true",1,[])) => .true.
  isTrue(_) default => .false.

  public isFalse(.cTerm(_,"false",0,[])) => .true.
  isFalse(_) default => .false.

  public implementation reform[cExp] => {.
    mkCond(Lc,Tst,Th,El) => valof{
      if .cCnd(_,T1,Th1,El1).=Th && El1==El then
	valis .cCnd(Lc,.cCnj(Lc,Tst,T1),Th1,El1)
      else if isTrue(Th) && isFalse(El) then
	valis Tst
      else if isFalse(Th) && isTrue(El) then
	valis .cNeg(Lc,Tst)
      else
      valis .cCnd(Lc,Tst,Th,El).
    }

    decorateVar(Lc,Nm,Vr,Val) where genDebug! && present(Val,(V)=>V==Vr) => .cVarNme(Lc,Nm,Vr,Val).
    decorateVar(Lc,Nm,Vr,Val) => Val.

    pullWhere(.cTerm(Lc,Lbl,Ix,Args)) where (NArgs,Gx) .= pullWheres(Args) =>
      (.cTerm(Lc,Lbl,Ix,NArgs),Gx).
    pullWhere(Exp) default => (Exp,.none).

    mkCase(Lc,Tst,[(PLc,Ptn,Val)],Deflt) => mkCond(Lc,.cMatch(PLc,Ptn,Tst),Val,Deflt).
    mkCase(Lc,V,Cases,Deflt) => .cCase(Lc,V,Cases,Deflt,typeOf(Deflt)).

    mkIndex(Lc,Tst,[(PLc,Ptn,Val)],Deflt) => mkCond(Lc,.cMatch(PLc,Ptn,Tst),Val,Deflt).
    mkIndex(Lc,V,Cases,Deflt) => .cIxCase(Lc,V,Cases,Deflt,typeOf(Deflt)).

    mkLtt(Lc,V,E,X) => .cLtt(Lc,V,E,X).
  .}

  public implementation reform[aAction] => {
    mkCond(Lc,Tst,Th,El) where
	.aIftte(Lc0,T1,Th1,El1).=Th && El1==El => .aIftte(Lc0,.cCnj(Lc,Tst,T1),Th1,El1).
    mkCond(Lc,.cMatch(_,.cAnon(_,_),_),Th,_) => Th.
    mkCond(Lc,.cMatch(_,.cVar(_,Vr),Vl),Th,_) => .aLtt(Lc,Vr,Vl,Th).
    mkCond(Lc,Tst,Th,El) => .aIftte(Lc,Tst,Th,El).

    decorateVar(Lc,Nm,Vr,Act) where genDebug! && present(Act,(V)=>V==Vr) => .aVarNme(Lc,Nm,Vr,Act).
    decorateVar(Lc,Nm,Vr,Act) => Act.

    pullWhere(A) => (A,.none).

    mkCase(Lc,Tst,[(PLc,Ptn,Val)],Deflt) => mkCond(Lc,.cMatch(PLc,Ptn,Tst),Val,Deflt).
    mkCase(Lc,V,Cases,Deflt) => .aCase(Lc,V,Cases,Deflt).

    mkIndex(Lc,Tst,[(PLc,Ptn,Val)],Deflt) => mkCond(Lc,.cMatch(PLc,Ptn,Tst),Val,Deflt).
    mkIndex(Lc,V,Cases,Deflt) => .aIxCase(Lc,V,Cases,Deflt).

    mkLtt(Lc,V,E,X) => .aLtt(Lc,V,E,X).
  }

  public pullWheres: all e ~~ reform[e],hasLoc[e] |= (cons[e])=>(cons[e],option[cExp]).
  pullWheres([]) => ([],.none).
  pullWheres([A,..As]) where (NA,NG).=pullWhere(A) && (NAs,Gx) .= pullWheres(As) =>
      ([NA,..NAs],mergeGoal(locOf(A),NG,Gx)).

  dfVars:(cons[cDefn],set[cV])=>set[cV].
  dfVars([.fnDef(_,Nm,Tp,_,_),..Ds],D) => dfVars(Ds,D\+.cV(Nm,Tp)).
  dfVars([.prDef(_,Nm,Tp,_,_),..Ds],D) => dfVars(Ds,D\+.cV(Nm,Tp)).
  dfVars([.glDef(_,Nm,Tp,_),..Ds],D) => dfVars(Ds,D\+.cV(Nm,Tp)).
  dfVars([_,..Ds],D) => dfVars(Ds,D).
  dfVars([],D) => D.

  dclVrs:(cons[decl],set[cV])=>set[cV].
  dclVrs(Decs,Vrs) => foldLeft(dclVr,Vrs,Decs).

  dclVr(Df,Vrs) => case Df in {
    | .funDec(_,_,Nm,Tp) => Vrs\+.cV(Nm,Tp::ltipe)
    | .varDec(_,_,Nm,Tp) => Vrs\+.cV(Nm,Tp::ltipe)
    | .cnsDec(_,_,Nm,_,Tp) => Vrs\+.cV(Nm,Tp::ltipe)
    | .implDec(_,_,Nm,Tp) => Vrs\+.cV(Nm,Tp::ltipe)
    | _ default => Vrs
  }

  public validProg:(cons[cDefn],cons[decl]) => ().
  validProg(Defs,Decls) => valof{

    D = dfVars(Defs,dclVrs(Decls,[]));

    for Df in Defs do{
      case Df in {
	| .fnDef(Lc,Nm,Tp,Args,Val) do {
	  D1 = foldLeft(((V,DD)=>DD\+V),D,Args);
	  if ~validE(Val,D1) then{
	    reportError("$(Df) not valid",Lc)
	  }
	}
	| .prDef(Lc,Nm,Tp,Args,Act) do {
	  D1 = foldLeft(((V,DD)=>DD\+V),D,Args);
	  if ~validA(Act,D1) then{
	    reportError("$(Df) not valid",Lc)
	  }
	}
	| .glDef(Lc,Nm,Tp,Val) do {
	  if ~validE(Val,D) then{
	    reportError("$(Df) not valid",Lc)
	  }
	}
	| _ do {}
      }
    };
    valis ()
  }

  validE:(cExp,set[cV]) => boolean.
  validE(Exp,Vrs) => case Exp in {
    | .cVoid(Lc) => .true
    | .cUnrch(_,_) => .true
    | .cAnon(Lc,_) => valof{
      reportError("anons not allowed in expressions",Lc);
      valis .false
    }
    | .cVar(Lc,V) =>  V .<. Vrs ?? .true || valof{
      reportError("variable $(V) not in scope",Lc);
      valis .false
    }
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cFlt(_,_) => .true
    | .cTerm(_,_,_,Args) => {? E in Args *> validE(E,Vrs) ?}
    | .cNth(_,R,_,_) => validE(R,Vrs)
    | .cSetNth(_,R,_,V) => validE(R,Vrs) && validE(V,Vrs)
    | .cClos(_,_,_,F,_) => validE(F,Vrs)
    | .cSv(_,_) => .true
    | .cSvSet(_,E,V) => validE(E,Vrs) && validE(V,Vrs)
    | .cCel(_,E,_) => validE(E,Vrs)
    | .cGet(_,E,_) => validE(E,Vrs)
    | .cCall(_,_,Args,_) => {? E in Args *> validE(E,Vrs) ?}
    | .cOCall(_,Op,Args,_) => validE(Op,Vrs) && {? E in Args *> validE(E,Vrs) ?}
    | .cECall(_,_,Args,_) => {? E in Args *> validE(E,Vrs) ?}
    | .cXECall(_,_,Args,_,Tk) => {? E in Args *> validE(E,Vrs) ?} && validE(Tk,Vrs)
    | .cThrw(_,Tk,E,_) => validE(Tk,Vrs) && validE(E,Vrs)
    | .cRsmThrw(_,F,Tk,E,_) => validE(F,Vrs) && validE(Tk,Vrs) && validE(E,Vrs)
    | .cSeq(_,L,R) => validE(L,Vrs) && validE(R,Vrs)
    | .cCnj(_,L,R) => valof{
      V1 = glVars(L,Vrs);
      valis validE(L,V1) && validE(R,V1)
    }
    | .cDsj(_,L,R) => validE(L,Vrs) && validE(R,Vrs)
    | .cNeg(_,R) => validE(R,Vrs)
    | .cCnd(_,Ts,L,R) => valof{
      V1 = glVars(Ts,Vrs);
      valis validE(Ts,V1) && validE(L,V1) && validE(R,Vrs)
    }
    | .cLtt(_,B,V,E) => validE(V,Vrs) && validE(E,Vrs\+B)
    | .cCase(_,G,Cs,Df,_) => validE(G,Vrs) && validCases(Cs,validE,Vrs) && validE(Df,Vrs)
    | .cIxCase(_,G,Cs,Df,_) => validE(G,Vrs) && validCases(Cs,validE,Vrs) && validE(Df,Vrs)
    | .cMatch(_,V,E) => valof{
      V1 = glVars(E,Vrs);
      valis validPtn(V,V1) && validE(E,V1)
    }
    | .cResum(_,L,R,_) => validE(L,Vrs) && validE(R,Vrs)
    | .cSusp(_,L,R,_) => validE(L,Vrs) && validE(R,Vrs)
    | .cRetyr(_,L,R,_) => validE(L,Vrs) && validE(R,Vrs)
    | .cVarNme(_,_,_,E) => validE(E,Vrs)
    | .cAbort(_,_) => .true
    | .cTry(_,B,Tk,E,H,_) => valof{
      -- the Try binds both the token (for the body) and the error variable
      V0 = ptnVrs(Tk,Vrs);
      V1 = ptnVrs(E,V0);
      valis validE(B,V0) && validE(H,V1)
    }
    | .cValof(_,A,_) => validA(A,Vrs)
  }

  validPtn:(cExp,set[cV]) => boolean.
  validPtn(Exp,Vrs) => case Exp in {
    | .cVoid(Lc) => .true
    | .cAnon(_,_) => .true
    | .cVar(_,_) => .true
    | .cInt(_,_) => .true
    | .cBig(_,_) => .true
    | .cChar(_,_) => .true
    | .cString(_,_) => .true
    | .cFlt(_,_) => .true
    | .cTerm(_,_,_,Args) => {? E in Args *> validPtn(E,Vrs) ?}
    | .cSvDrf(_,P,_) => validPtn(P,Vrs)
    | _ default => valof{
      reportError("invalid pattern: $(Exp)",locOf(Exp));
      valis .false
    }
  }

  validCases:all e ~~ (cons[cCase[e]],(e,set[cV])=>boolean,set[cV]) => boolean.
  validCases([],_,_) => .true.
  validCases([(_,A,E),..Cs],P,Vrs) => valof{
    D1 = ptnVrs(A,Vrs);
    valis validPtn(A,D1) && P(E,D1) && validCases(Cs,P,Vrs)
  }

  validA:(aAction,set[cV])=>boolean.
  validA(Ac,Vrs) => case Ac in {
    | .aNop(_) => .true
    | .aSeq(_,A1,A2) => valof{
      if .aDefn(_,P,V) .= A1 then{
	V1 = ptnVrs(P,Vrs);
	valis validPtn(P,V1) && validE(V,Vrs) && validA(A2,V1);
      } else if .aMatch(_,P,V) .= A1 then{
	V1 = ptnVrs(P,Vrs);
	valis validPtn(P,V1) && validE(V,Vrs) && validA(A2,V1);
      } else {
	valis validA(A1,Vrs) && validA(A2,Vrs)
      }
    }
    | .aLbld(_,_,A) => validA(A,Vrs)
    | .aBreak(_,L) => .true
    | .aValis(_,E) => validE(E,Vrs)
    | .aDo(_,E) => validE(E,Vrs)
    | .aSetNth(_,V,_,E) => validE(V,Vrs) && validE(E,Vrs)
    | .aDefn(_,P,E) => validPtn(P,ptnVrs(P,Vrs)) && validE(E,Vrs)
    | .aMatch(_,P,E) => validPtn(P,ptnVrs(P,Vrs)) && validE(E,Vrs)
    | .aAsgn(_,L,V) => validE(L,Vrs) && validE(V,Vrs)
    | .aCase(_,G,Cs,Df) => validE(G,Vrs) && validCases(Cs,validA,Vrs) && validA(Df,Vrs)
    | .aIxCase(_,G,Cs,Df) => validE(G,Vrs) && validCases(Cs,validA,Vrs) && validA(Df,Vrs)
    | .aIftte(_,G,Th,E) => valof{
      D1 = glVars(G,Vrs);
      valis validE(G,D1) && validA(Th,D1) && validA(E,Vrs)
    }
    | .aWhile(_,G,A) => valof{
      D1 = glVars(G,Vrs);
      valis validE(G,D1) && validA(A,D1)
    }
    | .aTry(_,B,Tk,E,Hs) => valof{
      V1 = ptnVrs(Tk,Vrs);
      V2 = ptnVrs(E,V1);
      valis validA(B,V1) && validA(Hs,V2)
    }
    | .aThrw(_,Tk,E) => validE(Tk,Vrs) && validE(E,Vrs)
    | .aLtt(_,B,V,A) => validE(V,Vrs) && validA(A,Vrs\+B)
    | .aVarNme(_,_,_,A) => validA(A,Vrs)
    | .aAbort(_,_) => .true
  }

  public ptnVrs:(cExp,set[cV]) => set[cV].
  ptnVrs(E,Vrs) => case E in {
    | .cVoid(_) => Vrs
    | .cAnon(_,_) => Vrs
    | .cVar(_,V) => Vrs\+V
    | .cInt(_,_) => Vrs
    | .cBig(_,_) => Vrs
    | .cChar(_,_) => Vrs
    | .cString(_,_) => Vrs
    | .cFlt(_,_) => Vrs
    | .cTerm(_,_,_,Args) => foldLeft(ptnVrs,Vrs,Args)
    | .cNth(_,R,_,_) => ptnVrs(R,Vrs)
    | .cSvDrf(_,S,_) => ptnVrs(S,Vrs)
  }

  public glVars:(cExp,set[cV])=>set[cV].
  glVars(G,Vrs) => case G in {
    | .cCnj(_,L,R) => glVars(R,glVars(L,Vrs))
    | .cDsj(_,L,R) => valof{
      D1 = glVars(L,[]);
      D2 = glVars(R,[]);
      valis Vrs\/(D1/\D2)
    }
    | .cNeg(_,R) => Vrs
    | .cCnd(_,Ts,L,R) => valof{
      D1 = glVars(Ts,glVars(L,[]));
      D2 = glVars(R,[]);
      valis Vrs\/(D1/\D2)
    }
    | .cMatch(_,P,_) => ptnVrs(P,Vrs)
    | _ default => Vrs
  }

  public contract all e ~~ present[e] ::= {
    present:(e,(cExp)=>boolean)=>boolean
  }

  public implementation present[cExp] => {
    present(E,F) => presentInExp(E,F)
  }

  public implementation present[aAction] => {
    present(A,F) => presentInAct(A,F)
  }

  public implementation present[cDefn] => {
    present(.fnDef(_,_,_,_,E),F) => presentInExp(E,F).
    present(.prDef(_,_,_,_,A),F) => presentInAct(A,F).
    present(.glDef(_,_,_,E),F) => presentInExp(E,F).
    present(_,_) default => .false
  }

  public lblUsed:(aAction,string) => boolean.
  lblUsed(A,Lb) => foldAct(A,((T)=>isBreak(T,Lb),(_)=>.false),presentAlgebra).

  public varUsed:all T ~~ present[T] |= (T,cV) => boolean.
  varUsed(T,V) => present(T,(Ex)=>(.cVar(_,VV).=Ex ?? VV==V || .false)).

  isBreak(.aBreak(_,Lb),Lb) => .true.
  isBreak(_,_) default => .false.

  /* present: check something being present */
  presentAlgebra:treeAlgebra[((aAction)=>boolean,(cExp)=>boolean),boolean,boolean].
  presentAlgebra = treeAlgebra{
    onVoid((_,ET),Lc)=>ET(.cVoid(Lc)).
    onAnon((_,ET),Lc,Tp)=>ET(.cAnon(Lc,Tp)).
    onUnrch((_,ET),Lc,Tp)=>ET(.cUnrch(Lc,Tp)).
    onVar((_,ET),Lc,V)=>ET(.cVar(Lc,V)).
    onCel(_,_,E,_)=>E.
    onGet(_,_,E,_)=>E.
    onInt((_,ET),Lc,Ix)=>ET(.cInt(Lc,Ix)).
    onChar((_,ET),Lc,Cx)=>ET(.cChar(Lc,Cx)).
    onBig((_,ET),Lc,Ix)=>ET(.cBig(Lc,Ix)).
    onFlt((_,ET),Lc,Dx)=>ET(.cFlt(Lc,Dx)).
    onString((_,ET),Lc,Sx)=>ET(.cString(Lc,Sx)).
    onTerm(_,_,_,_,Args)=>orAll(Args).
    onNth(_,_,R,_,_)=>R.
    onSetNth(_,_,R,_,E)=>R||E.
    onClos(_,_,_,_,F,_)=>F.
    onSv((_,ET),Lc,Tp)=>ET(.cSv(Lc,Tp)).
    onSvDrf(_,_,E,_)=>E.
    onSvSet(_,_,E,V)=>E||V.
    onCall((_,ET),Lc,Nm,Args,Tp)=>ET(.cCall(Lc,Nm,[],Tp))||orAll(Args).
    onOCall((_,ET),Lc,Op,Args,Tp)=>ET(.cOCall(Lc,.cVoid(Lc),[],Tp))||Op||orAll(Args).
    onECall((_,ET),Lc,Nm,Args,Tp)=>ET(.cECall(Lc,Nm,[],Tp))||orAll(Args).
    onXECall((_,ET),Lc,Nm,Args,Tp,Tk)=>ET(.cXECall(Lc,Nm,[],Tp,.cVoid(Lc)))||orAll(Args)||Tk.
    onSeq(_,_,L,R)=>L||R.
    onCnj(_,_,L,R)=>L||R.
    onDsj(_,_,L,R)=>L||R.
    onNeg(_,_,R)=>R.
    onCnd(_,_,T,L,R)=>T||L||R.
    onLtt(_,_,_,D,E)=>D||E.
    onCase(Env,_,Sel,Cases,Dflt,_)=>Sel||presentCasesE(Cases,Env)||Dflt.
    onIxCase(Env,_,Sel,Cases,Dflt,_)=>Sel||presentCasesE(Cases,Env)||Dflt.
    onMatch(_,_,P,E)=>P||E.
    onResum(_,_,T,M,_)=>T||M.
    onSusp(_,_,T,M,_)=>T||M.
    onRetyr(_,_,T,M,_)=>T||M.
    onVarNme(_,_,_,_,E)=>E.
    onAbort((_,ET),Lc,Ms)=>ET(.cAbort(Lc,Ms)).
    onTry(_,_,B,Tk,E,H,_)=>B||Tk||E||H.
    onThrw(_,_,Tk,E,_)=>Tk||E.
    onRsmThrw(_,_,F,Tk,E,_)=>F||Tk||E.
    onValof(_,_,A,_)=>A.

    onANop((AT,_),Lc)=>AT(.aNop(Lc)).
    onASeq(_,_,L,R)=>L||R.
    onALbld(_,_,_,A)=>A.
    onABreak((AT,_),Lc,L)=>AT(.aBreak(Lc,L)).
    onAValis(_,_,E)=>E.
    onADo(_,_,E)=>E.
    onASetNth(_,_,V,_,E)=>V||E.
    onADefn(_,_,_,E)=>E.
    onAMatch(_,_,P,E)=>P||E.
    onAAsgn(_,_,L,V)=>L||V.
    onACase(Env,_,G,Cs,D)=>G||presentCasesA(Cs,Env)||D.
    onAIxCase(Env,_,G,Cs,D)=>G||presentCasesA(Cs,Env)||D.
    onAIftte(_,_,G,Th,El)=>G||Th||El.
    onAWhile(_,_,G,B)=>G||B.
    onATry(_,_,B,Tk,E,H)=>B||Tk||E||H.
    onAThrw(_,_,Tk,E)=>Tk||E.
    onALtt(_,_,_,D,B)=>D||B.
    onAVarNme(_,_,_,_,B)=>B.
    onAAbort((AT,_),Lc,Ms)=>AT(.aAbort(Lc,Ms)).

    extendLtt(Nv,_)=>Nv.
    onRaw(_,_)=>.none.
    onARaw(_,_)=>.none.
    }.

  orAll:(cons[boolean]) => boolean.
  orAll(Bs) => foldLeft((B,Sf)=>B||Sf,.false,Bs).

  presentCasesE:(cons[cCase[cExp]],((aAction)=>boolean,(cExp)=>boolean)) => boolean.
  presentCasesE(Cs,Env) => case Cs in {
    | [] => .false
    | [(_,Ptn,Rep),..Rest] =>
      foldExp(Ptn,Env,presentAlgebra) || foldExp(Rep,Env,presentAlgebra) || presentCasesE(Rest,Env)
  }.

  presentCasesA:(cons[cCase[aAction]],((aAction)=>boolean,(cExp)=>boolean)) => boolean.
  presentCasesA(Cs,Env) => case Cs in {
    | [] => .false
    | [(_,Ptn,Rep),..Rest] =>
      foldExp(Ptn,Env,presentAlgebra) || foldAct(Rep,Env,presentAlgebra) || presentCasesA(Rest,Env)
  }.

  presentInExp:(cExp,(cExp)=>boolean) => boolean.
  presentInExp(E,F) => foldExp(E,((_)=>.false,F),presentAlgebra).

  presentInAct:(aAction,(cExp)=>boolean) => boolean.
  presentInAct(A,F) => foldAct(A,((_)=>.false,F),presentAlgebra).

  public freezeDefn:(cDefn) => data.
  freezeDefn(D) => case D in {
    | .fnDef(Lc,Nm,Tp,Vrs,Vl) => mkCons("fun",[Lc::data,.strg(Nm),frzeTp(Tp),
	mkTpl(Vrs//frzeVar),frzeExp(Vl)])
    | .prDef(Lc,Nm,Tp,Vrs,Act) => mkCons("prc",[Lc::data,.strg(Nm),frzeTp(Tp),
	mkTpl(Vrs//frzeVar),frzeAct(Act)])
    | .glDef(Lc,Nm,Tp,Vl) => mkCons("glb",[Lc::data,.strg(Nm),frzeTp(Tp),frzeExp(Vl)])
    | .tpDef(Lc,Tp,TpRl,Map) => mkCons("tpe",[Lc::data,encodeSig(Tp),
	.strg(encodeTpRlSignature(TpRl)),
	mkTpl(ixLeft((Lbl,Ix,Lst)=>[mkTpl([.symb(Lbl),.intgr(Ix)]),..Lst],[],Map))])
    | .lblDef(Lc,Lbl,Tp,Ix) => mkCons("cns",[Lc::data,.symb(Lbl),encodeSig(Tp),.intgr(Ix)])
  }

  frzeVar(.cV(Nm,Tp)) => mkTpl([.strg(Nm),frzeTp(Tp)]).

  frzeExp:(cExp)=>data.
  frzeExp(Ex) => case Ex in {
    | .cVoid(Lc) => mkCons("void",[Lc::data])
    | .cAnon(Lc,Tp) => mkCons("anon",[Lc::data,frzeTp(Tp)])
    | .cUnrch(Lc,Tp) => mkCons("unreachable",[Lc::data,frzeTp(Tp)])
    | .cVar(Lc,.cV(V,Tp)) => mkCons("var",[Lc::data,.strg(V),frzeTp(Tp)])
    | .cInt(Lc,Ix) => mkCons("int",[Lc::data,.intgr(Ix)])
    | .cChar(Lc,Cx) => mkCons("chr",[Lc::data,.chr(Cx)])
    | .cFlt(Lc,Dx) => mkCons("flt",[Lc::data,.flot(Dx)])
    | .cBig(Lc,Bx) => mkCons("big",[Lc::data,.strg(Bx::string)])
    | .cString(Lc,Sx) => mkCons("str",[Lc::data,.strg(Sx)])
    | .cTerm(Lc,Nm,Ix,Args) => mkCons("term",[Lc::data,.strg(Nm),.intgr(Ix),mkTpl(Args//frzeExp)])
    | .cNth(Lc,T,Ix,Tp) => mkCons("nth",[Lc::data,frzeExp(T),.intgr(Ix),
	frzeTp(Tp)])
    | .cSetNth(Lc,T,Ix,R) => mkCons("setnth",[Lc::data,frzeExp(T),.intgr(Ix),
	frzeExp(R)])
    | .cClos(Lc,N,A,F,Tp) => mkCons("clos",[Lc::data,.strg(N),.intgr(A),frzeExp(F),
	frzeTp(Tp)])
    | .cSv(Lc,Tp) => mkCons("sav",[Lc::data,frzeTp(Tp)])
    | .cSvDrf(Lc,E,Tp) => mkCons("svget",[Lc::data,frzeExp(E),frzeTp(Tp)])
    | .cSvSet(Lc,E,V) => mkCons("svset",[Lc::data,frzeExp(E),frzeExp(V)])
    | .cCall(Lc,Nm,Args,Tp) => mkCons("call",[Lc::data,.strg(Nm),mkTpl(Args//frzeExp),
	frzeTp(Tp)])
    | .cOCall(Lc,Op,Args,Tp) => mkCons("ocll",[Lc::data,frzeExp(Op),
	mkTpl(Args//frzeExp),frzeTp(Tp)])
    | .cECall(Lc,Nm,Args,Tp) => mkCons("ecall",[Lc::data,.strg(Nm),mkTpl(Args//frzeExp),
	frzeTp(Tp)])
    | .cXECall(Lc,Nm,Args,Tp,Tk) => mkCons("xecall",[Lc::data,.strg(Nm),
	mkTpl(Args//frzeExp),frzeTp(Tp),frzeExp(Tk)])
    | .cCel(Lc,E,Tp) => mkCons("cel",[Lc::data,frzeExp(E),frzeTp(Tp)])
    | .cGet(Lc,E,Tp) => mkCons("get",[Lc::data,frzeExp(E),frzeTp(Tp)])
    | .cThrw(Lc,Tk,X,Tp) => mkCons("throw",[Lc::data,frzeExp(Tk),frzeExp(X),frzeTp(Tp)])
    | .cRsmThrw(Lc,F,Tk,X,Tp) =>
      mkCons("rsmthrow",[Lc::data,frzeExp(F),frzeExp(Tk),frzeExp(X),frzeTp(Tp)])
    | .cSeq(Lc,L,R) => mkCons("seq",[Lc::data,frzeExp(L),frzeExp(R)])
    | .cCnj(Lc,L,R) => mkCons("cnj",[Lc::data,frzeExp(L),frzeExp(R)])
    | .cDsj(Lc,L,R) => mkCons("dsj",[Lc::data,frzeExp(L),frzeExp(R)])
    | .cNeg(Lc,R) => mkCons("neg",[Lc::data,frzeExp(R)])
    | .cCnd(Lc,T,L,R) => mkCons("cnd",[Lc::data,frzeExp(T),frzeExp(L),frzeExp(R)])
    | .cMatch(Lc,L,R) => mkCons("mtch",[Lc::data,frzeExp(L),frzeExp(R)])
    | .cLtt(Lc,.cV(V,Tp),B,X) => mkCons("ltt",[Lc::data,.strg(V),frzeTp(Tp),
	frzeExp(B),frzeExp(X)])
    | .cCase(Lc,G,Cs,Df,Tp) => mkCons("case",[Lc::data,frzeExp(G),
	freezeCases(Cs,frzeExp),frzeExp(Df),frzeTp(Tp)])
    | .cIxCase(Lc,G,Cs,Df,Tp) => mkCons("index",[Lc::data,frzeExp(G),
	freezeCases(Cs,frzeExp),frzeExp(Df),frzeTp(Tp)])
    | .cAbort(Lc,Msg) => mkCons("abrt",[Lc::data,.strg(Msg)])
    | .cTry(Lc,B,Tk,E,H,Tp) => mkCons("try",[Lc::data,frzeExp(B),frzeExp(Tk),frzeExp(E),frzeExp(H),frzeTp(Tp)])
    | .cResum(Lc,L,R,Tp) => mkCons("rsme",[Lc::data,frzeExp(L),frzeExp(R),frzeTp(Tp)])
    | .cSusp(Lc,L,R,Tp) => mkCons("susp",[Lc::data,frzeExp(L),frzeExp(R),frzeTp(Tp)])
    | .cRetyr(Lc,L,R,Tp) => mkCons("retyr",[Lc::data,frzeExp(L),frzeExp(R),frzeTp(Tp)])
    | .cVarNme(Lc,N,V,B) => mkCons("vrs",[Lc::data,.strg(N),frzeExp(V),frzeExp(B)])
    | .cValof(Lc,A,Tp) => mkCons("valof",[Lc::data,frzeAct(A),frzeTp(Tp)])
  }

  freezeCases:all e ~~ (cons[cCase[e]],(e)=>data) => data.
  freezeCases(Cs,F) => mkTpl(Cs//((Lc,Pt,E))=>mkTpl([Lc::data,frzeExp(Pt),F(E)])).

  frzeTp:(ltipe)=>data.
  frzeTp(Tp) => .strg(Tp::string).

  frzeAct:(aAction)=>data.
  frzeAct(Ac) => case Ac in {
    | .aNop(Lc) => mkCons("nop",[Lc::data])
    | .aSeq(Lc,L,R) => mkCons("seq",[Lc::data,frzeAct(L),frzeAct(R)])
    | .aLbld(Lc,L,I) => mkCons("lbld",[Lc::data,.strg(L),frzeAct(I)])
    | .aBreak(Lc,L) => mkCons("brek",[Lc::data,.strg(L)])
    | .aValis(Lc,V) => mkCons("vls",[Lc::data,frzeExp(V)])
    | .aDo(Lc,V) => mkCons("do",[Lc::data,frzeExp(V)])
    | .aSetNth(Lc,V,Ix,E) => mkCons("setix",[Lc::data,frzeExp(V),.intgr(Ix),frzeExp(E)])
    | .aDefn(Lc,P,V) => mkCons("defn",[Lc::data,frzeExp(P),frzeExp(V)])
    | .aMatch(Lc,P,V) => mkCons("match",[Lc::data,frzeExp(P),frzeExp(V)])
    | .aAsgn(Lc,P,V) => mkCons("asgn",[Lc::data,frzeExp(P),frzeExp(V)])
    | .aCase(Lc,G,C,D) => mkCons("case",[Lc::data,frzeExp(G),
	freezeCases(C,frzeAct),frzeAct(D)])
    | .aIxCase(Lc,G,C,D) => mkCons("index",[Lc::data,frzeExp(G),
	freezeCases(C,frzeAct),frzeAct(D)])
    | .aIftte(Lc,T,L,R) => mkCons("iftt",[Lc::data,frzeExp(T),frzeAct(L),frzeAct(R)])
    | .aWhile(Lc,T,I) => mkCons("whle",[Lc::data,frzeExp(T),frzeAct(I)])
    | .aTry(Lc,B,Tk,E,H) => mkCons("try",[Lc::data,frzeAct(B),frzeExp(Tk),frzeExp(E),frzeAct(H)])
    | .aThrw(Lc,Tk,E) => mkCons("throw",[Lc::data,frzeExp(Tk),frzeExp(E)])
    | .aLtt(Lc,.cV(V,Tp),B,X) => mkCons("ltt",[Lc::data,.strg(V),frzeTp(Tp),
	frzeExp(B),frzeAct(X)])
    | .aVarNme(Lc,N,V,B) => mkCons("vrs",[Lc::data,.strg(N),frzeExp(V),frzeAct(B)])
    | .aAbort(Lc,Msg) => mkCons("abrt",[Lc::data,.strg(Msg)])
  }

  public thawDefn:raises exception |= (data) => cDefn.
  thawDefn(D) => case D in {
    | .term("fun",[Lc,.strg(Nm),Sig,.term(_,Vrs),Vl]) =>
      .fnDef(thawLoc(Lc),Nm,thwTp(Sig),Vrs//thawVr,thwTrm(Vl))
    | .term("prc",[Lc,.strg(Nm),Sig,.term(_,Vrs),Act]) =>
      .prDef(thawLoc(Lc),Nm,thwTp(Sig),(Vrs//thawVr),thawAct(Act))
    | .term("glb",[Lc,.strg(V),Sig,Vl]) =>
      .glDef(thawLoc(Lc),V,thwTp(Sig),thwTrm(Vl))
    | .term("tpe",[Lc,Sig,.strg(RlSig),.term(_,Map)]) =>
      .tpDef(thawLoc(Lc),decodeSig(Sig),decodeTypeRuleSignature(RlSig),
      foldLeft((.term(_,[.symb(Lbl),.intgr(Ix)]),Mp)=>Mp[Lbl->Ix],[],Map))
    | .term("cns",[Lc,.symb(Lbl),Sig,.intgr(Ix)]) =>
      .lblDef(thawLoc(Lc),Lbl,decodeSig(Sig),Ix)
  }

  thawVr:raises exception |= (data) => cV.
  thawVr(.term(_,[.strg(Vn),Sig]))=>.cV(Vn,thwTp(Sig)).

  thwTrm:raises exception |= (data) => cExp.
  thwTrm(D) => case D in {
    | .term("void",[Lc]) => .cVoid(thawLoc(Lc))
    | .term("anon",[Lc,Sig]) => .cAnon(thawLoc(Lc),thwTp(Sig))
    | .term("unreachable",[Lc,Sig]) => .cUnrch(thawLoc(Lc),thwTp(Sig))
    | .term("var",[Lc,.strg(V),Sig]) => .cVar(thawLoc(Lc),.cV(V,thwTp(Sig)))
    | .term("int",[Lc,.intgr(Ix)]) => .cInt(thawLoc(Lc),Ix)
    | .term("chr",[Lc,.chr(Ix)]) => .cChar(thawLoc(Lc),Ix)
    | .term("flt",[Lc,.flot(Dx)]) => .cFlt(thawLoc(Lc),Dx)
    | .term("big",[Lc,.strg(Bx)]) => .cBig(thawLoc(Lc),Bx::bigint)
    | .term("str",[Lc,.strg(Sx)]) => .cString(thawLoc(Lc),Sx)
    | .term("term",[Lc,.strg(Nm),.intgr(Ix),.term(_,Args)]) => .cTerm(thawLoc(Lc),Nm,Ix,thwTerms(Args))
    | .term("nth",[Lc,E,.intgr(Ix),Sig]) =>
      .cNth(thawLoc(Lc),thwTrm(E),Ix,thwTp(Sig))
    | .term("setnth",[Lc,E,.intgr(Ix),R]) =>
      .cSetNth(thawLoc(Lc),thwTrm(E),Ix,thwTrm(R))
    | .term("clos",[Lc,.strg(N),.intgr(A),F,Sig]) =>
      .cClos(thawLoc(Lc),N,A,thwTrm(F),thwTp(Sig))
    | .term("sav",[Lc,Sig]) => .cSv(thawLoc(Lc),thwTp(Sig))
    | .term("svget",[Lc,E,Sig]) => .cSvDrf(thawLoc(Lc),thwTrm(E),thwTp(Sig))
    | .term("svset",[Lc,E,V]) => .cSvSet(thawLoc(Lc),thwTrm(E),thwTrm(V))
    | .term("cel",[Lc,E,Sig]) => .cCel(thawLoc(Lc),thwTrm(E),thwTp(Sig))
    | .term("get",[Lc,E,Sig]) => .cGet(thawLoc(Lc),thwTrm(E),thwTp(Sig))
    | .term("call",[Lc,.strg(Nm),.term(_,Args),Sig]) =>
      .cCall(thawLoc(Lc),Nm,thwTerms(Args),thwTp(Sig))
    | .term("ocll",[Lc,Op,.term(_,Args),Sig]) =>
      .cOCall(thawLoc(Lc),thwTrm(Op),thwTerms(Args),thwTp(Sig))
    | .term("ecall",[Lc,.strg(Nm),.term(_,Args),Sig]) =>
      .cECall(thawLoc(Lc),Nm,thwTerms(Args),thwTp(Sig))
    | .term("xecall",[Lc,.strg(Nm),.term(_,Args),Sig,KTrm]) =>
      .cXECall(thawLoc(Lc),Nm,thwTerms(Args),thwTp(Sig),thwTrm(KTrm))
    | .term("throw",[Lc,Tk,Op,Sig]) =>
      .cThrw(thawLoc(Lc),thwTrm(Tk),thwTrm(Op),thwTp(Sig))
    | .term("rsmthrow",[Lc,F,Tk,Op,Sig]) =>
      .cRsmThrw(thawLoc(Lc),thwTrm(F),thwTrm(Tk),thwTrm(Op),thwTp(Sig))
    | .term("seq",[Lc,L,R]) =>
      .cSeq(thawLoc(Lc),thwTrm(L),thwTrm(R))
    | .term("cnj",[Lc,L,R]) =>
      .cCnj(thawLoc(Lc),thwTrm(L),thwTrm(R))
    | .term("dsj",[Lc,L,R]) =>
      .cDsj(thawLoc(Lc),thwTrm(L),thwTrm(R))
    | .term("neg",[Lc,R]) =>
      .cNeg(thawLoc(Lc),thwTrm(R))
    | .term("cnd",[Lc,T,L,R]) =>
      .cCnd(thawLoc(Lc),thwTrm(T),thwTrm(L),thwTrm(R))
    | .term("mtch",[Lc,L,R]) => .cMatch(thawLoc(Lc),thwTrm(L),thwTrm(R))
    | .term("ltt",[Lc,.strg(V),Sig,B,X]) =>
      .cLtt(thawLoc(Lc),.cV(V,thwTp(Sig)),thwTrm(B),thwTrm(X))
    | .term("case",[Lc,G,Cs,Df,Sig]) => .cCase(thawLoc(Lc),thwTrm(G),
      thawCases(Cs,thwTrm),thwTrm(Df),thwTp(Sig))
    | .term("index",[Lc,G,Cs,Df,Sig]) => .cIxCase(thawLoc(Lc),thwTrm(G),
      thawCases(Cs,thwTrm),thwTrm(Df),thwTp(Sig))
    | .term("abrt",[Lc,.strg(M)]) => .cAbort(thawLoc(Lc),M)
    | .term("try",[Lc,B,Tk,E,H,Sig]) =>
      .cTry(thawLoc(Lc),thwTrm(B),thwTrm(Tk),thwTrm(E),thwTrm(H),thwTp(Sig))
    | .term("rsme",[Lc,L,R,Sig]) => .cResum(thawLoc(Lc),thwTrm(L),thwTrm(R),thwTp(Sig))
    | .term("susp",[Lc,L,R,Sig]) => .cSusp(thawLoc(Lc),thwTrm(L),thwTrm(R),thwTp(Sig))
    | .term("retyr",[Lc,L,R,Sig]) => .cRetyr(thawLoc(Lc),thwTrm(L),thwTrm(R),thwTp(Sig))
    | .term("vrs",[Lc,.strg(N),V,B]) => .cVarNme(thawLoc(Lc),N,thwTrm(V),thwTrm(B))
    | .term("valof",[Lc,A,T]) => .cValof(thawLoc(Lc),thawAct(A),thwTp(T))
  }

  thwTerms:raises exception |= (cons[data]) => cons[cExp].
  thwTerms([]) => [].
  thwTerms([A,..As]) => [thwTrm(A),..thwTerms(As)].

  thwTp:raises exception |= (data) => ltipe.
  thwTp(.strg(Sg)) where (Tp,[]) .= decTp(Sg::cons[char]) => Tp.

  thawLoc(L:data) => L::option[locn].

  thawCases:all e ~~ (data,(data)=>e) => cons[cCase[e]].
  thawCases(.term(_,Args),T) => (Args//(.term(_,[Lc,P,E]))=>
      (thawLoc(Lc),(try thwTrm(P) catch { (_:exception) => unreachable}),(try T(E) catch { (_:exception) => unreachable}))).

  thawAct:raises exception |= (data) => aAction.
  thawAct(A) => case A in {
    | .term("nop",[Lc]) => .aNop(thawLoc(Lc))
    | .term("seq",[Lc,L,R]) => .aSeq(thawLoc(Lc),thawAct(L),thawAct(R))
    | .term("lbld",[Lc,.strg(L),I]) => .aLbld(thawLoc(Lc),L,thawAct(I))
    | .term("brek",[Lc,.strg(L)]) => .aBreak(thawLoc(Lc),L)
    | .term("vls",[Lc,V]) => .aValis(thawLoc(Lc),thwTrm(V))
    | .term("do",[Lc,V]) => .aDo(thawLoc(Lc),thwTrm(V))
    | .term("setix",[Lc,V,.intgr(Ix),E]) => .aSetNth(thawLoc(Lc),thwTrm(V),Ix,thwTrm(E))
    | .term("defn",[Lc,P,V]) => .aDefn(thawLoc(Lc),thwTrm(P),thwTrm(V))
    | .term("match",[Lc,P,V]) => .aMatch(thawLoc(Lc),thwTrm(P),thwTrm(V))
    | .term("asgn",[Lc,P,V]) => .aAsgn(thawLoc(Lc),thwTrm(P),thwTrm(V))
    | .term("case",[Lc,G,C,D]) => .aCase(thawLoc(Lc),thwTrm(G),thawCases(C,thawAct),
      thawAct(D))
    | .term("index",[Lc,G,C,D]) => .aIxCase(thawLoc(Lc),thwTrm(G),thawCases(C,thawAct),
      thawAct(D))
    | .term("iftt",[Lc,T,L,R]) => .aIftte(thawLoc(Lc),thwTrm(T),thawAct(L),thawAct(R))
    | .term("whle",[Lc,T,I]) => .aWhile(thawLoc(Lc),thwTrm(T),thawAct(I))
    | .term("try",[Lc,B,Tk,E,H]) => .aTry(thawLoc(Lc),thawAct(B),thwTrm(Tk),thwTrm(E),thawAct(H))
    | .term("throw",[Lc,Tk,E]) => .aThrw(thawLoc(Lc),thwTrm(Tk),thwTrm(E))
    | .term("vrs",[Lc,.strg(N),V,B]) => .aVarNme(thawLoc(Lc),N,thwTrm(V),thawAct(B))
    | .term("ltt",[Lc,.strg(V),Sig,B,X]) =>
      .aLtt(thawLoc(Lc),.cV(V,thwTp(Sig)),thwTrm(B),thawAct(X))
    | .term("abrt",[Lc,.strg(M)]) => .aAbort(thawLoc(Lc),M)
  }

  glSpec ~> (string,cDefn,cons[string]).

  public implementation hasName[cDefn->>string] => {
    nameOf(.fnDef(_,Nm,_,_,_)) => Nm.
    nameOf(.prDef(_,Nm,_,_,_)) => Nm.
    nameOf(.glDef(_,Nm,_,_)) => Nm.
    nameOf(.tpDef(_,Tp,_,_)) => tpName(Tp).
    nameOf(.lblDef(_,.tLbl(Nm,_),_,_)) => Nm.
  }

  public sortDefs:(cons[cDefn]) => cons[cons[cDefn]].
  sortDefs(Defs) => valof{
    Globals : map[string,cDefn];
    Globals = { nameOf(Df)->Df | Df in Defs };
    AllRefs = foldRight((Df,A)=>[(nameOf(Df),Df,findRefs(Df,Globals)),..A],([]:cons[glSpec]),Defs);
    valis (topsort(AllRefs) // ((G) => (G//(((_,Df,_))=>Df))));
  }

  implementation depends[glSpec->>string] => {
    references((_,_,Refs)) => Refs.
    defined((Nm,_,_),Rf) => Nm==Rf.
  }

  findRefs:(cDefn,map[string,cDefn])=> cons[string].
  findRefs(Df,Gls) => let{
    findVRef(.cVar(_,.cV(V,_)),.inExp,SoF) =>
      ({? _ ?= Gls[V] && ~ V in SoF ?} ?? [V,..SoF] || SoF).
    findVRef(_,_,SoF) default => SoF.
  } in let{
    findD:(cDefn)=> cons[string].
    findD(.fnDef(_,_,_,_,Vl)) => foldV(Vl,.inExp,findVRef,[]).
    findD(.prDef(_,_,_,_,A)) => foldA(A,findVRef,[]).
    findD(.glDef(_,_,_,Vl)) => foldV(Vl,.inExp,findVRef,[]).
    findD(_) default => [].
  } in findD(Df).

  public vMode ::= .inExp | .inPtn.

  public foldV:all a ~~ (cExp,vMode,(cExp,vMode,a)=>a,a) => a.
  foldV(Ex,Mode,Fn,SoF) => case Ex in {
    | .cVoid(_) => SoF
    | .cAnon(_,_) => SoF
    | .cUnrch(_,_) => SoF
    | .cVar(_,_) => Fn(Ex,Mode,SoF)
    | .cInt(_,Ix) => SoF
    | .cChar(_,Cx) => SoF
    | .cFlt(_,Dx) => SoF
    | .cBig(_,Bx) => SoF
    | .cString(_,Sx) => SoF
    | .cTerm(Lc,Lb,_,Args) => foldRight((Arg,SF)=>foldV(Arg,Mode,Fn,SF),Fn(.cVar(Lc,.cV(Lb,.ptr)),Mode,SoF),Args)
    | .cNth(_,T,_,_) => foldV(T,Mode,Fn,SoF)
    | .cSetNth(_,T,_,R) => foldV(T,Mode,Fn,foldV(R,Mode,Fn,SoF))
    | .cClos(Lc,Nm,_,Fr,Tp) => foldV(Fr,Mode,Fn,Fn(.cVar(Lc,.cV(Nm,Tp)),Mode,SoF))
    | .cSv(_,_) => SoF
    | .cSvDrf(_,E,_) => foldV(E,Mode,Fn,SoF)
    | .cSvSet(_,E,V) => foldV(V,Mode,Fn,foldV(E,Mode,Fn,SoF))
    | .cCel(Lc,E,Tp) => foldV(E,Mode,Fn,SoF)
    | .cGet(Lc,E,Tp) => foldV(E,Mode,Fn,SoF)
    | .cCall(Lc,F,Args,Tp) => foldRight((Arg,SF)=>foldV(Arg,Mode,Fn,SF),Fn(.cVar(Lc,.cV(F,Tp)),Mode,SoF),Args)
    | .cOCall(_,Op,Args,_) => foldRight((Arg,SF)=>foldV(Arg,Mode,Fn,SF),foldV(Op,Mode,Fn,SoF),Args)
    | .cECall(_,_,Args,_) => foldRight((Arg,SF)=>foldV(Arg,Mode,Fn,SF),SoF,Args)
    | .cXECall(_,_,Args,_,Tk) => foldRight((Arg,SF)=>foldV(Arg,Mode,Fn,SF),foldV(Tk,Mode,Fn,SoF),Args)
    | .cThrw(_,Tk,X,_) => foldV(X,Mode,Fn,foldV(Tk,Mode,Fn,SoF))
    | .cRsmThrw(_,F,Tk,X,_) =>
      foldV(X,Mode,Fn,foldV(Tk,Mode,Fn,foldV(F,Mode,Fn,SoF)))
    | .cSeq(_,L,R) => foldV(R,Mode,Fn,foldV(L,Mode,Fn,SoF))
    | .cCnj(_,L,R) => foldV(R,Mode,Fn,foldV(L,Mode,Fn,SoF))
    | .cDsj(_,L,R) => foldV(R,Mode,Fn,foldV(L,Mode,Fn,SoF))
    | .cNeg(_,R) => foldV(R,Mode,Fn,SoF)
    | .cCnd(_,T,L,R) => foldV(R,Mode,Fn,foldV(L,Mode,Fn,foldV(T,Mode,Fn,SoF)))
    | .cMatch(_,L,R) => foldV(R,.inExp,Fn,foldV(L,.inPtn,Fn,SoF))
    | .cLtt(_,_,B,X) => foldV(X,Mode,Fn,foldV(B,.inExp,Fn,SoF))
    | .cCase(_,G,Cs,Df,_) =>
      foldV(Df,.inExp,Fn,foldECases(Cs,Mode,Fn,foldV(G,.inExp,Fn,SoF)))
    | .cIxCase(_,G,Cs,Df,_) =>
      foldV(Df,.inExp,Fn,foldECases(Cs,Mode,Fn,foldV(G,.inExp,Fn,SoF)))
    | .cAbort(_,_) => SoF
    | .cTry(_,B,Tk,E,H,_) => foldV(H,.inExp,Fn,foldV(B,.inExp,Fn,foldV(E,.inExp,Fn,foldV(Tk,.inExp,Fn,SoF))))
    | .cResum(_,L,R,_) => foldV(R,.inExp,Fn,foldV(L,.inPtn,Fn,SoF))
    | .cSusp(_,L,R,_) => foldV(R,.inExp,Fn,foldV(L,.inPtn,Fn,SoF))
    | .cRetyr(_,L,R,_) => foldV(R,.inExp,Fn,foldV(L,.inPtn,Fn,SoF))
    | .cVarNme(_,_,_,B) => foldV(B,Mode,Fn,SoF)
    | .cValof(_,A,_) => foldA(A,Fn,SoF)
  }

  foldECases:all a ~~ (cons[cCase[cExp]],vMode,(cExp,vMode,a)=>a,a)=>a.
  foldECases(Cs,Mode,Fn,SoF) =>
    foldRight(((_,Pt,E),SF)=>foldV(E,Mode,Fn,foldV(Pt,.inPtn,Fn,SF)),SoF,Cs).


  foldA:all a ~~ (aAction,(cExp,vMode,a)=>a,a) => a.
  foldA(Ac,Fn,SoF) => case Ac in {
    | .aNop(_) => SoF
    | .aSeq(_,L,R) => foldA(R,Fn,foldA(L,Fn,SoF))
    | .aLbld(_,L,I) => foldA(I,Fn,SoF)
    | .aBreak(_,L) => SoF
    | .aValis(_,V) => foldV(V,.inExp,Fn,SoF)
    | .aDo(_,V) => foldV(V,.inExp,Fn,SoF)
    | .aSetNth(_,V,Ix,E) => foldV(E,.inExp,Fn,foldV(V,.inExp,Fn,SoF))
    | .aDefn(_,P,V) => foldV(V,.inExp,Fn,foldV(P,.inPtn,Fn,SoF))
    | .aMatch(_,P,V) => foldV(V,.inExp,Fn,foldV(P,.inPtn,Fn,SoF))
    | .aAsgn(_,P,V) => foldV(V,.inExp,Fn,foldV(P,.inExp,Fn,SoF))
    | .aCase(_,G,C,D) => foldA(D,Fn,foldACases(C,Fn,foldV(G,.inExp,Fn,SoF)))
    | .aIxCase(_,G,C,D) => foldA(D,Fn,foldACases(C,Fn,foldV(G,.inExp,Fn,SoF)))
    | .aIftte(_,T,L,R) => foldA(R,Fn,foldA(L,Fn,foldV(T,.inExp,Fn,SoF)))
    | .aWhile(_,T,I) => foldA(I,Fn,foldV(T,.inExp,Fn,SoF))
    | .aTry(_,B,Tk,E,H) => foldA(B,Fn,foldA(H,Fn,foldV(Tk,.inExp,Fn,SoF)))
    | .aThrw(_,Tk,E) => foldV(E,.inExp,Fn,foldV(Tk,.inExp,Fn,SoF))
    | .aVarNme(_,_,_,B) => foldA(B,Fn,SoF)
    | .aLtt(_,_,B,A) => foldA(A,Fn,foldV(B,.inExp,Fn,SoF))
    | .aAbort(_,_) => SoF
  }

  foldACases:all a ~~ (cons[cCase[aAction]],(cExp,vMode,a)=>a,a)=>a.
  foldACases(Cs,Fn,SoF) =>
    foldRight(((_,Pt,A),SF)=>foldA(A,Fn,foldV(Pt,.inPtn,Fn,SF)),SoF,Cs).

  public genVar:(string,ltipe)=>cV.
  genVar(Pr,Tp) => .cV(genId(Pr),Tp).
}
